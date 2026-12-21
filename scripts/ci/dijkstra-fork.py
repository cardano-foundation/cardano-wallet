#!/usr/bin/env python3
"""Exercise a real Conway -> Dijkstra transition using the wallet's local-cluster.

Run with local-cluster, cardano-node and cardano-cli on PATH. The scheduled
fork is confined to a temporary copy of the testnet configuration.
"""

import argparse
from contextlib import contextmanager
from urllib.request import Request, urlopen
from urllib.error import HTTPError, URLError
import json
import os
from pathlib import Path
import shutil
import signal
import socket
import subprocess as sp
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
FORK_EPOCH = 4


def free_port():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        return str(sock.getsockname()[1])


def stop(process):
    if process.poll() is None:
        os.killpg(process.pid, signal.SIGINT)
        try:
            process.wait(timeout=15)
        except sp.TimeoutExpired:
            os.killpg(process.pid, signal.SIGKILL)
            process.wait()


def check_fork(work, cluster):
    node = work / "node.socket"
    deadline = time.monotonic() + 150
    last = None
    advances = 0
    while time.monotonic() < deadline:
        time.sleep(0.5)
        if cluster.poll() is not None:
            raise RuntimeError(f"local-cluster exited with {cluster.returncode}")
        if not node.exists():
            continue
        tip = json.loads(
            sp.check_output(
                [
                    "cardano-cli",
                    "query",
                    "tip",
                    "--testnet-magic",
                    "42",
                    "--socket-path",
                    node,
                ],
                timeout=10,
            )
        )
        if not tip.get("block"):
            continue
        expected = "Conway" if tip["epoch"] < FORK_EPOCH else "Dijkstra"
        if tip["era"] != expected:
            raise RuntimeError(f"Expected {expected}, got {tip}")
        if last is None and expected != "Conway":
            raise RuntimeError("Missed the Conway part of the test")
        if last is None or last["era"] != expected:
            print("Observed", tip, flush=True)
        if expected == "Dijkstra":
            if tip["epoch"] != FORK_EPOCH and not advances:
                raise RuntimeError("Missed the transition epoch")
            if tip["block"] > last["block"] and tip["slot"] > last["slot"]:
                advances += 1
            if advances >= 4:
                print("Chain advanced after fork", tip, flush=True)
                return
        last = tip
    raise TimeoutError(f"Fork did not complete, last tip {last}")


def api(port, path, body=None):
    request = Request(
        f"http://127.0.0.1:{port}/v2/{path}",
        data=json.dumps(body).encode() if body else None,
        headers={"Content-Type": "application/json"},
    )
    try:
        with urlopen(request, timeout=8) as response:
            return json.load(response)
    except HTTPError as exc:
        raise RuntimeError(f"{path}: {exc.read().decode()}") from exc


def fund(work, address):
    faucet = work / "configs/faucet-addrs/faucet99"
    network = ["--testnet-magic", "42", "--socket-path", work / "node.socket"]
    utxo = json.loads(
        sp.check_output(
            [
                "cardano-cli",
                "query",
                "utxo",
                *network,
                "--output-json",
                "--address",
                faucet.with_suffix(".addr").read_text().strip(),
            ],
            timeout=10,
        )
    )
    (txin,) = utxo
    tx = ["cardano-cli", "conway", "transaction"]
    sp.run(
        [
            *tx,
            "build",
            *network,
            "--tx-in",
            txin,
            "--tx-out",
            f"{address}+10000000",
            "--change-address",
            address,
            "--out-file",
            work / "body",
        ],
        check=True,
        timeout=10,
    )
    sp.run(
        [
            *tx,
            "sign",
            "--testnet-magic",
            "42",
            "--tx-body-file",
            work / "body",
            "--signing-key-file",
            faucet.with_suffix(".shelley.key"),
            "--out-file",
            work / "signed",
        ],
        check=True,
        timeout=10,
    )
    sp.run(
        [*tx, "submit", *network, "--tx-file", work / "signed"], check=True, timeout=10
    )
    return json.loads(
        sp.check_output(
            [*tx, "txid", "--tx-file", work / "signed"], text=True, timeout=10
        )
    )["txhash"]


@contextmanager
def wallet(work, name, database):
    port = free_port()
    with (work / f"{name}.log").open("w") as log:
        proc = sp.Popen(
            [
                "cardano-wallet",
                "serve",
                "--testnet",
                work / "cluster/byron-genesis.json",
                "--node-socket",
                work / "node.socket",
                "--database",
                work / database,
                "--listen-address",
                "127.0.0.1",
                "--port",
                port,
            ],
            start_new_session=True,
            stdout=log,
            stderr=sp.STDOUT,
        )
        try:
            for _ in range(60):
                if proc.poll() is not None:
                    raise RuntimeError(f"{name} exited with {proc.returncode}")
                try:
                    api(port, "network/information")
                    break
                except URLError:
                    time.sleep(0.5)
            else:
                raise TimeoutError(name)
            yield port
        except Exception:
            print(Path(log.name).read_text()[-2500:])
            raise
        finally:
            stop(proc)


def check_wallet(work, cluster, payments):
    account = {
        "name": "Dijkstra restoration",
        "mnemonic_sentence": sp.check_output(
            ["cardano-wallet", "recovery-phrase", "generate", "--size", "24"],
            text=True,
            timeout=15,
        ).split(),
        "passphrase": "local-cluster-only",
    }

    def pay(port):
        recipient = (work / "configs/faucet-addrs/faucet99.addr").read_text().strip()
        body = {
            "payments": [
                {
                    "address": recipient,
                    "amount": {"quantity": 3000000, "unit": "lovelace"},
                }
            ],
            "passphrase": account["passphrase"],
        }
        return api(port, path + "/transactions", body)["id"]

    def compare_utxo(port, state):
        addresses = api(port, path + "/addresses?state=used")
        if not addresses:
            raise RuntimeError("Missing used addresses")
        node = json.loads(
            sp.check_output(
                [
                    "cardano-cli",
                    "query",
                    "utxo",
                    "--testnet-magic",
                    "42",
                    "--socket-path",
                    work / "node.socket",
                    "--output-json",
                    *(arg for item in addresses for arg in ("--address", item["id"])),
                ],
                timeout=15,
            )
        )
        expected = sorted(out["value"]["lovelace"] for out in node.values())
        snapshot = api(port, path + "/utxo")["entries"]
        actual = sorted(out["ada"]["quantity"] for out in snapshot)
        if (
            not expected
            or actual != expected
            or sum(expected) != state["balance"]["total"]["quantity"]
        ):
            raise RuntimeError(f"UTxO mismatch: {expected} {actual} {state['balance']}")
        return sorted(node.items())

    def synced(port, era, txid):
        deadline = time.monotonic() + 135
        while time.monotonic() < deadline:
            time.sleep(0.5)
            info = api(port, "network/information")
            state = api(port, path)
            tip = json.loads(
                sp.check_output(
                    [
                        "cardano-cli",
                        "query",
                        "tip",
                        "--testnet-magic",
                        "42",
                        "--socket-path",
                        work / "node.socket",
                    ],
                    timeout=10,
                )
            )
            if (
                not tip.get("block")
                or tip["era"] != era
                or state["state"]["status"] != "ready"
            ):
                continue
            if (
                info["node_era"] != era.lower()
                or info["sync_progress"]["status"] != "ready"
            ):
                continue
            if any(
                t["height"]["quantity"] != tip["block"]
                or t["absolute_slot_number"] != tip["slot"]
                for t in (state["tip"], info["node_tip"])
            ):
                continue
            history = api(port, path + "/transactions")
            if not any(t["id"] == txid and t["status"] == "in_ledger" for t in history):
                continue
            print("Wallet matched", era, tip["block"], tip["slot"], txid, flush=True)
            return (
                state["balance"],
                sorted(t["id"] for t in history),
                compare_utxo(port, state),
            )
        raise TimeoutError(f"Wallet failed to follow {era}")

    startup = time.monotonic() + 135
    while not (work / "node.socket").exists():
        if time.monotonic() > startup:
            raise TimeoutError("Cluster socket")
        if cluster.poll() is not None:
            raise RuntimeError("Cluster exited before startup")
        time.sleep(0.5)
    with wallet(work, "continuous", "original") as port:
        path = "wallets/" + api(port, "wallets", account)["id"]
        address = api(port, path + "/addresses")[0]["id"]
        while api(port, "network/information")["node_tip"]["height"]["quantity"] < 15:
            if time.monotonic() > startup:
                raise TimeoutError("No blocks before funding")
            time.sleep(0.5)
        txid = fund(work, address)
        before = synced(port, "Conway", txid)
        if payments:
            txid = pay(port)
            before = synced(port, "Conway", txid)
        with wallet(work, "before", "resumed") as other:
            api(other, "wallets", account)
            if synced(other, "Conway", txid) != before:
                raise RuntimeError("Inconsistent pre-fork restoration")
        check_fork(work, cluster)
        if synced(port, "Dijkstra", txid) != before:
            raise RuntimeError("Continuous wallet changed at fork")
        params = api(port, "network/parameters")
        if params["eras"]["dijkstra"]["epoch_number"] != FORK_EPOCH:
            raise RuntimeError(params["eras"])
        if payments:
            txid = pay(port)
            after = synced(port, "Dijkstra", txid)
            if set(after[1]) != {*before[1], txid}:
                raise RuntimeError("Unexpected post-fork history")
        else:
            after = before
    for name in ("resumed", "fresh"):
        with wallet(work, name, name) as port:
            if name == "fresh":
                api(port, "wallets", account)
            if synced(port, "Dijkstra", txid) != after:
                raise RuntimeError(f"{name} changed balance or history")


def run(work, with_wallet, payments, backend):
    configs = work / "configs"
    shutil.copytree(ROOT / "lib/local-cluster/test/data/cluster-configs", configs)
    config = configs / "node-config.json"
    data = json.loads(config.read_text())
    print("LedgerDB", backend)
    data["LedgerDB"] = {"Backend": backend}
    data["TestDijkstraHardForkAtEpoch"] = FORK_EPOCH
    config.write_text(json.dumps(data))
    funds = work / "funds.json"
    funds.write_text(
        json.dumps(
            {
                "pureAdaFunds": [],
                "maryAllegraFunds": [],
                "massiveWalletFunds": [],
            }
        )
    )
    log = work / "process.log"
    with log.open("w") as out:
        cluster = sp.Popen(
            [
                "local-cluster",
                "--socket-path",
                work / "node.socket",
                "--cluster-configs",
                configs,
                "--cluster",
                work / "cluster",
                "--cluster-logs",
                work / "cluster.log",
                "--faucet-funds",
                funds,
                "--monitoring-port",
                free_port(),
            ],
            start_new_session=True,
            stdout=out,
            stderr=sp.STDOUT,
        )
        try:
            if with_wallet or payments:
                check_wallet(work, cluster, payments)
            else:
                check_fork(work, cluster)
        except Exception:
            for path in (
                log,
                work / "cluster.log",
                work / "cluster/relay/cardano-node.log",
            ):
                if path.exists():
                    print(path, path.read_text()[-2000:])
            raise
        finally:
            stop(cluster)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--wallet", action="store_true")
    parser.add_argument("--payments", action="store_true")
    parser.add_argument(
        "--ledger-db", choices=["V2InMemory", "V2LSM"], default="V2InMemory"
    )
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="fork-", dir="/tmp") as directory:
        run(Path(directory), args.wallet, args.payments, args.ledger_db)
