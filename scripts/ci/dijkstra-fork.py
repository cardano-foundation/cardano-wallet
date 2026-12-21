#!/usr/bin/env python3
"""Exercise a real Conway -> Dijkstra transition using the wallet's local-cluster.

Run with local-cluster, cardano-node and cardano-cli on PATH. The scheduled
fork is confined to a temporary copy of the testnet configuration.
"""

import argparse
from contextlib import contextmanager
from urllib.request import Request, urlopen
from urllib.error import HTTPError, URLError
from fractions import Fraction
import json
import os
from pathlib import Path
import shutil
import signal
import socket
import subprocess as sp
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]
FORK_EPOCH = 7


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


def query(work, *args):
    raw = sp.check_output(
        [
            "cardano-cli",
            "query",
            *args,
            "--testnet-magic",
            "42",
            "--socket-path",
            work / "node.socket",
        ],
        timeout=15,
    )
    return json.loads(raw, parse_float=Fraction)


def check_fork(work, cluster):
    node = work / "node.socket"
    deadline = time.monotonic() + 240
    last = None
    advances = 0
    while time.monotonic() < deadline:
        time.sleep(0.5)
        if cluster.poll() is not None:
            raise RuntimeError(f"local-cluster exited with {cluster.returncode}")
        if not node.exists():
            continue
        tip = query(work, "tip")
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
    utxo = query(
        work,
        "utxo",
        "--output-json",
        "--address",
        faucet.with_suffix(".addr").read_text().strip(),
    )
    (txin,) = utxo
    # Standalone wallet servers learn pools from blocks. Re-register an
    # existing genesis pool in the funding transaction so the wallet sees it.
    pool = work / "cluster/pool-1"
    sp.run(
        [
            "cardano-cli",
            "conway",
            "stake-pool",
            "registration-certificate",
            "--cold-verification-key-file",
            pool / "op.pub",
            "--vrf-verification-key-file",
            pool / "vrf.pub",
            "--pool-pledge",
            "0",
            "--pool-cost",
            "340000000",
            "--pool-margin",
            "0",
            "--pool-reward-account-verification-key-file",
            pool / "stake.pub",
            "--pool-owner-stake-verification-key-file",
            pool / "stake.pub",
            "--testnet-magic",
            "42",
            "--out-file",
            work / "pool.cert",
        ],
        check=True,
        timeout=10,
    )
    tx = ["cardano-cli", "conway", "transaction"]
    sp.run(
        [
            *tx,
            "build",
            *network,
            "--certificate-file",
            work / "pool.cert",
            "--witness-override",
            "3",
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
            "--signing-key-file",
            pool / "op.prv",
            "--signing-key-file",
            pool / "stake.prv",
            "--out-file",
            work / "signed",
        ],
        check=True,
        timeout=10,
    )
    # Retry only bootstrap funding if the relay lost it before inclusion.
    # Reuse the exact signed bytes so the transaction ID cannot change.
    submit = [*tx, "submit", *network, "--tx-file", work / "signed"]
    sp.run(submit, check=True, timeout=10)
    for _ in range(5):
        time.sleep(5)

        if not query(work, "utxo", "--output-json", "--tx-in", txin):
            break
        if query(work, "tx-mempool", "info")["numberOfTxs"] == 0:
            print("Faucet input unspent and relay mempool empty, resubmitting funding")
            result = sp.run(submit, timeout=10)
            if result.returncode and query(
                work, "utxo", "--output-json", "--tx-in", txin
            ):
                result.check_returncode()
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

    def sign_payment(port):
        recipient = (work / "configs/faucet-addrs/faucet99.addr").read_text().strip()
        body = {
            "payments": [
                {
                    "address": recipient,
                    "amount": {"quantity": 3000000, "unit": "lovelace"},
                }
            ]
        }
        return sign(port, body)

    def sign(port, body, taken=None, returned=None):
        unsigned = api(port, path + "/transactions-construct", body)
        selection = unsigned["coin_selection"]
        for field, amount in [
            ("deposits_taken", taken),
            ("deposits_returned", returned),
        ]:
            if [x["quantity"] for x in selection.get(field, [])] != (
                [] if amount is None else [amount]
            ):
                raise RuntimeError(f"Unexpected {field}: {selection}")
        if unsigned["fee"]["quantity"] <= 0 or not unsigned["coin_selection"]["change"]:
            raise RuntimeError("Missing fee or change")
        signed = api(
            port,
            path + "/transactions-sign",
            {
                "passphrase": account["passphrase"],
                "transaction": unsigned["transaction"],
                "encoding": "base16",
            },
        )
        return signed["transaction"]

    def submit(port, signed):
        return api(port, path + "/transactions-submit", {"transaction": signed})["id"]

    def delegate(port):
        pool = sp.check_output(
            [
                "cardano-cli",
                "conway",
                "stake-pool",
                "id",
                "--cold-verification-key-file",
                work / "cluster/pool-1/op.pub",
                "--output-format",
                "bech32",
            ],
            timeout=10,
            text=True,
        ).strip()
        if pool not in query(work, "stake-pools", "--output-json"):
            raise RuntimeError(f"Unregistered pool {pool}")
        deposit = query(work, "protocol-parameters")["stakeAddressDeposit"]
        join = {
            "delegations": [{"join": {"pool": pool, "stake_key_index": "0H"}}],
            "vote": "abstain",
        }
        joined = submit(port, sign(port, join, taken=deposit))
        synced(port, "Dijkstra", joined)
        address = api(port, path + "/stake-keys")["ours"][0]["key"]
        (state,) = query(work, "stake-address-info", "--address", address)
        if (
            state["stakeDelegation"]["stakePoolBech32"] != pool
            or state["stakeRegistrationDeposit"] != deposit
            or state["voteDelegation"] != "alwaysAbstain"
        ):
            raise RuntimeError(f"Unexpected delegation: {state}")
        quit_pool = {
            "delegations": [{"quit": {"stake_key_index": "0H"}}],
            "withdrawal": "self",
        }
        left = submit(port, sign(port, quit_pool, returned=deposit))
        restored = synced(port, "Dijkstra", left)
        if query(work, "stake-address-info", "--address", address):
            raise RuntimeError("Stake address remained registered after quitting")
        print("Delegation and voting", joined, "refund", deposit, left)
        return joined, left, restored

    def proxy(port, signed, *, reject=False):
        request = Request(
            f"http://127.0.0.1:{port}/v2/proxy/transactions",
            data=bytes.fromhex(signed),
            headers={"Content-Type": "application/octet-stream"},
        )
        try:
            with urlopen(request, timeout=15) as result:
                if reject or result.status != 202:
                    raise RuntimeError(f"Unexpected proxy result {result.status}")
                return json.load(result)["id"]
        except HTTPError as exc:
            body = json.load(exc)
            if (
                not reject
                or exc.code != 403
                or body.get("code") != "rejected_by_core_node"
            ):
                raise RuntimeError(
                    f"Unexpected proxy failure {exc.code}: {body}"
                ) from exc
            return body["message"]

    def mint_guard(port, recipient):
        # Sign all three transactions with the same keys. Only the guard
        # set changes. A signature alone does not satisfy a key guard.
        faucet = work / "configs/faucet-addrs/faucet98"
        faucet_address = faucet.with_suffix(".addr").read_text().strip()
        key = faucet.with_suffix(".shelley.key")

        def cli(*args):
            return sp.check_output(
                ["cardano-cli", *args], text=True, timeout=15
            ).strip()

        cli(
            "dijkstra",
            "address",
            "key-gen",
            "--signing-key-file",
            work / "guard.skey",
            "--verification-key-file",
            work / "vkey",
        )
        key_hash = cli(
            "dijkstra",
            "address",
            "key-hash",
            "--payment-verification-key-file",
            work / "vkey",
        )
        policy = work / "policy.json"
        tx = ["dijkstra", "transaction"]
        guard = work / "approval.json"
        guard.write_text(json.dumps({"type": "sig", "keyHash": key_hash}))
        script_hash = cli(*tx, "policyid", "--script-file", guard)
        policy.write_text(
            json.dumps(
                {
                    "type": "all",
                    "scripts": [
                        {"type": "guard", "credential": {"keyHash": key_hash}},
                        {"type": "guard", "credential": {"scriptHash": script_hash}},
                    ],
                }
            )
        )
        policy_id = cli(*tx, "policyid", "--script-file", policy)
        (txin,) = query(work, "utxo", "--output-json", "--address", faucet_address)
        for provided in ["key", "script", "both"]:
            allowed = provided == "both"
            cmd = [
                *tx,
                "build",
                "--testnet-magic",
                "42",
                "--socket-path",
                work / "node.socket",
                "--tx-in",
                txin,
                "--change-address",
                faucet_address,
                "--tx-out",
                f"{recipient}+5000000+1 {policy_id}.41",
                "--mint",
                f"1 {policy_id}.41",
                "--mint-script-file",
                policy,
                "--out-file",
                work / "guard.body",
            ]
            if provided != "script":
                cmd.extend(["--required-signer-hash", key_hash])
            if provided != "key":
                cmd.extend(["--guard-script-file", guard])
            cmd.extend(["--witness-override", "2"])
            cli(*cmd)
            cli(
                *tx,
                "sign",
                "--testnet-magic",
                "42",
                "--tx-body-file",
                work / "guard.body",
                "--signing-key-file",
                key,
                "--signing-key-file",
                work / "guard.skey",
                "--out-file",
                work / "guard.signed",
            )
            signed = json.loads((work / "guard.signed").read_text())["cborHex"]
            decoded = api(port, path + "/transactions-decode", {"transaction": signed})
            native = {
                "script_type": "native",
                "script": {
                    "all": [
                        {"guard": {"key_hash": key_hash}},
                        {"guard": {"script_hash": script_hash}},
                    ]
                },
            }
            (token,) = decoded["mint"]["tokens"]
            witnesses = decoded["witness_count"]
            if (
                token["policy_id"] != policy_id
                or token["policy_script"] != native
                or native not in witnesses["scripts"]
                or witnesses["bootstrap"] != 1
                or witnesses["verification_key"] != 1
            ):
                raise RuntimeError(f"Incorrect guard decoding: {token}, {witnesses}")
            posted = proxy(port, signed, reject=not allowed)
            if not allowed:
                if (
                    "ScriptWitnessNotValidating" not in posted
                    or policy_id not in posted
                ):
                    raise RuntimeError(f"Unexpected rejection for {provided}: {posted}")
                continue
            for _ in range(60):
                time.sleep(1)
                history = api(port, path + "/transactions")
                if any(
                    t["id"] == posted and t["status"] == "in_ledger" for t in history
                ):
                    outputs = query(
                        work, "utxo", "--address", recipient, "--output-json"
                    )
                    if not any(
                        output_id.startswith(posted + "#")
                        and output["value"].get(policy_id) == {"41": 1}
                        for output_id, output in outputs.items()
                    ):
                        raise RuntimeError(f"Missing minted asset under {policy_id}")
                    print("Confirmed mint with key and script guards", posted)
                    return
            raise TimeoutError("Guarded mint not confirmed")

    def compare_utxo(port, state):
        addresses = api(port, path + "/addresses?state=used")
        if not addresses:
            raise RuntimeError("Missing used addresses")
        node = query(
            work,
            "utxo",
            "--output-json",
            *(arg for item in addresses for arg in ("--address", item["id"])),
        )
        expected = sorted(out["value"]["lovelace"] for out in node.values())
        snapshot = api(port, path + "/utxo")["entries"]
        if any(out["assets"] for out in snapshot) or any(
            set(out["value"]) != {"lovelace"} for out in node.values()
        ):
            raise RuntimeError("Unexpected assets in the ADA-only fixture")
        actual = sorted(out["ada"]["quantity"] for out in snapshot)
        if (
            not expected
            or actual != expected
            or sum(expected) != state["balance"]["total"]["quantity"]
        ):
            raise RuntimeError(f"UTxO mismatch: {expected} {actual} {state['balance']}")
        return sorted(node.items())

    def compare_parameters(port):
        params = api(port, "network/parameters")
        ledger = query(work, "protocol-parameters")
        expected = {
            "desired_pool_number": ledger["stakePoolTargetNum"],
            "maximum_collateral_input_count": ledger["maxCollateralInputs"],
            "minimum_collateral_percentage": ledger["collateralPercentage"],
            "maximum_token_bundle_size": {
                "quantity": ledger["maxValueSize"],
                "unit": "byte",
            },
        }
        for field, value in expected.items():
            if params[field] != value:
                raise RuntimeError(f"{field}: wallet {params[field]}, node {value}")
        for field, raw in [
            ("memory_unit_price", "priceMemory"),
            ("step_price", "priceSteps"),
        ]:
            ratio = params["execution_unit_prices"][field]
            amount = (
                Fraction(ratio["numerator"], ratio["denominator"])
                if isinstance(ratio, dict)
                else Fraction(str(ratio))
            )
            if amount != ledger["executionUnitPrices"][raw]:
                raise RuntimeError(
                    f"{field}: wallet {ratio}, node {ledger['executionUnitPrices'][raw]}"
                )
        print("Protocol parameters matched", ledger["protocolVersion"])
        return params

    def synced(port, era, txid):
        deadline = time.monotonic() + 135
        while time.monotonic() < deadline:
            time.sleep(0.5)
            # A payment may land between two HTTP requests. Establish
            # inclusion before sampling the balance and both tips.
            history = api(port, path + "/transactions")
            included = next(
                (
                    t["inserted_at"]
                    for t in history
                    if t["id"] == txid and t["status"] == "in_ledger"
                ),
                None,
            )
            info = api(port, "network/information")
            state = api(port, path)
            tip = query(work, "tip")
            if era == "Conway" and tip.get("era") == "Dijkstra":
                raise RuntimeError(f"Missed pre-fork confirmation for {txid}")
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
            if included is None:
                continue
            if (
                included["height"]["quantity"] > tip["block"]
                or included["absolute_slot_number"] > tip["slot"]
            ):
                raise RuntimeError(f"Confirmation ahead of tip: {included}, {tip}")
            indexed = compare_utxo(port, state)
            if not any(key.startswith(txid + "#") for key, _ in indexed):
                raise RuntimeError(f"No ledger output for {txid}")
            print("Wallet matched", era, tip["block"], tip["slot"], txid, flush=True)
            return (
                state["balance"],
                sorted(t["id"] for t in history),
                indexed,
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
        # Allow the relay to establish transaction propagation to the pools.
        # Chain sync can be ready much earlier than the first outbound peer.
        while api(port, "network/information")["node_tip"]["height"]["quantity"] < 140:
            if time.monotonic() > startup:
                raise TimeoutError("No blocks before funding")
            time.sleep(0.5)
        txid = fund(work, address)
        before = synced(port, "Conway", txid)
        compare_parameters(port)
        if payments:
            txid = submit(port, sign_payment(port))
            before = synced(port, "Conway", txid)
            crossing = sign_payment(port)
        with wallet(work, "before", "resumed") as other:
            api(other, "wallets", account)
            if synced(other, "Conway", txid) != before:
                raise RuntimeError("Inconsistent pre-fork restoration")
        check_fork(work, cluster)
        if synced(port, "Dijkstra", txid) != before:
            raise RuntimeError("Continuous wallet changed at fork")
        params = compare_parameters(port)
        if params["eras"]["dijkstra"]["epoch_number"] != FORK_EPOCH:
            raise RuntimeError(params["eras"])
        if payments:
            cross_id = proxy(port, crossing)
            synced(port, "Dijkstra", cross_id)
            proxy(port, crossing, reject=True)
            print("Node rejected the spent transaction with HTTP 403")
            payment_id = submit(port, sign_payment(port))
            synced(port, "Dijkstra", payment_id)
            joined, txid, after = delegate(port)
            if set(after[1]) != {*before[1], cross_id, payment_id, joined, txid}:
                raise RuntimeError("Unexpected post-fork history")
        else:
            after = before
    for name in ("resumed", "fresh"):
        with wallet(work, name, name) as port:
            if name == "fresh":
                api(port, "wallets", account)
            if synced(port, "Dijkstra", txid) != after:
                raise RuntimeError(f"{name} changed balance or history")
            if payments and name == "fresh":
                mint_guard(port, address)


def run_envelope_node(args):
    """Migrate each generated node config after local-cluster patches it."""
    node = os.environ["FORK_NODE_EXE"]
    if args[0] == "run":
        index = args.index("--config") + 1
        config = Path(args[index])
        # local-cluster removes genesis hashes when it generates a flat file.
        # The versioned format requires hashes of the actual generated files.
        flat = config.read_text() + "\n"
        for era in ("Byron", "Shelley", "Alonzo", "Conway", "Dijkstra"):
            genesis = config.parent.parent / f"{era.lower()}-genesis.json"
            command = (
                ["byron", "genesis", "print-genesis-hash", "--genesis-json"]
                if era == "Byron"
                else ["hash", "genesis-file", "--genesis"]
            )
            digest = sp.check_output(
                ["cardano-cli", *command, genesis], text=True, timeout=15
            ).strip()
            flat += f"{era}GenesisHash: {digest}\n"
        hashed = config.with_suffix(".hashed.yaml")
        hashed.write_text(flat)
        versioned = config.with_suffix(".v2.yaml")
        versioned.write_bytes(
            sp.check_output([node, "config", "migrate", hashed], timeout=15)
        )
        args[index] = str(versioned)
    os.execv(node, [node, *args])


def run(work, with_wallet, payments, backend, envelope):
    env = os.environ.copy()
    if envelope:
        node = shutil.which("cardano-node")
        if not node:
            raise RuntimeError("Missing cardano-node")
        env["FORK_NODE_EXE"] = node
        wrapper = work / "cardano-node"
        shutil.copyfile(__file__, wrapper)
        wrapper.chmod(0o700)
        env["PATH"] = str(work) + os.pathsep + env["PATH"]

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
            env=env,
            stdout=out,
            stderr=sp.STDOUT,
        )
        try:
            if with_wallet or payments:
                check_wallet(work, cluster, payments)
            else:
                check_fork(work, cluster)
            if envelope:
                files = list((work / "cluster").glob("*/*.v2.yaml"))
                if not files or any(
                    "Version: 2" not in p.read_text().splitlines() for p in files
                ):
                    raise RuntimeError("Missing V2 node configuration")
                print("Verified V2 config files", len(files))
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
    if Path(sys.argv[0]).name == "cardano-node":
        run_envelope_node(sys.argv[1:])
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--envelope",
        action="store_true",
        help="Run every node with the versioned config envelope",
    )
    parser.add_argument("--wallet", action="store_true")
    parser.add_argument("--payments", action="store_true")
    parser.add_argument(
        "--ledger-db", choices=["V2InMemory", "V2LSM"], default="V2InMemory"
    )
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="fork-") as directory:
        run(Path(directory), args.wallet, args.payments, args.ledger_db, args.envelope)
