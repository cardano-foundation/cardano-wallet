# Dijkstra verification for cardano-wallet

This is a candidate checklist for [#5395](https://github.com/cardano-foundation/cardano-wallet/issues/5395).
The [DevX assessment](https://input-output-hk.github.io/devx-updates/map/readiness/cardano-wallet/)
scanned `e0c5ba1763`. The implementation starts from [#5484 at
24babdca1b](https://github.com/cardano-foundation/cardano-wallet/tree/24babdca1b1b72df681bd5e85cdd8e560564036d).
That revision bundles node 11.2.4 for Conway. Its compatibility results do
not establish Dijkstra compatibility for a release.

## Reproduce

Run from the repository root on Linux. All accounts, databases and sockets
are local to a temporary cluster. No public network or external funds are used.

```sh
nix shell --inputs-from . nixpkgs#python3 .#local-cluster .#cardano-cli .#cardano-node .#cardano-wallet \
  -c python3 -u scripts/ci/dijkstra-fork.py --payments
nix shell --inputs-from . nixpkgs#python3 .#local-cluster .#cardano-cli .#cardano-node .#cardano-wallet \
  -c python3 -u scripts/ci/dijkstra-fork.py --payments --envelope --ledger-db V2LSM
scripts/ci/dijkstra-stub-gate.sh
scripts/ci/dijkstra-census-negative-control.sh
```

Omit `--payments` for a node-only control or replace it with `--wallet`
for restoration without wallet submissions. The wallet run records
CLI tips and checks the wallet's height, slot, era, start epoch, transaction
history, balance and UTxO amounts. It repeats the checks with a pre-fork
database and a fresh restoration. The wallet snapshot API only exposes
amounts and assets. The fixture also compares the CLI's indexed outputs
across restorations. After restoration it submits three signed minting
transactions with the same input and policy. The policy requires a key
guard and a script guard. Each incomplete guard set must fail validation
for that policy. With both guards present, the wallet must record the
transaction and the node must report the minted token in the recipient's
UTxO. The fixture checks the structured script in the decoded mint and
witness count for all three transactions. A restart is a separate scenario from an actual chain
rollback.

The versioned run computes the hashes for all five generated genesis files
and invokes `cardano-node config migrate` before launching each node. A
flat local-cluster config deliberately omits those hashes. Migrating it
without adding them fails at startup. The forced epoch transition reports
the Dijkstra era with protocol version 12 in the test network. Do not infer
activation of later protocol features from these results.

The bundled mainnet configuration is distinct from this test network.
On 11.2.4, `cardano-node config resolve` on the flat mainnet file exits 1
on a cross-parser discrepancy in LedgerDB defaults. Both select V2InMemory.
The legacy parser reports default snapshot interval and query batch size,
where the envelope parser reports explicit values of 86400 and 100000.
The migrated envelope resolves successfully. Neither result measures the
memory footprint of a synced mainnet node.

## Local Linux observations

With node 11.2.4 and CLI 11.7.0.0, the #5484 wallet confirmed a Conway
payment and failed on the transition with `toCardanoEra: era not yet supported`.
The candidate wallet confirmed a Conway payment, a Conway transaction
submitted after the fork and a new Dijkstra payment. The node rejected reusing
the spent inputs. The wallet returned HTTP 403 for the replay.

The standalone server learns about pools from blocks. The faucet therefore
re-registers the first local genesis pool on-chain before the fork. After
the transition, the wallet joins that pool and delegates its vote to
`alwaysAbstain`. The CLI confirmed both choices and the 1,000,000 lovelace
stake deposit. The wallet then quit, reported the deposit refund and the
CLI confirmed that the stake address was no longer registered.

The following heights record when the wallet and CLI tips matched. The
last two columns include the entire transaction history through deregistration.

| Configuration | Payment | Join and vote | Quit | Resumed | Fresh |
| --- | ---: | ---: | ---: | ---: | ---: |
| Flat V2InMemory | 393 | 398 | 403 | 405 | 411 |
| Versioned V2LSM | 423 | 426 | 431 | 435 | 439 |

The Linux Nix executable had SHA-256
`8ab25196cb740a3dd97088b59202f4c8a3e0ef56bff15b7a52f86185a7c7a487`.
It also matched node 11.1.3 in Conway at heights 6, 8 and 11. Repeat
these runs against packaged artifacts before claiming release support.

## Public API changes

A decoded native script can contain a guard at any depth. For example, the
following requires either credential in the transaction's guard set.

```json
{
  "script_type": "native",
  "script": {
    "any": [
      {"guard": {"key_hash": "11111111111111111111111111111111111111111111111111111111"}},
      {"guard": {"script_hash": "22222222222222222222222222222222222222222222222222222222"}}
    ]
  }
}
```

Both hashes encode 28 bytes. A guard checks credential membership. It does
not add a signature to the witness count. Clients must retain the credential
kind and tree position. This supersedes the failure case in
[the original guard conversion design](../5431-dijkstra-native-script-conversion/spec.md).
A signature leaf with unknown key role is a plain 56-character hexadecimal
string. Its position inside or outside `guard` matters. Shared wallet
signing templates keep their existing grammar.

The network API adds the `dijkstra` era and reports nullable Conway and
Dijkstra start epochs. For `POST /v2/proxy/transactions`, the wallet chooses the
newest decoder up to the node era that preserves the supplied bytes. Several
eras can have identical encodings, so this does not prove the originating
era. Untagged database rows retain their existing format. Unsupported eras
return HTTP 403 `unsupported_era`. A node validation failure on external
input now returns HTTP 403 `rejected_by_core_node`. Clients previously
matching HTTP 500 `created_invalid_transaction` for this endpoint should
handle the two 403 cases separately. Wallet-built validation failures keep
their existing mapping.

## DevX surfaces and remaining release checks

| Surface | Implementation and evidence to check |
| --- | --- |
| block-encoding | Follow real Dijkstra blocks and restore historical Conway payments. Exercise rollback and replay separately. |
| cardano-api-haskell | Pinned at 11.12.0.0. The five live converters in Cardano.Api.Extra remain until #5290 retires their callers. |
| cardano-cli | Use the bundled 11.7.0.0 CLI for funding, independent tips and UTxOs. This does not qualify every CLI command. |
| era-identity | Verify both API conversions, JSON, the network page and the reported fork epoch. |
| node-configuration | Use a copied flat cluster config with a scheduled fork. Exercise the V2 envelope separately and run the [mainnet Docker jobs](https://github.com/cardano-foundation/cardano-wallet/pull/5489) for V2InMemory and V2LSM. |
| node-to-client-protocol | Consensus 5.5.0.0 with V23. Repeat the 11.1.3 Conway sync on release binaries. No V22 or earlier codec is offered. |
| plutus-language | Plutus 1.71.0.0 includes V4. Check language tags and script acceptance on the target ledger. |
| plutus-script-context | Exercise valid and invalid V4 contexts, cost models and collateral. Dependency versions alone give no execution evidence. |
| protocol-parameters | Check era starts and updated fees, minimum UTxO, deposits and execution prices against the node. |
| stake-pool-registration | The BLS parameter round trip covers presence and absence. Verify ledger acceptance, wallet projection and Peras activation rules separately. |
| transaction-encoding | EraDetectionSpec covers ambiguous and malformed CBOR. Verify signed bytes, IDs and history after a fork and restart. |
| transaction-rules | Ledger Conway 1.24.0.2 and Dijkstra 0.5.0.0. Payments, replay rejection, delegation, voting and refunds exercised locally. The ledger evaluator checks both guard kinds with identical hash bytes. The local mint fixture checks accepted and rejected guard combinations on-chain. |

Release acceptance also needs packaged Linux, macOS and Windows runs,
the full unit and integration suites, CodeQL, review and resolution of
open failures. Daedalus and cardano-wallet-js need their own consumer
checks for the new era, script variant and rejection codes. The wallet
connects directly to the node. Ogmios appears in documentation and has
no runtime role in these tests.
