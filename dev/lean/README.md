# Lean formalization

[Proof conventions](AGENTS.md) · [Theorem coverage](../research/transcendence/README.md)

The project pins Lean 4.36.0 and Mathlib v4.36.0. The default Lake target is
`UnivariateML`. The separate `Asymptotics` library and vendored libraries are
also available as explicit targets.

## Cloud setup

Run these commands from the repository root on Linux x86-64 with Python 3.11+,
Git, curl, GNU tar and zstd. The first run needs access to GitHub, its release
assets and `cache.mathlib.org`. Reserve at least 10 GiB for dependencies plus
space for project outputs. The [helper](../tools/cloud-lean-check.py) defaults
to a private `/workspace/lean-cloud` directory. Pass `--root /absolute/path`
on each invocation to use another persistent directory outside the checkout.

```sh
# Fetch pinned dependencies and verify the project's Mathlib imports.
python3 dev/tools/cloud-lean-check.py --setup

# Build the Poisson transcendence result, then a module with local imports.
python3 dev/tools/cloud-lean-check.py
python3 dev/tools/cloud-lean-check.py UnivariateML.Generic.Demo

# File paths, multiple targets and whole libraries work too.
python3 dev/tools/cloud-lean-check.py dev/lean/UnivariateML/Family/Lomax.lean Asymptotics.Basic.Argmax
python3 dev/tools/cloud-lean-check.py UnivariateML

# Expensive full build of all four libraries.
python3 dev/tools/cloud-lean-check.py --all
```

The helper verifies the release checksum on download, checks out the
manifest revisions and uses the upstream cache client in a private Mathlib
checkout. Lake's `--packages` option points the real project at these paths.
Builds use the project's options, compile local imports and reuse ignored
outputs under `dev/lean/.lake/build`. The helper sets `LEAN_NUM_THREADS=1`,
uses at most four cores and lowers priority. Run one build at a time.

Run `--setup` again to check the cache after changing imports. It runs
`lake --no-build build` on the Mathlib imports, so missing build artifacts
surface as a failed setup. Use a fresh private root if a pinned checkout
has changed. Search for lemmas in `/workspace/lean-cloud/mathlib/Mathlib/`.

To audit the axioms behind the shared exact-tie results, build the modules that
[TiesAudit.lean](TiesAudit.lean) imports, then run it with the command in its header.
It stops on any axiom beyond Lean's standard three, including a hidden `sorry`.

## Workstation with shared packages

From `dev/lean/`, use the existing CPU runner and the pinned Elan installation.

```sh
/tmp/umvl-cpu/run env LEAN_NUM_THREADS=1 nice -n 10 /home/jonas/.elan/bin/lake env lean UnivariateML/Generic/D8ExpInteger.lean
```

This direct check requires compiled imports. Search existing Mathlib sources in
`.lake/packages/mathlib/Mathlib/`. Keep the shared package tree intact as
described in the [project rules](AGENTS.md#shared-dependencies).

## Vendored libraries

`PaperLib/` and `TauCeti/` are unchanged copies of selected Apache-2.0 modules from
google-deepmind/formal-papers and TauCetiProject/TauCeti (weak convergence, continuous mapping,
Skorokhod representation, Cramér–Wold/martingale CLT, Donsker, Dudley chaining, Poisson limits).
Import them freely; never edit them. Provenance, pins, licences and the axiom audit:
[Vendor/README.md](Vendor/README.md).
