# Isolated Stirling sector proof on Lean 4.36.0

[DigammaSector.lean](DigammaSector.lean) proves the two analytic inputs of
[DigammaExpansion](../../UnivariateML/Generic/DigammaExpansion.lean).
It supplies the scalar expansion and the uniform expansion of
`U(x^r W(x,y))` for `r = 1` or `r = 2`, with `W` holomorphic and
positive at the center. The theorem `UnivariateML.DigammaSector.germ`
requires no external Stirling or holomorphy hypothesis on `U`.
[FellerParetoComplete.lean](FellerParetoComplete.lean) applies both
inputs to the [family proof](../../UnivariateML/Family/FellerParetoFinite.lean).
The resulting theorem
`UnivariateML.FellerParetoComponents.finite_component_criterion`
has only the nonempty sample and strict support hypotheses.

The default project keeps the unchanged TauCeti 4.36 sources. This separate
build exists because the sharp sector estimate came later. The recipe uses
59 modules from [TauCeti](https://github.com/TauCetiProject/TauCeti), listed
in [sources.txt](sources.txt). The 35 base files come from
`d91980bdc255e6e50506be147ad9bcb88eb9fcc0` and the other 24 from
`97b56f484416b81c654b2d5de71e45d4369fedc7`. Both use the
[Apache 2.0 licence](../LICENSE-TauCeti).

[prepare.py](prepare.py) reads immutable Git blobs. It adapts six files
in a new output directory. Sector bounds use the older argument API.
Two Bernoulli values are proved by kernel reduction. The digamma, Gauss
series, iterated derivative and Stirling series modules receive selected
lemmas and imports from the newer source. The generated directory also
contains the seven project modules used by the expansions, a copy
of the Lean configuration, the upstream licence and an axiom audit.

## Reproduce in the cloud

Start at the univariateML repository root. The two checkout arguments may
refer to the same Git repository if it contains both commits. For a fresh
run with the cloud helper's default dependency directory use the following.

```sh
set -eu
export LEAN_NUM_THREADS=1
repo=$PWD
work=$(mktemp -d)
git init -q "$work/upstream"
nice -n 10 taskset -c 0-3 git -C "$work/upstream" -c pack.threads=1 fetch --depth=1 \
  https://github.com/TauCetiProject/TauCeti.git \
  d91980bdc255e6e50506be147ad9bcb88eb9fcc0 \
  97b56f484416b81c654b2d5de71e45d4369fedc7
mkdir -p "$work/dev/tools"
cp dev/tools/cloud-lean-check.py "$work/dev/tools/"
python3 dev/lean/Vendor/stirling/prepare.py dev/lean \
  "$work/upstream" "$work/upstream" "$work/dev/lean"
python3 "$work/dev/tools/cloud-lean-check.py" UnivariateML.Generic.DigammaSector
cd "$work/dev/lean"
export PATH="/workspace/lean-cloud/lean-4.36.0-linux/bin:$PATH"
nice -n 10 taskset -c 0-3 lake --packages=/workspace/lean-cloud/packages.json env lean Audit.lean
cd "$repo"
python3 dev/tools/cloud-lean-check.py UnivariateML.Family.FellerParetoFinite
cd dev/lean
nice -n 10 taskset -c 0-3 lake --packages=/workspace/lean-cloud/packages.json env \
  python3 Vendor/stirling/check_family.py "$work/dev/lean"
```

[The family check](check_family.py) uses a temporary import directory.
The two builds use identical Lean configurations. Where they share a
module, the script checks that its sources match byte for byte, then uses
the main project's compiled copy. It leaves both build trees unchanged.
It compiles the final theorem, replays its module with `leanchecker` and
runs [FamilyAudit.lean](FamilyAudit.lean), including the final type.

The audits should list only `propext`, `Classical.choice` and `Quot.sound`.
The isolated proof can be retired once the pinned library supplies the
sector estimate directly.
