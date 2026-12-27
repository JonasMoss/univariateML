# FKML mixed-regime handoff

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) · [Published baseline](https://github.com/JonasMoss/univariateML/commit/22bbed24d5ba337268823320f38305afb1fd06f8) · [Shape atlas](../atlas.html)

**The last local build covered 10 of 15 global MLE laws in each mixed region.** The
published baseline proves the joint Poisson trial and Gaussian score limits.
The fitted laws below were checked in a separate checkout before access
failed. This recovery branch does not reproduce that Lean build.

| Free coordinates at fixed truth | Last local result |
|---|---|
| Any one of location, scale, fast shape, slow shape | 4/4 |
| Any two of those coordinates | 6/6 |
| Three coordinates or all four | 0/5 unconditional global laws |

Here $-1\le r<1/2<t<1$. The fast end can be left or right. These are
pointwise laws for measurable global maximizers. A numerical search still
needs its own certificate. The other five fits are the four triples and
the full model. Keep #114 open.

The [ten limit laws](mixed-laws.md) give the normalization and signs.
The [source archive](sources/README.md) holds unverified Lean text.
The [next comparison](next-comparison.md) sketches a common bound for
the remaining five fits.

## Find the original checkout first

Local `main` was 15 commits ahead of the published baseline. Its last
three commits were `3c5763c23` (location and slow shape), `68f3cd06f`
(scale and slow shape), and `b64560a0d` (both shapes, 8/15).
Branch `mixed-fast-pairs` at that last commit had **35 staged files**,
including 30 new `FKMLPivot*.lean` modules, the `Asymptotics.lean` imports,
the FKML README, asymptotics notes, atlas and Python check.
The index is essential for the last two pairs.

If the original checkout becomes available, preserve it before switching
branches. From its root, save the following to a separate durable location.
The bundle contains committed history. The two patches preserve the index
and any additional edits separately. Copy any listed untracked files too.

```sh
git status --short --branch
git log -3 --oneline main
git diff --cached --stat
backup=$(mktemp -d ../fkml-backup.XXXXXX)
git bundle create "$backup/history.bundle" --all
git bundle verify "$backup/history.bundle"
git diff --cached --binary --full-index > "$backup/index.patch"
git diff --binary --full-index > "$backup/unstaged.patch"
git ls-files --others --exclude-standard > "$backup/untracked.txt"
```

The last successful targeted run built 134 modules and checked 137
declarations. Only `propext`, `Classical.choice` and `Quot.sound` appeared.
The broader 332-module FKML build was interrupted before its result
could be confirmed. Prefer recovered Git objects to any transcription.

## Replay checks

After restoring the original sources and imports, use the
[Lean setup guide](../../../lean/README.md) and run
`bash dev/research/fkml/recovery/audit.sh` from the repository root.
Pass the same Lake options used for the checkout. The script stops
if the mixed imports are incomplete. Run the full FKML build separately.

The atlas and the proposed comparison have standalone numerical checks.
Run `python3 dev/research/fkml/atlas_check.py` with Python 3.10+, mpmath
and Node for the two Gaussian spreads. Run
`node dev/research/fkml/recovery/check-comparison.js` for 540 fast-tail
examples. These checks give numerical evidence only.
