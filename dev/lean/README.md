# Lean formalization (pilot)

Machine-checked versions of selected likelihood theorems from the family dossiers. Conventions and layers:
[AGENTS.md](AGENTS.md). Mathlib v4.36.0 (Lean 4.36.0, `~/.elan`). `.lake/` is not tracked; to set it up elsewhere,
run `lake exe cache get` once.

Check everything with `lake build` from this folder.

## Vendored libraries

`PaperLib/` and `TauCeti/` are unchanged copies of selected Apache-2.0 modules from
google-deepmind/formal-papers and TauCetiProject/TauCeti (weak convergence, continuous mapping,
Skorokhod representation, Cramér–Wold/martingale CLT, Donsker, Dudley chaining, Poisson limits).
Import them freely; never edit them. Provenance, pins, licences and the axiom audit:
[Vendor/README.md](Vendor/README.md).
