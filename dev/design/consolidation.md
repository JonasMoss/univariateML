# Outcome design

One outcome type for every family, agreed 2026-11-12 and in place since
2026-11-15. It replaced per-family status handling in the bindings. The
[decision log](../roadmap/decisions.md) has the choices under 2026-11-12, and
the migration plan that used to fill this page is in its git history.
Use the [completion rules](../COMPLETION.md#what-a-call-can-claim) to
interpret the flags for a particular result.

- A family's core decides its outcome in an overload `outcome(const <Family>Result&)`
  next to the fitter. Adapters report rejections that happen before the core
  call as invalid arguments.
- [`just strict`](../validation/README.md#strict-layer-checks-with-a-density-or-a-refinement)
  checks the outcomes. Its list of known failures may only shrink.
- [Three teaching families](../research/evaluations/2026-12-29-teaching.md)
  exercise finite nonattainment, inconsistency and an unbounded likelihood.

## Outcome model

The per-family status enums stay as family detail (decided 2026-11-13).
Bindings and generic code read only the outcome. Kinds:

| kind | meaning | flags and payload |
|---|---|---|
| estimate | a maximizer within `tol` | `certified` (global claim), `unique`; when not unique, every maximizer or a description of the set |
| limit | the supremum is a named limit model | `certified`: proved, or only "no gain above the stated margin" |
| nonexistence | proved: no maximizer and no limit model to name | reason (unbounded, unattained) |
| budget | work budget exhausted | witnesses and bounds |
| failure | invalid input, numerical or accuracy failure | reason; `attainable_tol` for accuracy stops |

Rules agreed with Jonas:

- **Limit within the margin.** A limit stop decided only by the likelihood
  margin stays a limit stop with `certified = FALSE`, and its message says that
  no improvement above the margin was found, not that none exists.
- **Non-unique maxima.** Proved non-uniqueness is an estimate with
  `unique = FALSE`. A finite set of maximizers is listed; a continuum is
  described (for example by its endpoints). Each family states its canonical
  representative for `coef()`. `vcov` and `confint` refuse; model selection
  works. If the global comparison stays unresolved, return an accurate
  search result with `certified = FALSE` and `unique = NA` when available.
  Keep comparison bounds as diagnostics. If the global value alone is
  certified, use `certified = TRUE` and `unique = NA`.
- **`tol` is a ceiling** on the coefficient error. A fitter may deliver more
  accuracy than asked. The default stays `1e-10` until the strict layer shows
  how often default fits stop on tolerance or conditioning.
- **Teaching families** use the same public outcome types and reasons.
  The sine example records an infinite arithmetic progression in a
  one-dimensional maximizer set. Inconsistency concerns repeated sampling
  and introduces no new status for a single fit.

The regime table in [relaxed-likelihood.tex](../research/relaxed-likelihood.tex)
(R1 to R8) is the reference for the kinds and reasons.

### The type (accepted 2026-11-13; in `core/outcome.hpp` as `FitOutcome`)

[`core/outcome.hpp`](../../univariateML-cpp/include/cppunivariate/core/outcome.hpp)
defines the kinds, the reasons and two uniqueness flags. `unique` is three-valued
in public: true, false, or `NA` when the number of maximizers is not proved
(`uniqueness_known` is false).

`StopDetail` keeps the limit model, candidates and bounds. The limit model
stays a `StopModel`; it is detail, not a kind.
