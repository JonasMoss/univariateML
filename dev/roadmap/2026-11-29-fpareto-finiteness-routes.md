# Feller–Pareto: routes to finiteness of stationary components

**Superseded for `min`.** The finite component theorem with `min` held is proved in Lean
([report of 2026-12-13](../research/evaluations/2026-12-13-fpareto-complete-lean-report.md)). For `min+shape1` and
`min+shape3` the almost-everywhere uniqueness is in Lean and finiteness of the components rests on the written proof.
No further work is planned ([#133](https://github.com/JonasMoss/univariateML/issues/133), closed 2026-12-25). The text below is the plan of 2026-11-29.

Three base-atlas claims for `fpareto` rest on their written proofs because one step is not in Lean: the
stationary set of the log likelihood has finitely many connected components. The claims are the `min` existence
criterion and the `min+shape1` and `min+shape3` uniqueness claims, all for almost every sample (see
[the proof plan](2026-11-28-proof-completion-plan.md#where-the-base-atlas-stands)). Four Lean passes stalled
there, the last being lean-burrwit (TASK-573,
[report](../research/evaluations/2026-11-28-lean-burrwit-report.md)). The written proofs get the step from
o-minimality, via the definability of $\Gamma$ on $(0,\infty)$.

The prior-work search prior-ominimal (TASK-586,
[report](../research/evaluations/2026-11-29-prior-ominimal-report.md)) mapped what exists and how long each
route would take. This note records the result so the work can be scheduled later.

## What exists

- O-minimality in Lean: Barton's `lean-omin` (Lean 3, semilinear example, part of monotonicity) and Chernikov's
  `abel-formalization` (Lean 4 + Mathlib, 2026, agent-assisted). The latter proves a transexponential expansion of
  the reals o-minimal and contains cell-cover and Wilkie-style machinery.
- Nobody has formalized an o-minimal structure that defines $\Gamma$ (van den Dries–Speissegger;
  Rolin–Servi–Speissegger).
- Real-closed-field quantifier elimination and CAD are formalized in Rocq/MathComp, Isabelle and HOL Light, but
  that covers algebraic sets only. Our scores contain digamma, so it doesn't apply.
- Mathlib has isolated zeros of analytic functions in one variable, but no multivariate semianalytic finiteness
  (Łojasiewicz, Bierstone–Milman).

## Routes

| Route | Covers | Size |
| --- | --- | --- |
| 1. Full o-minimality: a common o-minimal expansion defining $\exp$ and $\Gamma$ on $(0,\infty)$, then definable cell covers | All three claims, whole domain, including ties at the escape height | Large (a new library) |
| 2. Semianalytic finiteness on a compact superlevel set inside the open domain (Bierstone–Milman §2) | Heights strictly above the largest escape height $B$; ties at $B$ need a separate strict-collar argument | Large (preparation theorem in several variables) |
| 3. Family-specific profiling (recommended start) | `min+shape1` and `min+shape3` on compact shape intervals at once; whole domain once the endpoints are controlled | Medium, plus an open endpoint problem |

Route 3. Fix the shapes $p,q$. Power $a$ and log-scale $u$ have the strictly negative-definite nuisance Hessian
$-d^2/a^2-(p+q)\,\overline{\sigma(v_i)(1-\sigma(v_i))(d y_i-e)^2}$, so they profile out analytically (an
analytic implicit-function lemma in two variables is needed). With one free shape $t$, the stationary set is in
bijection with the zeros of $J'(t)$, where $J$ is the profiled height, and on compact intervals Mathlib's
one-variable isolated-zeros theorem finishes. Steps:

1. Hessian identity and negative definiteness; every nuisance root is the unique conditional optimum (small to
   medium).
2. Analytic implicit function for the two nuisance scores (medium; Mathlib's analytic inverse theorem is
   one-variable only).
3. Gluing and the envelope chain rule: free-shape score zeros correspond to full stationary points (small).
4. Compact finiteness for $J'$, with the constant-$J$ branch handled separately (small).
5. **Open mathematics:** finitely many zeros of $J'$ near $t\to0^+$ and $t\to\infty$, i.e. an eventual sign
   of $J'$ at each end. The ends are the power-cutoff face and the inverse transformed-gamma chart, swapped by
   reflection for the other hold. The leading term of the written gamma-seam expansion can vanish.
6. The `min` mask has two free shapes and needs compact planar analytic geometry (a preparation theorem in one
   variable over analytic coefficients, plus sign conditions). Large.

## Why step 5 is real mathematics

Analyticity on the open interval and convergence of $J$ at an endpoint do not prevent $J'$ from oscillating
infinitely often there. The function $J(t)=B-1/t+\sin(t^2)/t^3$ on $(2,\infty)$ is real-analytic, satisfies
$J<B$ and $J\to B$, and $J'$ changes sign infinitely often: the supremum escapes, and infinitely many local
maxima have heights tending to $B$. The function $J(t)=B-(1-\cos t)/t^2$ attains $B$ at every $t=2\pi k$ and also
tends to $B$: infinitely many global maximizers, tied with the escape limit. A Feller–Pareto proof therefore
needs an asymptotic expansion of $J'$ at each end with a provably nonzero leading term, or some other source of
tameness, which is what o-minimality would supply.
