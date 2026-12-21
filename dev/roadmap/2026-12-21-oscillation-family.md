# Log-periodic location family: a rate without a limit law

**Status:** banked 2026-12-21; not scheduled. New families are paused
(see [decisions](decisions.md), 2026-11-30), so adding this family needs
Jonas to lift the pause. The mathematics is in the private research
repository `JonasMoss/research`, folder `stats/oscillation`
(`manuscript/oscillation.tex`, `dev/notes/2026-11-18-paper-plan.md`).
Claims below are quoted from that manuscript draft unless marked
**unchecked**.

## Why

The catalogue covers failures in a given sample (step 1: unbounded,
unattained, escape) and pointwise asymptotics with a rate and a limit
law at each face (step 2). It has no family where the rate exists but the
normalized estimator has **no limit law**. Here the limits form a circle
indexed by the phase of $\log n$. The
[asymptotics map](../research/asymptotics-coverage/README.md) has no
status for that, and the
[paper plan](2026-11-02-ml-difficulties-paper.md) gallery has no entry.

## The family

$X_i=\theta+E_i$, with error density
$$
f(t)=t^{\kappa-1}H(\log_\gamma t),\qquad 0<t\le1,
$$
where $H$ is nonconstant with period 1, $\gamma>1$ and $\kappa>0$.
Cosine member: $H(x)=(1+\varepsilon\cos2\pi x)/Z$, so
$f(t)=Z^{-1}t^{\kappa-1}\{1+\varepsilon\cos(\omega\log t)\}$ with
$\omega=2\pi/\log\gamma$. The CDF is $F(t)=t^\kappa G(\log_\gamma t)$, with $G$
explicit for the cosine member. Write $r=\gamma^\kappa$ and
$\varphi_n=\{\log_r n\}$ (the phase).

Results (manuscript):

1. Rate: $n^{-1/\kappa}$ is minimax, and $X_{(1)}$ attains it.
2. No limit law: $n^{1/\kappa}(X_{(1)}-\theta)$ is within
   $4e^{-2}/n+e^{-n\min G}$ in Kolmogorov distance of $L_{\varphi_n}$, which
   has survival $\exp\{-u^\kappa G(\log_\gamma u-\varphi)\}$. The laws $L_\varphi$
   are distinct even up to scale. A subsequence converges iff its phases
   converge on the circle.
3. The local experiments converge along phases to Poisson experiments: a
   circle of limit experiments.
4. Fixed-multiplier coverage oscillates between $1-e^{-q^\kappa\min G}$ and
   $1-e^{-q^\kappa\max G}$. Subsampling with $m_n=n^a$ is inconsistent. The
   flat-prior (Pitman) interval is exact at every $n$.
5. If $f$ is nonincreasing, the likelihood increases on $\theta<X_{(1)}$ and
   diverges as $\theta\uparrow X_{(1)}$ (for $\kappa<1$). For the cosine member
   that holds iff $|\varepsilon|\le(1-\kappa)\{(1-\kappa)^2+\omega^2\}^{-1/2}$.

## What adding it would take

- **Coefficients.** $\theta$ free; $\gamma,\kappa,\varepsilon$ held (one
  family per cosine member, or held shape coefficients). Scale is not
  proposed.
- **d/p/q/r.** Small. $F$ is closed form; q is a monotone root solve on
  $(0,1]$; r uses the representation $E=\gamma^{-K}V$ (manuscript, Theorem 1);
  the mpmath truth table is direct.
- **Step 1 outcome.** For $\kappa<1$ the likelihood is $+\infty$ at
  $\theta=X_{(1)}$. That is open question 5 of the
  [pathological families note](../research/2026-11-14-pathological-families.md#5-decisions-and-open-questions)
  (`ssqnorm` with a datum at the pole): `Nonexistence`/`Unbounded`, or an
  estimate with infinite logLik. Recommendation: one decision for this
  family, `ssqnorm` and the threshold families with shape below one,
  favouring a flagged estimate at the unique blow-up point.
- **Variant $\kappa=1$ (unchecked).** $f=H(\log_\gamma t)$ has no limit at $0$, so
  the likelihood oscillates as $\theta\uparrow X_{(1)}$. When the global
  supremum is approached there it is not attained, giving `Unattained` in
  step 1 together with no limit law in step 2. Needs a proof of how often
  the supremum sits at $X_{(1)}$.
- **Step 2.** A new map status, for example "phase-indexed (semistable)":
  the entry is the circle $\{L_\varphi\}$ and the phase clock $\varphi_n$, not a
  rate and one law.
- **Step 3.** confint ([#83](https://github.com/JonasMoss/univariateML/issues/83))
  should dispatch to the conditional interval and refuse percentile and
  fixed-multiplier intervals for this family.

## Trigger to revisit

The pause on new families is lifted, or the ML-difficulties paper wants a
"rate without limit law" entry, or the step-1 pole decision above is made
for `ssqnorm` or the threshold families.

## Verification

Reproduce the manuscript's cosine checks ($\gamma=100$, $\kappa=1/2$): coverage
of the fixed-multiplier interval against $n$ across one decade, and the
Kolmogorov bound in item 2 at several phases. Then the usual dossier,
truth table and goldens. For $\kappa=1$, simulate how often the likelihood
supremum is approached at $X_{(1)}$ before claiming `Unattained`.
