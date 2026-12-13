# Tukey lambda: what holds where

Tukey lambda is a natural, not constructed, family that shows nearly every
difficulty this project studies:

* escapes to limits (scale collapse at ties, and a spike as the shape grows);
* nonexistence and unattained suprema;
* multiple maxima, plateaus and exact ties;
* a parameter that is not identifiable over its full range;
* support that depends on the parameters;
* three inference regimes.

This note collects, for every free subset and shape regime, what the theory
says and what the fitter does. It is meant as a worked example for the paper
(TASK-159; see the [showcase entry](../showcase.md#8-a-natural-pathological-family-tukey-lambda)).

The cause is structural. The family is defined by its quantile function
$Q(u)=\mu+\sigma\{u^\lambda-(1-u)^\lambda\}/\lambda$, so the density has no
closed form. One shape parameter sets tail weight, bounded or unbounded
support, the endpoint density, the modality and the inference regime.

Sources: the [theory report](2026-11-07-tlambda-theory-report.md), its
[subset inventory](2026-11-07-tlambda-theory-data/subsets.md) and
[proofs](2026-11-07-tlambda-theory-data/proofs.md); the
[certificate implementation](2026-11-07-tlambda-impl-report.md); the
[profile fitter](2026-11-08-tlambda-speed-impl-report.md); and the
[inference classification](2026-11-04-infer-moving-report.md#tukey-lambda).
Route and certification entries were checked against `certificate.hpp`. The
new runs are in the [evidence directory](2026-11-09-tlambda-status-matrix-data/README.md).

Evidence labels: theory entries are proved in the cited sources unless marked
open or numerical. "Certified" means the conditional likelihood-gap
certificate of the dossier: the gap is at most $n\cdot$`reltol` under computed
comparisons with practical padding. It bounds the likelihood gap, not the
coefficient error, and it does not imply uniqueness. Times are single
workstation runs and are orders of magnitude only.

## 1. Model: depends only on the true shape

| True $\lambda$ | Density | Inference theory |
|---|---|---|
| $\lambda<-1$ | Whole real line, tails $\propto\lvert x\rvert^{-1-1/\lvert\lambda\rvert}$ | Regular, $\sqrt n$ |
| $-1\le\lambda<0$ | Heavy tails, log-convex tails | Regular, $\sqrt n$. At $\lambda=-1$ with $\mu,\lambda$ free the fitting bound is active: a cone experiment, not ordinary Wald calibration |
| $\lambda=0$ | Logistic | Regular |
| $0<\lambda<1/2$ | Support $\mu\pm\sigma/\lambda$, zero density at the ends, log-concave | Regular, $\sqrt n$; information-estimator variances generally fail for $1/4\le\lambda<1/2$ |
| $\lambda=1/2$ | Same | Critical: endpoint directions Gaussian at $\sqrt{n\log n}$ |
| $1/2<\lambda<1$ | Same | Endpoint directions at $n^\lambda$, non-Gaussian; complement $\sqrt n$ |
| $\lambda=1$ | Uniform on $\mu\pm\sigma$ | Endpoints at rate $n$ |
| $1<\lambda<2$ | U-shaped, endpoint density $1/\sigma$ | Endpoints at rate $n$ |
| $\lambda=2$ | Uniform on $\mu\pm\sigma/2$, the same law as $\lambda=1$ | Endpoints at rate $n$ |
| $\lambda>2$ | Peaked (central density $2^{\lambda-2}/\sigma$), endpoint density $1/\sigma$ | Endpoints at rate $n$ |

Every real $\lambda$ is a valid model. Two model facts matter for fitting.
$\lambda=1$ and $\lambda=2$ give the same uniform law, so the shape is not
identifiable over the real line. And $\lambda=1$ is where the density changes
from vanishing at the endpoints to the U-shaped branch. Fisher information has full rank in every
regular free subset. No inference procedure is implemented for tlambda.

The fitting range is a likelihood matter, not a model property. Without
bounds, free-shape ML has no solution for any sample:

* Put $\mu$ on an observation and let $\lambda\to\infty$ with
  $\sigma\propto\lambda$. The log likelihood grows as
  $k\lambda\log2-n\log\lambda$, with $k\ge1$ observations at $\mu$.
* With $\mu$ on a single observation, shape $-a$ and $\sigma\to0$, the
  likelihood behaves as $\sigma^{(n-1)/a-1}$. That is unbounded once
  $a>n-1$.

A free shape is therefore fitted on $[-1,1]$. The lower bound $-1$ is the
choice under which $(n-k_j)/a-k_j\ge n-2k_j$, so the condition $2k<n$
suffices for every $n$. Holding $\mu$ away from the data removes the
negative-end escape, so the lower bound is dropped then. The upper bound $1$
stops before the U-shaped branch and keeps upper semicontinuity at the
uniform member; a cap at 2 would not. Free-shape fits thus return
$\lambda<-1$ only with $\mu$ held, and $\lambda>1$ never. Other estimators,
such as PPCC or L-moments, are not bound by this range.

## 2. Free shape

| Free | MLE exists | Unique? | Fitter | Certified | Time |
|---|---|---|---|---|---|
| $\mu,\sigma,\lambda$ | With $k$ the largest tie count: exists if $2k<n$, unbounded if $2k>n$. At $2k=n$ it exists if a finite fit beats the $\lambda=-1$ collapse faces; otherwise open, and the fitter stops numerically | Unknown | Shape profile | No | 0.03 s ($n=101$), 23 s ($n=10^5$) |
| $\sigma,\lambda$ ($\mu$ held) | Exists if and only if no observation equals $\mu$; otherwise unbounded | Unknown | Shape profile | No | 0.06 s ($n=500$) |
| $\mu,\lambda$ ($\sigma$ held) | Always | Unknown | Shape profile | No | 0.03 s ($n=500$) |
| $\lambda$ ($\mu,\sigma$ held) | Always | Not proved; the log density is not concave in $\lambda$ (numerical) | Scalar boxes | Yes | 13–18 s ($n=30$, `reltol` $10^{-8}$); 10 s ($n=101$), 48 s ($n=500$) |

## 3. Held shape: existence and uniqueness

For held $\lambda=-a<0$ and a value observed $k_j$ times, put
$e_j=(n-k_j)/a-k_j$, the collapse exponent of that value.

| Held $\lambda$ | $\mu,\sigma$ free | $\sigma$ free ($\mu$ held) | $\mu$ free ($\sigma$ held) |
|---|---|---|---|
| $\lambda=-a<0$ | Unbounded if any $e_j<0$; exists if all $e_j>0$. At $e_j=0$: not attained at $\lambda=-1$; open otherwise. Uniqueness not claimed | With $k$ the count at $\mu$: unbounded if $e<0$; supremum not attained if $e=0$; exists if $e>0$. Unique numerically (log-$\sigma$ concavity sweep); proof open | Always exists. Not unique: $\lambda=-1$, $\sigma=1$, data $\pm80/9$ have two global maxima |
| $0\le\lambda<1$ | Exists unless the data are constant; unique by strict concavity in $(1/\sigma,-\mu/\sigma)$ | Exists unless every $x_i=\mu$; unique | Exists if and only if range $<2\sigma/\lambda$ (always at $\lambda=0$); unique |
| $\lambda=1,2$ | Exact midrange uniform; unique | Exact $\sigma=\lambda\max_i\lvert x_i-\mu\rvert$ | Exists if and only if range $\le2\sigma/\lambda$; an interval of maximizers |
| $1<\lambda<2$ | Exists; maximum on the contact curve; uniqueness not claimed | Exact $\sigma=\lambda\max_i\lvert x_i-\mu\rvert$ | Two candidate contacts; exact two-point ties occur ($\lambda=3/2$, $\sigma=1$, data $\pm1/4$) |
| $\lambda>2$ | Exists; maximum on the contact curve; uniqueness not claimed | Exact, as above | Exists if support is feasible; uniqueness not claimed |

## 4. Held shape: what the fitter does

Default controls (`reltol` $10^{-7}$, `iterlim` 1000) unless stated.

| Held $\lambda$ | $\mu,\sigma$ free | $\sigma$ free ($\mu$ held) | $\mu$ free ($\sigma$ held) |
|---|---|---|---|
| $\lambda<0$ | Not certified: shape profile with several inner starts; collapse decisions exact. A $\lambda=-20$ stress sample stops numerically | Certified scalar boxes, slow: 5–17 s ($n=30$), 38 s ($n=101$, $\lambda=-2$), 64 s ($n=300$, $\lambda=-0.5$). At $n=30$, $\lambda=-2$, `reltol` $10^{-8}$, `iterlim` 2000 it exhausts its budget on both samples; `iterlim` 20000 certifies | Certified scalar boxes, 3–10 s ($n=30$, `reltol` $10^{-8}$) |
| $0\le\lambda<1$ | Certified: Newton and a tangent bound, milliseconds | Certified, milliseconds | Certified, milliseconds |
| $\lambda=1,2$ | Certified, exact | Certified, exact | Certified, exact; the plateau is returned |
| $1<\lambda<2$ | Certified contact-curve boxes, 0.05–0.25 s ($n=30$) | Certified, exact | Certified; the symmetric sample stops as a structured tie (`tie=1`) |
| $\lambda>2$ | Certified contact-curve boxes, 0.05–2.5 s ($n=30$), 17 s ($n=300$) | Certified, exact | Certified scalar boxes, 3–7 s ($n=30$, `reltol` $10^{-8}$) |

## Gaps and their evidence

1. **Free shape with a free nuisance, and held $\lambda<0$ with both
   nuisances free, are not certified.**
   - A direct box certificate at $n=31$ left a gap of 0.645 against
     $3.1\times10^{-6}$ after 128k evaluations, and 0.017 for the negative
     held shape
     ([implementation report](2026-11-07-tlambda-impl-report.md#timings-and-open-work)).
   - The profile fitter's support is numerical: 704 paired fits with no loss
     against the legacy multistart, $10^{-13}$ agreement with a 50-digit
     reference, and a held-$\mu$ case at shape $-19.5$ where the legacy fit
     was 148 log-likelihood units short.
2. **Tie equalities stop numerically by design.** These are $2k=n$ with free
   shape, and $e_j=0$ with free $\mu$ at $\lambda\ne-1$. The theory is open
   there, and a tolerance tie is never reported as nonattainment.
3. **The scalar box certificates use zeroth-order bounds.** Their work grows
   like $1/\sqrt{\texttt{reltol}}$, so the 2.0 target of $10^{-10}$ (TASK-150)
   would need about 30 times more boxes than the current default.
4. **Certificates and coefficient accuracy are separate.** The certified
   routes bound the likelihood gap. The uncertified profile routes are the
   ones verified to $10^{-10}$ in the coefficients against independent
   references.

Status: ML is rarely used for this family in practice; PPCC, L-moments and
percentile fits are the usual methods. On 2026-11-07 Jonas decided not to
pursue further certification (TASK-151). The 2026-11-08 profile fitter
replaced the legacy multistart without changing that, so the family stays
`certified: partial`.
