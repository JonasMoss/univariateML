# TASK-656 — Pointwise coverage of plug-in pivot intervals

**Date:** 2026-12-03. **Branch:** `codex/asymp-pivot`.

## Result

All required formal targets are closed. In particular the Poisson-root law's
shape continuity and strict CDF crossing, which initially looked like the
remaining obstacle, are proved, not assumed. The GPD and GEV coverage theorems
are actual instances of the generic coverage theorem, with no hypothesized
properties of the Poisson-root law. The optional Lean triangular-face
non-uniformity counterexample was not undertaken; the non-uniformity discussion
below is written mathematics.

Nine new Lean modules (2,390 lines) under `dev/lean/Asymptotics/Inference/`:
`Pivot`, `EndpointWald`, `PoissonPivot`, `PoissonTail`,
`PoissonWindowContinuity`, `PoissonShapeContinuity`, `PoissonSupport`,
`MixedPivotRate`, `MixedPivotCoverage`. Existing files are unchanged;
the temporary aggregate imports have been removed. No commits or board edits.

### Coverage machinery and constants

* **Generic central and one-sided intervals.** For a probability-measure
  valued law map, the lower quantile is the infimum of the set of points
  where the CDF is at least the requested probability. We prove the
  quantile/CDF equivalence, global measurability for measurable CDF evaluations,
  and continuity at a weakly continuous atomless truth with strict crossing
  at the relevant probability. Strict crossing on the right of the quantile
  suffices; below the quantile the definition of the lower inverse already
  gives strict inequality. Continuity of the truth CDF and atomlessness are
  equivalent by the Stieltjes singleton formula (both directions proved).
  The explicit measurability hypotheses are necessary for arbitrary law
  maps merely continuous at a single point; pointwise continuity at the
  truth alone is not a global measurability assertion. Estimators and rate
  evaluations are measurable (the scalar estimate may be AE-measurable,
  giving null-measurable events). Rate positivity is only needed eventually.
  Slutsky plus moving cutoffs, whose limiting boundary masses vanish,
  gives the central coverage $1-2\beta$ and both one-sided coverages
  $1-\beta$, for $0<\beta<1/2$. No independence between estimator,
  estimated rate and estimated critical values is assumed.
* **Wald.** For a limiting $N(0,v)$, $v>0$, any AE-measurable
  consistent variance estimate gives the limiting mass of $[-z,z]$ under
  $N(0,1)$, with arbitrary $z\geq0$. `normal_cutoff` proves existence
  of the nonnegative equal-tail normal cutoff for every $0<\beta<1/2$.
  The critical and regular deterministic rates are covered by exactly
  the same statement. Finite-sample negative variance estimates are
  harmless for the limit (Lean's real square root is total).
* **Exponent rates.** With $A_n=\hat\alpha_n$ and
  $\sqrt n(A_n-\alpha)=O_P(1)$, $\alpha>0$, tightness times the
  deterministic $\log n/\sqrt n=o(1)$ gives
  $\log n(A_n-\alpha)=o_P(1)$. On the event where (A_n) is close
  to the positive truth, the rate ratio is
  $\exp[-\log n(A_n-\alpha)/(A_n\alpha)]\to_P1$.
  The complement has probability tending to zero. Also proved:
  division by a consistent positive physical scale preserves the rate ratio;
  consistency from tightness at a diverging rate; and the generic Slutsky
  transfer to a stochastic rate. No plug-in is needed for the two
  deterministic square-root rates.
* **Triangular.** For interior truth $a<c<b$, each of the three
  marginal symmetric Wald intervals has nominal pointwise coverage
  using its own plug-in variance:
  $$
  \begin{array}{c|c|c}
  \text{coordinate}&\text{rate}&v\\
  a&\sqrt{n\log n}&(b-a)(c-a)\\
  b&\sqrt{n\log n}&(b-a)(b-c)\\
  c&\sqrt n&(c-a)(b-c)
  \end{array}
  $$
  This is marginal, not simultaneous, coverage. The input is the
  all-free global-fit theorem, including its consistency, not a local
  estimating equation assumed to select the right maximum.
* **Power-beta (shape held, true endpoint normalized to 1 as in the
  existing limit theorems).** For $\alpha>2$, rate $\sqrt n$ and
  variance $(\alpha-2)/\alpha$. At exactly $\alpha=2$, rate
  $\sqrt{n\log n}$ and variance $1$. For $1<\alpha<2$,
  rate $n^{1/\alpha}$ and equal-tail critical values of the canonical
  Poisson-root law give nominal coverage. There is no unknown shape
  plug-in in the existing held-shape power-beta experiment.
* **All-free GPD and GEV, fractional region.** In the physical endpoint
  chart the normalized rate is $n^{1/\alpha}/s$, where $s$ is
  the positive endpoint distance for GPD, and the positive physical
  edge scale for GEV. The limits used are the existing scaled/global
  mixed-rate limits. Root-n shape tightness and scale consistency are
  extracted from them. The plug-in normalizer and actual plug-in
  critical values are then both discharged. For GPD the fitted endpoint
  distance is also the scale in the denominator of the rate. For GEV
  the endpoint and scale are distinct coordinates of the endpoint chart.
  Each family has central and both one-sided coverage at arbitrary fixed
  interior truth. No extra smoothness assumption on the fitted shape law
  or independence between nuisance and endpoint estimates is required.

The interval is defined on every sample in the fractional instance:
`shapeForPivot` uses the shape $3/2$ solely for the *law* when the
estimated shape is not in $(1,2)$, and `scaleForPivot` uses scale 1
when the estimated scale is nonpositive. The rate still uses the raw
estimated exponent and the safely extended positive scale. These
extensions are measurable, agree with the desired formula on its
physical domain, and are continuous at the relevant truth. The shape
and scale are consistent, so the event that a fallback is needed has
probability tending to zero (use any sufficiently small fixed
neighborhood of the interior truth). This is not a procedure advertised
for the other Smith regimes; it is a totalization for a pointwise
theorem. $n=0$ or $n=1$ zero deterministic rates do not affect the
asymptotic statement.

## Poisson-root law: proofs rather than assumptions

Write $U_\alpha$ for the image of the canonical marked Poisson box
law under `poissonRoot α`. The new law is a `ProbabilityMeasure ℝ`,
not a distribution declared by an axiom. The following results are
unconditional within $1<\alpha<2$.

1. **No atoms.** On the full-measure good-path event a root at a fixed
   real $t$ is feasible and has score exactly zero there. The existing
   `poisson_score_no_atom` theorem (conditioning on one exponential
   mark) implies zero mass. The Stieltjes formula gives a continuous CDF.
2. **Uniform score truncation.** The centered proxy for the score
   difference between integer cutoffs $M,R$ has exactly the variance
   $V_{M,R}(\alpha)=\sum_{j=M}^{R-1}\lambda_j(\alpha)/j^2$,
   where $\lambda_j=(j+1)^\alpha-j^\alpha$.
   For $1<\alpha\le b<2$, $j\ge1$,
   $$
   \lambda_j(\alpha)/j^2\le 4j^{b-3}.
   $$
   This summable majorant controls every finite tail. On good paths
   and $M\ge2|v|$, the difference of the cut scores is bounded by
   the absolute centered proxy plus
   $2(1+|v|)\sum_{j=M}^{R-1}N_j/j^2+V_{M,R}$.
   The count envelope has expectation (V_{M,R}); the existing
   compensator step bound accounts for the last term. Chebyshev
   and Markov give, if $V_{M,R}<\varepsilon/3$,
   $$
     P_\alpha(|S_R(v)-S_M(v)|\ge\varepsilon)
     \le V_{M,R}(\alpha)
       \left(9/\varepsilon^2+6(1+|v|)/\varepsilon\right).
   $$
   Passing through the already proved dyadic a.s. limit gives
   a uniform (in shape and individual bounded shifts) arbitrary
   probability tolerance for $|S_\infty(v)-S_M(v)|$.
   This is a supremum of individual probability bounds, *not*
   an assertion about the probability of a supremum over all shifts.
3. **Continuity of the finite-window crossing.** The ordinary Poisson
   count law is weakly continuous in its rate by its exact singleton
   probabilities and the countable discrete basis. The exponential
   mark law is constant, so product continuity gives the finite prefix
   law on the original count/mark space. The box locations are jointly
   continuous in shape and mark on $1<\alpha<2$. Counts are locally
   constant, so any finite sum of capped marks is continuous jointly
   with shape. The cap is
   $\max(1/C,y+v)^{-1}$, $C>0$.
   At a threshold $t$ with $\alpha M^{\alpha-1}+t>0$, choose
   $C>H=(\alpha M^{\alpha-1}+t)/(\alpha-1)>0$.
   The capped sum test is exactly the crossing (including infeasible
   paths). The existing capped-sum no-atom lemma gives a null boundary
   at $H$. A joint law of a Dirac shape and the finite prefix law,
   plus Portmanteau, proves continuity in shape of the crossing
   probability; the cap remains valid on a neighborhood.
4. **Weak continuity of the full law.** For a fixed shift $v$, a
   large truncation makes infeasibility a finite-window event on good
   paths. The two crossing probabilities with thresholds $t+d,t$
   sandwich one another with the score truncation error. Choose
   $d>0$ small using the existing atomless limiting score crossing
   at zero; take the cutoff large using the uniform tail result;
   then use finite-window shape continuity at thresholds $\pm d$.
   This proves continuity of every full crossing probability in
   $\alpha$. The root-tail identity identifies it with
   $P(U_\alpha>v)$. Differences of tails give probabilities of
   every $Ioc(x,y)$, a pi-system basis. Thus the entire probability
   law is weakly continuous on the fractional shape subtype, and
   every CDF evaluation is continuous in shape.
5. **Strictly increasing CDF.** Here is the additional substantial
   argument beyond atomlessness. For any $x<y$, choose an integer
   box $j>\max(0,-x)$ and a small mark interval ($l,r]\subset(j,j+1)$
   with $r+x<l+y$. Choose a large $M$ with $M>j$, and put
   $D=\alpha M^{\alpha-1}$. The interval
   $$
      \frac{(D+2)(r+x)}{\alpha-1}< k <
      \frac{(D-2)(l+y)}{\alpha-1}
   $$
   has length greater than one for large $M$, and contains the
   nonnegative integer $k=\lfloor\text{lower bound}\rfloor+1$.
   Require exactly $k$ points in box $j$, each in ((l,r]),
   and zero points in every other prefix box. The mark interval
   probability is positive by the explicit conditional CDF; every
   count probability is positive. The prefix cylinder therefore
   has positive probability. It makes the score at $x$ greater
   than 2 and at $y$ less than -2; both shifts are feasible.
   Independently, the two tail errors at $x,y$ are smaller than 1
   with positive probability, by the uniform cutoff bound with
   error tolerance $1/4$ at each shift. Independence is proved
   using the restrictions of the independent box coordinates to
   disjoint prefix and tail index sets; the tail is a measurable
   function of the latter (zero the prefix and restore its deterministic
   compensator). On the intersection, strict score monotonicity and
   its unique zero put the root in $(x,y)$.
   Hence $P(U_\alpha\in(x,y))>0$ for all $x<y$. In combination
   with atomlessness this gives exactly the continuous, strictly
   increasing CDF needed by the generic theorem, at every interior
   probability, not merely the two requested quantiles. A Lebesgue
   density and pointwise positivity of that density are not claimed
   and are unnecessary.

## Non-uniformity and the two boundary regimes

The coverage results quantify over a *fixed* true parameter, then take
$n\to\infty$. They do not exchange the limit with an infimum or supremum
over the parameter space.

**Power-beta near 2.** There is even a simple actual non-uniformity
argument from the regular side for the held-shape experiment. For each
fixed positive $n$, couple the observations at all shapes near 2 by
$X_i(\alpha)=1-V_i^{1/\alpha}$ for independent uniform (V_i).
The positive observations depend continuously on shape almost surely.
For $\alpha>1$ the interior endpoint maximizer is the unique root of
$$
 \sum_i\frac{X_i}{b-X_i}=\frac n{\alpha-1},\qquad b>\max_iX_i .
$$
The strictly decreasing continuous crossing establishes continuity of
the finite-sample maximizer in shape for these paths. At shape 2 the
root equals the true endpoint 1 with probability zero: condition on
all but one observation in the displayed equation, whose left side is
strictly increasing in the remaining continuous observation at $b=1$.
The regular Wald half-width at fixed $n$ is
$z\sqrt{(\alpha-2)/(\alpha n)}\to0$ as $\alpha\downarrow2$.
Dominated convergence of the coverage indicators now gives coverage
tending to zero as $\alpha\downarrow2$ for each fixed $n$.
Choose $\alpha_n>2$ with coverage below $1/n$. This proves failure
of uniform nominal coverage on the regular-side shape range reaching
2 (written mathematics, not a separate Lean theorem).

**Fractional/critical power-beta and GEV.** The edge inverse-square
integral, with a cutoff at the natural extreme scale
$s_n=n^{-1/\alpha}$, is proportional to
$$
 \int_{s_n}^1 y^{\alpha-3}\,dy
 =\frac{1-n^{-(\alpha-2)/\alpha}}{\alpha-2},
$$
with value $(\log n)/2$ at shape 2. Thus a drifting distance from
2 of order $1/\log n$ changes the experiment, not merely a
constant in a fixed-shape CLT. For example
$\alpha_n=2-\kappa/\log n$ gives
$n^{1/\alpha_n}/\sqrt n\to e^{\kappa/4}$, whereas the critical
rate is $\sqrt{n\log n}$. The summable tail majorant in our
fractional proof requires an upper shape bound $b<2$; its sum
grows without bound as $b\uparrow2$. Weak continuity on the
open fractional regime is not uniform control of a triangular
array approaching the critical face. The same inverse-distance
mechanism underlies the GEV endpoint limit. A uniform inference
theorem there would need a crossover experiment and control of
the moving critical values and regime selection; it is not obtained
by plugging a consistent pointwise shape into this theorem. No
rigorous GEV drifting-shape coverage counterexample is claimed here.

**Right triangular face $c=b$.** Let $d=b-c\downarrow0$.
The interior mode variance is ((c-a)d), and its normal half-width
divided by the separation from the endpoint is of order
$\sqrt{(c-a)/(nd)}$. In particular it is not small when $nd=O(1)$.
The probability of an observation on the right of the mode is
(d/(b-a)); the mode score on the two sides is
(-1/(c-a)) and (1/d). The rare right-side scores carry a
non-vanishing $indeed dominant as (d\to0)$ fraction of the
variance. Along $nd=O(1)$, their standardized jump sizes are not
small, and the fixed-truth Lindeberg argument for the mode does not
apply. A finite expected number of right-side observations also
means that the order constraint can matter in the local fit.
The endpoint/mode interior Gaussian result and continuous-variance
plug-in cannot justify uniform Wald coverage up to that face.
The boundary experiment and any precise drifting-truth coverage
failure are separate calculations (TASK-657 pursues boundary limits);
the optional Lean mode non-uniformity statement is not claimed.

## Validation

The workstation suspended/rebooted during the first work period;
all final modules were rechecked after restart, serially with the
specified wrapper, `nice -n 10`, `LEAN_NUM_THREADS=1`, `timeout 1200`,
and `/usr/bin/time -f '%e s %M KB'`. No Mathlib rebuild or cache
download was performed. Successful final-source individual checks
(Pivot rechecked after adding the continuous-CDF converse):

| module | lines | elapsed s | max RSS KB |
|---|---:|---:|---:|
| Pivot | 668 | 3.71 | 1753560 |
| EndpointWald | 135 | 3.05 | 1699732 |
| PoissonPivot | 158 | 2.88 | 1721864 |
| PoissonTail | 259 | 3.69 | 1746524 |
| PoissonWindowContinuity | 258 | 4.17 | 1706772 |
| PoissonShapeContinuity | 204 | 7.77 | 1718948 |
| PoissonSupport | 279 | 9.06 | 1754132 |
| MixedPivotRate | 147 | 2.75 | 1705260 |
| MixedPivotCoverage | 282 | 3.07 | 1720392 |

Slowest successful final-source checks: PoissonSupport, then
PoissonShapeContinuity, then PoissonWindowContinuity. Peak final
individual RSS 1,754,132 KB (PoissonSupport, about 1.67 GiB).
An earlier cold dependency build before the reboot reported
378.63 s and peak 2,186,560 KB (failed only on the then-in-progress
Pivot module; the old temporary log was lost in reboot).
No declaration in the new modules approached the 60 s target.

Final aggregate command (all nine modules temporarily imported):

```sh
/usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

Result: **Build completed successfully (8764 jobs).** 29.97 s,
1,579,052 KB maximum RSS as reported by time. Existing style/linter
warnings and a few new harmless style/unused-section-variable warnings
were not errors. All nine temporary import lines were removed after the
build; `git diff --exit-code dev/lean/Asymptotics.lean` returned 0.
No occurrence of `sorry`, `admit`, `axiom`, or `native_decide`
in any new Lean source.

## Appendix A — Open items

**None of the required targets is open.** In particular shape
continuity, atomlessness, strict CDF crossing, shape CDF measurability,
and actual GPD/GEV plug-in coverage are all checked. The stronger
unrequested density claim is not needed; the proved full-support
and atomlessness properties suffice. The optional Lean non-uniformity
counterexample for triangular mode is not included. There are no
placeholder lemmas or unproved moment/remainder assumptions in the
new results.

## Appendix B — Copied public Lean theorem statements

The following are the statements (proof bodies omitted) from the final
new files. Section variables such as `Ω`, `P`, and the corresponding
probability and measurable-space instances are inherited from their
source module; namespaces are indicated with each subsection. The
source files also include private helper lemmas and definitions.

### `Pivot.lean`

Namespace `Asymptotics.Inference`.

```lean
theorem inequality_coverage {E : Type*} [NormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
    {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E} {c : E}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hY : TendstoInMeasure P Y atTop (fun _ ↦ c))
    (hm : ∀ n, AEMeasurable (Y n) P)
    {f : ℝ × E → ℝ} (hf : Continuous f)
    (hzero : Q {x | f (x,c) = 0} = 0) :
    Tendsto (fun n ↦ P.real {ω | f (X n ω,Y n ω) ≤ 0}) atTop
      (𝓝 (Q.real {x | f (x,c) ≤ 0}))
```

```lean
theorem moving_interval {X l u : ℕ → Ω → ℝ} {a b : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hl : TendstoInMeasure P l atTop (fun _ ↦ a))
    (hu : TendstoInMeasure P u atTop (fun _ ↦ b))
    (hlm : ∀ n, AEMeasurable (l n) P) (hum : ∀ n, AEMeasurable (u n) P)
    (ha : Q {a} = 0) (hb : Q {b} = 0) :
    Tendsto (fun n ↦ P.real {ω | l n ω ≤ X n ω ∧ X n ω ≤ u n ω}) atTop
      (𝓝 (Q.real (Icc a b)))
```

```lean
theorem moving_upper {X u : ℕ → Ω → ℝ} {b : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hu : TendstoInMeasure P u atTop (fun _ ↦ b))
    (hum : ∀ n, AEMeasurable (u n) P) (hb : Q {b} = 0) :
    Tendsto (fun n ↦ P.real {ω | X n ω ≤ u n ω}) atTop
      (𝓝 (Q.real (Iic b)))
```

```lean
theorem moving_lower {X l : ℕ → Ω → ℝ} {a : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hl : TendstoInMeasure P l atTop (fun _ ↦ a))
    (hlm : ∀ n, AEMeasurable (l n) P) (ha : Q {a} = 0) :
    Tendsto (fun n ↦ P.real {ω | l n ω ≤ X n ω}) atTop
      (𝓝 (Q.real (Ici a)))
```

```lean
theorem scalar_wald {G V : ℕ → Ω → ℝ} {g v : ℝ} {r : ℕ → ℝ}
    (hv : 0 < v) (hr : ∀ᶠ n in atTop, 0 < r n)
    (hG : TendstoInDistribution (fun n ω ↦ r n * (G n ω-g)) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal))
    (hV : TendstoInMeasure P V atTop (fun _ ↦ v))
    (hm : ∀ n, AEMeasurable (V n) P) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |G n ω-g| ≤ z * Real.sqrt (V n ω) / r n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

```lean
theorem quantile_le_iff (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (x : ℝ) :
    quantile Q p ≤ x ↔ p ≤ cdf (Q : Measure ℝ) x
```

```lean
theorem measurable_quantile {Θ : Type*} [MeasurableSpace Θ]
    {L : Θ → ProbabilityMeasure ℝ} (hL : ∀ x : ℝ,
      Measurable (fun t ↦ cdf (L t : Measure ℝ) x)) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) :
    Measurable (fun t ↦ quantile (L t) p)
```

```lean
theorem quantile_continuousAt {Θ : Type*} [MetricSpace Θ]
    {L : Θ → ProbabilityMeasure ℝ} {t : Θ}
    (hL : ContinuousAt L t) (ha : ∀ x : ℝ, (L t : Measure ℝ) {x} = 0)
    {p : ℝ} (hp : 0 < p) (hp1 : p < 1)
    (hs : ∀ x > quantile (L t) p, p < cdf (L t : Measure ℝ) x) :
    ContinuousAt (fun u ↦ quantile (L u) p) t
```

```lean
theorem cdf_quantile (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (hc : Continuous (cdf (Q : Measure ℝ))) :
    cdf (Q : Measure ℝ) (quantile Q p) = p
```

```lean
theorem quantile_masses (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (hc : Continuous (cdf (Q : Measure ℝ)))
    (ha : ∀ x : ℝ, (Q : Measure ℝ) {x} = 0) :
    (Q : Measure ℝ).real (Iic (quantile Q p)) = p ∧
    (Q : Measure ℝ).real (Ici (quantile Q p)) = 1-p
```

```lean
theorem plugin_pivot_coverage {Θ : Type*} [MetricSpace Θ] [MeasurableSpace Θ]
    {t : Θ} {T : ℕ → Ω → Θ} {G : ℕ → Ω → ℝ} {g : ℝ}
    {r : ℕ → Θ → ℝ} {L : Θ → ProbabilityMeasure ℝ}
    (hT : TendstoInMeasure P T atTop (fun _ ↦ t))
    (hTm : ∀ n, Measurable (T n))
    (hGm : ∀ n, AEMeasurable (G n) P)
    (hr : ∀ᶠ n in atTop, ∀ u, 0 < r n u)
    (hrm : ∀ n, Measurable (r n))
    (hRatio : TendstoInMeasure P (fun n ω ↦ r n (T n ω) / r n t)
      atTop (fun _ ↦ 1))
    (hG : TendstoInDistribution (fun n ω ↦ r n t * (G n ω-g)) atTop id
      (fun _ ↦ P) (L t : Measure ℝ))
    (hL : ContinuousAt L t)
    (hLm : ∀ x : ℝ, Measurable (fun u ↦ cdf (L u : Measure ℝ) x))
    (hc : Continuous (cdf (L t : Measure ℝ)))
    (ha : ∀ x : ℝ, (L t : Measure ℝ) {x} = 0)
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2)
    (hs : ∀ x > quantile (L t) β, β < cdf (L t : Measure ℝ) x)
    (hs' : ∀ x > quantile (L t) (1-β), 1-β < cdf (L t : Measure ℝ) x) :
    Tendsto (fun n ↦ P.real {ω | G n ω - quantile (L (T n ω)) (1-β) / r n (T n ω) ≤ g ∧
      g ≤ G n ω - quantile (L (T n ω)) β / r n (T n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω - quantile (L (T n ω)) (1-β) / r n (T n ω) ≤ g})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | g ≤ G n ω - quantile (L (T n ω)) β / r n (T n ω)})
      atTop (𝓝 (1-β))
```

```lean
theorem tight_mul_small {X : ℕ → Ω → ℝ} {d : ℕ → ℝ}
    (hX : BoundedInProbability P X) (hd : Tendsto d atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ d n * X n ω) atTop (fun _ ↦ 0)
```

```lean
theorem exponent_rate_plugin {A : ℕ → Ω → ℝ} {α : ℝ}
    (hα : 0 < α)
    (hA : BoundedInProbability P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) * (A n ω-α))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ) ^ (A n ω)⁻¹ / (n:ℝ) ^ α⁻¹)
      atTop (fun _ ↦ 1)
```

```lean
theorem continuous_cdf_of_atomless (Q : ProbabilityMeasure ℝ)
    (ha : ∀ x : ℝ, (Q : Measure ℝ) {x} = 0) :
    Continuous (cdf (Q : Measure ℝ))
```

```lean
theorem atomless_of_continuous_cdf (Q : ProbabilityMeasure ℝ)
    (hc : Continuous (cdf (Q : Measure ℝ))) (x : ℝ) :
    (Q : Measure ℝ) {x} = 0
```

```lean
theorem normal_cutoff {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    ∃ z : ℝ, 0 ≤ z ∧ (gaussianReal 0 1).real (Icc (-z) z) = 1-2*β
```

```lean
theorem deterministic_rate_ratio {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, r n ≠ 0) :
    TendstoInMeasure P (fun n _ ↦ r n / r n) atTop (fun _ ↦ 1)
```

```lean
theorem scalar_plugin_wald {Θ : Type*} [MetricSpace Θ] [MeasurableSpace Θ]
    {T : ℕ → Ω → Θ} {t : Θ} {G : ℕ → Ω → ℝ} {g : ℝ}
    {r : ℕ → ℝ} {v : Θ → ℝ}
    (hT : TendstoInMeasure P T atTop (fun _ ↦ t)) (hTm : ∀ n, Measurable (T n))
    (hv : ContinuousAt v t) (hvm : Measurable v) (hvpos : 0 < v t)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (hG : TendstoInDistribution (fun n ω ↦ r n*(G n ω-g)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (v t).toNNReal)) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |G n ω-g| ≤ z*Real.sqrt (v (T n ω))/r n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

```lean
theorem consistent_of_tight_rate {X : ℕ → Ω → ℝ} {x : ℝ} {r : ℕ → ℝ}
    (hr : Tendsto r atTop atTop)
    (hX : BoundedInProbability P (fun n ω ↦ r n*(X n ω-x))) :
    Consistent P X x
```

```lean
theorem pair_consistent {X Y : ℕ → Ω → ℝ} {x y : ℝ}
    (hx : TendstoInMeasure P X atTop (fun _ ↦ x))
    (hy : TendstoInMeasure P Y atTop (fun _ ↦ y)) :
    TendstoInMeasure P (fun n ω ↦ (X n ω,Y n ω)) atTop (fun _ ↦ (x,y))
```

```lean
theorem scaled_exponent_rate_plugin {A S : ℕ → Ω → ℝ} {α c : ℝ}
    (hα : 0 < α) (hc : 0 < c)
    (hA : BoundedInProbability P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*(A n ω-α)))
    (hS : Consistent P S c) :
    TendstoInMeasure P
      (fun (n : ℕ) ω ↦ ((n:ℝ)^(A n ω)⁻¹ / S n ω) / ((n:ℝ)^α⁻¹ / c))
      atTop (fun _ ↦ 1)
```

```lean
theorem estimated_rate_limit {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → ℝ} {G R : ℕ → Ω → ℝ} {r : ℕ → ℝ} {g : ℝ}
    (hG : TendstoInDistribution (fun n ω ↦ r n*(G n ω-g)) atTop Z (fun _ ↦ P) Q)
    (hRatio : TendstoInMeasure P (fun n ω ↦ R n ω/r n) atTop (fun _ ↦ 1))
    (hr : ∀ᶠ n in atTop, r n ≠ 0)
    (hRm : ∀ n, AEMeasurable (R n) P) (hGm : ∀ n, AEMeasurable (G n) P) :
    TendstoInDistribution (fun n ω ↦ R n ω*(G n ω-g)) atTop Z (fun _ ↦ P) Q
```

### `EndpointWald.lean`

Namespace `Asymptotics.Endpoint.Triang`.

```lean
theorem global_wald_coverage (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).1 - p.1| ≤
      z * Real.sqrt (((m.estimate n ω).2.1-(m.estimate n ω).1)*
        ((m.estimate n ω).2.2-(m.estimate n ω).1)) / rate n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) ∧
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).2.1 - p.2.1| ≤
      z * Real.sqrt (((m.estimate n ω).2.1-(m.estimate n ω).1)*
        ((m.estimate n ω).2.1-(m.estimate n ω).2.2)) / rate n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) ∧
    Tendsto (fun n ↦ P.real {ω | |(m.estimate n ω).2.2 - p.2.2| ≤
      z * Real.sqrt (((m.estimate n ω).2.2-(m.estimate n ω).1)*
        ((m.estimate n ω).2.1-(m.estimate n ω).2.2)) / Real.sqrt (n:ℝ)})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

Namespace `Asymptotics.Endpoint`.

```lean
theorem powerBeta_regular_wald {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |B.estimate n ω-1| ≤
      z*Real.sqrt ((α-2)/α) / regularRate n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

```lean
theorem powerBeta_critical_wald
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood 2 (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |B.estimate n ω-1| ≤
      z*Real.sqrt 1 / criticalRate n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z)))
```

### `PoissonPivot.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonRootLaw_atomless {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (x : ℝ) :
    (poissonRootLaw α : Measure ℝ) {x} = 0
```

```lean
theorem poissonRootLaw_continuous_cdf {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    Continuous (cdf (poissonRootLaw α : Measure ℝ))
```

```lean
theorem powerBeta_fractional_pivot_coverage {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    Tendsto (fun n ↦ P.real {ω |
      B.estimate n ω - Inference.quantile (poissonRootLaw α) (1-β) / endpointScale α n ≤ 1 ∧
      1 ≤ B.estimate n ω - Inference.quantile (poissonRootLaw α) β / endpointScale α n})
      atTop (𝓝 (1-2*β))
```

```lean
theorem boxMass_inverse_square_uniform {α b : ℝ} (hα : 1 < α) (hab : α ≤ b)
    (hb : b < 2) {j : ℕ} (hj : 0 < j) :
    (boxMass α j : ℝ)/(j:ℝ)^2 ≤ 4*(j:ℝ)^(b-3)
```

```lean
theorem centeredCountTail_uniform_small {b : ℝ} (hb : b < 2) {ε : ℝ} (hε : 0 < ε) :
    ∃ M : ℕ, 0 < M ∧ ∀ {α : ℝ}, 1 < α → α ≤ b → ∀ R ≥ M,
      variance (centeredCountTail α M R) (poissonLaw α) < ε
```

### `PoissonTail.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonScore_tail_envelope {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {M R : ℕ} (hM : 0 < M) (hMR : M ≤ R) {v : ℝ} (hMv : 2*|v| ≤ (M:ℝ)) :
    ∀ᵐ ω ∂poissonLaw α,
      |poissonScore α ω R v - poissonScore α ω M v| ≤
        |centeredCountTail α M R ω| +
          2*(1+|v|)*(∑ j ∈ Finset.Ico M R, ((ω j).1 : ℝ)/(j:ℝ)^2) +
          ∑ j ∈ Finset.Ico M R, (boxMass α j : ℝ)/(j:ℝ)^2
```

```lean
theorem poissonScore_tail_probability {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {M R : ℕ} (hM : 0 < M) (hMR : M ≤ R) {v ε : ℝ}
    (hMv : 2*|v| ≤ (M:ℝ)) (hε : 0 < ε)
    (hsmall : (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) < ε/3) :
    (poissonLaw α).real {ω | ε ≤ |poissonScore α ω R v-poissonScore α ω M v|}
      ≤ (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) *
        (9/ε^2 + 6*(1+|v|)/ε)
```

```lean
theorem poissonScore_uniform_cutoff_on {b : ℝ} (hb : b < 2) (K : ℝ) (hK0 : 0 ≤ K)
    {ε η : ℝ} (hε : 0 < ε) (hη : 0 < η) (M₀ : ℕ) :
    ∃ M : ℕ, M₀ ≤ M ∧ K ≤ (M:ℝ) ∧
      ∀ {α : ℝ}, 1 < α → α ≤ b → ∀ v : ℝ, |v| ≤ K →
        (poissonLaw α).real {ω | ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|} < η
```

```lean
theorem poissonScore_uniform_cutoff {b : ℝ} (hb : b < 2) (v : ℝ)
    {ε η : ℝ} (hε : 0 < ε) (hη : 0 < η) (M₀ : ℕ) :
    ∃ M : ℕ, M₀ ≤ M ∧ |v| ≤ (M:ℝ) ∧
      ∀ {α : ℝ}, 1 < α → α ≤ b →
        (poissonLaw α).real {ω | ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|} < η
```

### `PoissonWindowContinuity.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonCutCrossing_shape_continuous (M : ℕ) (v t : ℝ) (a : FractionalShape)
    (ht : 0 < (a:ℝ)*(M:ℝ)^((a:ℝ)-1)+t) :
    ContinuousAt (fun u : FractionalShape ↦
      (poissonLaw (u:ℝ)).real (poissonCutCrossing (u:ℝ) M v t)) a
```

### `PoissonShapeContinuity.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonCrossing_shape_continuous (v : ℝ) :
    Continuous (fun a : FractionalShape ↦
      (poissonLaw (a:ℝ)).real (poissonThresholdCrossing (a:ℝ) v 0))
```

```lean
theorem poissonRootLaw_continuous :
    Continuous (fun a : FractionalShape ↦ poissonRootLaw (a:ℝ))
```

### `PoissonSupport.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonRootLaw_full_support {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {x y : ℝ} (hxy : x < y) :
    0 < (poissonRootLaw α : Measure ℝ) (Ioo x y)
```

### `MixedPivotRate.lean`

Namespace `Asymptotics.Endpoint.GPDJoint`.

```lean
theorem global_plugin_rate {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInMeasure P
      (fun n ω ↦ (endpointScale (shapeEstimate m n ω) n / endpointEstimate m n ω) /
        (endpointScale α n / c)) atTop (fun _ ↦ 1)
```

```lean
theorem global_estimated_pivot_limit {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution
      (fun n ω ↦ (endpointScale (shapeEstimate m n ω) n / endpointEstimate m n ω) *
        (endpointEstimate m n ω-c)) atTop
      (fun z : PoissonSpace × ℝ ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal))
```

Namespace `Asymptotics.Endpoint.GEV`.

```lean
theorem global_plugin_rate {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInMeasure P
      (fun n ω ↦ (endpointScale (chart (m.estimate n ω)).2.2 n /
        (chart (m.estimate n ω)).2.1) / (endpointScale α n / a))
      atTop (fun _ ↦ 1)
```

```lean
theorem global_estimated_pivot_limit {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution
      (fun n ω ↦ (endpointScale (chart (m.estimate n ω)).2.2 n /
        (chart (m.estimate n ω)).2.1) *((chart (m.estimate n ω)).1-e0)) atTop
      (fun z : PoissonSpace × Nuisance ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹))
```

### `MixedPivotCoverage.lean`

Namespace `Asymptotics.Endpoint`.

```lean
theorem poissonRootLaw_strict_cdf {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    StrictMono (cdf (poissonRootLaw α : Measure ℝ))
```

```lean
theorem poissonRootLaw_cdf_shape_continuous (x : ℝ) :
    Continuous (fun t : FractionalShape ↦ cdf (poissonRootLaw (t:ℝ) : Measure ℝ) x)
```

```lean
theorem shapeForPivot_eq {a : ℝ} (h1 : 1 < a) (h2 : a < 2) :
    shapeForPivot a = ⟨a,h1,h2⟩
```

```lean
theorem measurable_shapeForPivot : Measurable shapeForPivot
```

```lean
theorem continuousAt_shapeForPivot {a : ℝ} (h1 : 1 < a) (h2 : a < 2) :
    ContinuousAt shapeForPivot a
```

```lean
theorem scaleForPivot_pos (s : ℝ) : 0 < scaleForPivot s
```

```lean
theorem measurable_scaleForPivot : Measurable scaleForPivot
```

```lean
theorem continuousAt_scaleForPivot {s : ℝ} (hs : 0 < s) : ContinuousAt scaleForPivot s
```

```lean
theorem fractional_plugin_coverage {A S G : ℕ → Ω → ℝ} {α c g : ℝ}
    (h1 : 1 < α) (h2 : α < 2) (hc : 0 < c)
    (hA : BoundedInProbability P (fun n ω ↦ Real.sqrt (n:ℝ)*(A n ω-α)))
    (hS : Consistent P S c)
    (hAm : ∀ n, Measurable (A n)) (hSm : ∀ n, Measurable (S n))
    (hGm : ∀ n, AEMeasurable (G n) P)
    (hG : TendstoInDistribution (fun n ω ↦ (endpointScale α n/c)*(G n ω-g))
      atTop id (fun _ ↦ P) (poissonRootLaw α : Measure ℝ))
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ g ∧
      g ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ g})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | g ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)})
      atTop (𝓝 (1-β))
```

```lean
theorem poisson_marginal_limit {E : Type*} [MeasurableSpace E]
    {Q : Measure E} [IsProbabilityMeasure Q] {α : ℝ} {X : ℕ → Ω → ℝ}
    (h : let := poissonLaw_probability α
      TendstoInDistribution X atTop (fun z : PoissonSpace × E ↦ poissonRoot α z.1)
        (fun _ ↦ P) ((poissonLaw α).prod Q)) :
    TendstoInDistribution X atTop id (fun _ ↦ P) (poissonRootLaw α : Measure ℝ)
```

Namespace `Asymptotics.Endpoint.GPDJoint`.

```lean
theorem global_plugin_coverage {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    let G := endpointEstimate m
    let A := shapeEstimate m
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (G n ω) ≤ c ∧
      c ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (G n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (G n ω) ≤ c})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | c ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (G n ω)})
      atTop (𝓝 (1-β))
```

Namespace `Asymptotics.Endpoint.GEV`.

```lean
theorem global_plugin_coverage {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    let G n ω := (chart (m.estimate n ω)).1
    let S n ω := (chart (m.estimate n ω)).2.1
    let A n ω := (chart (m.estimate n ω)).2.2
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ e0 ∧
      e0 ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ e0})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | e0 ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)})
      atTop (𝓝 (1-β))
```
