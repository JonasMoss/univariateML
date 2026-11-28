# Fixed-count uniqueness and exact witnesses

TASK-570 · baseline `6cbeb8c7` · `codex/lean-ae16`

The joined half-t theorem at held endpoint and scale now proves finiteness of the stationary list on the entire positive-shape domain. Lean also checks the exact reflected Tukey lambda example at shape five, the strict collapse comparison for the slash unit pair, the upper endpoint of the held-scale GEV bracket, and a transfer for arbitrary finite paired skew-t samples. The table records the outcome of all 20 atlas targets. The five family declarations have atlas rows with coverage cells left empty for review. [Atlas map](../existence-atlas/lean-map.d/lean-ae16.csv)

## Proof evidence and scope

The half-t derivative is the likelihood times one half the Laplace transform of a sum of kernels, one for each squared standardized residual. The quotient at the origin is a divided difference. The kernel is analytic there and the sum is positive at the common test point 4 for every nonempty sample, including samples with zero residuals. Consequently a first nonzero analytic term exists and fixes the sign on a small positive interval. At large Laplace arguments, the signed integral on an initial interval dominates the absolute tail integral by an exponential factor. This handles cancellation of any finite number of initial coefficients. At small shape, the logistic part of the transform is bounded below by $1/v-1/(v+1)$, and $v\log(1+r/v)\to0$ for every squared residual $r\ge0$. The two collars confine every stationary point to a compact positive interval. The join retains the existing a.e. comparison, normal comparison and one-magnitude decision, with positive occupied counts and any fixed count at the endpoint. Nonempty constants are included in the pointwise clauses. [Earlier half-t proof](2026-11-28-lean-ae7-report.md#half-t-stationary-lists)

The GEV source uses the per-observation reverse height $-r/4$ and the total candidate log likelihood at the upper endpoint in the same paragraph. In total log likelihood the optimized reverse height at $r=100$ is $-100$. The new comparison is in totals on both sides. The bound $\log 101<5$ follows from a finite Taylor lower bound at 5 with rational coefficients. At Tukey lambda shape five, the endpoint and mode give likelihood $2/25$. Each centered density at the two observations is at most $1/5$, since $u^5\le u^4$ on $[0,1]$ and the physical residual has magnitude one. The checked positive-shape attainment criterion and reflection then give the two finite winners. [GEV transition proof](2026-11-25-gev-math-report.md#global-ties-with-public-scale-or-location-held) · [Tukey lambda held shape](2026-11-27-tlambda-atlas-math-report.md#tlambda-held-lambda)

The AE5 weighted proof derives equality of sample-coordinate derivatives at two winning heights and cancels each positive count. The AE7 Student results already discharge the rational score separation and the applicable face comparisons. The AE10 GEV results already compare the composed moving endpoint heights. The AE11 slash and skew-t proofs already establish joint analyticity and perform the required incidence projections. Their remaining gaps concern named examples or the scope of a public result. In particular, the strict-majority Tukey lambda divergence clause already has a Lean proof at shape minus one, including constants, which supersedes that part of the AE10 inventory. [AE5 weighted theorem](2026-11-28-lean-ae5-report.md#shared-theorem) · [AE10 coverage review](2026-11-28-atlas-coverage16-report.md) · [AE11 proof summary](2026-11-28-lean-ae11-report.md#shared-work) · [Existing strict-majority proof](../../lean/UnivariateML/Family/TLCollapse.lean#L423)

## Results and remaining proof obligations

| Family | Held | Result and effort |
| --- | --- | --- |
| gev | all free | **Open.** Checked that AE10 includes the strict charts, the Gumbel seam and the moving reverse endpoint at the seven-level threshold. Reduced the four-level exception to the positive-shape nuisance profile on the certified window. The least-zero construction still needs Lean enclosures for the opposing heights at $t=.29494,.29497$, strict curvature and inward scores on the positive window, and exclusion of every exterior shape except minus one. Pointwise continuity alone gives no exterior exclusion. |
| gev | mu | **Open.** Checked that the AE10 comparison includes both slack and moving-scale contact. On ((0,t,1,2-t)) the reverse scale is $2-7t/4$ at (mu=3t/4). The last strict-better transition needs the uniformly compact superlevel argument along that moving hold, the losing strip near shape minus one, and both endpoint comparisons. |
| gev | sigma | **Open.** Proved the exact upper-end strict comparison for $r=100$ at scale one. The remaining steps are the unique restricted winner at $r=4$, uniform exclusion near shape minus one along the path, and passage to equality at the specified infimum $r_S$. The one-sample compactness theorem needs a uniform form for this passage. |
| ht | mu | **Open.** On the squared-width chart the shape is $n/R(u)-1$ with $R(u)=\sum d_i^2/(u+d_i^2)$. For strictly positive residuals it has a simple zero at zero width and $u/v(u)$ has a positive limit. To use the fixed-scale small-shape estimate, the bound must be uniform for the resulting bounded standardized residuals and the scale derivative must be canceled by the scale equation. The large-width collar still needs the first nonvanishing score term after composing the analytic width correction with the Gamma normalizer. |
| ht | mu+sigma | **Checked.** Joined the compact interval result to both proved collars. The same theorem states fixed-count a.e. uniqueness, strict normal comparison, the pointwise attainment test and the exact one-magnitude decision. |
| lst | all free | **Open.** The AE7 join covers four levels and at-most-two-level nonattainment. The current ST3 theorem separately covers the fourth-moment screens and the twelve-observation example. For the joint six-radius witness, geodesic nuisance uniqueness reduces the calculation to the centered scale root. Lean still needs the interval height reversals, the uniform gap at df 30, the exclusion below df two and beyond $4{,}000{,}000$, and the least equality of the two continuous maxima. |
| lst | mu | **Open.** The held-zero joint witness uses the same scale root and separator. The extension to the whole positive-shape domain needs the uniform small-df bound below .05 and the analytic score bound through df two, in addition to the shared height reversals and large-df bound. The held-center escape classification is checked separately. |
| sgomp | all free | **Open.** The checked wide-bracket witness proves separated winners and includes a fixed zero count in the ordinary chart. The exact outlier bracket $[8.60,8.62]$ still needs certified conditional-shape brackets, exterior rate exclusions, negative curvature on the positive winning window and strict height-difference monotonicity. For a finite list on general nonconstants, confine the rates by the superlevel bound and continue the implicit shape root through its zero seam at $V=n/2$ using the strictly negative shape Hessian. |
| slash | all free | **Open.** Proved strict loss at all finite points for the named unit paired sample. The existing AE11 proof covers the five-level null result, conditional scale and the off-point witnesses. The max-defined equality sample $X(e_*)$ still requires one compact finite comparison box uniform in (e), the rational strict win at $e_0$, and agreement of the dyadic lower-bound limit with the supremum of strict wins. The criterion with weak inequality can then retain the equality case. |
| st | alpha | **Open.** AE11 handles the joint analytic score including shape motion and proves the fixed-df nuisance singleton under strict atom masses at zero slant. The exact joint Student crossing still needs the six-radius certification. The symmetric $2^{128}$ example requires a separate strict centered profile bound for every df above one. |
| st | alpha+xi | **Open.** Checked the earlier five-level analytic comparison and the existing public witness with two winning scales at df one. The supporting proof has a private strict comparison of every df above one with the maximum of two df-one scales. The public statement still needs that universal winner restriction at the witness equality. The existential theorem alone cannot yield it. |
| st | xi | **Open.** Proved the exact sign-pair reduction for arbitrary physical finite samples, retaining the full argmax equivalence. The specified paired Student crossing would transfer directly after certification. The symmetric $2^{128}$ singleton still needs the same strict centered shape comparison as at held zero slant. |
| std | all free | **Open.** The checked face comparison and ST3 screens apply to this mask, including the fourteen-observation example. The exact six-radius crossing still needs both endpoint reversals, the df-30 gap, the Gaussian tail comparison and the joint optimizer's continuity on both shape windows. The nuisance uniqueness from the centered paired profile is already checked. |
| std | mean | **Open.** The held-zero joint crossing eliminates the location solve but retains the exact per-shape scale solve. The proof stops at the same verified scale brackets and uniform height bounds as the joint example, with the excluded floor at df two. |
| std | mean+sd | **Open.** The scalar path removes the nuisance scale root. The missing rational log-Gamma and log enclosures must prove the height reversals at $t=0,1/8$, the df-30 gap, and strict exclusion below df 2.00001 and above $10^7$. The cited least crossing cannot be replaced by the high-precision numerical root. |
| tlambda | all free | **Open.** The tight-uniform reduction, strict-majority divergence and exact attainment criterion are checked in earlier modules. The two-level win reduces to concavity of the inverse square root of the quantile derivative and a sharp integral bound along the quantile segment. Seven-level uniqueness still needs nonuniform score identification and comparison to the tight range height and moving half-atom collapse. The uniform derivative vanishes at nonextreme coordinates. |
| tlambda | lambda | **Open.** Proved the exact shape-five reflected winner clause. The remaining five-level comparison needs identification across different location-scale pairs and the moving included endpoint charts. The pointwise interval $[0,8/3]$ needs the strict reciprocal-scale/location concavity proof on its concave pieces and the anchored support-width argument on ((1,2)). |
| tlambda | lambda+sigma | **Open.** The earlier join covers positive fits below shape one and both exact uniform intervals. Above shape one a contact sets location to an indexed extreme plus or minus (sigma/lambda). Comparing its composed height with both the interior and opposite contact height is still needed. The pair at shape $3/2$ needs the strict convexity argument on the interior to exclude all but the two feasible endpoints. The negative-shape pair needs the strict curvature at the midpoint followed by attainment and reflection. |
| tlambda | mu | **Open.** The tight uniform height depends on an active maximum absolute radius. Its derivative at other levels is zero, while a nonuniform radial score at a noncentral interior level need not vanish. The cross-envelope calculation with the active coordinate and identification of nonuniform pairs remain to be formalized. The ((t_*,1)) witness still needs a uniform losing collar below shape one, the compact subuniform comparison and the two strict endpoint height tests. |
| tlambda | sigma | **Open.** The entire feasible uniform interval and the interior reduction outside it are already checked. The nonuniform proof needs endpoint and tail score identification for shape-location pairs and its five-level incidence step. The wide pair ((0,10^{20})) still needs the far-residual shape score bound, the exterior location-height bounds at minus one and the strict curvature on the two reflected intervals to count exactly two winners. |

The exact GEV and shifted Gompertz witnesses are specified in their family reports. The Student witness obligations refer to the full interval certificates, including both windows and exterior tails. The Tukey lambda proofs distinguish the fitted $[-1,1]$ interval from the separately held positive shapes. [GEV](2026-11-25-gev-math-report.md#exactly-two-all-free-global-maxima) · [Shifted Gompertz](2026-11-25-sgomp-math-report.md#exact-separated-maxima-and-the-crossing) · [Student paths](2026-11-27-tfree-atlas-math-report.md#exact-crossing-proofs) · [Slash equality](2026-11-25-slash-math-report.md#exact-examples-of-all-three-outcomes) · [Skew-t source claims](2026-11-27-uniq-locscale-math-report.md#st-held-alpha) · [Tukey lambda](2026-11-27-tlambda-atlas-math-report.md)

## Verification

All six AE16 modules passed the prescribed direct Lean checks on the workstation. The final `lake build` completed successfully with **9,124 jobs**, with temporary imports of all six modules. The imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed. The atlas checker passed. The new proofs contain no proof placeholders.

## Checked family statements

### `gev` held `sigma`

`UnivariateML.AE16GEV.held_scale_right_endpoint`. The sample (0,100,100,100) at scale one admits a shape-one fit that beats every feasible reverse-exponential fit. Verifies the upper endpoint of the held-scale crossing bracket. The transition and lower endpoint are open. [Lean declaration](../../lean/UnivariateML/Family/AE16GEV.lean#L26)

```lean
theorem held_scale_right_endpoint :
    let x : Fin 4 → ℝ := ![0,100,100,100]
    (1,0,1) ∈ EVGEV.domain x ∧
      ∀ m : ℝ, (-1,m,1) ∈ EVGEV.domain x →
        GEV.logLik x (-1) (m,1) < GEV.logLik x 1 (0,1)
```

### `ht` held `mu+sigma`

`UnivariateML.AE16Half.ht_mu_sigma`. At held endpoint and scale the positive-shape stationary list is finite, with fixed-count a.e. uniqueness, strict normal comparison, and the exact one-magnitude decision. Uses positive occupied counts on a nonempty level chart and any fixed count at the held endpoint. [Lean declaration](../../lean/UnivariateML/Family/AE16Half.lean#L343)

```lean
theorem ht_mu_sigma {n : ℕ} (b : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let L := fun v ↦ SkewLSHalfT.likelihood (AE7Student.withCenter w x b k) b v s
      (∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) →
      (∃! v, v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v) ∧
      ∀ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v →
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b s (AE7Student.withCenter w x b k i)) < L v) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.withCenter w x b k
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      let G := ∏ i, 2 * SkewLSGaussian.φ ((y i-b)/s)/s
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔
        ∃ v > 0, HasDerivAt L 0 v ∧ G ≤ L v) ∧
      Set.Finite {v ∈ Ioi (0 : ℝ) | deriv L v = 0}) ∧
    (∀ x : Fin n → ℝ, ∀ d : ℝ, (∀ i, x i = b ∨ x i = b+d) →
      let y := AE7Student.withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun i ↦ y i ≠ b)).card : ℝ)/N
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      Set.Subsingleton {v ∈ Ioi 0 | IsMaxOn L (Ioi 0) v} ∧
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔ 1 < W*(Q^2-2*Q)))
```

### `slash` held `all free`

`UnivariateML.AE16Slash.unit_pair_strict_collapse`. Every positive-scale finite fit to (0,0,-1,1) lies strictly below the vertical collapse at zero. Verifies the paired example. The prescribed finite/collapse equality sample is open. [Lean declaration](../../lean/UnivariateML/Family/AE16Slash.lean#L24)

```lean
theorem unit_pair_strict_collapse (m : ℝ) {s : ℝ} (hs : 0 < s) :
    likelihood ![0,0,-1,1] m s < collapseValue ![0,0,-1,1] 0
```

### `st` held `xi`

`UnivariateML.AE16Skew.paired_location_argmax`. For any nonempty sign-paired sample at the held location, the skew-t maximizers are exactly the zero-slant centered Student maximizers on df at least one. Transfer applies to arbitrary finite paired observations. The prescribed replicated crossing and centered singleton are open. [Lean declaration](../../lean/UnivariateML/Family/AE16Skew.lean#L25)

```lean
theorem paired_location_argmax {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N) (m : ℝ)
    (e : Equiv.Perm (Fin N)) (he : ∀ i, x (e i) - m = -(x i - m))
    (a q α : ℝ) (ha : 0 < a) (hq : 1 ≤ q) :
    Maximizer x (freeSlantDomain (some m) none none) (m,a,q,α) ↔
      α = 0 ∧ IsMaxOn (fun r : ℝ × ℝ ↦ TDist.likelihood x m r.2 r.1)
        (Ioi 0 ×ˢ Ici 1) (a,q)
```

### `tlambda` held `lambda`

`UnivariateML.AE16Tukey.shape_five_reflected_maxima`. The sample (-1,1) at held shape five has two distinct reflected global maximizers with opposite nonzero locations. Verifies the named exact counterexample. The full pointwise singleton range and five-level comparison are open. [Lean declaration](../../lean/UnivariateML/Family/AE16Tukey.lean#L87)

```lean
theorem shape_five_reflected_maxima :
    let x : Fin 2 → ℝ := ![-1,1]
    let M := fun (s m : ℝ) (p : Fin 2 → ℝ) ↦
      (m,p) ∈ graph x 5 s ∧
        ∀ t > 0, ∀ q ∈ graph x 5 t, graphLikelihood 5 t q ≤ graphLikelihood 5 s (m,p)
    ∃ s > 0, ∃ m : ℝ, m ≠ 0 ∧ ∃ p q, M s m p ∧ M s (-m) q
```

## Checked generic statements

The kernel uses a divided difference to include the origin. Analyticity and a positive test value give a signed initial interval. The last lemma transfers an initial positive interval to eventual positivity of an integrable Laplace transform. [Lean module](../../lean/UnivariateML/Generic/AE16Laplace.lean)

```lean
def shapeKernel (r t : ℝ) : ℝ :=
  2 / (1 + exp (-t)) + (r - 1) * exp (-r*t) +
    dslope (fun u : ℝ ↦ exp (-r*u)) 0 t

theorem shapeKernel_eq {r t : ℝ} (ht : t ≠ 0) :
    shapeKernel r t =
      2 / (1 + exp (-t)) + (r - 1) * exp (-r*t) - (1 - exp (-r*t)) / t

theorem analytic_nontrivial_sum {n : ℕ} (hn : 0 < n) (r : Fin n → ℝ)
    (hr : ∀ i, 0 ≤ r i) :
    (∀ t, AnalyticAt ℝ (fun u ↦ ∑ i, shapeKernel (r i) u) t) ∧
      0 < ∑ i, shapeKernel (r i) 4

theorem eventually_signed_sum {n : ℕ} (hn : 0 < n) (r : Fin n → ℝ)
    (hr : ∀ i, 0 ≤ r i) :
    (∀ᶠ t in 𝓝[>] (0 : ℝ), 0 < ∑ i, shapeKernel (r i) t) ∨
      (∀ᶠ t in 𝓝[>] (0 : ℝ), (∑ i, shapeKernel (r i) t) < 0)

theorem eventually_positive_transform {K : ℝ → ℝ} (hK : Continuous K)
    {b v₀ : ℝ} (hb : 0 < b) (hPos : ∀ t ∈ Ioo 0 b, 0 < K t)
    (hI : IntegrableOn (fun t ↦ exp (-v₀*t)*K t) (Ioi 0)) :
    ∀ᶠ v : ℝ in atTop, 0 < ∫ t in Ioi (0 : ℝ), exp (-v*t)*K t
```
