# Generalized beta atlas proofs, third pass

TASK-540 · `codex/lean-genbeta3` · Base `8837cf9b`

Nine targets have joined Lean statements for their likelihood branches. The fixed-endpoint,
fixed-first-shape uniqueness claim remains open for arbitrary positive first shape. The
unit-first-shape theorem identifies the entire maximizing set on its attained branch.
The atlas fragment maps 17 public family theorems and leaves coverage cells empty for
independent review. [Atlas mapping](../existence-atlas/lean-map.d/lean-genbeta3.csv)

## Targets and proof work

| Held | Question | Result and effort |
|---|---|---|
| `scale+shape1` | Failure | Joined the compact nonconstant superlevels to a constant ray and an iff for divergence of the joint rate. Proved collapse by normalizing the powered beta and bounding the mass away from an observation with diverging density. |
| `scale+shape1` | Uniqueness | **Open for general first shape.** Transferred the strict Kumaraswamy profile at first shape one, including the change of scale and the swap from power–shape to shape–power order. Examined the finite-difference digamma bound as a candidate for the curvature step below. |
| `scale+shape2` | Criterion | Wrote the likelihood in product-rate and power coordinates, bounded the product rate uniformly at both power ends, and optimized both face values. For nonunit constants, normalized an exponential or gamma tangent minorant to obtain strict loss at every finite pair. The criterion retains equality with an applicable face and includes the full unit ridge. |
| `scale+shape2` | Failure | Extracted a positive rate limit through either power end and used the unique optimum of each face in the rate. The strict finite witness above the power height excludes that escape above unit shape. The constant-data ordering follows from positivity of the gamma score gap. |
| `scale` | Criterion | Proved the uniform gamma ratio for bounded increments. Used concavity at finite and small powers to localize near-optimal sequences. At large power eliminated the upper shape using the gamma secant bound and confined the product rate using the gap between mean and minimum log distance. Both fitted faces are reachable, so an actual stationary witness tying or beating them gives attainment. |
| `scale` | Failure | Recovered the large-power rate by equality in the fitted exponential comparison. Bounded upper shape loses strictly because the moving cutoff improves the fitted power height. With diverging upper shape, `p log(q R_a) - q R_a → 0` forces both the fitted cutoff and zero contact penalty. Proved constant collapse with both shapes free by bounding density uniformly on bounded upper-shape intervals. |
| `shape1` | Failure | Used the normalized log-concave density to bound the total log likelihood on nonconstants uniformly over the regular branch. Joined the exact contact, the subunit rate iff and regular constant collapse. |
| `shape2` | Criterion | Confined the product rate and endpoint slack on regular nonconstant superlevels. Exhausted finite power and both power ends, including contact losses. Optimized the shifted-gamma face by first fitting the rate, then using the two tails of the slack profile. Joined the stationary comparison to the subunit and unit regimes and the constant collapse cases. |
| `shape2` | Failure | Proved the shifted-gamma and power limit formulas along drifting paths. Equality on the power face needs zero limiting slack and divergent scaled slack. The joined theorem also includes exact subunit contacts, the constant rate test and both escapes of the attained unit ridge. |
| `shape3` | Failure | Specialized the uniform two-site bound and joint trace at fixed power. Transferred the regular constant witness with increasing first beta shape, and proved concentration for any divergent regular path. |

## Open uniqueness step

For fixed first shape `p`, write `A(q) = ψ(q+p) - ψ(q)` and `I(q) = -A′(q)`.
The finite-difference digamma comparison in the previous pass gives, on passing to a
derivative, `q I(q) ≥ p/(q+p)`. The score gap also gives
`A(q) > log((q+p)/q)`, so the required lower bound `1 - exp(-A(q))` is larger
than `p/(q+p)`. The comparison therefore leaves the sign of the Schur complement
undecided. The remaining Lean work is to prove the stronger inequality
`q I > 1 - exp(-A)` and differentiate the conditional optimum through the power
profile. The written proof obtains the inequality from the trigamma integral
comparison for `t ψ₁(t)`. [Written curvature proof](2026-11-27-genbeta-atlas-math-report.md#genbeta-held-scaleshape1)

## Scope and source comparison

The held-endpoint results use strictly positive log distances. The free-endpoint
results use nonnegative distances from the sample maximum with at least one zero.
The data-only Jacobian is omitted in those charts. Comparisons use total log likelihood,
including the gamma objective. Repeated observations contribute separately to each sum,
including all tied contacts. Count strata can be represented by repeating each occupied
level its count and omitting levels of count zero.

The collapse conclusions give vanishing probability outside each fixed-radius
log-distance neighborhood of the observation. The nonconstant escape theorems concern
parameters and sampled likelihood and give subsequence classifications as in the written
proof. Weak convergence of the nonconstant face laws, the menu of subunit weak limits,
and the separated asymptotic normalizer expansions on all constant paths remain
outside these Lean conclusions. The joint divergence tests with a free endpoint use
the exact beta normalizer. The fitted shifted-gamma value is attained, and the
criterion uses its optimal height. No source claim was contradicted.
[Atlas mathematics](2026-11-27-genbeta-atlas-math-report.md) ·
[Rate and weak-law source](2026-11-25-genbeta-limits-math-report.md#rate-conditions-and-laws)

## Verification

- The workstation baseline passed `lake build` with **8,870 jobs**. The final workstation build with the temporary imports passed with **8,886 jobs**.
- Focused `lake env lean` runs passed for all eight new modules. The axiom audit on the 23 public theorems returned only `propext`, `Classical.choice` and `Quot.sound`.
- `python3 dev/tools/existence_atlas.py --check` passed. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed.

## Public family statements

### `UnivariateML.GB3EndpointBound.held_scale_shape1_failure`

`genbeta` · `scale+shape1`. Nonconstant held-endpoint superlevels are compact. Constant samples have an unbounded ray, an exact joint rate test and concentration. [GB3EndpointBound.lean](../../lean/UnivariateML/Family/GB3EndpointBound.lean#L389)

```lean
theorem held_scale_shape1_failure (hn : 0 < n) {x : Fin n → ℝ} {b p : ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hp : 0 < p) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun v : ℝ × ℝ ↦ logLik x b p v.1 v.2
    ((∀ c : ℝ, IsCompact {v ∈ D | c ≤ L v}) ↔ ∃ i j, x i ≠ x j) ∧
    ∀ z, (∀ i, x i = z) →
      let y := log (b / z)
      Tendsto (fun a : ℝ ↦ L (p * exp (a * y), a)) atTop atTop ∧
      ∀ {l : Filter ℕ} {q a : ℕ → ℝ},
        (∀ᶠ j in l, (q j, a j) ∈ D) →
        (Tendsto (fun j ↦ L (q j, a j)) l atTop ↔
          Tendsto q l atTop ∧ Tendsto a l atTop ∧
          Tendsto (fun j ↦ log (a j) + p * log (q j * exp (-(a j * y))) -
            log (Gamma p) + (q j - 1) * log (1 - exp (-(a j * y)))) l atTop) ∧
        (Tendsto (fun j ↦ L (q j, a j)) l atTop → ∀ ε > 0,
          Tendsto (fun j ↦ ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-y|},
            exp (log (a j) - Beta.logBeta (p,q j) - p*a j*u +
              (q j-1)*log (1-exp (-(a j*u))))) l (𝓝 0))
```

### `UnivariateML.GB3UnitFirstShape.held_scale_first_shape_one_unique`

`genbeta` · `scale+shape1`. At unit first shape a nonconstant interior sample has a singleton maximizing set. [GB3UnitFirstShape.lean](../../lean/UnivariateML/Family/GB3UnitFirstShape.lean#L55)

```lean
theorem held_scale_first_shape_one_unique {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    {b : ℝ} (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hne : ∃ i j, x i ≠ x j) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ logLik x b 1 v.1 v.2
    ∃ v ∈ D, {w ∈ D | IsMaxOn F D w} = {v}
```

### `UnivariateML.GB3HeldScaleShape2.held_scale_shape2_criterion`

`genbeta` · `scale+shape2`. Finite attainment holds on the unit ridge and otherwise exactly on nonconstant data with an actual stationary witness reaching the applicable faces. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L975)

```lean
theorem held_scale_shape2_criterion (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ endpointObjective y (v.1/v.2) q v.2 0
    let W := ∑ i, (log ((n : ℝ)/∑ j, y j) - ((n : ℝ)/∑ j, y j) * y i)
    let R := (n : ℝ)*q/∑ i, y i
    let G := ∑ i, (log R - R*y i - log (Gamma q) + (q-1)*log (R*y i))
    ((∃ v ∈ D, IsMaxOn F D v) ↔ q = 1 ∨
      ((∃ i j, y i ≠ y j) ∧
        ∃ v ∈ D, fderiv ℝ F v = 0 ∧ G ≤ F v ∧ (q < 1 → W ≤ F v))) ∧
    (q = 1 → ∀ v ∈ D, IsMaxOn F D v ↔ v.1 = (n : ℝ)/∑ i, y i)
```

### `UnivariateML.GB3HeldScaleShape2.held_scale_shape2_failure`

`genbeta` · `scale+shape2`. The only outer maximizing subsequences reach fitted gamma or, at upper shape at most one, fitted fixed-endpoint power. Constants and the unit ridge are included. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L1090)

```lean
theorem held_scale_shape2_failure (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ endpointObjective y (v.1/v.2) q v.2 0
    let P := (n : ℝ)/∑ i, y i
    let R := (n : ℝ)*q/∑ i, y i
    let G := ∑ i, (log R - R*y i - log (Gamma q) + (q-1)*log (R*y i))
    let W := ∑ i, (log P - P*y i)
    ∃ B, IsLUB (F '' D) B ∧
      Tendsto (fun a : ℝ ↦ F (R,a)) (𝓝[>] 0) (𝓝 G) ∧
      Tendsto (fun a : ℝ ↦ F (P,a)) atTop (𝓝 W) ∧
      (q = 1 → B = W ∧ ∀ v ∈ D, IsMaxOn F D v ↔ v.1 = P) ∧
      ((∀ i j, y i = y j) → q ≠ 1 → (∀ v ∈ D, F v < B) ∧
        (q < 1 → B = W ∧ G < W) ∧ (1 < q → B = G ∧ W < G)) ∧
      (∀ v : ℕ → ℝ × ℝ, (∀ j, v j ∈ D) → Tendsto (F ∘ v) atTop (𝓝 B) →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ z ∈ D, IsMaxOn F D z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
          (B = G ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
            Tendsto (fun j ↦ (v (φ j)).2) atTop (𝓝 0)) ∨
          (q ≤ 1 ∧ B = W ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 P) ∧
            Tendsto (fun j ↦ (v (φ j)).2) atTop atTop)))
```

### `UnivariateML.GB3MovingPower.moving_power_contact_trace`

`genbeta` · `scale`. The moving-power trace includes the penalty at every observation tied at the cutoff. [GB3MovingPower.lean](../../lean/UnivariateML/Family/GB3MovingPower.lean#L134)

```lean
theorem moving_power_contact_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ}
    {p q a : ι → ℝ} {m r c τ : ℝ} (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hr : 0 < r)
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j)
    (ha : Tendsto a l atTop) (hq : Tendsto q l atTop)
    (hrate : Tendsto (fun j ↦ p j * a j) l (𝓝 r))
    (hcut : Tendsto (fun j ↦ log (q j) / a j) l (𝓝 c))
    (hτ : Tendsto (fun j ↦ q j * exp (-(a j*m))) l (𝓝 τ)) :
    Tendsto (fun j ↦ endpointObjective y (p j) (q j) (a j) 0) l
      (𝓝 (∑ i, (log r - r*(y i-c) - if y i = m then τ else 0)))
```

### `UnivariateML.GB3MovingPower.moving_power_face_max`

`genbeta` · `scale`. The moving-power trace is maximized exactly at the sample cutoff, fitted rate and zero penalty, reached along an explicit path. [GB3MovingPower.lean](../../lean/UnivariateML/Family/GB3MovingPower.lean#L348)

```lean
theorem moving_power_face_max (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) (hne : ∃ i, m < y i) :
    let R := (n : ℝ)/∑ i, (y i-m)
    let T := fun r c τ : ℝ ↦ ∑ i, (log r - r*(y i-c) - if y i = m then τ else 0)
    0 < R ∧
    (∀ r > 0, ∀ c ≤ m, ∀ τ ≥ 0,
      T r c τ ≤ T R m 0 ∧ (T r c τ = T R m 0 ↔ r = R ∧ c = m ∧ τ = 0)) ∧
    Tendsto (fun a : ℝ ↦ endpointObjective y (R/a) (exp (a*m)/a) a 0) atTop (𝓝 (T R m 0))
```

### `UnivariateML.GB3MovingPower.held_scale_small_power_winner`

`genbeta` · `scale`. Every small-power sequence reaching the fitted gamma height or higher has the fitted shape and rate and reaches exactly that height, and conversely. [GB3MovingPower.lean](../../lean/UnivariateML/Family/GB3MovingPower.lean#L520)

```lean
theorem held_scale_small_power_winner (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ g ∈ UnivariateML.Gamma.domain,
      let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
      IsMaxOn G UnivariateML.Gamma.domain g ∧
      ∀ (a : ℕ → ℝ) (v : ℕ → ℝ × ℝ) (B : ℝ),
        (∀ j, 0 < a j) → (∀ j, v j ∈ UnivariateML.Gamma.domain) →
        Tendsto a atTop (𝓝 0) → G g ≤ B →
          (Tendsto (fun j ↦ endpointObjective y ((v j).2/a j) (v j).1 (a j) 0) atTop (𝓝 B) ↔
            B = G g ∧ Tendsto v atTop (𝓝 g))
```

### `UnivariateML.GB3MovingPower.held_scale_criterion`

`genbeta` · `scale`. Constants are unbounded. On nonconstants a finite fit exists exactly when a stationary point reaches both fitted face heights. [GB3MovingPower.lean](../../lean/UnivariateML/Family/GB3MovingPower.lean#L911)

```lean
theorem held_scale_criterion (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective y v.1 v.2.1 v.2.2 0
    let r := (n : ℝ)/∑ i, (y i-m)
    let W := ∑ i, (log r-r*(y i-m))
    ((∀ i, y i = m) → ¬ BddAbove (F '' D) ∧ ¬ ∃ v ∈ D, IsMaxOn F D v) ∧
    ((∃ i, m < y i) →
      ∃ g ∈ UnivariateML.Gamma.domain,
        let G := fun w : ℝ × ℝ ↦ gammaTotal y w.1 w.2
        IsMaxOn G UnivariateML.Gamma.domain g ∧
        ((∃ v ∈ D, IsMaxOn F D v) ↔
          ∃ v ∈ D, fderiv ℝ F v = 0 ∧ max (G g) W ≤ F v))
```

### `UnivariateML.GB3MovingPower.held_scale_failure`

`genbeta` · `scale`. Constants collapse under divergence. Nonconstant maximizing subsequences have finite winning clusters or reach fitted gamma or moving power with a vanishing contact penalty. [GB3MovingPower.lean](../../lean/UnivariateML/Family/GB3MovingPower.lean#L1210)

```lean
theorem held_scale_failure (hn : 0 < n) {y : Fin n → ℝ} {m : ℝ}
    (hm : 0 < m) (hy : ∀ i, m ≤ y i) (hmin : ∃ i, y i = m) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective y v.1 v.2.1 v.2.2 0
    let R := (n : ℝ)/∑ i, (y i-m)
    let W := ∑ i, (log R-R*(y i-m))
    ((∀ i, y i = m) → ¬ BddAbove (F '' D) ∧
      ∀ (v : ℕ → ℝ × ℝ × ℝ), (∀ j, v j ∈ D) →
        Tendsto (F ∘ v) atTop atTop →
        Tendsto (fun j ↦ (v j).2.1) atTop atTop ∧
        ∀ ε > 0, Tendsto (fun j ↦ ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-m|},
          exp (log ((v j).2.2) - Beta.logBeta ((v j).1,(v j).2.1) -
            (v j).1 * (v j).2.2 * u + ((v j).2.1-1)*log (1-exp (-((v j).2.2*u)))))
          atTop (𝓝 0)) ∧
    ((∃ i, m < y i) →
      let J := UnivariateML.Gamma.domain
      let G := fun g : ℝ × ℝ ↦ gammaTotal y g.1 g.2
      ∃ B, IsLUB (F '' D) B ∧
        (∃ g ∈ J, IsMaxOn G J g ∧ Tendsto (fun a : ℝ ↦ F (g.2/a,g.1,a))
          (𝓝[>] 0) (𝓝 (G g))) ∧
        Tendsto (fun a : ℝ ↦ F (R/a,exp (a*m)/a,a)) atTop (𝓝 W) ∧
        ∀ v : ℕ → ℝ × ℝ × ℝ, (∀ j, v j ∈ D) → Tendsto (F ∘ v) atTop (𝓝 B) →
          ∃ φ : ℕ → ℕ, StrictMono φ ∧
            ((∃ z ∈ D, IsMaxOn F D z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
            (∃ g ∈ J, IsMaxOn G J g ∧ B = G g ∧
              Tendsto (fun j ↦ ((v (φ j)).2.1,(v (φ j)).1*(v (φ j)).2.2)) atTop (𝓝 g) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 0)) ∨
            (B = W ∧
              Tendsto (fun j ↦ (v (φ j)).1*(v (φ j)).2.2) atTop (𝓝 R) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop atTop ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
              Tendsto (fun j ↦ log ((v (φ j)).2.1)/(v (φ j)).2.2) atTop (𝓝 m) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1 * exp (-((v (φ j)).2.2*m))) atTop (𝓝 0))))
```

### `UnivariateML.GB3HeldScaleConstant.held_scale_constant_concentration`

`genbeta` · `scale`. Every divergent constant-data path sends the second shape to infinity and concentrates at the observation. [GB3HeldScaleConstant.lean](../../lean/UnivariateML/Family/GB3HeldScaleConstant.lean#L130)

```lean
theorem held_scale_constant_concentration {n : ℕ} (hn : 0 < n)
    {y : ℝ} (hy : 0 < y) {ι : Type*} {l : Filter ι} {p q a : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j)
    (hdiv : Tendsto (fun j ↦ GBEndpointTrace.endpointObjective (fun _ : Fin n ↦ y)
      (p j) (q j) (a j) 0) l atTop) :
    Tendsto q l atTop ∧ ∀ ε > 0, Tendsto (fun j ↦
      ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-y|},
        exp (log (a j) - Beta.logBeta (p j,q j) - p j*a j*u +
          (q j-1)*log (1-exp (-(a j*u))))) l (𝓝 0)
```

### `UnivariateML.GB3EndpointBound.held_shape1_failure`

`genbeta` · `shape1`. Every sample admits the subunit contact spike. Nonconstants require that spike, and constants allow regular collapse with an exact joint likelihood rate. [GB3EndpointBound.lean](../../lean/UnivariateML/Family/GB3EndpointBound.lean#L295)

```lean
theorem held_shape1_failure (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) {p : ℝ} (hp : 0 < p) :
    (∀ q > 0, ∀ a s, endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1) ∧
    (∀ q ∈ Ioo 0 1, ∀ a > 0, Tendsto (endpointObjective d p q a) (𝓝[>] 0) atTop) ∧
    (∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < q j ∧ q j < 1 ∧ 0 < a j ∧ 0 < s j) →
      (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
        Tendsto s l (𝓝 0) ∧ Tendsto (fun j ↦ endpointTrace d p (q j) (a j) (s j)) l atTop)) ∧
    ((∃ i, 0 < d i) → ∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < q j ∧ 0 < a j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
      (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
        (∀ᶠ j in l, q j < 1) ∧ Tendsto s l (𝓝 0) ∧
        Tendsto (fun j ↦ endpointTrace d p (q j) (a j) (s j)) l atTop)) ∧
    ((∀ i, d i = 0) →
      (∀ q ≥ 1, Tendsto (fun a : ℝ ↦ endpointObjective d p q a a⁻¹) atTop atTop) ∧
      ∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
        (∀ᶠ j in l, 1 ≤ q j ∧ 0 < a j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p,q j) - p*a j*s j +
          (q j-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
          Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q j = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p,q j) - p*a j*y +
              (q j-1)*log (1-exp (-(a j*y))))) l (𝓝 0)))
```

### `UnivariateML.GB3EndpointBound.held_shape2_singular_unit_constant`

`genbeta` · `shape2`. At subunit upper shape the spike is unbounded. Unit nonconstants have the entire closed-contact ridge. Regular constants collapse under the joint rate test. [GB3EndpointBound.lean](../../lean/UnivariateML/Family/GB3EndpointBound.lean#L466)

```lean
theorem held_shape2_singular_unit_constant (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    (∀ p a s, 0 < p → (endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1)) ∧
    (q < 1 → ¬ BddAbove (F '' D) ∧
      ∀ {l : Filter ℕ} {p a s : ℕ → ℝ}, (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto s l (𝓝 0) ∧
          Tendsto (fun j ↦ endpointTrace d (p j) q (a j) (s j)) l atTop)) ∧
    (q = 1 → (∃ i, 0 < d i) →
      (∃ v ∈ D, IsMaxOn F D v) ∧
      (∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧
        v.1*v.2.1 = (n : ℝ)/∑ i, d i) ∧
      ∀ a > 0, IsMaxOn F D (((n : ℝ)/∑ i, d i)/a,a,0)) ∧
    ((∀ i, d i = 0) → 1 ≤ q →
      ¬ BddAbove (F '' D) ∧ ∀ {l : Filter ℕ} {p a s : ℕ → ℝ},
        (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p j,q) - p j*a j*s j +
          (q-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p j,q) - p j*a j*y +
              (q-1)*log (1-exp (-(a j*y))))) l (𝓝 0)))
```

### `UnivariateML.GB3HeldScaleShape2.held_shape2_rate_slack_box`

`genbeta` · `shape2`. Finite superlevels confine the product rate and slack at held upper shape above one. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L646)

```lean
theorem held_shape2_rate_slack_box (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q) (L : ℝ) :
    ∃ δ M S, 0 < δ ∧ ∀ p a s : ℝ, 0 < p → 0 < a → 0 < s →
      L ≤ endpointObjective d p q a s → p*a ∈ Icc δ M ∧ s ≤ S
```

### `UnivariateML.GB3HeldScaleShape2.held_shape2_regular_face_limits`

`genbeta` · `shape2`. The shifted-gamma and power limits retain endpoint slack and all tied-contact penalties. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L1270)

```lean
theorem held_shape2_regular_face_limits {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) {q R : ℝ} (hq : 1 < q) (hR : 0 < R) {r a s : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < r j ∧ 0 < a j ∧ 0 < s j) (hr : Tendsto r l (𝓝 R)) :
    let F := fun j ↦ endpointObjective d (r j/a j) q (a j) (s j)
    (∀ S > 0, Tendsto a l (𝓝 0) → Tendsto s l (𝓝 S) →
      Tendsto F l (𝓝 (∑ i, (log R - R*(S+d i) - log (Gamma q) +
        (q-1)*log (R*(S+d i)))))) ∧
    (∀ S > 0, Tendsto a l atTop → Tendsto s l (𝓝 S) →
      Tendsto F l (𝓝 (∑ i, (log R-R*(S+d i))))) ∧
    (∀ Z > 0, Tendsto a l atTop → Tendsto s l (𝓝 0) →
      Tendsto (fun j ↦ a j*s j) l (𝓝 Z) →
      Tendsto F l (𝓝 (∑ i, (log R-R*d i+(q-1)*log (1-(if d i = 0 then exp (-Z) else 0)))))) ∧
    (Tendsto a l atTop → Tendsto s l (𝓝 0) → Tendsto (fun j ↦ a j*s j) l atTop →
      Tendsto F l (𝓝 (∑ i, (log R-R*d i))))
```

### `UnivariateML.GB3HeldScaleShape2.held_shape2_criterion`

`genbeta` · `shape2`. At unit shape precisely nonconstants attain. Above one nonconstants attain exactly when a stationary point reaches both fitted faces. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L1833)

```lean
theorem held_shape2_criterion (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    let U := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let L := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d (v.1/v.2.1) q v.2.1 v.2.2
    let J := Ioi (0 : ℝ) ×ˢ Ioi 0
    let G := fun z : ℝ × ℝ ↦ ∑ i, (log z.1-z.1*(z.2+d i)-log (Gamma q) +
      (q-1)*log (z.1*(z.2+d i)))
    let R := (n : ℝ)/∑ i, d i
    let W := ∑ i, (log R-R*d i)
    ((∃ v ∈ D, IsMaxOn F D v) ↔ (∃ i, 0 < d i) ∧
      (q = 1 ∨ (1 < q ∧ ∃ z ∈ J, IsMaxOn G J z ∧
        ∃ v ∈ U, fderiv ℝ L v = 0 ∧ max (G z) W ≤ L v))) ∧
    (q = 1 → (∃ i, 0 < d i) →
      ∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧ v.1*v.2.1 = R)
```

### `UnivariateML.GB3HeldScaleShape2.held_shape2_failure`

`genbeta` · `shape2`. The joined classification covers subunit divergence, unbounded regular collapse, the attained unit ridge and both fitted regular escape faces. [GB3HeldScaleShape2.lean](../../lean/UnivariateML/Family/GB3HeldScaleShape2.lean#L1951)

```lean
theorem held_shape2_failure (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    (∀ p a s, 0 < p → (GBEndpointTrace.endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1)) ∧
    (q < 1 → ¬ BddAbove (F '' D) ∧
      ∀ {l : Filter ℕ} {p a s : ℕ → ℝ}, (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto s l (𝓝 0) ∧
          Tendsto (fun j ↦ GBEndpointTrace.endpointTrace d (p j) q (a j) (s j)) l atTop)) ∧
    (q = 1 → (∃ i, 0 < d i) →
      (∃ v ∈ D, IsMaxOn F D v) ∧
      (∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧
        v.1*v.2.1 = (n : ℝ)/∑ i, d i) ∧
      (∀ a > 0, IsMaxOn F D (((n : ℝ)/∑ i, d i)/a,a,0)) ∧
      let r := (n : ℝ)/∑ i, d i
      Tendsto (fun a : ℝ ↦ F (r/a,a,0)) (𝓝[>] 0) (𝓝 (F (r,1,0))) ∧
      Tendsto (fun a : ℝ ↦ F (r/a,a,0)) atTop (𝓝 (F (r,1,0)))) ∧
    ((∀ i, d i = 0) → 1 ≤ q →
      ¬ BddAbove (F '' D) ∧ ∀ {l : Filter ℕ} {p a s : ℕ → ℝ},
        (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p j,q) - p j*a j*s j +
          (q-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p j,q) - p j*a j*y +
              (q-1)*log (1-exp (-(a j*y))))) l (𝓝 0))) ∧
    (1 < q → (∃ i, 0 < d i) →
      let U := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
      let L := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d (v.1/v.2.1) q v.2.1 v.2.2
      let J := Ioi (0 : ℝ) ×ˢ Ioi 0
      let G := fun v : ℝ × ℝ ↦ ∑ i, (log v.1 - v.1*(v.2+d i) - log (Gamma q) +
        (q-1)*log (v.1*(v.2+d i)))
      let R := (n : ℝ)/∑ i, d i
      let W := ∑ i, (log R-R*d i)
      ∃ B, IsLUB (L '' U) B ∧
        (∃ g ∈ J, IsMaxOn G J g ∧
          Tendsto (fun a : ℝ ↦ L (g.1,a,g.2)) (𝓝[>] 0) (𝓝 (G g))) ∧
        Tendsto (fun a : ℝ ↦ L (R,a,log a/a)) atTop (𝓝 W) ∧
        ∀ v : ℕ → ℝ × ℝ × ℝ, (∀ j, v j ∈ U) →
          Tendsto (fun j ↦ L (v j)) atTop (𝓝 B) →
          ∃ φ : ℕ → ℕ, StrictMono φ ∧
            ((∃ z ∈ U, IsMaxOn L U z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
            (∃ g ∈ J, IsMaxOn G J g ∧ B = G g ∧
              Tendsto (fun j ↦ ((v (φ j)).1,(v (φ j)).2.2)) atTop (𝓝 g) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop (𝓝 0)) ∨
            (B = W ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 0) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
              Tendsto (fun j ↦ (v (φ j)).2.1*(v (φ j)).2.2) atTop atTop)))
```

### `UnivariateML.GB3EndpointBound.held_shape3_failure`

`genbeta` · `shape3`. At fixed power nonconstant maximizing escapes require the subunit spike. Constants also collapse on the regular branch with an exact joint rate test. [GB3EndpointBound.lean](../../lean/UnivariateML/Family/GB3EndpointBound.lean#L340)

```lean
theorem held_shape3_failure (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) {a : ℝ} (ha : 0 < a) :
    (∀ p > 0, ∀ q > 0, ∀ s, endpointExtended d p q a s = ⊤ ↔ s = 0 ∧ q < 1) ∧
    (∀ p > 0, ∀ q ∈ Ioo 0 1, Tendsto (endpointObjective d p q a) (𝓝[>] 0) atTop) ∧
    (∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ q j < 1 ∧ 0 < s j) →
      (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
        Tendsto s l (𝓝 0) ∧ Tendsto (fun j ↦ endpointTrace d (p j) (q j) a (s j)) l atTop)) ∧
    ((∃ i, 0 < d i) → ∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
      (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
        (∀ᶠ j in l, q j < 1) ∧ Tendsto s l (𝓝 0) ∧
        Tendsto (fun j ↦ endpointTrace d (p j) (q j) a (s j)) l atTop)) ∧
    ((∀ i, d i = 0) →
      Tendsto (fun p : ℝ ↦ endpointObjective d p 1 a 0) atTop atTop ∧
      (∀ q ≥ 1, Tendsto (fun p : ℝ ↦ endpointObjective d p q a (-log (1-p⁻¹)/a)) atTop atTop) ∧
      ∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
        (∀ᶠ j in l, 0 < p j ∧ 1 ≤ q j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
        let rate := fun j ↦ log a - Beta.logBeta (p j,q j) - p j*a*s j +
          (q j-1)*log (1-exp (-(a*s j)))
        (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
          Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q j = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log a - Beta.logBeta (p j,q j) - p j*a*y +
              (q j-1)*log (1-exp (-(a*y))))) l (𝓝 0)))
```
