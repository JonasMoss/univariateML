# TASK-602 exact crossings on moving and boundary branches

## Results

| Atlas row | Checked result |
| --- | --- |
| GEV, held location | The exact last strict improvement \(t_L\) has the reverse-exponential fit and a separated global co-winner. The joined theorem covers the five-level a.e. conclusion and the held-location attainment branches. |
| GEV, held scale | The exact first strict improvement \(r_S\) lies in \((4,100)\). The reverse exponential and at least one separated fit globally maximize there. The joined theorem covers five-level a.e. uniqueness, attainment, and the constant branch. |
| Fréchet, held scale | The least profile-height equality \(r_S\) lies in \((39,40)\). There are global maximizing shapes strictly on each side of \(6/5\). The joined theorem covers each fixed occupied-count pattern with at least five levels. |
| Shifted Gompertz, all free | On the nine-ones path, coexistence of the exponential and any positive-shape global maximizer singles out one outlier in \([8.60,8.62]\). Its maximizing set has exactly two members. The joined theorem covers the five-positive-level a.e. claim at any fixed zero count and finite stationary comparison for every nonconstant nonnegative sample. |
| GEV, all free | **Open at the named \(t_*\).** Lean checks the lower bracket endpoint comparison, uniform loss through shape \(-99/100\), unique nuisance optimization at every fixed fitted shape, and common location and scale bounds for all competitive fits. The prior a.e. theorem remains applicable. |

The atlas map shard records all 13 public family declarations with coverage left for independent review. [Map](../existence-atlas/lean-map.d/lean-cross1.csv) · [Atlas](../existence-atlas/atlas.csv)

## Evidence, scope, and effort

- **GEV, held location.** The new proof bounds the lower endpoint height of an explicit feasible shape-one point with scale \(1/100\). At \(t=1\) a strict weighted two-level inequality gives the sole reverse contact winner. The proof encloses small and large scale uniformly as the held location \(3t/4\) moves. A tangent bound excludes a strip immediately above shape \(-1\). The supremum argument uses a compact moving superlevel of the support-extended likelihood. The stated hold, crossing definition, and unspecified count of other co-winners follow the source. The held-location and held-scale proofs share the 3.6-second integrated module build. [Written crossing](2026-11-25-gev-math-report.md#global-ties-with-public-scale-or-location-held) · [Prior Lean scope](2026-11-28-lean-ae10-report.md)
- **GEV, held scale.** The work proves the unique reverse winner at \(r=4\) from a strict two-level bound that includes the Gumbel seam. It uses the checked losing-strip and \(r=100\) inequalities, proves uniform location containment, and takes the infimum over strict improvements. The support-extended compact superlevel supplies the separated co-winner. Lean uses the optimized reverse branch's total log likelihood \(-r\), equivalent to \(-r/4\) per observation. The 3.6-second build above checks both GEV holds and their joined statements. [Written crossing](2026-11-25-gev-math-report.md#global-ties-with-public-scale-or-location-held) · [Prior endpoint evidence](2026-11-28-lean-ae16-report.md)
- **Fréchet, held scale.** Three exact rectangle replays verify the opposing endpoint comparisons and the separator throughout the bracket. A gap maximum has zero gap score. An interior band maximizer also has zero shape score. The certificates discard a rectangle by a strict height bound or by excluding a necessary score zero. The exclusion at \(\lambda\ge10\), compact gap attainment, and profile continuity come from prior Lean results. The first rational replay ended without a Lean verdict. The completed replay uses fixed-denominator logarithm bounds, shorter exponential range reduction, and the interior shape score. The integrated module build took 146 seconds. The least-equality definition and unspecified counts within the two bands follow the atlas. [Written crossing](2026-11-25-frechet-math-report.md#fréchet-single-holds) · [Prior Lean scope](2026-11-28-lean-ae15-report.md)
- **Shifted Gompertz, all free.** The signed conditional shape root stays analytic through zero. A competitive rate enclosure and analyticity give finitely many stationary fits at or above the optimized exponential height. The exponential is eligible according to its one-sided shape score. The narrow-bracket proof uses rate and shape times \(\exp(-\mathrm{rate})\), verifies the right endpoint, confines competitive stationary points to the inner rectangle, and certifies strict concavity there by diagonal dominance of the negative Hessian. The relative height falls strictly along the entire bracket. The three subdivision trees visit 1,671, 1,419, and 55 boxes, respectively. All three comparisons replay in the kernel. The final 169-second module build includes the strengthened public conclusion that any outlier with both kinds of global winner equals the certified crossing. [Written comparison](2026-11-25-sgomp-math-report.md) · [Prior Lean scope](2026-11-28-lean-ae10-report.md)
- **GEV, all free.** The physical-parameter attempt gives the competitive box. The positive-shape pivot gives a rational trial shape \(147/400\) and pivot \(63/200\) whose enclosed height at the lower endpoint beats every reverse-exponential fit. In the reflected chart, a power-mean bound and a tangent at the normalized endpoint gap extend the uniform exclusion to all \(-1<\xi\le-99/100\). The one-minimum count and the fixed-shape criterion give uniqueness and attainment of the nuisance pair across the fitted shape interval. The integrated module build took 6.0 seconds. These results settle those ingredients and leave the named crossing open. [Written crossing and interval certificate](2026-11-25-gev-math-report.md#exactly-two-all-free-global-maxima) · [Prior Lean scope](2026-11-28-lean-ae10-report.md)

### Open all-free GEV obligations

Let \(P(\xi,t)\) denote the optimized log likelihood per observation, \(R(t)=-1-\log(5/4-t)\), and \(J=[8/25,21/50]\). Lean proofs are still needed for the following steps.

1. The optimized positive-band height \(\max_{\xi\in J}P(\xi,29497/100000)\) is strictly below \(R(29497/100000)\). The lower-end comparison is checked.
2. The shape intervals outside \(J\) and the proved reverse collar are uniformly excluded as global winners across the data bracket. The written certificate uses profile value or score bounds on the remaining negative, Gumbel, and positive pieces.
3. The positive band has inward endpoint scores and strictly negative profile curvature across the data bracket. The fixed-shape theorem settles conditional location and scale. It leaves the maximization across shapes and continuity of the optimized band height to prove.
4. With these comparisons and continuity, take the least equality and prove that its global maximizing set consists of the reverse exponential and the unique positive-band winner.

The common physical box is broad. The attempted pivot and reflected-chart comparisons leave competitive interior shapes unresolved, in particular the log-rate quotient through \(\xi=0\). The written proof bounds that quotient and its shape derivative by monotone integral corners. Translating those enclosures and enclosing the nuisance root uniformly on each data and shape rectangle remain necessary to finish the comparisons. [Source certificate](2026-11-25-gev-math-data/tie_certificate.py)

### Source discrepancies

- The November 27 held-scale Fréchet summary names the sample as \((0,1,r_S)\). The primary proof and the atlas specify the eight observations \((0,0,0,1/20,1/20,1/20,1/20,r_S)\), which Lean uses. The theorem states separation across \(6/5\), the scope of the atlas claim. [Summary](2026-11-27-uniq-shape-math-report.md#frechet-held-sigma) · [Primary proof](2026-11-25-frechet-math-report.md#fréchet-single-holds)
- The historical parameter-rules table still includes the annotation “now \(-1/2\)” for the lower GEV shape restriction. The atlas and the fitted Lean domain for this job use \([-1,1]\), including the closed reverse-exponential member. [Historical table](../../roadmap/2026-10-29-parameter-rules.md) · [GEV dossier](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md)

## Verification

The final workstation Lean build finished successfully with **9,312 jobs**. The temporary root imports covered all seven new modules. The staged builds completed at 9,306 jobs after Fréchet, 9,308 after all-free GEV, and 9,310 after the held GEV module. The initial dependency build completed at 9,298 jobs. Shared compilation and time waiting for slots overlap the proof work. The module timings above give separately measured compilation effort for each target.

The final builds ran in the foreground through the four-slot wrapper with niceness 10 and one Lean thread. The final atlas check also returned zero through the four-slot wrapper. The root import diff had exit status zero after restoration. The delivered Lean files contain no proof placeholders or native decision axioms. The interval proof code compares exact dyadics with proved real enclosures.

```sh
/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build
/tmp/umvl-cpu/run4 nice -n 10 python3 dev/tools/existence_atlas.py --check
git diff --exit-code dev/lean/UnivariateML.lean
```

The Lean build runs from the Lean project directory. The other two checks run from the worktree root.

## Public family declarations

### `UnivariateML.CX1GEVHeld.held_scale_crossing`

At held scale one the infimum of the strict-improvement set is interior. The optimized reverse point and another feasible point at a larger shape both maximize the total likelihood.

```lean
theorem held_scale_crossing :
    let x := fun (r : ℝ) (i : Fin 4) ↦ if i = 0 then 0 else r
    let D := fun r ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (q.2,1) ∈ GEV.domain (x r) q.1}
    let L := fun r (q : ℝ × ℝ) ↦ GEV.logLik (x r) q.1 (q.2,1)
    let rS := sInf {r ∈ Icc (4 : ℝ) 100 | ∃ q ∈ D r, -r < L r q}
    rS ∈ Ioo (4 : ℝ) 100 ∧ (-1,rS-1) ∈ D rS ∧
      IsMaxOn (L rS) (D rS) (-1,rS-1) ∧
      ∃ q ∈ D rS, -1 < q.1 ∧ IsMaxOn (L rS) (D rS) q
```

### `UnivariateML.CX1GEVHeld.held_scale`

The held-scale atlas row joins five-level a.e. uniqueness on each ordered count stratum, attainment on all expanded samples, the singleton constant branch, and the exact scale-one exception.

```lean
theorem held_scale {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} (hs : 0 < s) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      ∃ p ∈ S, IsMaxOn (fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2) S p) ∧
    (∀ m : ℝ,
      let y : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ := fun _ ↦ m
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∀ p, p ∈ S ∧ IsMaxOn L S p ↔ p = (-1,m-s,s)) ∧
    (let x := fun (r : ℝ) (i : Fin 4) ↦ if i = 0 then 0 else r
     let D := fun r ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (q.2,1) ∈ GEV.domain (x r) q.1}
     let L := fun r (q : ℝ × ℝ) ↦ GEV.logLik (x r) q.1 (q.2,1)
     let rS := sInf {r ∈ Icc (4 : ℝ) 100 | ∃ q ∈ D r, -r < L r q}
     rS ∈ Ioo (4 : ℝ) 100 ∧ (-1,rS-1) ∈ D rS ∧
       IsMaxOn (L rS) (D rS) (-1,rS-1) ∧
       ∃ q ∈ D rS, -1 < q.1 ∧ IsMaxOn (L rS) (D rS) q)
```

### `UnivariateML.CX1GEVHeld.held_location_crossing`

On the written four-observation path the supremum of parameters with a strict improvement over the optimized reverse face is interior. At that parameter the face and a separated shape are global maximizers.

```lean
theorem held_location_crossing :
    let x := fun t : ℝ ↦ (![0,t,1,2-t] : Fin 4 → ℝ)
    let m := fun t : ℝ ↦ 3*t/4
    let S := fun t : ℝ ↦ 2-t-m t
    let R := fun t : ℝ ↦ -4 * log (S t) - 4 + (3-3*t)/S t
    let D := fun t ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (m t,q.2) ∈ GEV.domain (x t) q.1}
    let L := fun t (q : ℝ × ℝ) ↦ GEV.logLik (x t) q.1 (m t,q.2)
    let tL := sSup {t ∈ Icc (1/10000 : ℝ) 1 | ∃ q ∈ D t, R t < L t q}
    tL ∈ Ioo (1/10000 : ℝ) 1 ∧ (-1,S tL) ∈ D tL ∧
      IsMaxOn (L tL) (D tL) (-1,S tL) ∧
      ∃ q ∈ D tL, -1 < q.1 ∧ IsMaxOn (L tL) (D tL) q
```

### `UnivariateML.CX1GEVHeld.held_location`

The held-location atlas row joins the five-level a.e. implication when attained, the full attainment criterion, and the exact co-winner at the moving hold \(3t_L/4\).

```lean
theorem held_location {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.1 = m}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ S, IsMaxOn L S p) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      let S : Set (ℝ × ℝ) := {p | p.1 ∈ Icc (-1 : ℝ) 1 ∧ (m,p.2) ∈ GEV.domain y p.1}
      let L := fun p : ℝ × ℝ ↦ GEV.logLik y p.1 (m,p.2)
      (∃ p ∈ S, IsMaxOn L S p) ↔
        (∃ i, y i < m) ∨ 2*k < Fintype.card (Σ i, Fin (w i)) ∨
          ((∀ i, m ≤ y i) ∧ Fintype.card (Σ i, Fin (w i)) = 2*k ∧
            ∃ d > 0, ∀ i, m < y i → y i-m=d)) ∧
    (let x := fun t : ℝ ↦ (![0,t,1,2-t] : Fin 4 → ℝ)
     let m := fun t : ℝ ↦ 3*t/4
     let S := fun t : ℝ ↦ 2-t-m t
     let R := fun t : ℝ ↦ -4 * log (S t) - 4 + (3-3*t)/S t
     let D := fun t ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (m t,q.2) ∈ GEV.domain (x t) q.1}
     let L := fun t (q : ℝ × ℝ) ↦ GEV.logLik (x t) q.1 (m t,q.2)
     let tL := sSup {t ∈ Icc (1/10000 : ℝ) 1 | ∃ q ∈ D t, R t < L t q}
     tL ∈ Ioo (1/10000 : ℝ) 1 ∧ (-1,S tL) ∈ D tL ∧
       IsMaxOn (L tL) (D tL) (-1,S tL) ∧
       ∃ q ∈ D tL, -1 < q.1 ∧ IsMaxOn (L tL) (D tL) q)
```

### `UnivariateML.CX1GEVFree.all_free_lower_endpoint`

A positive-shape feasible point in the written band at the lower data endpoint beats every reverse-exponential fit. This is the lower comparison for the open all-free GEV crossing.

```lean
theorem all_free_lower_endpoint :
    let t := (29494/100000 : ℝ)
    let y : Fin 4 → ℝ := ![0,t,1,2-t]
    ∃ p ∈ EVGEV.domain y, p.1 ∈ Ioo (8/25 : ℝ) (21/50) ∧
      ∀ q ∈ EVGEV.domain y, q.1 = -1 →
        GEV.logLik y q.1 q.2 < GEV.logLik y p.1 p.2
```

### `UnivariateML.CX1GEVFree.all_free_losing_strip`

Every member just above reverse shape through \(-99/100\) loses strictly to the optimized reverse height throughout the data bracket. This is the reverse-side exclusion for the open crossing.

```lean
theorem all_free_losing_strip :
    ∀ t ∈ Icc (29494/100000 : ℝ) (29497/100000),
      let y : Fin 4 → ℝ := ![0,t,1,2-t]
      ∀ p ∈ EVGEV.domain y, -1 < p.1 → p.1 ≤ -99/100 →
        GEV.logLik y p.1 p.2 < -4-4*log (5/4-t)
```

### `UnivariateML.CX1GEVFree.all_free_fixed_shape_unique`

Location and scale attain a unique conditional maximum at each fitted shape throughout the data bracket. This establishes the fixed-shape part of the profile for the open crossing.

```lean
theorem all_free_fixed_shape_unique {t ξ : ℝ}
    (ht : t ∈ Icc (29494/100000 : ℝ) (29497/100000))
    (hξ : ξ ∈ Icc (-1 : ℝ) 1) :
    ∃! p, GEV.IsMLE (![0,t,1,2-t] : Fin 4 → ℝ) ξ p
```

### `UnivariateML.CX1GEVFree.all_free_competitive_bounded`

A single location and scale rectangle contains every feasible fit that reaches the reverse height anywhere on the data bracket. This supplies nuisance bounds for the open crossing.

```lean
theorem all_free_competitive_bounded {t : ℝ}
    (ht : t ∈ Icc (29494/100000 : ℝ) (29497/100000))
    {p : EVGEV.Parameters} (hp : p ∈ EVGEV.domain (![0,t,1,2-t] : Fin 4 → ℝ))
    (h : -4-4*log (5/4-t) ≤ GEV.logLik (![0,t,1,2-t] : Fin 4 → ℝ) p.1 p.2) :
    p.2.1 ∈ Icc (-exp 100) (exp 100) ∧ p.2.2 ∈ Icc (exp (-20)) (exp 5)
```

### `UnivariateML.CX1Frechet.held_sigma_crossing`

The least equality between the two compact-window profile maxima gives two global co-winners with shapes on strict opposite sides of the separator.

```lean
theorem held_sigma_crossing :
    let L := fun r (p : ℝ × ℝ) ↦ Frechet.logLik (W1Frechet.sample r) p.1 p.2 1
    let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
    let H := fun r k ↦ sSup ((fun d ↦ L r (k,d)) '' Icc (1/16) 1)
    ∃ rS ∈ Ioo (39 : ℝ) 40,
      IsLeast {r ∈ Icc (39 : ℝ) 40 | sSup (H r '' Icc 1 (6/5)) =
        sSup (H r '' Icc (6/5) 10)} rS ∧
      ∃ p ∈ D, ∃ q ∈ D, p.1 < 6/5 ∧ 6/5 < q.1 ∧
        IsMaxOn (L rS) D p ∧ IsMaxOn (L rS) D q
```

### `UnivariateML.CX1Frechet.held_sigma`

The held-scale Fréchet atlas row joins the occupied-count a.e. result at positive scale and the exact eight-observation witness at scale one.

```lean
theorem held_sigma {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {s : ℝ} (hs : 0 < s) :
    (let n := Fintype.card (AE11Occupied.Occupied counts)
     let w := AE11Occupied.counts counts
     let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
       Frechet.logLik (AE5Lomax.expanded w (fun i ↦ x i-m)) p.1 p.2 s
     let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
     5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
       ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
       ((∃! p, p ∈ D ∧ IsMaxOn (L x m) D p) ↔ ∃ i, m < x i)) ∧
    (let L := fun r (p : ℝ × ℝ) ↦ Frechet.logLik (W1Frechet.sample r) p.1 p.2 1
     let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
     let H := fun r k ↦ sSup ((fun d ↦ L r (k,d)) '' Icc (1/16) 1)
     ∃ rS ∈ Ioo (39 : ℝ) 40,
       IsLeast {r ∈ Icc (39 : ℝ) 40 | sSup (H r '' Icc 1 (6/5)) =
         sSup (H r '' Icc (6/5) 10)} rS ∧
       ∃ p ∈ D, ∃ q ∈ D, p.1 < 6/5 ∧ 6/5 < q.1 ∧
         IsMaxOn (L rS) D p ∧ IsMaxOn (L rS) D q)
```

### `UnivariateML.CX1ShiftedGompertz.finite_stationary_comparison`

On any nonconstant nonnegative sample, the complete maximizing set is recovered by comparing a finite collection of competitive stationary points and the eligible exponential. Zeros are allowed.

```lean
theorem finite_stationary_comparison (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (hne : ∃ i j, x i ≠ x j) :
    let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
    let e := (exponentialRate x,0)
    let C : Set (ℝ × ℝ) :=
      {q | q = e ∧ (n : ℝ) ≤ 2*survivalSum x e.1} ∪
      {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0 ∧ L e ≤ L q}
    C.Finite ∧ ∀ p, (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔
      p ∈ C ∧ IsMaxOn L C p
```

### `UnivariateML.CX1ShiftedGompertz.narrow_crossing`

The written bracket contains a sample whose maximizing set is the exponential and one positive-shape fit. Any sample in the bracket at which the exponential and any positive-shape fit both globally maximize has the same outlier.

```lean
theorem narrow_crossing :
    ∃ M ∈ Icc (43/5 : ℝ) (431/50),
      let L := fun t (p : ℝ × ℝ) ↦ logLik (fun i : Fin 10 ↦ if i = 0 then t else 1) p.1 p.2
      let W := fun t ↦ {q ∈ jointDomain | IsMaxOn (L t) jointDomain q}
      let e := fun t : ℝ ↦ (10/(9+t),0)
      ∃ p : ℝ × ℝ, 0 < p.2 ∧ W M = {e M,p} ∧
        ∀ t ∈ Icc (43/5 : ℝ) (431/50), e t ∈ W t →
          (∃ q ∈ W t, 0 < q.2) → t = M
```

### `UnivariateML.CX1ShiftedGompertz.all_free`

The all-free shifted Gompertz atlas row joins a.e. uniqueness with arbitrary fixed zero count, attainment on nonconstant samples, finite stationary comparison, and the exact two-winner witness with uniqueness of the crossing.

```lean
theorem all_free (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (Function.Injective x) →
      ∃! p, p ∈ jointDomain ∧ IsMaxOn (fun q : ℝ × ℝ ↦
        logLik (AE10ShiftedGompertz.sample w x k) q.1 q.2) jointDomain p) ∧
    (∀ x : Fin n → ℝ, (∀ i, 0 ≤ x i) →
      let y := AE10ShiftedGompertz.sample w x k
      ((∃ p ∈ jointDomain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik y q.1 q.2) jointDomain p) ↔
        ∃ i j, y i ≠ y j)) ∧
    (∀ {m : ℕ} (x : Fin m → ℝ), (∀ i, 0 ≤ x i) → (∃ i j, x i ≠ x j) →
      let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
      let e := (exponentialRate x,0)
      let C : Set (ℝ × ℝ) :=
        {q | q = e ∧ (m : ℝ) ≤ 2*survivalSum x e.1} ∪
        {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0 ∧ L e ≤ L q}
      C.Finite ∧ ∀ p, (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔
        p ∈ C ∧ IsMaxOn L C p) ∧
    (∃ M ∈ Icc (43/5 : ℝ) (431/50),
      let L := fun t (p : ℝ × ℝ) ↦ logLik (fun i : Fin 10 ↦ if i = 0 then t else 1) p.1 p.2
      let W := fun t ↦ {q ∈ jointDomain | IsMaxOn (L t) jointDomain q}
      let e := fun t : ℝ ↦ (10/(9+t),0)
      ∃ p : ℝ × ℝ, 0 < p.2 ∧ W M = {e M,p} ∧
        ∀ t ∈ Icc (43/5 : ℝ) (431/50), e t ∈ W t →
          (∃ q ∈ W t, 0 < q.2) → t = M)
```

## Public supporting declarations

### `UnivariateML.CX1Crossing.first_improvement`

The compact projection identifies the infimum of strict improvements and supplies a weak competitor there. This is the held-scale GEV argument.

```lean
theorem first_improvement {X : Type*} [TopologicalSpace X]
    {a b : ℝ} {W : Set ℝ} {K : Set (ℝ × X)}
    (hK : IsCompact K) (hW : W ⊆ Prod.fst '' K)
    (hKI : Prod.fst '' K ⊆ Icc a b) (ha : a ∉ Prod.fst '' K) (hb : b ∈ W)
    (hleft : ∀ t ∈ W, a < t → ∃ u ∈ W, u < t) :
    sInf W ∈ Ioo a b ∧ sInf W ∉ W ∧ ∃ x, (sInf W, x) ∈ K
```

### `UnivariateML.CX1Crossing.last_improvement`

The compact projection identifies the supremum of strict improvements and supplies a weak competitor there. This is the held-location GEV argument.

```lean
theorem last_improvement {X : Type*} [TopologicalSpace X]
    {a b : ℝ} {W : Set ℝ} {K : Set (ℝ × X)}
    (hK : IsCompact K) (hW : W ⊆ Prod.fst '' K)
    (hKI : Prod.fst '' K ⊆ Icc a b) (ha : a ∈ W) (hb : b ∉ Prod.fst '' K)
    (hright : ∀ t ∈ W, t < b → ∃ u ∈ W, t < u) :
    sSup W ∈ Ioo a b ∧ sSup W ∉ W ∧ ∃ x, (sSup W, x) ∈ K
```

### `UnivariateML.CX1Analytic.implicit_second`

A nonzero second-coordinate derivative gives a local analytic solution of the implicit score equation. This continues the shifted Gompertz conditional shape through zero.

```lean
theorem implicit_second {Q : ℝ × ℝ → ℝ} {x y c : ℝ}
    (hQ : AnalyticAt ℝ Q (x,y))
    (hc : HasDerivAt (fun t ↦ Q (x,t)) c y) (hc0 : c ≠ 0) :
    ∃ G : ℝ → ℝ, AnalyticAt ℝ G x ∧ G x = y ∧
      ∀ᶠ t in 𝓝 x, Q (t,G t) = Q (x,y)
```

### `UnivariateML.CX1Analytic.finite_zeros`

A nonzero analytic function on a connected domain has finitely many zeros in each compact subset. This controls shifted Gompertz stationary rates.

```lean
theorem finite_zeros {U K : Set ℝ} {f : ℝ → ℝ}
    (hU : IsPreconnected U) (hK : IsCompact K) (hKU : K ⊆ U)
    (hf : AnalyticOnNhd ℝ f U) (hne : ∃ x ∈ U, f x ≠ 0) :
    {x ∈ K | f x = 0}.Finite
```

### `UnivariateML.CX1Intervals.log_mem`

A positive interval member has its logarithm in the certified enclosure used by the crossing comparisons.

```lean
theorem log_mem {x : ℝ} {I : Interval Dyadic} (hx : x ∈ I) (hp : 0 < x) (prec : ℕ) :
    Real.log x ∈ log I prec
```

### `UnivariateML.CX1Intervals.quickExp_mem`

The Taylor interval with short range reduction contains the real exponential of each input member. This is used by the Fréchet and shifted Gompertz replays.

```lean
theorem quickExp_mem {x : ℝ} {I : Interval Dyadic} (hx : x ∈ I) (prec : ℕ) :
    Real.exp x ∈ quickExp I prec
```

### `UnivariateML.CX1Intervals.invPos_mem`

The reciprocal enclosure contains the reciprocal of each positive member. This bounds the normalized shifted Gompertz scores.

```lean
theorem invPos_mem {I : Interval Dyadic} {x : ℝ} (hx : x ∈ I) (hp : 0 < x) (prec : ℕ) :
    x⁻¹ ∈ invPos I prec
```

### `UnivariateML.CX1Intervals.verify_sound`

If the finite subdivision accepts its root, any property certified on every accepted leaf holds throughout that box. This justifies the rectangle replays.

```lean
theorem verify_sound (axis : Box → Fin 3) (acceptable : Box → Bool) {P : (Fin 3 → ℝ) → Prop}
    (h : ∀ B, acceptable B = true → ∀ x : Fin 3 → ℝ, (∀ i, x i ∈ B i) → P x)
    {n : ℕ} {B : Box} (hb : verify axis acceptable n B = true) {x : Fin 3 → ℝ}
    (hx : ∀ i, x i ∈ B i) : P x
```

### `UnivariateML.CX1Intervals.lt_of_isTrue`

A definite interval comparison implies a strict inequality for any actual interval members.

```lean
theorem lt_of_isTrue {X Y : Interval Dyadic} {x y : ℝ}
    (hx : x ∈ X) (hy : y ∈ Y) (h : (X.lt Y).isTrue = true) : x < y
```

### `UnivariateML.CX1Intervals.segment_mem`

Enclosures for the endpoints of a real segment give a dyadic enclosure for every point of the segment. This relates the transformed shifted Gompertz rectangles to the exact input brackets.

```lean
theorem segment_mem {I J : Interval Dyadic} {a b x : ℝ} (ha : a ∈ I) (hb : b ∈ J)
    (hx : x ∈ Icc a b) : x ∈ (⟨I.lb,J.ub⟩ : Interval Dyadic)
```
