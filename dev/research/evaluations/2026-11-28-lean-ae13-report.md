# Fixed-count uniqueness for GED, Huber and SGED

TASK-554 · 2026-11-28 · base commit 3cf02258

Ten family declarations checked. The GED declarations join the exact attainment comparisons to finite-winner identification, including the full median class for a winning shape-one fit. The Huber declarations join the normalized likelihood criteria to the strict-core geometry, fixed-cutoff location sets and fixed-count comparisons. In all-free SGED, any winning superunit fit is almost everywhere the sole finite winner at four or more occupied levels. The pure unit-shape comparison remains open.

The level measure is Lebesgue measure on the independently varying occupied levels for each fixed positive count pattern. The expansion repeats each level by its count for the pointwise criteria. A zero count contributes zero to the sum and drops that label from the occupied chart. The pointwise parts apply when level coordinates coincide, and their hypotheses provide a nonempty expanded sample. A chart with a residual fixed at zero requires a separate measure comparison from the freely varying chart.

## Coverage and effort by atlas target

| Family | Held | Checked work or specific attempt | Open proof obligation |
| --- | --- | --- | --- |
| GED | all free | Transported the kernel-scale profile and range-uniform criterion to standard deviation. Combined the superunit comparison with the moving lower-median knot and retained the whole Laplace median class with its one fitted scale. | Prove strict off-null separation from the range uniform and formalize the eight-observation median interval and its open neighborhood. The written finite/uniform example is an excluded-face tie, distinct from the median witness. |
| GED | mean | Expanded the weighted score comparison and joined the closed profile cutoff, its two endpoints and the stationary candidates to the centered-uniform decision. The all-zero branch is unbounded. Inspected the real-analytic profile argument for root finiteness. | Establish a nonconstant analytic extension of the profiled score on a neighborhood of the compact cutoff, together with the exact candidate scales. The constant-away shape ordering, off-null uniform separation and the crossing with multiplicity 2^131072 remain open. |
| GED | mean+sd | Reflected and duplicated the sample about the held mean. Convexity of the power loss centers the reflected fit at that mean, and its centered log height is twice the original height. This gives the exact uniform-contact decision on the original chart. | Prove the all-zero winning shape, the strict off-null face comparison and the named separated-envelope crossing at a_* with eight zeros and the two signed nonzero radii. |
| GED | sd | Transferred the reciprocal-shape attainment test through the exponential height. The mixed comparison excludes shape-one co-winners of a superunit fit. A winning unit fit gives exactly the median set at the held scale. | Prove the small-sd comparison giving the exact (-1,1), sd 1/10 witness and the open even-size families. The statement uses the exact contact decision, with strict off-null uniform separation remaining open. |
| Huber | all free | Proved that the constant-tail-slope path improves any candidate with all its strict-core observations at at most one level. The proof accounts for exact joins by a squared-hinge correction whose derivative vanishes at the contact. Two distinct core levels and a strict tail identify the finite fit from its sample score. A strict core also makes the conditional location singleton. Joined the two-face attainment and escape criterion. | Prove a finite inventory for the profiled stationary cutoffs and the strict off-null comparison to both optimized faces. A normal core line meeting a clipped score and the moving median in the Laplace score require different comparisons. |
| Huber | mu | Specialized the path to a fixed center. Every winner has a nonzero strict-core radius and a distinct strict-tail radius. Thus samples with at most one nonzero magnitude fail to attain. Joined the exact escape decision and unique conditional scale. | Establish the finite profiled stationary list, the anchored-zero level chart and strict off-null face heights. On a sign cell, the scale equation is quadratic in inverse scale. Substituting the cutoff score gives an equation in the Gaussian tail share. Finiteness needs nonidentity and endpoint control for those equations, in addition to the cell calculation. |
| Huber | mu+sigma | Joined the finite stationary list, exact normal comparison, equal-magnitude pointwise singleton and strict normal separation on freely varying level charts. A strict tail distinguishes the smaller finite cutoff from the larger one and from the normal score. | Extend the same argument to a separately anchored zero residual, which adds a cutoff-dependent term to the normalizer on the chart of free levels. |
| Huber | sigma | Joined the exact normal decision and almost-everywhere cutoff class, with strict normal separation. Retained the full clipped-score interval. Included the exact (-10,10), scale-one example and constructed a nonempty open region of plateaus at every positive even size. | The open construction proves a plateau at every winning cutoff on the region. Pointwise uniqueness of the cutoff everywhere in that region would also require the small-cutoff profile comparison used in the written proof. |
| SGED | all free | Transferred the width and reciprocal-shape charts and joined the full half/uniform and constant-collapse decision. Proved that a winning unit fit has a knot join. On each knot order cell, a unit fit has two possible scores off the moving coordinate. The superunit score is strictly decreasing, so at four levels its winning height cannot tie that unit fit. | Compare two moving unit knots. For distinct adjacent knots with both exteriors occupied, equal ordinary scores force equal widths, which would give a flat gap. The all-free unit proof still needs simultaneous chart differentiation and the endpoint occupation argument in Lean. The reflected eight-observation witness and strict face comparisons remain open. |
| SGED | mean | Located the exact held-mean half and uniform decision. At unit shape the mean constraint is c + b - a = μ. At a moving knot x_j this gives b = a + μ - x_j. Substituting keeps the contact residual zero. | Build that sample-dependent width chart, and a chart for noncontact joins, before applying the mixed separation theorem and joining the criterion. The fixed-width moving-knot lemma applies when the widths are independent of x_j. The reflected witness remains open. |
| SGED | mean+nu | Located the fixed-shape held-mean criterion and the existing three-level superunit comparison. For subunit shape, proved the common-exterior score-ratio bound in Lean. Preserving the mean on a contact chart requires solving the width difference by the fixed positive half-moment. | Attach the two moving-contact derivatives and prove five-level separation on the held-mean domain. The unit-shape case requires the exact named reflected witness. |
| SGED | mean+sd | Located the joint held-moment boundary criterion. At unit shape the constraint is b - a = μ - c and a² + b² = σ². At a knot use d = μ - x_j and the widths (sqrt(2σ² - d²) - d)/2 and (sqrt(2σ² - d²) + d)/2. These formulas are smooth when the absolute value of d is less than σ. | Differentiate the composed height there and join the mixed comparison to the exact half and uniform criterion. The held-sd reflected witness remains open. |
| SGED | mean+sd+xi | At unit shape the moment and skew holds fix the widths and the join. Off the fixed contact hyperplane the Laplace score takes two values, while the superunit spatial score is strictly decreasing. Located the held-moment uniform comparison and the checked GED unit-skew specialization. | Put this fixed unit candidate and the superunit envelope on the same held domain in Lean. Prove strict uniform separation and the named a_*, b_0 crossing at unit skew. |
| SGED | mean+xi | Located the held-skew criterion and the unit-skew GED identification. At nonunit skew the unit-shape contact equations determine a positive width from μ - x_j. At unit skew the join is fixed at μ. | Construct both contact charts and attach the mixed separation and attainment decision at arbitrary held skew. The large-count GED witness remains open. |
| SGED | nu | Located the exact fixed-shape half comparison. For the subunit knot profile the Lean derivative lemma covers both positive same-side residual loss and its zero case. The derivative at the approached knot is unbounded as a third level moves toward it. | Establish nonidentity of the two analytic knot heights on the correct one-variable chamber and transfer null fibers to the three-level measure. At shape one the all-free-width knot argument applies, with the unit-shape pair comparison and named witness still open. |
| SGED | nu+sd | Located the fixed-shape free-mean held-sd decision and its half limits. Below one, fixing skew fixes the widths, so a knot chart can move x_j at constant widths. The exterior-ratio bound allows at most one equality per common exterior. | Formalize the two moving contacts at the five-level threshold. At unit shape prove the skew-direction derivative along the variance curve excludes every flat gap and then compare knots at three levels. The reflected witness remains open. |
| SGED | sd | Located the held-sd half/uniform decision and the constant half-peak classification. Widths at each fixed shape and skew are independent of the free join, so the checked mixed lemma applies once the variance holds are transported. | Carry out that transport and prove the held-sd unit knot and unit pair comparisons. The reflected witness and off-null face comparisons remain open. |
| SGED | sd+xi | Located the exact width-constrained uniform contact criterion and the fixed-skew conditional unit median inequalities. The two held parameters fix both widths at unit shape. | Join the physical width constraints to the superunit and moving-median charts, retaining the entire weighted median set. At unit skew, the small-sd pair and the open even-size comparison reduce to the open GED witness proof. |
| SGED | xi | Located the exact free-width fixed-skew criterion and the common profiled width for all unit median locations. A knot endpoint uses the checked mixed incidence argument when the width ratio is fixed. | Join the median endpoint chart, the held-skew uniform comparison and the finite classes in one statement. At unit skew the eight-observation witness and its open persistence reduce to the open GED proof. |

## Source scope and discrepancies

- The lean-ae5 inventory mentions subunit comparisons in free-shape masks. The cited written proof fits free shape on p ≥ 1. Subunit comparisons are required in the held-shape masks that admit them. The all-free GED and SGED declarations use the fitted shape domain. [Written separation proof](2026-11-27-uniq-skew2-math-report.md#sged-and-ged-separation)
- The held-mean-and-sd GED inventory predates the exact contact criteria. The reflected-sample proof uses the public held-sd height identity and the public contact decision. It gives a contact criterion in the expanded physical likelihood without unfolding the private held-moment trace. [Held-mask review](2026-11-28-atlas-coverage11-report.md)
- The earlier Huber two-point calculation compares two observations with equal counts. The strict-core and strict-tail conclusion now excludes a finite all-free winner whenever there are only two occupied levels, also with unequal counts. For the finite-only comparison the checked all-free uniqueness result applies on every nonempty level chart. The four-level threshold in the written result also covers optimized face comparisons, which remain open here. [Two-observation calculation](2026-10-29-huber-free-epsilon-report.md#mathematics-proved-from-the-stated-density) · [Written Huber comparison](2026-11-27-uniq-locscale-math-report.md#huber-clipped-score-separation)
- A unit-shape SGED fit with a fixed nonunit skew uses a weighted median. A full interval depends on the count balance and can occur with an odd total at nonunit skew. The checked all-free unit-knot argument uses independent width variation and cannot be used to erase a fixed-skew median interval. [Written median comparison](2026-11-27-uniq-skew2-math-report.md#open-sets-of-median-intervals)

## Verification

- The initial workstation dependency build passed with 9,010 jobs and reused the Mathlib cache. The direct Lean checks and the final build used the shared one-slot lock with one Lean thread.
- The final workstation build with all five temporary AE13 imports passed with **9,020 jobs**. The output contains linter diagnostics. The temporary imports were removed and the root file passed its Git comparison.
- The atlas checker passed with ten map entries and empty independent-review grades. [Atlas fragment](../existence-atlas/lean-map.d/lean-ae13.csv)

## Checked family statements

### ged held all free

The full fitted GED criterion joins the four-level maximizing-class theorem and the shape-one median set. [UnivariateML.AE13GED.all_free](../../lean/UnivariateML/Family/AE13GED.lean#L479)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let N := Fintype.card (Σ i, Fin (w i))
    let hN := AE6Counts.expanded_card_pos hw hn
    let D : Set (ℝ × ℝ × ℝ) := {p | 1 ≤ p.1 ∧ 0 < p.2.2}
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ Ged.logLik p.1 (X x) (p.2.1,p.2.2)
    let M := fun x ↦ {p ∈ D | IsMaxOn (L x) D p}
    (∀ x, (¬ LocationScale.Nonconstant (X x) → ¬ BddAbove (L x '' D) ∧ M x = ∅) ∧
      (LocationScale.Nonconstant (X x) →
        ∃ l r : Fin N, (∀ i, X x l ≤ X x i ∧ X x i ≤ X x r) ∧
          let K := Icc 1 (uniformCutoff N) ×ˢ Icc (X x l) (X x r)
          let F := -(N : ℝ) * log (X x r - X x l)
          ∃ y ∈ K, IsMaxOn (freeSdProfile (X x)) K y ∧
            ((M x).Nonempty ↔ F ≤ freeSdProfile (X x) y) ∧
            (freeSdProfile (X x) y < F → IsLUB (L x '' D) F)) ∧
      (∀ p ∈ M x, p.1 = 1 →
        {q | (1,q) ∈ M x} = Laplace.medianSet (X x) hN ×ˢ
          {sqrt 2 * Laplace.meanAbsDev (X x) (Laplace.lowerMedian (X x) hN)})) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ M x, (1 < p.1 → M x = {p}) ∧ (p.1 = 1 → ∀ q ∈ M x, q.1 = 1))
```

### ged held mean

The centered uniform comparison and zero-residual collapse join finite uniqueness on two-level fixed-count charts. [UnivariateML.AE13GED.held_mean](../../lean/UnivariateML/Family/AE13GED.lean#L45)

```lean
theorem held_mean {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let X := AE5Lomax.expanded w
    let N := Fintype.card (Σ i, Fin (w i))
    let D := Ici (1 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ kernelLogLik p.1 (X x) m p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let F := fun x p ↦ freeSdProfile (X x) (p,m)
    let C := fun x ↦ {p ∈ Icc 1 (uniformCutoff N) |
      p = 1 ∨ p = uniformCutoff N ∨ deriv (F x) p = 0}
    (∀ x, ((∀ i, x i = m) → ¬ BddAbove (L x '' D) ∧ ¬ ∃ p, M x p) ∧
      ((∃ i, x i ≠ m) → BddAbove (L x '' D) ∧
        ∃ i : Fin N, (∀ j, |X x j-m| ≤ |X x i-m|) ∧
          let H := -(N : ℝ)*log (2*|X x i-m|)
          DifferentiableOn ℝ (F x) (Ioi 0) ∧
          ((∃ p, M x p) ↔ ∃ p ∈ C x, H ≤ F x p) ∧
          ((∀ p ∈ C x, F x p < H) → IsLUB (L x '' D) H))) ∧
    (2 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q)
```

### ged held mean+sd

Reflection gives the exact held-moment uniform-contact decision, joined to finite uniqueness on two-level charts. [UnivariateML.AE13GED.held_mean_sd](../../lean/UnivariateML/Family/AE13GED.lean#L157)

```lean
theorem held_mean_sd {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let L := fun x p ↦ Ged.logLik p (X x) (m,s)
    let M := fun x p ↦ p ∈ Ici (1 : ℝ) ∧ IsMaxOn (L x) (Ici 1) p
    (∀ x, ∃ r : ℝ, (∀ i, |X x i-m| ≤ r) ∧ (∃ i, |X x i-m| = r) ∧
      ((∃ p, M x p) ↔ r ≠ sqrt 3*s ∨
        (r = sqrt 3*s ∧ ∃ p ∈ Ici (1 : ℝ),
          TP3GEDSd.contactHeight (Fin.addCases (X x) (fun i ↦ 2*m-X x i))
            s (m-r) (m+r) ≤ exp (2 * L x p)))) ∧
    (2 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q)
```

### ged held sd

The held-sd contact criterion joins the four-level maximizing-class theorem and the complete shape-one median set. [UnivariateML.AE13GED.held_sd](../../lean/UnivariateML/Family/AE13GED.lean#L581)

```lean
theorem held_sd {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let hN := AE6Counts.expanded_card_pos hw hn
    let E := Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let F := fun x ↦ TP3GEDSd.height (X x) s
    let D := Ici (1 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ Ged.logLik p.1 (X x) (p.2,s)
    let M := fun x ↦ {p ∈ D | IsMaxOn (L x) D p}
    (∀ x, (∃ a b, (∀ i, X x i ∈ Icc a b) ∧ (∃ i, X x i = a) ∧ (∃ i, X x i = b) ∧
        ((M x).Nonempty ↔ (b-a)/2 ≠ sqrt 3*s ∨
          ((b-a)/2 = sqrt 3*s ∧ ∃ y ∈ E, TP3GEDSd.contactHeight (X x) s a b ≤ F x y))) ∧
      (∀ p ∈ M x, p.1 = 1 → {m | (1,m) ∈ M x} = Laplace.medianSet (X x) hN)) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ M x, (1 < p.1 → M x = {p}) ∧ (p.1 = 1 → ∀ q ∈ M x, q.1 = 1))
```

### huber held all free

The two-face criterion joins strict core and tail geometry, singleton fixed-cutoff slices and almost-everywhere finite uniqueness. [UnivariateML.AE13Huber.all_free](../../lean/UnivariateML/Family/AE13Huber.lean#L1319)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let hN := AE6Counts.expanded_card_pos hw hn
    let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ logLikelihood (X x) p.1 p.2.1 p.2.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let B := fun x ↦ max (Normal.logLik (X x) (Normal.mean (X x)) (Normal.sd (X x) (Normal.mean (X x))))
      (Laplace.logLik (X x) (Laplace.lowerMedian (X x) hN)
        (Laplace.meanAbsDev (X x) (Laplace.lowerMedian (X x) hN)))
    (∀ x, ((∃ p, M x p) ↔
      (∃ i j, x i ≠ x j) ∧ ∃ c > 0, ∃ m s : ℝ, 0 < s ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood (X x) c q.1 q.2) LocationScale.domain (m,s) ∧
        HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood (X x) t q.1 q.2) ''
          LocationScale.domain)) 0 c ∧ B x ≤ L x (c,m,s)) ∧
      ((¬ ∃ p, M x p) ↔
        ((¬ ∃ i j, x i ≠ x j) ∧ ¬ BddAbove (L x '' D)) ∨
        ((∃ i j, x i ≠ x j) ∧ (∀ p ∈ D, L x p < B x) ∧ IsLUB (L x '' D) (B x))) ∧
      (∀ p, M x p →
        (∃ i j, x i ≠ x j ∧ |x i-p.2.1| < p.1*p.2.2 ∧ |x j-p.2.1| < p.1*p.2.2) ∧
        (∃ i, p.1*p.2.2 < |x i-p.2.1|) ∧
        {q ∈ LocationScale.domain | IsMaxOn (fun r : ℝ × ℝ ↦ logLikelihood (X x) p.1 r.1 r.2)
          LocationScale.domain q} = {p.2})) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q)
```

### huber held mu

The held-center criterion joins conditional scale uniqueness, strict core and tail radii and almost-everywhere finite uniqueness. [UnivariateML.AE13Huber.held_mu](../../lean/UnivariateML/Family/AE13Huber.lean#L1024)

```lean
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let X := AE5Lomax.expanded w
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ logLikelihood (X x) p.1 m p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let B := fun x ↦ max (Normal.logLik (X x) m (Normal.sd (X x) m))
      (Laplace.logLik (X x) m (Laplace.meanAbsDev (X x) m))
    (∀ x, ((∃ p, M x p) ↔
      (∃ i, x i ≠ m) ∧ ∃ c > 0, ∃ s > 0,
        IsMaxOn (logLikelihood (X x) c m) (Ioi 0) s ∧
        HasDerivAt (fun t ↦ sSup (logLikelihood (X x) t m '' Ioi 0)) 0 c ∧
        B x ≤ L x (c,s)) ∧
      ((¬ ∃ p, M x p) ↔
        ((∀ i, x i = m) ∧ ¬ BddAbove (L x '' D)) ∨
        ((∃ i, x i ≠ m) ∧ (∀ p ∈ D, L x p < B x) ∧ IsLUB (L x '' D) (B x))) ∧
      ((∃ i, x i ≠ m) → ∀ c > 0, ∃! s, 0 < s ∧
        IsMaxOn (logLikelihood (X x) c m) (Ioi 0) s) ∧
      (∀ p, M x p →
        (∃ i, 0 < |x i-m| ∧ |x i-m| < p.1*p.2) ∧ (∃ i, p.1*p.2 < |x i-m|))) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, M x p → M x q → p = q)
```

### huber held mu+sigma

A finite stationary set, exact normal comparison, equal-radius singleton and almost-everywhere cutoff uniqueness. [UnivariateML.AE13Huber.held_mu_sigma](../../lean/UnivariateML/Family/AE13Huber.lean#L191)

```lean
theorem held_mu_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let L := fun x c ↦ logLikelihood (X x) c m s
    let B := fun x ↦ Normal.logLik (X x) m s
    let M := fun x c ↦ 0 < c ∧ IsMaxOn (L x) (Ioi 0) c
    let R := fun x ↦ {c ∈ Ioi 0 | deriv (L x) c = 0}
    (∀ x, (R x).Finite ∧
      ((∃ c, M x c) ↔ ∃ c ∈ R x, B x ≤ L x c) ∧
      ((¬ ∃ c, M x c) ↔ (∀ c > 0, L x c < B x) ∧ IsLUB (L x '' Ioi 0) (B x)) ∧
      (∀ a b, (∃ r, ∀ j, |(X x j - m) / s| = r) → M x a → M x b → a = b)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ a b, M x a → M x b → a = b) ∧ (∀ c, M x c → B x < L x c))
```

### huber held sigma

The held-scale criterion joins almost-everywhere cutoff uniqueness and normal separation, the full conditional interval, the exact pair and open even-size plateaus. [UnivariateML.AE13Huber.held_sigma](../../lean/UnivariateML/Family/AE13Huber.lean#L543)

```lean
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    let X := AE5Lomax.expanded w
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun x (p : ℝ × ℝ) ↦ logLikelihood (X x) p.1 p.2 s
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let N := fun x ↦ Normal.logLik (X x) (Normal.mean (X x)) s
    let hN := AE6Counts.expanded_card_pos hw hn
    (∀ x, ((∃ p, M x p) ↔ ∃ c > 0, ∃ m,
        IsMaxOn (fun u ↦ L x (c,u)) univ m ∧
        HasDerivAt (fun t ↦ sSup ((fun u ↦ L x (t,u)) '' univ)) 0 c ∧
        N x ≤ L x (c,m)) ∧
      ((¬ ∃ p, M x p) ↔ (∀ p ∈ D, L x p < N x) ∧ IsLUB (L x '' D) (N x)) ∧
      ∀ c > 0, (∃ m, M x (c,m)) →
        {m | M x (c,m)} = {m | Huber.locationScore c (X x) s m = 0} ∧
        ((Huber.erodedMedian c (X x) hN s).Nonempty →
          {m | M x (c,m)} = Huber.erodedMedian c (X x) hN s) ∧
        ∃ a b, a ≤ b ∧ {m | M x (c,m)} = Icc a b ∧
          (a = b ↔ Laplace.upperMedian (X x) hN - Laplace.lowerMedian (X x) hN ≤ 2 * (c*s))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      (∀ p q, M x p → M x q → p.1 = q.1) ∧ (∀ p, M x p → N x < L x p)) ∧
    (∃ c ∈ Ioo (0 : ℝ) (1/2), ∀ p ∈ D,
      IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood separatedPair q.1 q.2 1) D p ↔
        p.1 = c ∧ p.2 ∈ Icc (-10+c) (10-c)) ∧
    (∀ k : ℕ, 0 < k → ∃ V : Set (Fin (k+k) → ℝ), IsOpen V ∧ V.Nonempty ∧ ∀ x ∈ V,
      let L := fun p : ℝ × ℝ ↦ logLikelihood x p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        p.1 < 1/2 ∧ ∀ m ∈ Icc (-s) s, IsMaxOn L D (p.1,m))
```

### sged held all free

At four occupied levels strict power scores separate superunit winners from equal-height unit-shape winners in moving-knot charts. [UnivariateML.AE13SGED.superunit_unit_knot_separation](../../lean/UnivariateML/Family/AE13SGED.lean#L92)

```lean
theorem superunit_unit_knot_separation {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 4 ≤ n) (A : Set Parameter) (hA : IsLocallyClosed A)
    (hpar : ∀ p ∈ A, 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (B : Set (ℝ × ℝ)) (hB : IsLocallyClosed B)
    (hwidth : ∀ ab ∈ B, 0 < ab.1 ∧ 0 < ab.2) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ A, IsMaxOn (fun r ↦ logLik w r x) A p →
      ∀ (j : Fin n), ∀ ab ∈ B,
        IsMaxOn (fun uv : ℝ × ℝ ↦ logLik w (1, x j, uv.1, uv.2) x) B ab →
        logLik w p x ≠ logLik w (1, x j, ab.1, ab.2) x
```

### sged held all free

The exact all-free SGED boundary criterion joins almost-everywhere exclusion of every finite co-winner of a superunit winner. [UnivariateML.AE13SGED.all_free_superunit](../../lean/UnivariateML/Family/AE13SGED.lean#L467)

```lean
theorem all_free_superunit {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let X := AE5Lomax.expanded w
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let L := fun x ↦ SG4Chart.value (X x)
    let B := fun x ↦ sSup (SG4Envelope.faceHeights D C (SG4FreeWidth.face (X x)))
    (∀ x, ((∃ c, (∀ i, X x i = c) ∧ Tendsto (fun u : ℝ ↦ L x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (L x) D p) ∨
      ((∃ i j, x i ≠ x j) ∧ IsLUB (SG4Envelope.faceHeights D C (SG4FreeWidth.face (X x))) (B x) ∧
        ((∃ p ∈ D, IsMaxOn (L x) D p) ↔ ∃ p ∈ D, B x ≤ L x p) ∧
        ((¬ ∃ p ∈ D, IsMaxOn (L x) D p) → IsLUB (L x '' D) (B x) ∧
          ∀ (p : ℕ → SG4Chart.Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (L x ∘ p) atTop (𝓝 (B x)) →
              b ∈ C \ D ∧ SG4FreeWidth.face (X x) b = B x)))) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn (L x) D p → IsMaxOn (L x) D q →
        p.2.2.1 < 1 → p = q)
```

## Checked supporting statements

Deleting zero-count terms preserves the weighted likelihood sum. [UnivariateML.AE13Counts.sum_occupied](../../lean/UnivariateML/Generic/AE13Counts.lean#L15)

```lean
theorem sum_occupied {n : ℕ} (w : Fin n → ℕ) (f : Fin n → ℝ) :
    (∑ i, (w i : ℝ) * f i) =
      ∑ i ∈ Finset.univ.filter (fun i ↦ 0 < w i), (w i : ℝ) * f i
```

The positive-width superunit score is strictly decreasing even across its own join. [UnivariateML.AE13Power.strictAnti_joined_score](../../lean/UnivariateML/Generic/AE13Power.lean#L25)

```lean
theorem strictAnti_joined_score {c a b p : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hp : 1 < p) :
    StrictAnti (fun x : ℝ ↦
      a * (max (c-x) 0) ^ (p-1) - b * (max (x-c) 0) ^ (p-1))
```

Three coordinates remain after deleting one contact on a four-level chart. An injective score and a two-valued score differ at one of them. [UnivariateML.AE13Power.differs_off_contact](../../lean/UnivariateML/Generic/AE13Power.lean#L51)

```lean
theorem differs_off_contact {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {f : ℝ → ℝ} (hf : Function.Injective f)
    (g : Fin n → ℝ) (j : Fin n) (a b : ℝ)
    (hg : ∀ i ≠ j, g i = a ∨ g i = b) : ∃ i ≠ j, f (x i) ≠ g i
```

The derivative of the profiled subunit cost diverges toward the moving knot, with or without other loss on that side. [UnivariateML.AE13Power.subunit_profile_slope](../../lean/UnivariateML/Generic/AE13Power.lean#L79)

```lean
theorem subunit_profile_slope {A k p q : ℝ} (hA : 0 ≤ A) (hk : 0 < k)
    (hp : 0 < p) (hp' : p < 1) (hq : 0 < q) (hq' : q ≤ 1) :
    Tendsto (deriv (fun r : ℝ ↦ (A + k*r^p)^q)) (𝓝[>] 0) atTop
```

Two distinct strict exterior distances cannot both have equal score magnitudes for a fixed subunit exponent and shifted joins. [UnivariateML.AE13Power.subunit_exterior_unique](../../lean/UnivariateML/Generic/AE13Power.lean#L101)

```lean
theorem subunit_exterior_unique {d a b p r s : ℝ} (hd : 0 < d) (ha : 0 < a) (_hb : 0 < b)
    (hp : p < 1) (hr : 0 < r) (hs : 0 < s)
    (h₁ : a*r^(p-1) = b*(r+d)^(p-1)) (h₂ : a*s^(p-1) = b*(s+d)^(p-1)) :
    r = s
```

