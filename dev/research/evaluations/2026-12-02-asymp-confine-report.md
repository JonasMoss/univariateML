# TASK-650 — consistency by confinement, then compact Wald

2026-12-02 · `codex/asymp-confine` · working-copy report (no commit)

## Result

Four new modules, all checked without `sorry`, `admit`, added axioms or
`native_decide`:

| Module | Responsibility |
|---|---|
| `Asymptotics/Confine/Basic.lean` | Uniform-exclusion events, finite covers, one-observation and extended-log envelopes, compact Wald, near-maximizer consistency |
| `Asymptotics/Confine/Blocks.lean` | Positive-margin disjoint-block envelopes, cyclic prefix bound, mixed block sizes, truncated extended-log route |
| `Asymptotics/Confine/SkewNormal.lean` | Re-derivation of centred skew-normal consistency at normal symmetry |
| `Asymptotics/Confine/GPD.lean` | Re-derivation of joint GPD consistency with held threshold, using its existing square-root ratio contrast |

The core abstraction is **uniform exclusion with a fixed positive margin per
observation**. The event need not be a measurable uncountable parameter
supremum: an observable envelope supplies a null-measurable good event, and
the uniformly quantified bounds hold on an additional common full-measure
set. The outer failure measure suffices. Finite unions take the minimum of
the margins. `Excludes.confines` states that *all* parameters competitive
within that margin lie in the deterministic confining set on the same event.
In particular any approximation with slack tending to zero in probability
is eventually confined in probability.

No compactification is required to prove confinement. Compact separation
is a second, independent finite-cover argument, on the compact subset away
from the truth. For continuous parameter sections the existing
`exists_integrable_neighborhood_envelope` from Wald/BlocksEnvelope is reused
on the local domain. A direct `WaldCondition` instance would require
pointwise bounds on every parameter of an ambient normed space and is not
a natural fit for an arbitrary compact subtype with a.e. bounds. The new
finite-cover theorem uses the same argument on a compact subset without
requiring that embedding. The upper-semicontinuous variant uses the same
dominated-convergence construction with explicit measurable neighborhood
suprema. See the precise measurability qualification below.

Block envelopes are **uniform per-observation** separation, not just a
strict comparison of totals. Following Wald/Blocks, for each residue
class the prefix length is between k and 2k−1. Cycling the k-observation
block around that prefix bounds every parameter uniformly; the rest uses
the existing disjoint-block SLLN. The new proof uses a measurable witness
for the prefix plus actual block envelopes, so needs no continuity or
parameter-supremum measurability on an escape region. The block truth
integral is proved to equal k times the one-observation integral, rather
than assumed. Different escape regions can use different positive block
sizes. These bounds are valid at every sufficiently large sample size,
not just multiples of the block size.

For a moving-support model, a finite integrable upper truncation is
sufficient. The extended real likelihood is retained for evaluating
competitiveness: a sum equal to minus infinity cannot beat a finite truth.
The real contrast caps its gap there at one; all exclusion margins are
then capped at one half. An actual extended likelihood comparison with
nonnegative mean slack implies the comparison required by the assembly.
The block version accepts a block envelope of a real pointwise upper
truncation; the domination transfer is also available independently.

## Generic statements (copied from the new Lean files)

All are in namespace `Asymptotics`; the section variables for the following
statements are `{Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
{P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}`, with locally
shadowed types where present. Statements omit proof bodies only.


```lean
def Excludes (P : Measure Ω) (C : ℕ → Ω → Θ → ℝ)
    (S : Set Θ) (δ : ℝ) : Prop :=
  ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n ω, ω ∈ G n → ∀ θ ∈ S, δ < C n ω θ
```

```lean
def meanGap (sample : IIDSample P ν)
    (L : X → Θ → ℝ) (truth : Θ) (n : ℕ) (ω : Ω) (θ : Θ) : ℝ :=
  empiricalMean sample (fun x ↦ L x truth) n ω -
  empiricalMean sample (fun x ↦ L x θ) n ω
```

```lean
def extendedMeanGap (sample : IIDSample P ν)
    (t : X → ℝ) (L : X → Θ → EReal) (n : ℕ) (ω : Ω) (θ : Θ) : ℝ :=
  let sum := ∑ i ∈ Finset.range n, L (sample.obs i ω) θ
  if sum = ⊥ then 1 else if sum = ⊤ then 0 else
    empiricalMean sample t n ω - (n:ℝ)⁻¹ * sum.toReal
```
### Confinement and the uniform event

```lean
theorem excludes_finite {ι : Type*} (F : Finset ι) {C : ℕ → Ω → Θ → ℝ}
    (S : ι → Set Θ) (h : ∀ i ∈ F, ∃ δ > 0, Excludes P C (S i) δ) :
    ∃ δ > 0, Excludes P C (⋃ i ∈ F, S i) δ
```

```lean
theorem excludes_of_envelope (sample : IIDSample P ν) {L : X → Θ → ℝ}
    {truth : Θ} {S : Set Θ} {g : X → ℝ}
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ g x)
    (hgap : (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ
```

```lean
theorem confines_of_envelopes {ι : Type*} (sample : IIDSample P ν)
    {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (h : ∀ i ∈ F, ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ S i, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ
```

```lean
theorem Excludes.confines {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {δ : ℝ}
    (h : Excludes P C (domain \ K) δ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ θ ∈ domain, C n ω θ ≤ δ → θ ∈ K
```

```lean
theorem excludes_of_mean_bound (sample : IIDSample P ν) {C : ℕ → Ω → Θ → ℝ}
    {S : Set Θ} {t g : X → ℝ}
    (ht : Measurable t) (hti : Integrable t ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hgap : (∫ x, g x ∂ν) < ∫ x, t x ∂ν)
    (H : ℕ → Set Ω) (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0))
    (hb : ∀ n ω, ω ∈ H n → ∀ θ ∈ S,
      empiricalMean sample t n ω - empiricalMean sample g n ω ≤ C n ω θ) :
    ∃ δ > 0, Excludes P C S δ
```
### Extended logs and upper truncations

```lean
theorem Excludes.extended_of_dom (sample : IIDSample P ν)
    {t : X → ℝ} {R : X → Θ → ℝ} {L : X → Θ → EReal} {S : Set Θ}
    {d : ℝ}
    (h : Excludes P (fun n ω θ ↦ empiricalMean sample t n ω -
      empiricalMean sample (fun x ↦ R x θ) n ω) S d)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (R x θ : EReal)) :
    Excludes P (extendedMeanGap sample t L) S (min d (1/2))
```

```lean
theorem confines_of_extended_envelopes {ι : Type*} (sample : IIDSample P ν)
    {t : X → ℝ} {L : X → Θ → EReal} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable t) (hti : Integrable t ν)
    (h : ∀ i ∈ F, ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ S i, L x θ ≤ (g x : EReal)) ∧
      (∫ x, g x ∂ν) < ∫ x, t x ∂ν) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample t L) (domain \ K) δ
```

```lean
theorem extendedMeanGap_le_of_competitive (sample : IIDSample P ν)
    {t : X → ℝ} {L : X → Θ → EReal} {n : ℕ} (hn : 0 < n)
    {ω : Ω} {θ : Θ} {slack : ℝ} (hs : 0 ≤ slack)
    (hfit : ((∑ i ∈ Finset.range n, t (sample.obs i ω)) : ℝ) ≤
      (∑ i ∈ Finset.range n, L (sample.obs i ω) θ) + ((n : ℝ) * slack : ℝ)) :
    extendedMeanGap sample t L n ω θ ≤ slack
```
### Block envelopes

```lean
theorem excludes_of_block_envelope {Θ : Type*}
    (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {L : X → Θ → ℝ} {truth : Θ} {S : Set Θ} {g : (Fin k → X) → ℝ}
    (ht : Measurable (fun x ↦ L x truth))
    (hti : Integrable (fun x ↦ L x truth) ν)
    (hg : Measurable g) (hgi : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hb : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ S, finLogLikelihood L x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      (k:ℝ) * ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ
```

```lean
theorem confines_of_block_envelopes {Θ ι : Type*} (sample : IIDSample P ν)
    {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (h : ∀ i ∈ F, ∃ k : ℕ, 0 < k ∧ ∃ g : (Fin k → X) → ℝ,
      Measurable g ∧ Integrable g (Measure.pi fun _ : Fin k ↦ ν) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
        ∀ θ ∈ S i, finLogLikelihood L x θ ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
        (k:ℝ) * ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ
```

```lean
theorem excludes_of_truncated_block_envelope {Θ : Type*}
    (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {R : X → Θ → ℝ} {L : X → Θ → EReal} {truth : Θ} {S : Set Θ}
    {g : (Fin k → X) → ℝ}
    (ht : Measurable (fun x ↦ R x truth))
    (hti : Integrable (fun x ↦ R x truth) ν)
    (hdom : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (R x θ : EReal))
    (hg : Measurable g) (hgi : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hb : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ S, finLogLikelihood R x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      (k:ℝ) * ∫ x, R x truth ∂ν) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample (fun x ↦ R x truth) L) S δ
```
### Compact Wald

```lean
theorem compact_excludes {Θ : Type*} [TopologicalSpace Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hsep : ∀ z ∈ A, ∃ (U : Set Θ) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ
```

```lean
theorem compact_excludes_of_continuous {Θ : Type*} [TopologicalSpace Θ]
    [SecondCountableTopology Θ] [FirstCountableTopology Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : truth ∉ A)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hm : ∀ θ ∈ K, Measurable (fun x ↦ L x θ))
    (hi : ∀ θ ∈ K, Integrable (fun x ↦ L x θ) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    (hu : ∀ z ∈ K, ∃ (W : Set Θ) (upper : X → ℝ), IsOpen W ∧ z ∈ W ∧
      Integrable upper ν ∧ (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ W, L x θ ≤ upper x))
    (hg : ∀ θ ∈ K, θ ≠ truth → (∫ x, L x θ ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ
```

```lean
theorem compact_excludes_of_usc {Θ : Type*} [TopologicalSpace Θ]
    [FirstCountableTopology Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : truth ∉ A)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hm : ∀ θ ∈ K, Measurable (fun x ↦ L x θ))
    (hi : ∀ θ ∈ K, Integrable (fun x ↦ L x θ) ν)
    (hc : ∀ x, UpperSemicontinuousOn (L x) K)
    (hSup : ∀ U : Set Θ, IsOpen U →
      Measurable (fun x ↦ ⨆ θ : (K ∩ U : Set Θ), (L x θ : EReal)))
    (hu : ∀ z ∈ K, ∃ (W : Set Θ) (upper : X → ℝ), IsOpen W ∧ z ∈ W ∧
      Integrable upper ν ∧ (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ W, L x θ ≤ upper x))
    (hg : ∀ θ ∈ K, θ ≠ truth → (∫ x, L x θ ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ
```
### Assembly (chart and ordinary coordinates)

```lean
theorem consistent_of_positive_excludes_chart {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {truth : E}
    (m : EstimatorSequence Ω E) (chart : E → Θ) (report : Θ → E) {slack : ℕ → Ω → ℝ}
    (hconf : ∃ δ > 0, Excludes P C (domain \ K) δ)
    (hcompact : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P C
      (K ∩ {θ | ε ≤ dist (report θ) truth}) δ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (chart (m.estimate n ω) ∈ domain ∧
      report (chart (m.estimate n ω)) = m.estimate n ω ∧
      C n ω (chart (m.estimate n ω)) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate truth
```

```lean
theorem consistent_confined {Θ : Type*} [NormedAddCommGroup Θ] [NormedSpace ℝ Θ]
    [MeasurableSpace Θ] [BorelSpace Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (hK : IsCompact K)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ)
    (hsep : ∀ z ∈ K, z ≠ truth → ∃ (U : Set Θ) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν)
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      empiricalMean sample (fun x ↦ L x truth) n ω ≤
      empiricalMean sample (fun x ↦ L x (m.estimate n ω)) n ω + slack n ω)})
      atTop (𝓝 0)) : Consistent P m.estimate truth
```

## Validation re-derivations

### Skew-normal


```lean
theorem consistent_via_confinement {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate truth
```

The existing nuisance/shape arguments and `competitive_confinement` are
used as established family facts. Their exact competitiveness premise
gives `Excludes … 0`; the fixed-margin chart assembly accepts slack zero.
For the compact stage, `rectangle_compact`, `rectangle_subset`,
`directLogDensity_upper`, measurability, integrability, continuity,
and `direct_expected_gap` are the only family-specific analytic facts.
The reported-coordinate distance uses `continuous_toCentered`, and the
fit-event conversion uses `toDirect_mem` and `toCentered_toDirect`.
The old `compact_wald_separation` and `consistent` theorems are **not**
called. No new family-specific integrability, identity or KL gap is assumed.

Line counts (physical Lean declaration lines, excluding surrounding
docstrings and blank separators; includes statement):

| Part | Original | New |
|---|---:|---:|
| nuisance_confinement | 74 | reused |
| shape_confinement | 79 | reused |
| competitive_confinement | 61 | reused |
| compact_wald_separation + consistent | 86 + 54 = 140 | 57 |
| Total across these five declarations / replacement | 354 | 271 (214 reused + 57 new) |

The assembly and compact stage are reduced by 83 lines (59%). The family’s
existing confinement derivation is not copied or replaced. The new
statement has exactly the old maximizing-in-probability premise; no
claim is made that the old exact confinement lemma alone proves an
approximate-fit positive margin.

### Generalized Pareto


```lean
theorem global_consistency_via_confinement {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) : Consistent P m.estimate (unchart 1 α)
```

The original `global_compact_containment`, `compact_sqrt_separation`,
and `global_sqrt_ratio_sum` supply the family facts. The former confines
the given global-fit sequence almost surely eventually; this is converted
to confinement in probability by the generic null-event lemma.
The compact contrast is the square-root density ratio, with the truth
section explicitly set to the constant one. Neighborhoods for nontruth
points are intersected with the complement of the truth singleton. The
actual product-likelihood maximization gives a mean square-root contrast
at least one on the full-measure support event. This makes the real
contrast comparison legitimate despite support changes. The new
theorem never calls `global_consistency_pending`. It needs only α > 1
(the old α < 2 premise was not used in its consistency proof).

The original final assembly is 62 declaration lines; the new version is
81 (including the statement). Thus this is a reuse/validation success,
not a line-count improvement: the original already used a short
almost-sure finite-cover proof, whereas the new proof explicitly
converts containment and fit events to the probability interface. The
large existing GPD family-specific envelope and escape facts are unchanged.

## Limitations and open items

* No named unfinished lemmas and no new family-specific analytic claims
  left as hypotheses in either validation. All four new modules compile.
* For real-valued upper-semicontinuous parameter sections, the compact
  constructor explicitly requires measurability of the supremum over
  `K ∩ U` for open U, and integrability of the point log densities.
  Separate observation measurability and USC alone do not imply this
  supremum measurability (the countable-dense-set argument in Wald applies
  to lower semicontinuity). The continuous variant proves measurability
  by the existing theorem and needs no such extra premise. A general
  measurable-projection/analytic-set route for arbitrary jointly
  measurable USC models is not formalized here. For moving support or
  expectation −∞ on the compact part, establish the local real
  upper-envelope gap directly or use a valid real contrast, as in GPD.
* Extended-real escape envelopes are handled via any integrable real
  upper truncation with a strict expected gap, as permitted by the
  LLN-friendly formulation; the theorem does not itself manufacture such
  a truncation from an extended Lebesgue integral comparison.
  For blocks, the extended-log variant uses a block envelope of a real
  pointwise upper truncation, not a bare extended-real block sum with no
  such truncation. These qualifications are explicit in the statements.
* Positive-margin confinement for approximate skew-normal fits would
  require strengthening the existing exact-competitiveness nuisance and
  shape inequalities. The validation is the requested exact-fit theorem;
  the general near-fit theorem does not silently assume that strengthening.
  GPD validation likewise uses the established exact global fit facts.
* No changes to the coverage inventory, old family proofs, or root import
  file remain; the coordinator can add the four imports when integrating.

## Checks and resource use

Every individual check was run from `dev/lean/` with
`/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>`,
sequentially. Final individual checks on the final sources:

| Module | Wall time | Maximum RSS (KB) | Result |
|---|---:|---:|---|
| Confine/Basic.lean | 1.82 s | 1,717,396 | pass |
| Confine/Blocks.lean | 1.85 s | 1,719,332 | pass |
| Confine/SkewNormal.lean | 1.62 s | 1,696,772 | pass |
| Confine/GPD.lean | 1.79 s | 1,688,512 | pass |

Blocks was the slowest final individual module and had the highest final
individual RSS (about 1.64 GiB). During iteration, a failed Basic check
took 8.23 s / 1,752,912 KB; the initial combined-file checks reached
1,761,968 KB. The first full build (63.69 s, 2,183,500 KB) exposed a
GPD goal-order/measurability issue which was corrected. It also built
previously missing cached Endpoint modules; Mathlib was not rebuilt.

With the four new imports temporarily appended to `Asymptotics.lean`:

```text
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
Build completed successfully (8636 jobs).
12.53 s 1540228 KB
```

That build compiled all four final new modules (Basic 2.0 s, Blocks
2.1 s, GPD 1.3 s, SkewNormal 1.5 s; root 1.1 s). After the individual
checks the final repeat of the required command also completed
successfully (8636 jobs), in 2.83 s / 895,948 KB. No new-module warnings
were reported in the final build; pre-existing warnings elsewhere were
replayed. The largest observed RSS across the job was 2,183,500 KB
during the initial full build.

All temporary import lines have been removed. The required
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero. There were
no git-writing commands, board edits, non-Lean builds or Mathlib updates.
