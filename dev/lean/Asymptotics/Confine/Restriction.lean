module

public import Asymptotics.Basic.ExtendedArgmax
public import Asymptotics.Confine.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.ENNRealLogExp

set_option linter.style.header false

/-!
# Restriction of an extended likelihood to a compact comparison set

Exterior separation is stated simultaneously for all candidates.
A witness may depend on the exterior candidate. This permits both a
fixed benchmark and interpolation back to the boundary of a local set.

## Deviations

The probability results require a gap on events whose probabilities
tend to one. The estimator need not maximize on exceptional samples.
They do not give almost sure eventual attainment.
-/

public section

open Filter Topology MeasureTheory Set
open scoped ENNReal

namespace Asymptotics

variable {Ω Θ : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Total criterion advantage over each exterior trial, in units of n.
The good event does not depend on the choice of near maximizer. -/
@[expose] def ExteriorGap (P : Measure Ω) (L : ℕ → Ω → Θ → EReal)
    (S K : Set Θ) (δ : ℝ) : Prop :=
  ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n ω, ω ∈ G n → ∀ x ∈ S \ K, ∃ y ∈ K, L n ω x + (((n : ℝ)*δ : ℝ) : EReal) < L n ω y

/-- Restrict one ambient gap to any slice that reaches the comparison
benchmark. The recovery trials may depend on the data. -/
theorem exteriorGap_of_benchmark {L : ℕ → Ω → Θ → EReal} {B K S : Set Θ}
    {δ : ℝ} (hS : S ⊆ B) {b : ℕ → Ω → EReal} {G : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hbound : ∀ n ω, ω ∈ G n → (⨆ x : (B \ K : Set Θ), L n ω x) < b n ω)
    (hgap : ∀ n ω, ω ∈ G n → ∀ x ∈ B \ K,
      L n ω x + (((n : ℝ) * δ : ℝ) : EReal) < b n ω)
    (hbench : ∀ n ω, ω ∈ G n → b n ω ≤ ⨆ x : S, L n ω x) :
    ExteriorGap P L S (K ∩ S) δ :=
  ⟨G, hG, fun n ω hw ↦ restrict_exterior hS (hbound n ω hw)
    (hbench n ω hw) (hgap n ω hw)⟩

/-- The same events as the historical Frechet extended likelihood
definitions, for arbitrary data types and random criteria. -/
@[expose] def NearMaximum [MeasurableSpace Θ] (P : Measure Ω) (f : ℕ → Ω → Θ → EReal)
    (D : Set Θ) (m : EstimatorSequence Ω Θ) (r : ℕ → Ω → ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧ ∀ q ∈ D,
    f n ω q ≤ f n ω (m.estimate n ω) + (r n ω : EReal))}) atTop (𝓝 0)

@[expose] def ExactMaximum [MeasurableSpace Θ] (P : Measure Ω) (f : ℕ → Ω → Θ → EReal)
    (D : Set Θ) (m : EstimatorSequence Ω Θ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
    IsMaxOn (f n ω) D (m.estimate n ω))}) atTop (𝓝 0)

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} {s : IIDSample P ν} {D K : Set Θ}
  {L : X → Θ → EReal} {δ : ℝ}

/-- Reuse the capped extended-log contrast from the existing
confinement library with a finite true likelihood as benchmark. -/
theorem Excludes.benchmark [IsProbabilityMeasure P] {t : X → ℝ} {p : Θ}
    (he : Excludes P (extendedMeanGap s t L) D δ)
    (hd : 0 ≤ δ) (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ x ∈ D, extendedTotal s L n ω x + (((n:ℝ)*δ:ℝ):EReal) <
        extendedTotal s L n ω p := by
  obtain ⟨G,hG,h⟩ := he
  let T := {ω | ∀ i, L (s.obs i ω) p = (t (s.obs i ω) : EReal)}
  have hT : P Tᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have ha := ht
    rw [← (s.law i).map_eq] at ha
    exact ae_of_ae_map (s.law i).aemeasurable ha
  refine ⟨fun n ↦ if 0 < n then G n ∩ T else ∅, ?_, ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [ite_eq_left hn, compl_inter]
    exact (measure_union_le _ _).trans_eq (by rw [hT,add_zero])
  intro n ω hw x hx
  change ω ∈ (if 0 < n then G n ∩ T else ∅) at hw
  split_ifs at hw with hn
  · rw [extendedTotal,extendedTotal]
    have ht' : ∀ i, L (s.obs i ω) p = (t (s.obs i ω) : EReal) := hw.2
    have heq : ∑ i ∈ Finset.range n, L (s.obs i ω) p =
        ((∑ i ∈ Finset.range n, t (s.obs i ω) : ℝ) : EReal) := by
      simp_rw [ht']
      exact (map_sum Real.toERealAddHom (fun i ↦ t (s.obs i ω)) (Finset.range n)).symm
    rw [heq]
    exact lt_of_not_ge fun hfit ↦ (h n ω hw.1 x hx).not_ge
      (extendedMeanGap_le_of_competitive s hn hd hfit)
  · exact False.elim hw

theorem Excludes.exteriorGap [IsProbabilityMeasure P] {t : X → ℝ} {p : Θ}
    (he : Excludes P (extendedMeanGap s t L) (D \ K) δ)
    (hd : 0 ≤ δ) (hp : p ∈ K) (ht : ∀ᵐ x ∂ν, L x p = (t x : EReal)) :
    ExteriorGap P (extendedTotal s L) D K δ := by
  obtain ⟨G,hG,h⟩ := he.benchmark hd ht
  exact ⟨G,hG,fun n ω hw x hx ↦ ⟨p,hp,h n ω hw x hx⟩⟩

variable [MeasurableSpace Θ] {m : EstimatorSequence Ω Θ} {f : ℕ → Ω → Θ → EReal}

/-- Changing observations on a single null set preserves near optimality
without requiring a measurable supremum over the parameter set. -/
theorem NearMaximum.congr_ae {g : ℕ → Ω → Θ → EReal} {r : ℕ → Ω → ℝ}
    (hm : NearMaximum P f D m r) (he : ∀ᵐ ω ∂P, ∀ n, f n ω = g n ω) :
    NearMaximum P g D m r := by
  unfold NearMaximum at *
  apply hm.congr'
  refine Eventually.of_forall fun n ↦ measure_congr ?_
  filter_upwards [he] with ω hw
  simp only [hw n]

theorem ExactMaximum.congr_ae {g : ℕ → Ω → Θ → EReal}
    (hm : ExactMaximum P f D m) (he : ∀ᵐ ω ∂P, ∀ n, f n ω = g n ω) :
    ExactMaximum P g D m := by
  unfold ExactMaximum at *
  apply hm.congr'
  refine Eventually.of_forall fun n ↦ measure_congr ?_
  filter_upwards [he] with ω hw
  simp only [hw n]

/-- A global near fit is also a compact near fit with the same slack.
Only the probability of exceeding the exterior margin matters. -/
theorem ExteriorGap.restrict_near (hg : ExteriorGap P f D K δ)
    (hK : K ⊆ D) {r : ℕ → Ω → ℝ}
    (hr : Tendsto (fun n : ℕ ↦ P {ω | (n : ℝ)*δ < r n ω}) atTop (𝓝 0))
    (hm : NearMaximum P f D m r) :
    NearMaximum P f K m r := by
  obtain ⟨G,hG,h⟩ := hg
  let A (n : ℕ) (ω : Ω) := m.estimate n ω ∈ D ∧ ∀ x ∈ D,
    f n ω x ≤ f n ω (m.estimate n ω) + (r n ω : EReal)
  have ha : Tendsto (fun n ↦ P {ω | ¬ A n ω}) atTop (𝓝 0) := hm
  have hlim := (ha.add hG).add hr
  simp only [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine le_trans (measure_mono ?_) ((measure_union_le _ _).trans
    (add_le_add (measure_union_le {ω | ¬ A n ω} (G n)ᶜ) le_rfl))
  intro ω hω
  by_contra hbad
  have hw : A n ω := Classical.byContradiction fun hn ↦ hbad (Or.inl (Or.inl hn))
  have hwG : ω ∈ G n := Classical.byContradiction fun hn ↦ hbad (Or.inl (Or.inr hn))
  have hwδ : r n ω ≤ (n : ℝ)*δ := le_of_not_gt fun hn ↦ hbad (Or.inr hn)
  apply hω
  refine ⟨?_, fun q hq ↦ hw.2 q (hK hq)⟩
  by_contra hn
  obtain ⟨y, hy, hlt⟩ := h n ω hwG _ ⟨hw.1, hn⟩
  exact hlt.not_ge ((hw.2 y (hK hy)).trans (add_le_add le_rfl (EReal.coe_le_coe_iff.mpr hwδ)))

/-- A total error tending to zero also meets the margin condition. -/
theorem ExteriorGap.restrict (hg : ExteriorGap P f D K δ)
    (hd : 0 < δ) (hK : K ⊆ D) {r : ℕ → Ω → ℝ}
    (hr : TendstoInMeasure P r atTop (fun _ ↦ 0))
    (hm : NearMaximum P f D m r) :
    NearMaximum P f K m r := by
  apply hg.restrict_near hK _ hm
  rw [tendstoInMeasure_iff_dist] at hr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hr δ hd)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_ge_atTop (1 : ℕ)] with n hn
  apply measure_mono
  intro ω hω
  rw [mem_ofPred_eq, Real.dist_eq, sub_zero]
  exact (le_mul_of_one_le_left hd.le (by exact_mod_cast hn : (1:ℝ) ≤ n)).trans
    (le_trans (le_of_lt hω) (le_abs_self _))

/-- Compact exact selectors are global on the same good events. -/
theorem ExteriorGap.global_of_compact (hg : ExteriorGap P f D K δ)
    (hd : 0 ≤ δ) (hK : K ⊆ D) (hm : ExactMaximum P f K m) :
    ExactMaximum P f D m := by
  obtain ⟨G,hG,h⟩ := hg
  let A (n : ℕ) (ω : Ω) := m.estimate n ω ∈ K ∧
    IsMaxOn (f n ω) K (m.estimate n ω)
  have ha : Tendsto (fun n ↦ P {ω | ¬ A n ω}) atTop (𝓝 0) := hm
  have hlim := ha.add hG
  simp only [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_contra hbad
  have hw : A n ω := Classical.byContradiction fun hn ↦ hbad (Or.inl hn)
  have hwG : ω ∈ G n := Classical.byContradiction fun hn ↦ hbad (Or.inr hn)
  apply hω
  apply (isMaxOn_iff_of_exterior (f := f n ω) hK _ _).mpr hw
  intro x hx
  obtain ⟨y,hy,hlt⟩ := h n ω hwG x hx
  exact ⟨y,hy,lt_of_le_of_lt (le_add_of_nonneg_right
    (EReal.coe_nonneg.mpr (mul_nonneg (Nat.cast_nonneg n) hd))) hlt⟩


section Selection

variable [TopologicalSpace Θ] [PolishSpace Θ] [BorelSpace Θ]

/-- Joint upper semicontinuity on the compact comparison set suffices
for measurable global attainment with probability tending to one. -/
theorem ExteriorGap.exists_exact (s : IIDSample P ν) [TopologicalSpace X]
    [SecondCountableTopology X] [OpensMeasurableSpace X]
    (hg : ExteriorGap P (extendedTotal s L) D K δ) (hd : 0 ≤ δ)
    (hK : K ⊆ D) (hc : IsCompact K) (hne : K.Nonempty)
    (hu : ∀ n, UpperSemicontinuousOn
      (fun z : (Fin n → X) × Θ ↦ ∑ i, L (z.1 i) z.2) (univ ×ˢ K)) :
    ∃ m, ExactMaximum P (extendedTotal s L) D m := by
  obtain ⟨m,hm⟩ := s.exists_extended_compact_fit (L:=L) (K:=K)
    (fun n ↦ exists_measurable_extended_argmax (F:=fun d : Fin n → X ↦
      fun q ↦ ∑ i, L (d i) q) hc hne (hu n))
  refine ⟨m,hg.global_of_compact hd hK ?_⟩
  exact tendsto_const_nhds.congr' (Eventually.of_forall fun n ↦
    (show P {ω | ¬ (m.estimate n ω ∈ K ∧
      IsMaxOn (extendedTotal s L n ω) K (m.estimate n ω))} = 0 from hm n).symm)

omit [MeasurableSpace X] [MeasurableSpace Θ] [PolishSpace Θ] [BorelSpace Θ] in
/-- A continuous density may vanish. Taking the extended logarithm
after multiplication avoids continuity assumptions on real log scores. -/
theorem usc_extended_total [TopologicalSpace X]
    {g : X × Θ → ℝ} (h : ContinuousOn g (univ ×ˢ K))
    (he : ∀ x q, L x q = ENNReal.log (ENNReal.ofReal (g (x, q)))) :
    ∀ n, UpperSemicontinuousOn
      (fun z : (Fin n → X) × Θ ↦ ∑ i, L (z.1 i) z.2) (univ ×ˢ K) := by
  intro n
  let a (i : Fin n) (z : (Fin n → X) × Θ) := g (z.1 i,z.2)
  have ha (i : Fin n) : ContinuousOn (a i) (univ ×ˢ K) :=
    h.comp (by fun_prop : ContinuousOn (fun z : (Fin n → X) × Θ ↦ (z.1 i,z.2)) _)
      (fun _ hz ↦ ⟨trivial,hz.2⟩)
  have hf (I : Finset (Fin n)) (z : (Fin n → X) × Θ) :
      ∑ i ∈ I, L (z.1 i) z.2 = ENNReal.log (∏ i ∈ I, ENNReal.ofReal (a i z)) := by
    induction I using Finset.induction_on with
    | empty => simp
    | @insert i I hi ih =>
      rw [Finset.sum_insert hi,Finset.prod_insert hi,ENNReal.log_mul_add,ih,he]
  simp_rw [hf]
  apply ContinuousOn.upperSemicontinuousOn
  apply ENNReal.continuous_log.comp_continuousOn
  have hp (I : Finset (Fin n)) :
      ContinuousOn (fun z ↦ ∏ i ∈ I, ENNReal.ofReal (a i z)) (univ ×ˢ K) := by
    induction I using Finset.induction_on with
    | empty => simp only [Finset.prod_empty]; exact continuousOn_const
    | @insert i I hi ih =>
      simp_rw [Finset.prod_insert hi]
      exact (ENNReal.continuous_ofReal.comp_continuousOn (ha i)).ennreal_mul ih
        (fun _ _ ↦ .inr (ENNReal.prod_ne_top fun _ _ ↦ ENNReal.ofReal_ne_top))
        (fun _ _ ↦ .inr ENNReal.ofReal_ne_top)
  exact hp _

theorem ExteriorGap.exists_exact_density (s : IIDSample P ν) [TopologicalSpace X]
    [SecondCountableTopology X] [OpensMeasurableSpace X]
    (hg : ExteriorGap P (extendedTotal s L) D K δ) (hd : 0 ≤ δ)
    (hK : K ⊆ D) (hc : IsCompact K) (hne : K.Nonempty)
    {g : X × Θ → ℝ} (h : ContinuousOn g (univ ×ˢ K))
    (he : ∀ x q, L x q = ENNReal.log (ENNReal.ofReal (g (x, q)))) :
    ∃ m, ExactMaximum P (extendedTotal s L) D m :=
  hg.exists_exact s hd hK hc hne (usc_extended_total h he)

/-- A data-only rule, defined on every finite sample, including samples
for which a maximum does not exist. Whenever a maximum exists the
selected point is one. The cover and the selection do not use the law. -/
theorem exists_density_rule [TopologicalSpace X] [SecondCountableTopology X]
    [OpensMeasurableSpace X] (hD : IsSigmaCompact D) (hne : D.Nonempty)
    {g : X × Θ → ℝ} (h : ∀ K ⊆ D, IsCompact K → K.Nonempty → ContinuousOn g (univ ×ˢ K))
    (he : ∀ x q, L x q = ENNReal.log (ENNReal.ofReal (g (x, q)))) :
    ∃ a : (n : ℕ) → (Fin n → X) → Θ, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ D ∧ ((∃ q ∈ D, IsMaxOn (fun z ↦ ∑ i, L (x i) z) D q) →
        IsMaxOn (fun z ↦ ∑ i, L (x i) z) D (a n x)) := by
  have hex (n : ℕ) := exists_measurable_argmax_when_attained (F:=fun x : Fin n → X ↦
    fun z ↦ ∑ i, L (x i) z) hD hne fun K hK hc hn ↦ usc_extended_total (h K hK hc hn) he n
  choose a ha hmax using hex
  exact ⟨a,fun n ↦ ⟨ha n,hmax n⟩⟩

end Selection

end Asymptotics

end
