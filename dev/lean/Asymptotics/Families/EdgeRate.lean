module

public import Asymptotics.Families.EdgeConsistency
public import Asymptotics.Families.BroadCompetitive
public import Asymptotics.Basic.ScalarScore

set_option linter.style.header false

/-! # Scaled tightness of competitive held-shape fits

Physical consistency puts a chosen fit inside each fixed neighborhood.
To use a path-dependent Taylor radius, take the union over late sample
sizes of escaping fits in a shrinking neighborhood. The resulting events
decrease to a null set. The count margin and the score bound are enforced
outside measurable covers of their exceptional sets.

## Deviations

The fit must be measurable up to null sets and competitive with truth
with probability tending to one. Physical consistency and a local broad
expansion are inputs. No measurability of a random Taylor radius is used.
-/

public section

open Real MeasureTheory Filter Topology Set
open scoped ENNReal
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem shrink_window {E : ℕ → ℝ → Set Ω}
    (hm : ∀ n r, NullMeasurableSet (E n r) P) (hmono : ∀ n, Monotone (E n))
    (h : ∀ᵐ ω ∂P, ∃ r > 0, ∀ᶠ n in atTop, ω ∉ E n r)
    {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ r > 0, ∀ᶠ n in atTop, P (E n r) ≤ η := by
  let a (k : ℕ) := 1 / ((k : ℝ) + 1)
  have ha : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have ham : Antitone a := by
    intro i j hij
    exact one_div_le_one_div_of_le (by positivity) (by gcongr)
  let U (k : ℕ) := ⋃ n ≥ k, E n (a k)
  have hU (k : ℕ) : NullMeasurableSet (U k) P :=
    NullMeasurableSet.iUnion fun n ↦ NullMeasurableSet.iUnion fun _ ↦ hm n _
  have hUm : Antitone U := by
    intro i j hij ω hω
    obtain ⟨n, hn, hw⟩ := mem_iUnion₂.mp hω
    exact mem_iUnion₂.mpr ⟨n, hij.trans hn, hmono n (ham hij) hw⟩
  have hz : P (⋂ k, U k) = 0 := by
    apply measure_eq_zero_iff_ae_notMem.mpr
    filter_upwards [h] with ω hw hω
    obtain ⟨r, hr, hn⟩ := hw
    obtain ⟨k, hk⟩ := eventually_atTop.1 (hn.and (ha.eventually (gt_mem_nhds hr)))
    obtain ⟨n, hn', hw'⟩ := mem_iUnion₂.mp (mem_iInter.mp hω k)
    exact (hk n hn').1 (hmono n (hk k le_rfl).2.le hw')
  have ht := tendsto_measure_iInter_atTop hU hUm ⟨0, measure_ne_top _ _⟩
  rw [hz] at ht
  obtain ⟨k, hk⟩ := (ht.eventually (gt_mem_nhds hη)).exists
  refine ⟨a k, by unfold a; positivity, ?_⟩
  filter_upwards [eventually_ge_atTop k] with n hn
  exact (measure_mono (subset_iUnion₂ n hn)).trans hk.le

variable {ν : Measure ℝ} {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {v c I : ℝ}

omit [IsProbabilityMeasure P] in
private theorem score_coord (s : IIDSample P ν) (f : ℝ → ℝ) (n : ℕ) (ω : Ω) :
    |(∑ i : Fin n, f (s.obs i ω)) / sqrt n| ≤ ‖normalizedScore s (scalarScore f) n ω‖ := by
  refine le_trans ?_ (PiLp.norm_apply_le _ 0)
  rw [Real.norm_eq_abs, normalizedScore, PiLp.smul_apply, smul_eq_mul,
    WithLp.ofLp_sum, Finset.sum_apply, div_eq_inv_mul]
  exact le_of_eq (congrArg (fun y ↦ |(sqrt n)⁻¹ * y|)
    (Fin.sum_univ_eq_sum_range (fun i ↦ f (s.obs i ω)) n))

private theorem rate_box {e I K : ℝ} (he : 0 < e) (hI : 0 < I) (hK : 0 < K) :
    ∃ B > 0, ∀ D A r : ℝ, 0 ≤ A → e * (|D| + A) + I / 4 * r ^ 2 ≤ K →
      |D| ≤ B ∧ A ≤ B ∧ |r| ≤ B := by
  refine ⟨max (K / e) (sqrt (K / (I / 4))), by positivity, ?_⟩
  intro D A r hA hb
  have h₁ := (le_div_iff₀' he).mpr
    (show e * (|D| + A) ≤ K from (le_add_of_nonneg_right (by positivity)).trans hb)
  have h₂ := (le_div_iff₀' (show 0 < I / 4 by positivity)).mpr
    (show I / 4 * r ^ 2 ≤ K from (le_add_of_nonneg_left (by positivity)).trans hb)
  refine ⟨le_max_of_le_left ((le_add_of_nonneg_right hA).trans h₁),
    le_max_of_le_left ((le_add_of_nonneg_left (abs_nonneg D)).trans h₁), le_max_of_le_right ?_⟩
  simpa only [sqrt_sq_eq_abs] using sqrt_le_sqrt h₂

omit [IsProbabilityMeasure P] in
theorem BroadExpansion.held_box {s : IIDSample P ν}
    (hb : BroadExpansion s φ f c I) (hc : 0 < c) (hI : 0 < I)
    {δ e K : ℝ} (hδ : 0 < δ) (he : 0 < e) (hK : 0 < K)
    (L : ℝ → ℝ → ℝ) (v R : ℝ) :
    ∃ B > 0, ∀ᵐ ω ∂P, ∃ ρ > 0, ∀ᶠ n : ℕ in atTop, ∀ D A r : ℝ,
      Margin L v (depths s c n ω) δ e K →
      ‖normalizedScore s (scalarScore f) n ω‖ ≤ R →
      Admissible (depths s c n ω) D A →
      0 ≤ heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) D A r →
      |D / (n * c)| < ρ ∧ A / n < ρ ∧ |r / sqrt n| < ρ →
      |D| ≤ B ∧ A ≤ B ∧ |r| ≤ B := by
  obtain ⟨B, hB, hbox⟩ := rate_box he hI (show 0 < K + 2 * R ^ 2 / I by positivity)
  refine ⟨B, hB, ?_⟩
  filter_upwards [hb.competitive hc hI] with ω hw
  obtain ⟨a, ha, hh⟩ := hw e he
  have hl : 0 < log (1 + δ) := log_pos (by linarith)
  let ρ := min a (min δ (min (δ / c) (log (1 + δ))))
  refine ⟨ρ, by unfold ρ; positivity, ?_⟩
  filter_upwards [hh, eventually_gt_atTop 0] with n hn hn0 D A r hm hz hf hg hu
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn0
  have hd := hu.1.trans_le (min_le_left _ _)
  have hr := hu.2.2.trans_le (min_le_left _ _)
  have hD : D < δ * n := by
    have hl' : D / (n * c) < δ / c := (lt_of_le_of_lt (le_abs_self _) hu.1).trans_le
      ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
    exact ((div_lt_iff₀ (by positivity)).mp hl').trans_eq (by field_simp)
  have hA : A ≤ δ * n := ((div_lt_iff₀ hn').mp
    (hu.2.1.trans_le ((min_le_right _ _).trans (min_le_left _ _)))).le
  have hscale : exp (r / sqrt n) ≤ 1 + δ :=
    (le_log_iff_exp_le (by positivity)).mp (((le_abs_self _).trans hu.2.2.le).trans
      ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))))
  have hin := hn L v δ K (D / (n * c)) (r / sqrt n) A 0 hm hδ hd hr
  have hD' : (n : ℝ) * (D / (n * c)) * c = D := by field_simp
  rw [hD', neg_zero, add_zero] at hin
  have hout := hin hD hA hscale hf hg
  rw [div_pow, sq_sqrt hn'.le] at hout
  have hlin : (n : ℝ) * I / 4 * (r ^ 2 / n) = I / 4 * r ^ 2 := by field_simp
  rw [hlin] at hout
  apply hbox D A r hf.1
  apply hout.trans
  have hs := pow_le_pow_left₀ (abs_nonneg _) ((score_coord s f n ω).trans hz) 2
  rw [sq_abs] at hs
  gcongr

theorem Family.held_rate (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hcons : HeldConsistent s (L v) φ c) (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    {D A r : ℕ → Ω → ℝ} (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (Admissible (depths s c n ω) (D n ω) (A n ω) ∧
      0 ≤ heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))})
      atTop (𝓝 0)) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
      P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ |r n ω| ≤ B)} ≤ ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal (ε / 5)
  have hη : 0 < η := ENNReal.ofReal_pos.mpr (by positivity)
  obtain ⟨δ, hδ, e, he, C, hC, hmargin⟩ := h.sample s
  obtain ⟨R, _, hscore⟩ := exists_eventually_norm_tail (hs.clt s) hη
  let N := C / (ε / 5)
  have hN : 0 < N := by unfold N; positivity
  let K := C * (N + 2)
  have hK : 0 < K := by unfold K; positivity
  obtain ⟨B, hB, hbox⟩ := hb.held_box h.peak hI hδ he hK L v R
  refine ⟨B, hB, ?_⟩
  let M (n : ℕ) := {ω | ¬ Margin L v (depths s c n ω) δ e K}
  let S (n : ℕ) := {ω | R ≤ ‖normalizedScore s (scalarScore f) n ω‖}
  let F (n : ℕ) := {ω | ¬ (Admissible (depths s c n ω) (D n ω) (A n ω) ∧
      0 ≤ heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))}
  let bad (n : ℕ) := toMeasurable P (M n ∪ S n ∪ F n)
  let escape (n : ℕ) := {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ |r n ω| ≤ B)}
  let near (n : ℕ) (t : ℝ) := {ω | |D n ω / (n * c)| < t ∧ A n ω / n < t ∧
    |r n ω / sqrt n| < t}
  let E (n : ℕ) (t : ℝ) := (escape n ∩ near n t) \ bad n
  have hm (n : ℕ) (t : ℝ) : NullMeasurableSet (E n t) P := by
    have hd : AEMeasurable (D n) P := measurable_fst.comp_aemeasurable (hmeas n)
    have ha : AEMeasurable (A n) P :=
      (measurable_fst.comp measurable_snd).comp_aemeasurable (hmeas n)
    have hr : AEMeasurable (r n) P :=
      (measurable_snd.comp measurable_snd).comp_aemeasurable (hmeas n)
    have habs {g : Ω → ℝ} (hg : AEMeasurable g P) : AEMeasurable (fun ω ↦ |g ω|) P :=
      continuous_abs.measurable.comp_aemeasurable hg
    have hm' : NullMeasurableSet (escape n) P :=
      ((nullMeasurableSet_le (habs hd) aemeasurable_const).inter
        ((nullMeasurableSet_le ha aemeasurable_const).inter
          (nullMeasurableSet_le (habs hr) aemeasurable_const))).compl
    have hn : NullMeasurableSet (near n t) P :=
      (nullMeasurableSet_lt (habs (hd.div_const _)) aemeasurable_const).inter
        ((nullMeasurableSet_lt (ha.div_const _) aemeasurable_const).inter
          (nullMeasurableSet_lt (habs (hr.div_const _)) aemeasurable_const))
    exact (hm'.inter hn).diff (measurableSet_toMeasurable _ _).nullMeasurableSet
  have hmono (n : ℕ) : Monotone (E n) := by
    rintro a b hab ω ⟨⟨hw, h₁, h₂, h₃⟩, hgood⟩
    exact ⟨⟨hw, h₁.trans_le hab, h₂.trans_le hab, h₃.trans_le hab⟩, hgood⟩
  have hevent : ∀ᵐ ω ∂P, ∃ t > 0, ∀ᶠ n in atTop, ω ∉ E n t := by
    filter_upwards [hbox] with ω hw
    obtain ⟨t, ht, he'⟩ := hw
    refine ⟨t, ht, ?_⟩
    filter_upwards [he'] with n hn hE
    have hgood : ω ∉ M n ∪ S n ∪ F n := fun H ↦ hE.2 (subset_toMeasurable _ _ H)
    have hM : Margin L v (depths s c n ω) δ e K :=
      not_not.mp fun hno ↦ hgood (Or.inl (Or.inl hno))
    have hS : ‖normalizedScore s (scalarScore f) n ω‖ ≤ R :=
      le_of_not_ge fun hno ↦ hgood (Or.inl (Or.inr hno))
    have hF : ω ∉ F n := fun hno ↦ hgood (Or.inr hno)
    obtain ⟨hf, hg⟩ := not_not.mp hF
    exact hE.1.1 (hn _ _ _ hM hS hf hg hE.1.2)
  obtain ⟨t, ht, ht'⟩ := shrink_window hm hmono hevent hη
  obtain ⟨γ, hγ, hc⟩ := hcons t ht
  filter_upwards [ht', hscore, hfit.eventually (gt_mem_nhds hη),
    hc.eventually (gt_mem_nhds hη), eventually_gt_atTop 0] with n hn hs' hf' hc' hn0
  have hM : P (M n) ≤ η := by
    apply (hmargin hn0 hN).trans
    have hne : C / N = ε / 5 := by unfold N; field_simp
    rw [hne]
  have hbad : P (bad n) ≤ η + η + η := by
    unfold bad
    rw [measure_toMeasurable]
    exact (measure_union_le _ _).trans (add_le_add
      ((measure_union_le _ _).trans (add_le_add hM hs'.le)) hf'.le)
  have hbound : η + (η + η + η) + η = ENNReal.ofReal ε := by
    unfold η
    rw [← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity)]
    congr 1
    ring
  rw [← hbound]
  refine le_trans ?_ (add_le_add ((measure_union_le _ _).trans (add_le_add hn hbad)) hc'.le)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hno : ω ∈ bad n
  · exact Or.inl (Or.inr hno)
  apply or_iff_not_imp_right.mpr
  intro hcons'
  have hF : ω ∉ F n := fun hh ↦ hno (subset_toMeasurable _ _ (Or.inr hh))
  obtain ⟨hf, hg⟩ := not_not.mp hF
  exact Or.inl ⟨⟨hw, not_not.mp hcons' _ _ _ hf
    ((mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (Nat.cast_nonneg n)) hγ.le).trans hg)⟩, hno⟩

end Asymptotics.ThinEdge

end
