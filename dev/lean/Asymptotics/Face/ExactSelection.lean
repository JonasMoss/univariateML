module

public import Asymptotics.Face.Halfspace
public import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-!
# Exact selection at a smooth face

The weak limit of a nonnegative fitted coordinate can have an atom at
zero even if no finite sample ever selects zero. Differentiate the
actual criterion along the efficient direction to recover the event.
One may differentiate at the full fit, or at the constrained fit under
concavity. The score limit need only put zero mass on the tie.

## Deviations

Localization, validity of the local chart, the directional derivative
expansion and the score limit are hypotheses. The examples check the
information and score algebra, without establishing these stochastic
inputs for a physical family. A signed coordinate is outside the
one-sided setting.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face.ExactSelection

section Deterministic
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  {S : Set E} {L : E → ℝ} {x y w : E} {A : E →L[ℝ] ℝ}

/-- The inward derivative at a full fit is nonpositive, and zero at
an interior fit. The domain may be local and depend on the sample. -/
theorem full_sign {h : ℝ} (hm : IsLocalMaxOn L S x)
    (hd : HasFDerivWithinAt L A S x) (hw : w ∈ posTangentConeAt S x)
    (hback : 0 < h → -w ∈ posTangentConeAt S x) :
    A w ≤ 0 ∧ (0 < h → A w = 0) := by
  exact ⟨hm.hasFDerivWithinAt_nonpos hd hw,
    fun hp ↦ hm.hasFDerivWithinAt_eq_zero hd hw (hback hp)⟩

/-- A constrained fit supplies the sign test if the objective is
concave on the local comparison region. Here B measures depth into the
half-space. The unrestricted and restricted optima need not be unique. -/
theorem profile_sign {B : E →L[ℝ] ℝ} (hc : ConcaveOn ℝ S L)
    (hx : x ∈ S) (hBx : 0 ≤ B x) (hm : IsMaxOn L S x)
    (hy : y ∈ S) (hBy : B y = 0)
    (hr : IsMaxOn L (S ∩ {u | B u = 0}) y) (hd : HasFDerivWithinAt L A S y)
    (hw : w ∈ posTangentConeAt S y) (hn : 0 < B w)
    (ht : ∀ u, B u = 0 → u ∈ posTangentConeAt (S ∩ {v | B v = 0}) y)
    (hne : A w ≠ 0) :
    B x = 0 ↔ A w ≤ 0 := by
  constructor
  · intro hb
    have hm' : IsMaxOn L S y := isMaxOn_iff.mpr fun _ hu ↦
      (hm hu).trans (hr ⟨hx,hb⟩)
    exact hm'.isLocalMaxOn.hasFDerivWithinAt_nonpos hd hw
  intro ha
  by_contra hnot
  have hp := lt_of_le_of_ne hBx (Ne.symm hnot)
  have hmin : IsMinOn L (segment ℝ y x) y := by
    refine isMinOn_iff.mpr fun u hu ↦ ?_
    simpa only [min_eq_left (show L y ≤ L x from hm hy)]
      using hc.min_le_of_mem_segment hy hx hu
  have hseg := hmin.isLocalMinOn.hasFDerivWithinAt_nonneg
    (hd.mono (hc.1.segment_subset hy hx))
    (sub_mem_posTangentConeAt_of_segment_subset (Subset.refl _))
  let c := B x / B w
  let u := c • w - (x - y)
  have hu : B u = 0 := by
    simp only [u,c,map_sub,map_smul,smul_eq_mul,hBy,sub_zero,div_mul_cancel₀ _ hn.ne',
      sub_self]
  have hu0 := hr.isLocalMaxOn.hasFDerivWithinAt_eq_zero (hd.mono inter_subset_left)
    (ht u hu) (ht (-u) (by rw [map_neg,hu,neg_zero]))
  have hneg := mul_neg_of_pos_of_neg (show 0 < c from div_pos hp hn)
    (lt_of_le_of_ne ha hne)
  rw [show u = c • w - (x - y) from rfl,map_sub,map_smul,smul_eq_mul,sub_eq_zero] at hu0
  exact hneg.not_ge (hseg.trans_eq hu0.symm)

end Deterministic

/-- A score off the approximation strip decides membership by the
complementary signs of depth and derivative. The curvature factor is
the efficient information or any positive rescaling. -/
theorem decide {h d s j ε : ℝ} (hh : 0 ≤ h) (hj : 0 < j)
    (hd : d ≤ 0) (hint : 0 < h → d = 0)
    (he : |d - (s - j * h)| ≤ ε) (ha : ε < |s|) :
    h = 0 ↔ s ≤ 0 := by
  obtain ⟨hl,hu⟩ := abs_le.mp he
  constructor
  · rintro rfl
    by_contra! hp
    rw [abs_of_pos hp] at ha
    linarith
  · intro hs
    by_contra hn
    have hp := lt_of_le_of_ne hh (Ne.symm hn)
    rw [abs_of_nonpos hs] at ha
    linarith [hint hp,mul_pos hj hp]

section Efficient
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- With information J, use the efficient direction w satisfying J w = v
for the face normal v. Any positive scalar multiple can be used as well.
Control of the full gradient error suffices for the scalar comparison. -/
theorem efficient_error {J : E →L[ℝ] E} (H : Information J) {v w : E}
    {j : ℝ} (hw : J w = j • v) (x z g : E) :
    |⟪g, w⟫ - (⟪z, w⟫ - j * ⟪v, x⟫)| ≤ ‖g - (z - J x)‖ * ‖w‖ := by
  have he : ⟪J x, w⟫ = j * ⟪v, x⟫ := by
    rw [H.symmetric x w,hw,real_inner_smul_left]
  simpa only [inner_sub_left,he] using abs_real_inner_le_norm (g - (z - J x)) w

end Efficient

section Probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : ℕ → Ω → ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- Portmanteau control of a fixed, sufficiently narrow strip. Only
the mass of the tie itself matters, even for a discontinuous limit. -/
theorem small_strip (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ᶠ n in atTop, P {ω | |s n ω| ≤ δ} < η := by
  let C (k : ℕ) : Set ℝ := {x | |x| ≤ ((k : ℝ) + 1)⁻¹}
  have hc (k : ℕ) : IsClosed (C k) := isClosed_le continuous_abs continuous_const
  have ha : Antitone C := by
    intro k l hkl x hx
    exact hx.trans (inv_anti₀ (by positivity : 0 < (k : ℝ) + 1)
      (add_le_add_left (Nat.cast_le.mpr hkl) _))
  have hi : (⋂ k, C k) = {0} := by
    ext x
    simp only [mem_iInter,mem_singleton_iff]
    constructor
    · intro hx
      by_contra hne
      have hp := abs_pos.mpr hne
      obtain ⟨k,hk⟩ := exists_nat_gt (|x|⁻¹)
      have hlt : ((k : ℝ) + 1)⁻¹ < |x| := by
        rw [← inv_inv |x|]
        exact (inv_lt_inv₀ (by positivity) (inv_pos.mpr hp)).mpr (by linarith)
      exact hlt.not_ge (hx k)
    · rintro rfl k
      change |(0 : ℝ)| ≤ ((k : ℝ) + 1)⁻¹
      rw [abs_zero]
      positivity
  have hlim : Tendsto (fun k ↦ ν (C k)) atTop (𝓝 0) := by
    have h := tendsto_measure_iInter_atTop (μ := ν)
      (fun k ↦ (hc k).measurableSet.nullMeasurableSet) ha ⟨0,measure_ne_top _ _⟩
    simpa only [hi,h0,Function.comp_def] using h
  obtain ⟨k,hk⟩ := (hlim.eventually (Iio_mem_nhds hη)).exists
  have hb := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hs.tendsto (hc k)
  change limsup (fun n ↦ (P.map (s n)) (C k)) atTop ≤ (ν.map id) (C k) at hb
  rw [Measure.map_id] at hb
  have he := eventually_lt_of_limsup_lt (hb.trans_lt hk)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (s n)) (C k)) from
      ⟨⊤,Eventually.of_forall fun _ ↦ le_top⟩)
  refine ⟨((k : ℝ) + 1)⁻¹,by positivity,?_⟩
  filter_upwards [he] with n hn
  rw [Measure.map_apply_of_aemeasurable (hs.forall_aemeasurable n) (hc k).measurableSet] at hn
  exact hn

/-- It suffices to check a sign rule off every fixed strip, on
events of probability tending to one. The event B may be an outer
event such as existence of an optimizer on a face. -/
theorem sign_bridge (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {B : ℕ → Set Ω}
    (he : ∀ ε : ℝ, 0 < ε → ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ε < |s n ω| → (ω ∈ B n ↔ s n ω ≤ 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0) := by
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨ε,hε,hstrip⟩ := small_strip hs h0 hhalf
  obtain ⟨G,hG,hgood⟩ := he ε hε
  filter_upwards [hstrip,hG.eventually (Iio_mem_nhds hhalf)] with n ht hg
  have hsub : {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)} ⊆ {ω | |s n ω| ≤ ε} ∪ (G n)ᶜ := by
    intro ω hw
    by_cases ha : ε < |s n ω|
    · exact Or.inr fun h ↦ hw (hgood n ω h ha)
    · exact Or.inl (le_of_not_gt ha)
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  exact (ENNReal.add_lt_add ht hg).trans_eq (ENNReal.add_halves η)

/-- Pass from vanishing disagreement probability to the limiting face
probability. The limit may be asymmetric, as under drifting truths. -/
theorem probability (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {B : ℕ → Set Ω}
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (ν (Iic 0))) := by
  have hf : ν.map id (frontier (Iic 0)) = 0 := by
    rw [Measure.map_id]
    exact measure_mono_null (frontier_Iic_subset 0) h0
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hs.tendsto hf
  change Tendsto (fun n ↦ (P.map (s n)) (Iic 0)) atTop (𝓝 ((ν.map id) (Iic 0))) at ht
  rw [Measure.map_id] at ht
  let A (n : ℕ) := {ω | s n ω ≤ 0}
  let C (n : ℕ) := {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}
  have ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 (ν (Iic 0))) := by
    refine ht.congr' (Eventually.of_forall fun n ↦ ?_)
    exact Measure.map_apply_of_aemeasurable (hs.forall_aemeasurable n) measurableSet_Iic
  have hlow (n : ℕ) : P (A n) - P (C n) ≤ P (B n) := by
    apply tsub_le_iff_right.mpr
    refine (measure_mono (t := B n ∪ C n) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn h ↦ hn (h.mpr hw)
  have hhigh (n : ℕ) : P (B n) ≤ P (A n) + P (C n) := by
    refine (measure_mono (t := A n ∪ C n) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn h ↦ hn (h.mp hw)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using ENNReal.Tendsto.sub ha he (Or.inr (by simp)))
    (by simpa using ha.add he)
    (Eventually.of_forall hlow) (Eventually.of_forall hhigh)

theorem gaussian_probability {v : ℝ≥0} (hv : v ≠ 0)
    (hs : TendstoInDistribution s atTop id (fun _ ↦ P) (gaussianReal 0 v))
    {B : ℕ → Set Ω}
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (1 / 2)) := by
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  simpa only [gaussian_half_nonpositive v hv] using probability hs (measure_singleton _) he

/-- The approximation may fail off an event of probability tending to
one. No independence between the score, error or event is required. -/
theorem bridge_of_remainder (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {B G : ℕ → Set Ω} {r : ℕ → Ω → ℝ}
    (hr : TendstoInMeasure P r atTop (fun _ ↦ 0))
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n ω, ω ∈ G n → |r n ω| < |s n ω| → (ω ∈ B n ↔ s n ω ≤ 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0) := by
  apply sign_bridge hs h0
  intro ε hε
  refine ⟨fun n ↦ G n ∩ {ω | |r n ω| < ε},?_,
    fun n ω hw ha ↦ he n ω hw.1 (lt_trans hw.2 ha)⟩
  have hlim := hG.add ((tendstoInMeasure_iff_dist.mp hr) ε hε)
  rw [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  rw [compl_inter]
  apply (measure_union_le _ _).trans
  apply add_le_add le_rfl
  exact measure_mono fun ω hw ↦ by
    change ¬ |r n ω| < ε at hw
    simpa only [mem_ofPred_eq, Real.dist_eq, sub_zero] using le_of_not_gt hw

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- At a regular point of the half-space chart, feasibility of the
positive tangent and all tangents at an interior point is automatic. -/
theorem depth_tangent {B : E →L[ℝ] ℝ} {S : Set E} {x w : E}
    (hloc : ∀ᶠ u in 𝓝 x, 0 ≤ B u → u ∈ S)
    (hx : 0 ≤ B x) (hw : 0 ≤ B w ∨ 0 < B x) : w ∈ posTangentConeAt S x := by
  have ht : Tendsto (fun t : ℝ ↦ x + t • w) (𝓝[>] 0) (𝓝 x) := by
    simpa using ((show Continuous (fun t : ℝ ↦ x + t • w) by fun_prop).continuousWithinAt
      (x := 0) (s := Ioi 0)).tendsto
  apply mem_posTangentConeAt_of_frequently_mem
  apply Eventually.frequently
  rcases hw with hp|hp
  · filter_upwards [ht.eventually hloc,self_mem_nhdsWithin] with t h ht
    apply h
    rw [map_add,map_smul,smul_eq_mul]
    exact add_nonneg hx (mul_nonneg (mem_Ioi.mp ht).le hp)
  · filter_upwards [ht.eventually hloc,(B.continuous.continuousAt.tendsto.comp ht).eventually
      (lt_mem_nhds hp)] with t h ht
    exact h (le_of_lt ht)

/-- At the full fit the actual inward derivative is the efficient
score minus positive curvature times the fitted depth, up to a
vanishing error. Once the full fit is localized, no assumption on
the restricted fit or the global shape of the criterion is needed. -/
theorem full_bridge (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {x : ℕ → Ω → E} {B : E →L[ℝ] ℝ}
    {A : ℕ → Ω → E →L[ℝ] ℝ} {w : E} {j : ℝ} (hj : 0 < j) (hw : 0 < B w)
    (hr : TendstoInMeasure P
      (fun n ω ↦ A n ω w - (s n ω - j * B (x n ω))) atTop (fun _ ↦ 0))
    {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hfit : ∀ n ω, ω ∈ G n → 0 ≤ B (x n ω) ∧ ∃ (S : Set E) (L : E → ℝ),
      IsLocalMaxOn L S (x n ω) ∧ HasFDerivWithinAt L (A n ω) S (x n ω) ∧
      ∀ᶠ u in 𝓝 (x n ω), 0 ≤ B u → u ∈ S) :
    Tendsto (fun n ↦ P {ω | ¬ (B (x n ω) = 0 ↔ s n ω ≤ 0)}) atTop (𝓝 0) := by
  apply bridge_of_remainder hs h0 (B := fun n ↦ {ω | B (x n ω) = 0}) hr hG
  intro n ω hgood ha
  obtain ⟨hx,S,L,hm,hd,hloc⟩ := hfit n ω hgood
  obtain ⟨hd',hint⟩ := full_sign (h := B (x n ω)) hm hd
    (depth_tangent hloc hx (.inl hw.le)) (fun hp ↦ depth_tangent hloc hx (.inr hp))
  exact decide hx hj hd' hint le_rfl ha

/-- Alternatively differentiate at the restricted optimum. Concavity
on a common local set suffices. The probability event may depend on n
and the local set may depend on both n and the observations. -/
theorem profile_bridge (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {x y : ℕ → Ω → E} {B : E →L[ℝ] ℝ}
    {A : ℕ → Ω → E →L[ℝ] ℝ} {w : E} (hw : 0 < B w)
    (hr : TendstoInMeasure P (fun n ω ↦ A n ω w - s n ω) atTop (fun _ ↦ 0))
    {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hfit : ∀ n ω, ω ∈ G n → 0 ≤ B (x n ω) ∧ B (y n ω) = 0 ∧
      ∃ (S : Set E) (L : E → ℝ), ConcaveOn ℝ S L ∧ x n ω ∈ S ∧ y n ω ∈ S ∧
        IsMaxOn L S (x n ω) ∧ IsMaxOn L (S ∩ {u | B u = 0}) (y n ω) ∧
        HasFDerivWithinAt L (A n ω) S (y n ω) ∧
        ∀ᶠ u in 𝓝 (y n ω), 0 ≤ B u → u ∈ S) :
    Tendsto (fun n ↦ P {ω | ¬ (B (x n ω) = 0 ↔ s n ω ≤ 0)}) atTop (𝓝 0) := by
  apply bridge_of_remainder hs h0 (B := fun n ↦ {ω | B (x n ω) = 0}) hr hG
  intro n ω hgood ha
  obtain ⟨hBx,hBy,S,L,hc,hx,hy,hm,hrest,hd,hloc⟩ := hfit n ω hgood
  have ht (u : E) (hu : B u = 0) : u ∈ posTangentConeAt (S ∩ {z | B z = 0}) (y n ω) := by
    have hlim : Tendsto (fun t : ℝ ↦ y n ω + t • u) (𝓝[>] 0) (𝓝 (y n ω)) := by
      simpa using ((show Continuous (fun t : ℝ ↦ y n ω + t • u) by fun_prop).continuousWithinAt
        (x := 0) (s := Ioi 0)).tendsto
    apply mem_posTangentConeAt_of_frequently_mem
    apply Eventually.frequently
    filter_upwards [hlim.eventually hloc] with t h
    have he : B (y n ω + t • u) = 0 := by simp [hBy,hu]
    exact ⟨h he.ge,he⟩
  have hne : A n ω w ≠ 0 := by
    intro hz
    simp [hz] at ha
  apply (profile_sign hc hx hBx hm hy hBy hrest hd (depth_tangent hloc hBy.ge (.inl hw.le))
    hw ht hne).trans
  change |A n ω w - s n ω| < |s n ω| at ha
  obtain ⟨hl,hu⟩ := abs_lt.mp ha
  rcases le_or_gt (s n ω) 0 with h|h
  · rw [abs_of_nonpos h] at hu
    exact iff_of_true (by linarith) h
  · rw [abs_of_pos h] at hl
    exact iff_of_false (by linarith) (not_le.mpr h)

end Probability

/-- Project the vector gradient expansion onto an efficient direction.
This gives the scalar error assumption of `full_bridge`. For the
restricted fit, the depth term vanishes identically on the face. -/
theorem efficient_remainder {Ω E : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [InnerProductSpace ℝ E] {P : Measure Ω}
    {J : E →L[ℝ] E} (H : Information J) {v w : E} {j : ℝ} (hw : J w = j • v)
    {x z g : ℕ → Ω → E}
    (hr : TendstoInMeasure P (fun n ω ↦ g n ω - (z n ω - J (x n ω))) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ ⟪g n ω, w⟫ - (⟪z n ω, w⟫ - j * ⟪v, x n ω⟫))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist] at hr ⊢
  intro ε hε
  have hp : 0 < ‖w‖ + 1 := by positivity
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (hr (ε / (‖w‖ + 1)) (div_pos hε hp)) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono fun ω hω ↦ ?_
  simp only [mem_ofPred_eq, dist_zero_right, Real.norm_eq_abs] at hω ⊢
  apply (div_le_iff₀ hp).mpr
  exact (hω.trans (efficient_error H hw _ _ _)).trans
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right zero_le_one) (norm_nonneg _))

/-!
### Checks of the two one-sided score formulas

See the transformed gamma power-held and NIG tilt-held charts in
`dev/research/law-closure/extra-gb2.md` and `extra-nig-normal.md`.
The coordinates below are centered and scaled. The bounds on actual
derivatives are explicit inputs to the checks.
-/

/-- For fixed p the transformed gamma chart has nuisance coordinate
u and inward coordinate r. Subtracting the nuisance equation leaves
the efficient score zR - zU and curvature p(p+1)/2. -/
theorem transformed_gamma_fixed_shape {p u r zU zR gU gR ε : ℝ}
    (hp : 0 < p) (hr : 0 ≤ r) (hu : gU = 0)
    (hg : gR ≤ 0) (hint : 0 < r → gR = 0)
    (heU : |gU - (zU - (p * u + p * r))| ≤ ε)
    (heR : |gR - (zR - (p * u + (p * (p + 3) / 2) * r))| ≤ ε)
    (ha : 2 * ε < |zR - zU|) :
    r = 0 ↔ zR - zU ≤ 0 := by
  refine decide hr (by positivity : 0 < p * (p + 1) / 2) hg hint ?_ ha
  rw [hu] at heU
  obtain ⟨hl,hu'⟩ := abs_le.mp heU
  obtain ⟨hl',hu''⟩ := abs_le.mp heR
  exact abs_le.mpr ⟨by linarith,by linarith⟩

/-- With tilt held in NIG at a normal truth, the inward direction in
the last two coordinates is (a,1), where a is tilt times true SD.
This test does not apply to the signed scale-held coordinate. -/
theorem nig_fixed_tilt {a b z₃ z₄ g₃ g₄ ε : ℝ} (hb : 0 ≤ b)
    (hg : a * g₃ + g₄ ≤ 0) (hint : 0 < b → a * g₃ + g₄ = 0)
    (he₃ : |g₃ - (z₃ - (3 / 2) * (a * b))| ≤ ε)
    (he₄ : |g₄ - (z₄ - (3 / 8) * b)| ≤ ε)
    (ha : (|a| + 1) * ε < |a * z₃ + z₄|) :
    b = 0 ↔ a * z₃ + z₄ ≤ 0 := by
  refine decide hb (by positivity : 0 < (3 / 2) * a ^ 2 + 3 / 8) hg hint ?_ ha
  have h := add_le_add (mul_le_mul_of_nonneg_left he₃ (abs_nonneg a)) he₄
  rw [← abs_mul] at h
  rw [add_mul |a| 1 ε,one_mul]
  refine le_trans ?_ ((abs_add_le _ _).trans h)
  exact le_of_eq (congrArg abs (by ring))

end Asymptotics.Face.ExactSelection

end
