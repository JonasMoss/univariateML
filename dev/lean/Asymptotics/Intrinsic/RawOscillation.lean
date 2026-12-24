module

public import Asymptotics.Intrinsic.CellSelector

set_option linter.style.header false

/-!
# Local oscillation of raw remainders

## Deviations

The chart is defined on a full neighborhood. The smooth route uses
common almost-everywhere derivative bounds on balls. Only the selector
route requires an order on observations.
-/

@[expose] public section
open MeasureTheory Filter Topology TopologicalSpace
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X} {m : ℕ}
    {F : EuclideanSpace ℝ (Fin m) → X → ℝ}
    {R : EuclideanSpace ℝ (Fin m) → Lp ℝ 2 μ}
local notation "Y" => EuclideanSpace ℝ (Fin m)

/-- The global width is little-o of the radius. Cell widths only need
a fixed linear bound. Versions identify the chart used for normalization. -/
def RawOscillation (μ : Measure X) (F : Y → X → ℝ) (R : Y → Lp ℝ 2 μ) : Prop :=
  ∃ L : ℝ, 0 ≤ L ∧ ∀ t : ℝ, 0 < t → ∃ b : ℝ, 0 < b ∧ ∀ r : ℝ, 0 < r → r ≤ b →
    (∀ y, ‖y‖ ≤ r → ⇑(R y) =ᵐ[μ] F y) ∧
    Oscillation μ (fun i : {y : Y // ‖y‖ ≤ r} ↦ F i.val) Subtype.val r L (t * r)

theorem CellSelector.rawOscillation [LinearOrder X] [Nonempty X] {δ A : ℝ} {K : ℕ}
    (h : CellSelector μ F R δ A K) : RawOscillation μ F R := by
  refine ⟨cellFactor m K A,Real.sqrt_nonneg _,fun t ht ↦ ?_⟩
  obtain ⟨b,hb,hb'⟩ := h.flat (t ^ 2) (by positivity)
  have hδ := h.radius
  refine ⟨min b (δ / 3),lt_min hb (by positivity),fun r hr hrb ↦ ?_⟩
  obtain ⟨hrb,hrδ⟩ := le_min_iff.mp hrb
  obtain ⟨B,hi,he,hd⟩ := hb' r hr hrb
  exact ⟨fun y hy ↦ h.versions y (by linarith),h.oscillation hr (by linarith) hi
    (by rw [mul_pow]; exact he) hd (fun i ↦ i.property) (ae_of_all _ fun _ _ ↦ rfl)⟩

/-- The same bound applies to every subfamily, including repeated indices. -/
theorem Oscillation.reindex {ι κ : Type*} {f : ι → X → ℝ} {z : ι → Y} {r L b : ℝ}
    (h : Oscillation μ f z r L b) (j : κ → ι) :
    Oscillation μ (f ∘ j) (z ∘ j) r L b := by
  obtain ⟨B,hi,he,hd⟩ := h.globalBound
  refine ⟨fun i ↦ h.radius (j i),fun i ↦ h.square (j i),
    ⟨B,hi,he,hd.mono fun _ hx i ↦ hx (j i)⟩,?_⟩
  intro y w hw hwr
  obtain ⟨a,W,ha,hW,he',hd'⟩ := h.cell y w hw hwr
  exact ⟨a,W,ha,hW,he',hd'.mono fun _ hx i ↦ hx (j i)⟩

theorem RawOscillation.bound {r L b : ℝ}
    (hv : ∀ y, ‖y‖ ≤ r → ⇑(R y) =ᵐ[μ] F y)
    (h : Oscillation μ (fun i : {y : Y // ‖y‖ ≤ r} ↦ F i.val) Subtype.val r L b)
    (hb : 0 ≤ b) (y : Y) (hy : ‖y‖ ≤ r) : ‖R y‖ ≤ b := by
  obtain ⟨B,hi,he,hd⟩ := h.globalBound
  apply le_of_sq_le_sq _ hb
  rw [norm_sq_integral]
  refine (integral_mono_ae (Lp.memLp _).integrable_sq hi.integrable_sq ?_).trans he
  filter_upwards [hv y hy,hd] with x hx hx'
  rw [hx,← sq_abs (F y x)]
  exact pow_le_pow_left₀ (abs_nonneg _) (hx' ⟨y,hy⟩) 2

variable {δ : ℝ} {B : X → ℝ}

/-- A fixed pointwise Lipschitz envelope, with differentiability required
only at truth. No measurability assumption on a supremum or derivative. -/
structure LipschitzRemainder (μ : Measure X) (F : Y → X → ℝ) (R : Y → Lp ℝ 2 μ)
    (δ : ℝ) (B : X → ℝ) : Prop where
  radius : 0 < δ
  versions : ∀ y, ‖y‖ ≤ δ → ⇑(R y) =ᵐ[μ] F y
  moment : MemLp B 2 μ
  nonneg : ∀ᵐ x ∂μ, 0 ≤ B x
  zero : ∀ᵐ x ∂μ, F 0 x = 0
  derivative : ∀ᵐ x ∂μ, HasFDerivAt (fun y ↦ F y x) (0 : Y →L[ℝ] ℝ) 0
  lip : ∀ᵐ x ∂μ, ∀ y z : Y, ‖y‖ ≤ δ → ‖z‖ ≤ δ → |F y x - F z x| ≤ B x * ‖y - z‖

theorem LipschitzRemainder.of_derivative (hδ : 0 < δ)
    (hv : ∀ y, ‖y‖ ≤ δ → ⇑(R y) =ᵐ[μ] F y) (hb : MemLp B 2 μ)
    (hz : ∀ᵐ x ∂μ, F 0 x = 0)
    (G : Y → X → Y →L[ℝ] ℝ)
    (hg : ∀ᵐ x ∂μ, G 0 x = 0 ∧ ∀ y, ‖y‖ ≤ δ →
      HasFDerivAt (fun z ↦ F z x) (G y x) y ∧ ‖G y x‖ ≤ B x) :
    LipschitzRemainder μ F R δ B := by
  refine ⟨hδ,hv,hb,hg.mono fun _ hx ↦ (norm_nonneg _).trans
    (hx.2 0 (by simpa using hδ.le)).2,hz,?_,?_⟩
  · filter_upwards [hg] with x hx
    rw [← hx.1]
    exact (hx.2 0 (by simpa using hδ.le)).1
  filter_upwards [hg] with x hx
  intro y z hy hz'
  have mem (w : Y) : w ∈ Metric.closedBall (0 : Y) δ ↔ ‖w‖ ≤ δ := by
    rw [Metric.mem_closedBall,dist_zero_right]
  exact (convex_closedBall (0 : Y) δ).norm_image_sub_le_of_norm_hasFDerivWithin_le
    (f := fun y ↦ F y x) (f' := fun y ↦ G y x)
    (fun w hw ↦ (hx.2 w ((mem w).mp hw)).1.hasFDerivWithinAt)
    (fun w hw ↦ (hx.2 w ((mem w).mp hw)).2) ((mem z).mpr hz') ((mem y).mpr hy)

/-- A measurable scaled width, constructed from dense samples of the ball. -/
theorem LipschitzRemainder.width (h : LipschitzRemainder μ F R δ B)
    {r : ℝ} (hr : 0 < r) (hrδ : r ≤ δ) :
    ∃ W : X → ℝ, MemLp W 2 μ ∧ ∀ᵐ x ∂μ, 0 ≤ W x ∧ W x ≤ B x ∧
      (∀ y, ‖y‖ ≤ r → |F y x| ≤ W x * r) ∧
      ∀ t : ℝ, (∀ y, ‖y‖ ≤ r → |F y x| ≤ t * r) → W x ≤ t := by
  let I := {y : Y // ‖y‖ ≤ r}
  let : Nonempty I := ⟨⟨0,by simpa using hr.le⟩⟩
  obtain ⟨u,hu⟩ := exists_dense_seq I
  let f := fun (i : I) x ↦ |F i.val x| / r
  let W := fun x ↦ ⨆ j, f (u j) x
  have hm : AEMeasurable W μ := by
    apply AEMeasurable.iSup
    intro j
    have hf := (Lp.memLp _).ae_eq (h.versions (u j).val ((u j).property.trans hrδ))
    exact hf.aemeasurable.norm.div_const r
  have hbound : ∀ᵐ x ∂μ, 0 ≤ W x ∧ W x ≤ B x ∧
      BddAbove (Set.range fun j ↦ f (u j) x) := by
    filter_upwards [h.lip,h.zero,h.nonneg] with x hx hx0 hb
    have hl (j : ℕ) : f (u j) x ≤ B x := by
      have he := hx (u j).val 0 ((u j).property.trans hrδ) (by simpa using h.radius.le)
      rw [hx0,sub_zero,sub_zero] at he
      exact (div_le_iff₀ hr).mpr (he.trans (mul_le_mul_of_nonneg_left (u j).property hb))
    exact ⟨(div_nonneg (abs_nonneg _) hr.le).trans
      (le_ciSup (show BddAbove (Set.range fun j ↦ f (u j) x) from
        ⟨B x,Set.forall_mem_range.mpr hl⟩) 0),ciSup_le hl,⟨B x,Set.forall_mem_range.mpr hl⟩⟩
  refine ⟨W,h.moment.of_le hm.aestronglyMeasurable (hbound.mono fun x hx ↦ ?_),?_⟩
  · rw [Real.norm_of_nonneg hx.1,Real.norm_eq_abs]
    exact hx.2.1.trans (le_abs_self _)
  filter_upwards [hbound,h.lip] with x hbx hx
  refine ⟨hbx.1,hbx.2.1,?_,fun t ht ↦ ciSup_le fun j ↦
    (div_le_iff₀ hr).mpr (ht _ (u j).property)⟩
  have hb := hbx.1.trans hbx.2.1
  have hc : Continuous (fun i : I ↦ F i.val x) := by
    apply LipschitzWith.continuous (K := ⟨B x,hb⟩)
    apply LipschitzWith.of_dist_le_mul
    intro i j
    rw [Real.dist_eq,Subtype.dist_eq,dist_eq_norm]
    exact hx _ _ (i.property.trans hrδ) (j.property.trans hrδ)
  intro y hy
  refine hu.induction_on (p := fun i ↦ |F i.val x| ≤ W x * r) ⟨y,hy⟩
    (isClosed_le hc.abs continuous_const) (fun j ↦ ?_)
  exact (div_le_iff₀ hr).mp (le_ciSup hbx.2.2 j)

theorem LipschitzRemainder.flat (h : LipschitzRemainder μ F R δ B) : ChartFlat μ F := by
  intro ε hε
  by_contra! hbad
  have hd := h.radius
  choose r hr hr' bad using fun n : ℕ ↦ hbad (min δ (1 / ((n : ℝ) + 1))) (by positivity)
  have ht : Tendsto r atTop (𝓝 0) := squeeze_zero (fun n ↦ (hr n).le)
    (fun n ↦ (hr' n).trans (min_le_right _ _)) tendsto_one_div_add_atTop_nhds_zero_nat
  choose W hw hw' using fun n ↦ h.width (hr n) ((hr' n).trans (min_le_left _ _))
  have lim : ∀ᵐ x ∂μ, Tendsto (fun n ↦ W n x) atTop (𝓝 0) := by
    filter_upwards [ae_all_iff.mpr hw',h.zero,h.derivative] with x hx hx0 hder
    apply Metric.tendsto_nhds.mpr
    intro t ht'
    obtain ⟨a,ha,ha'⟩ := Metric.eventually_nhds_iff.mp
      (hder.isLittleO.bound (half_pos ht'))
    filter_upwards [ht.eventually (gt_mem_nhds ha)] with n hn
    rw [dist_zero_right,Real.norm_of_nonneg (hx n).1]
    refine lt_of_le_of_lt ((hx n).2.2.2 (t / 2) ?_) (half_lt_self ht')
    intro y hy
    have he := ha' (y := y) (by rw [dist_zero_right]; exact hy.trans_lt hn)
    simp only [hx0,zero_apply,sub_zero,Real.norm_eq_abs] at he
    exact he.trans (mul_le_mul_of_nonneg_left hy (by positivity))
  have hi : Tendsto (fun n ↦ ∫ x, W n x ^ 2 ∂μ) atTop (𝓝 0) := by
    have hh := tendsto_integral_of_dominated_convergence (F := fun n x ↦ W n x ^ 2)
      (f := fun _ ↦ (0 : ℝ) ^ 2) (fun x ↦ B x ^ 2)
      (fun n ↦ (hw n).integrable_sq.aestronglyMeasurable) h.moment.integrable_sq
      (fun n ↦ (hw' n).mono fun x hx ↦ by
        rw [Real.norm_of_nonneg (sq_nonneg _)]
        exact pow_le_pow_left₀ hx.1 hx.2.1 2)
      (lim.mono fun _ hx ↦ hx.pow 2)
    simpa using hh
  obtain ⟨n,hn⟩ := (hi.eventually (gt_mem_nhds hε)).exists
  have he : (∫ x, (W n x * r n) ^ 2 ∂μ) ≤ ε * r n ^ 2 := by
    simp_rw [mul_pow]
    rw [integral_mul_const]
    exact mul_le_mul_of_nonneg_right hn.le (sq_nonneg _)
  exact (bad n (fun x ↦ W n x * r n) ((hw n).mul_const _).integrable_sq he)
    ((hw' n).mono fun _ hx ⟨y,hy,he'⟩ ↦ he'.not_ge (hx.2.2.1 y hy))

theorem LipschitzRemainder.rawOscillation (h : LipschitzRemainder μ F R δ B) :
    RawOscillation μ F R := by
  let L := Real.sqrt (∫ x, B x ^ 2 ∂μ)
  have hδ := h.radius
  have mem (y : Y) (hy : ‖y‖ ≤ δ) : MemLp (F y) 2 μ :=
    (Lp.memLp _).ae_eq (h.versions y hy)
  refine ⟨L,Real.sqrt_nonneg _,fun t ht ↦ ?_⟩
  obtain ⟨b,hb,hb'⟩ := h.flat (t ^ 2) (by positivity)
  refine ⟨min b (δ / 2),lt_min hb (by positivity),fun r hr hrb ↦ ?_⟩
  obtain ⟨hrb,hrδ⟩ := le_min_iff.mp hrb
  obtain ⟨W,hi,he,hd⟩ := hb' r hr hrb
  refine ⟨fun y hy ↦ h.versions y (by linarith),fun i ↦ i.property,
    fun i ↦ mem _ (i.property.trans (by linarith)),⟨_,abs_memLp_of_sq hi,?_,?_⟩,?_⟩
  · simpa only [sq_abs,mul_pow] using he
  · exact hd.mono fun _ hx i ↦ (hx _ i.property).trans (le_abs_self _)
  intro y w hw hwr
  by_cases hy : ‖y‖ ≤ δ
  · refine ⟨F y,_,mem y hy,h.moment.mul_const w,?_,?_⟩
    · simp_rw [mul_pow]
      rw [integral_mul_const]
      unfold L
      rw [Real.sq_sqrt (integral_nonneg fun _ ↦ sq_nonneg _)]
    filter_upwards [h.lip,h.nonneg] with x hx hb'
    intro i hi'
    exact (hx _ _ (i.property.trans (by linarith)) hy).trans
      (mul_le_mul_of_nonneg_left hi' hb')
  refine ⟨0,0,MemLp.zero,MemLp.zero,by simp [sq_nonneg],ae_of_all _ fun x i hi' ↦ ?_⟩
  have ht' := norm_sub_norm_le y i.val
  rw [norm_sub_rev] at ht'
  change ‖i.val - y‖ ≤ w at hi'
  exact (hy (by linarith [i.property])).elim

end Asymptotics.Intrinsic
end
