module

public import Asymptotics.Families.FKMLPivotLeftCalc
import all Asymptotics.Families.FKMLPivotLeftCalc
import all Asymptotics.Families.FKMLFastNear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform bounds for varying FKML fast-shape scores

## Deviations
Issue #114. The shape and probability vary jointly near the fractional
endpoint. The score is differentiated with respect to the shape along
a path preserving that endpoint, or with respect to the probability
at fixed shape. The opposite shape stays fixed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.PivotLeft

variable {t a p r : ℝ}

private theorem smooth_eval {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F]
    {f : F → ℝ} {x y : F} {X₀ Y₀ : ℝ × ℝ → F}
    (hf : ContDiffAt ℝ 1 f x) (hx : Tendsto X₀ (axis t) (𝓝 x))
    (hy : Tendsto Y₀ (axis t) (𝓝 y)) :
    Tendsto (fun z ↦ fderiv ℝ f (X₀ z) (Y₀ z)) (axis t) (𝓝 (fderiv ℝ f x y)) := by
  have hc : ContinuousAt (fun z : F × F ↦ fderiv ℝ f z.1 z.2) (x,y) :=
    ((hf.continuousAt_fderiv one_ne_zero).comp continuousAt_fst).clm_apply continuousAt_snd
  exact hc.tendsto.comp (hx.prodMk_nhds hy)

private theorem w_lim (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ W z.1 r z.2) (axis t) (𝓝 (1 / t)) := by
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  apply ((gap_lim_closed ht hr).div ha (show t ≠ 0 by linarith [ht.1])).congr
  intro z
  unfold W
  rw [Pi.div_apply]
  ring

private theorem speed_lim (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ z.1 * pivotSpeed k z.1 r z.2 + log z.2) (axis t)
      (𝓝 (if k then 0 else 1 / t)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  have hy := (hp.mono_right nhdsWithin_le_nhds).const_sub 1
  have hL := ((pl_zero (sub_pos.mpr ht.2)).comp ((ha.const_sub 1).prodMk hp)).mul
    (hy.rpow_const (p := r-1) (.inl (by norm_num)))
  have hd := (norms r ht.2).1
  have hb : Tendsto (fun z : ℝ × ℝ ↦ if k then 1/z.1 - W z.1 r z.2 else 1/z.1) (axis t)
      (𝓝 (if k then 0 else 1/t)) := by
    have hi := (tendsto_const_nhds (x := (1:ℝ))).div ha ht0.ne'
    cases k
    · exact hi
    simpa using hi.sub (w_lim ht hr)
  have h := (hb.add hL).div hd one_ne_zero
  simp only [zero_mul, add_zero, div_one] at h
  apply h.congr'
  filter_upwards [ea ht0] with z hz
  have hx := hz.2.1
  have hy' := sub_pos.mpr hz.2.2
  have ht' := hz.1
  simp only [pivotSpeed, W, dN, Function.comp_apply, Pi.div_apply]
  field_simp
  ring

private theorem da_lim (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun z : ℝ × ℝ ↦ daY k z.1 r z.2) (axis t) (𝓝 ((1,0,0), 1/t * (-1/t))) ∧
    Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ z.1 * pivotSpeed k z.1 r z.2) (axis t) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  have hp' := hp.mono_right nhdsWithin_le_nhds
  have h := speed_lim k ht hr
  have hu {f : ℝ × ℝ → ℝ} (hf : Tendsto f (axis t) (𝓝 0))
      (hl : Tendsto (fun z ↦ f z * log z.2) (axis t) (𝓝 0)) :
      Tendsto (fun z ↦ f z * pivotSpeed k z.1 r z.2) (axis t) (𝓝 0) := by
    have h' := ((hf.mul h).sub hl).div ha ht0.ne'
    simp only [zero_mul, sub_zero, zero_div] at h'
    apply h'.congr'
    filter_upwards [ea ht0] with z hz
    have := hz.1
    rw [Pi.div_apply]
    field_simp
    ring
  refine ⟨?_, hu (pa_zero ht0) (pl_zero ht0)⟩
  have hpL : Tendsto (fun z : ℝ × ℝ ↦ z.2 * log z.2) (axis t) (𝓝 0) := by
    simpa [Function.comp_def] using (continuous_mul_log.tendsto _).comp hp'
  have hL : Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ (1 - z.1) * log z.2) (axis t) (𝓝 0) :=
    (pl_zero (sub_pos.mpr ht.2)).comp ((ha.const_sub 1).prodMk hp)
  have hP := ((ha.const_sub 1).mul (hu (small_lim ht.2) hL)).sub hL
  simp only [mul_zero, sub_zero] at hP
  have hW : Tendsto (fun z : ℝ × ℝ ↦ daW k z.1 r z.2) (axis t) (𝓝 (1/t * (-1/t))) := by
    apply (w_lim ht hr).mul
    cases k
    · simpa [neg_div] using (tendsto_const_nhds (x := (0:ℝ)) |>.sub h)
    simpa using ((tendsto_const_nhds (x := (-1:ℝ))).div ha ht0.ne').sub h
  refine Tendsto.prodMk_nhds (Tendsto.prodMk_nhds tendsto_const_nhds
    (Tendsto.prodMk_nhds (hu hp' hpL) ?_)) hW
  apply hP.congr
  intro z
  ring

private theorem limits (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ A B₀ : ℝ,
      Tendsto (fun z : ℝ × ℝ ↦ dpS k z.1 r z.2) (axis t) (𝓝 A) ∧
      Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 * daS k z.1 r z.2) (axis t) (𝓝 0) ∧
      Tendsto (fun z : ℝ × ℝ ↦ daJ k z.1 r z.2) (axis t) (𝓝 B₀) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : Tendsto (fun z : ℝ × ℝ ↦ z.1) (axis t) (𝓝 t) := tendsto_fst
  have hp : Tendsto (fun z : ℝ × ℝ ↦ z.2) (axis t) (𝓝[>] 0) := tendsto_snd
  have hp' := hp.mono_right nhdsWithin_le_nhds
  have hX : Tendsto (fun z : ℝ × ℝ ↦ X z.1 z.2) (axis t) (𝓝 (t,0,0)) :=
    ha.prodMk_nhds (hp'.prodMk_nhds (small_lim ht.2))
  have hY : Tendsto (fun z : ℝ × ℝ ↦ Y z.1 r z.2) (axis t) (𝓝 ((t,0,0), 1/t)) :=
    hX.prodMk_nhds (w_lim ht hr)
  obtain ⟨hU,hV,hJ⟩ := smooth k (x := (t,0,0)) ht0 zero_lt_one le_rfl r (1/t)
  have hU' := hU.continuousAt.tendsto.comp hX
  obtain ⟨hA,hW⟩ := da_lim k ht hr
  have hj := smooth_eval hJ hY hA
  have h₁ := (smooth_eval hU hX hA.fst_nhds).mul (pl_zero ht0)
  have h₂ := hU'.mul hW
  have h₃ := (smooth_eval hV hY hA).mul (pa_zero ht0)
  have hs := (gap_lim_closed ht hr).mul ((h₁.add h₂).add h₃)
  simp only [mul_zero, add_zero] at hs
  have hPL : Tendsto (fun z : ℝ × ℝ ↦ log z.2 • dpX z.1 z.2) (axis t) (𝓝 (0,0,0)) := by
    have hl : Tendsto (fun z : ℝ × ℝ ↦ z.2 * log z.2) (axis t) (𝓝 0) := by
      simpa [Function.comp_def] using (continuous_mul_log.tendsto _).comp hp'
    have hu : Tendsto (fun z : ℝ × ℝ ↦ z.2 ^ (1 - z.1) * log z.2) (axis t) (𝓝 0) :=
      (pl_zero (sub_pos.mpr ht.2)).comp ((ha.const_sub 1).prodMk hp)
    have h := hu.mul (ha.const_sub 1)
    rw [zero_mul] at h
    apply (Tendsto.prodMk_nhds (tendsto_const_nhds (x := (0:ℝ))) (hl.prodMk_nhds h)).congr
    intro z
    simp only [dpX, Prod.smul_mk, smul_eq_mul, mul_zero, Prod.mk.injEq]
    constructor
    · trivial
    constructor <;> ring
  have hdp := Tendsto.prodMk_nhds (tendsto_const_nhds (x := (0:ℝ)))
    (hp'.prodMk_nhds ((small_lim ht.2).mul (ha.const_sub 1)))
  have hdy := hdp.prodMk_nhds ((norms r ht.2).1.sub (ha.mul (w_lim ht hr)))
  have hu := ((smooth_eval hU hX hPL).add hU').add (smooth_eval hV hY hdy)
  refine ⟨_, _, hu, ?_, hj⟩
  apply hs.congr'
  filter_upwards [ea ht0] with z hz
  have := hz.2.1
  simp only [daS, daY, Function.comp_apply]
  field_simp

private theorem gap_jac (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hp : p ∈ Ioo (0 : ℝ) (1 / 2)) : gap t r p ≤ 6 * (p * jac t r p) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hp1 : p < 1 := by linarith [hp.2]
  have hx := hp.1
  have hy := sub_pos.mpr hp1
  have h : p ≤ p ^ t := by
    simpa using rpow_le_rpow_of_exponent_ge hx hp1.le ht.2.le
  apply (gap_le_power_add ht0 (show r ∈ Icc (-1 : ℝ) 1 from ⟨hr.1, by linarith [hr.2]⟩)
    ⟨hx.le,hp.2.le⟩).trans
  rw [jac, mul_left_comm p, mul_add p, rpow_sub_one hx.ne', mul_div_cancel₀ _ hx.ne']
  nlinarith [mul_pos hx (rpow_pos_of_pos hy (r - 1)), ht.1, ht.2]

/-- Both score derivatives have at most a simple pole in the gap.
The derivative of the scaled location score stays bounded. -/
theorem uniform_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ e ∈ Ioo (0 : ℝ) 1, ∀ p ∈ Ioo (0 : ℝ) e,
      (∃ d : ℝ, HasDerivAt (pivotScore k t r) d p ∧ |d| * gap t r p ≤ C * jac t r p) ∧
      ∀ a : ℝ, |a - t| ≤ e → ∀ v : ℝ → ℝ, ∀ g : ℝ, v a = p →
        HasDerivAt v (v a * pivotSpeed k a r (v a)) a →
        (∀ᶠ z in 𝓝 a, gap z r (v z) = (if k then 1 else z / t) * g) →
        ∃ A B : ℝ, HasDerivAt (fun z ↦ pivotScore k z r (v z)) A a ∧
          HasDerivAt (fun z ↦ scaledLocation z r (v z)) B a ∧
          |gap a r p * A| ≤ C ∧ |B| ≤ C := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨A₀,B₀,hp₀,hs₀,hj₀⟩ := limits k ht hr
  obtain ⟨s, hs, u, hu, hsu⟩ := eventually_prod_iff.mp
    ((hp₀.abs.eventually_lt_const (lt_add_one _)).and
      ((hs₀.abs.eventually_lt_const (by norm_num : |(0:ℝ)| < 1)).and
        ((hj₀.abs.eventually_lt_const (lt_add_one _)).and (ea ht0))))
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp hs
  obtain ⟨η,hη,hη'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hu
  let e := min (δ/2) (min η (1/2))
  let C := 6 * (|A₀| + 1) + (|B₀| + 1)
  have he : 0 < e := lt_min (half_pos hδ) (lt_min hη (by norm_num))
  have h2 : e ≤ 1/2 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨C, by unfold C; positivity, e, ⟨he, by linarith⟩, fun p hp ↦ ?_⟩
  have hp' : p ∈ Ioo (0:ℝ) (1/2) := ⟨hp.1, hp.2.trans_le h2⟩
  have hp'' : p ∈ Ioo (0:ℝ) 1 := ⟨hp.1, by linarith [hp'.2]⟩
  have hpu : u p := hη' ⟨hp.1,hp.2.trans_le ((min_le_right _ _).trans (min_le_left _ _))⟩
  constructor
  · refine ⟨_, p_deriv k ht0 r hp'', ?_⟩
    have hb : |dpS k t r p| < |A₀| + 1 := (hsu (hδ' (Metric.mem_ball_self hδ)) hpu).1
    have hC : 6 * |dpS k t r p| ≤ C := by unfold C; linarith [abs_nonneg B₀]
    have := hp.1
    rw [abs_div, abs_of_pos hp.1]
    apply (mul_le_mul_of_nonneg_left (gap_jac ht hr hp')
      (by positivity : 0 ≤ |dpS k t r p| / p)).trans
    exact le_trans (by field_simp; exact le_rfl)
      (mul_le_mul_of_nonneg_right hC (jac_pos ht0 hp'').le)
  intro a ha v g hv hd hg
  have has : s a := by
    apply hδ'
    rw [Metric.mem_ball, Real.dist_eq]
    exact ha.trans_lt ((min_le_left _ _).trans_lt (half_lt_self hδ))
  obtain ⟨_,hA,hB,ha0,hp₁⟩ := hsu has hpu
  obtain ⟨h₁,h₂⟩ := a_deriv k ha0 ht0 (hv.symm ▸ hp'') hd hg
  refine ⟨_, daJ k a r (v a), h₁, ?_, ?_, ?_⟩
  · apply h₂.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds ha0, hd.continuousAt.eventually
      (Ioo_mem_nhds (show 0 < v a from hv.symm ▸ hp''.1)
        (show v a < 1 from hv.symm ▸ hp''.2))] with z hz hz'
    exact (J_eq hz r hz').symm
  · rw [hv]
    exact hA.le.trans (show 1 ≤ C by unfold C; linarith [abs_nonneg A₀, abs_nonneg B₀])
  rw [hv]
  exact hB.le.trans (show |B₀| + 1 ≤ C by unfold C; linarith [abs_nonneg A₀])

theorem uniform (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ e ∈ Ioo (0 : ℝ) 1, ∀ p ∈ Ioo (0 : ℝ) e,
      (∃ d : ℝ, HasDerivAt (pivotScore k t r) d p ∧ |d| * gap t r p ≤ C * jac t r p) ∧
      ∀ a : ℝ, |a - t| ≤ e → ∀ v : ℝ → ℝ, ∀ g : ℝ, v a = p →
        HasDerivAt v (v a * pivotSpeed k a r (v a)) a →
        (∀ᶠ z in 𝓝 a, gap z r (v z) = (if k then 1 else z / t) * g) →
        ∃ A B : ℝ, HasDerivAt (fun z ↦ pivotScore k z r (v z)) A a ∧
          HasDerivAt (fun z ↦ scaledLocation z r (v z)) B a ∧
          |gap a r p * A| ≤ C ∧ |B| ≤ C :=
  uniform_closed k ⟨ht.1.le, ht.2⟩ hr

end Asymptotics.FKMLMixed.PivotLeft
