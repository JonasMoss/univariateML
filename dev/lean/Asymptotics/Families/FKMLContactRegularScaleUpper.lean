module

public import Asymptotics.Families.FKMLRegularTaylor
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # A one-sided score bound for scale and the opposite shape

Issue #142. For a negative opposite shape the pure scale score is bounded
above. At a nonnegative shape, combining log scale with four times the
shape score gives a negative leading term at the opposite endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t b y v K : ℝ}

private theorem velocity_identity (b : ℝ) (hy : y ∈ Ioo (0:ℝ) 1) :
    tail b y - b*velocity b y = -(y^b*log y) := by
  have he : (fun a ↦ a * -tail a y) = fun a ↦ y^a-1 := by
    ext a
    by_cases h : a = 0
    · simp [h]
    rw [tail,ite_eq_right h]
    field_simp
    ring
  have h := (hasDerivAt_id' b).mul (shape_deriv ⟨hy.1,hy.2.le⟩ b)
  change HasDerivAt (fun a ↦ a * -tail a y) _ b at h
  rw [he] at h
  have hd := h.unique (((hasDerivAt_id' b).const_rpow hy.1).sub_const 1)
  linarith

private theorem velocity_compare {z : ℝ} (b K : ℝ) (hy : 0 < y) (hz : y ≤ z)
    (hz' : z ≤ 1) (hlog : log z ≤ -K) :
    velocity b z - K*tail b z ≤ velocity b y - K*tail b y := by
  rcases hz.eq_or_lt with rfl|h
  · exact le_rfl
  have hd (x : ℝ) (hx : x ∈ Icc y z) :
      HasDerivAt (fun x ↦ velocity b x - K*tail b x)
        (x^(b-1)*log x - K*(-(x^(b-1)))) x :=
    (velocity_deriv ⟨hy.trans_le hx.1,hx.2.trans hz'⟩ b).sub
      ((tail_deriv b (hy.trans_le hx.1)).const_mul K)
  obtain ⟨u,hu,he⟩ := exists_hasDerivAt_eq_slope _ _ h
    (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ hd x (Ioo_subset_Icc_self hx))
  have hu' := hy.trans hu.1
  have hu'' := (log_le_log hu' hu.2.le).trans hlog
  rw [eq_div_iff (sub_pos.mpr h).ne'] at he
  have hn := mul_nonpos_of_nonpos_of_nonneg
    (show u^(b-1)*log u-K*(-(u^(b-1))) ≤ 0 by
      linarith [mul_le_mul_of_nonneg_left hu'' (rpow_nonneg hu'.le (b-1))]) (sub_nonneg.mpr h.le)
  linarith

private theorem velocity_near (ht : t ∈ Ico (0:ℝ) 1) (hK : t*K < 1) :
    ∀ᶠ y in 𝓝[>] (0:ℝ), K*tail t y < velocity t y := by
  rcases ht.1.eq_or_lt with h|h
  · subst t
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one,
      tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot (-2*K))] with y hy hl
    rw [velocity_zero ⟨hy.1,hy.2.le⟩,tail,ite_eq_left rfl]
    nlinarith [mul_lt_mul_of_neg_left hl (log_neg hy.1 hy.2)]
  have hl : Tendsto (tail t) (𝓝[>] 0) (𝓝 (1/t)) := by
    have hc : ContinuousAt (tail t) 0 := by
      unfold tail
      simp only [ite_eq_right h.ne']
      fun_prop (disch := first | exact Or.inr h.le | exact h.ne')
    simpa [tail,h.ne',zero_rpow h.ne'] using hc.continuousWithinAt (s:=Ioi 0) |>.tendsto
  have hp := hl.const_mul (1-t*K)
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one,
    (tendsto_log_mul_rpow_nhdsGT_zero h).neg.eventually_lt hp
      (by rw [neg_zero]; exact mul_pos (sub_pos.mpr hK) (one_div_pos.mpr h))] with y hy he
  have hid := velocity_identity t hy
  apply (mul_lt_mul_iff_right₀ h).mp
  linarith

private theorem ratio_near (ht : t ∈ Ico (0:ℝ) 1) (hK : t*K < 1) :
    ∃ z ∈ Ioo (0:ℝ) 1, ∀ᶠ b in 𝓝 t, ∀ y ∈ Ioo (0:ℝ) z, K*tail b y ≤ velocity b y := by
  have ho : ∀ᶠ z in 𝓝[>] (0:ℝ), z ∈ Ioo (0:ℝ) 1 := Ioo_mem_nhdsGT zero_lt_one
  obtain ⟨z,hz,hz',hl⟩ := (ho.and ((velocity_near ht hK).and
      (tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot (-K))))).exists
  have hz0 : z ∈ Ioc (0:ℝ) 1 := ⟨hz.1,hz.2.le⟩
  have hc : ContinuousAt (fun b ↦ K*tail b z) t := continuousAt_const.mul
    (by simpa only [Pi.neg_def,neg_neg] using (shape_deriv hz0 t).continuousAt.neg)
  refine ⟨z,hz,?_⟩
  filter_upwards [hc.eventually_lt (velocity_shape_deriv hz0 t).continuousAt hz']
    with b hb y hy
  linarith [velocity_compare b K hy.1 hy.2.le hz.2.le hl.le]

private theorem score_form (b c v : ℝ) :
    scaleScore 1 b v + c*rightScore 1 b v =
      (tail b (1-v)-(1-v)-c*velocity b (1-v))*contribution b 1 (1-v)-1 +
      c*((1-v)^(b-1)*(-log (1-v))/(1+(1-v)^(b-1))) := by
  simp only [scaleScore,rightScore,leftScore,locationScore,quantile,displacement,
    show tail 1 v = 1-v by simp [tail],show ∀ u, contribution 1 b u = 0 by simp [contribution],
    sub_self,rpow_zero,div_eq_mul_inv]
  rw [add_comm ((1-v)^(b-1))]
  ring

private theorem score_coarse (hb : b < 1) (hv : v ∈ Ioo (0:ℝ) 1) {c : ℝ} (hc : 0 ≤ c) :
    scaleScore 1 b v + c*rightScore 1 b v ≤
      (1-b)*tail (-b) (1-v) + c*(-log (1-v)) := by
  have hy : 1-v ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩
  have hL := log_neg hy.1 hy.2
  have hV := velocity_compare b 0 hy.1 hy.2.le le_rfl (by simp)
  simp [show velocity b 1 = 0 by simp [velocity]] at hV
  have ht := same_bound (b:=1) hb hy
  rw [abs_of_pos (tail_pos_local (-b) hy)] at ht
  have hA : 0 ≤ contribution b 1 (1-v) := by
    have := sub_pos.mpr hb
    have := hy.1
    unfold contribution
    positivity
  have hs := mul_le_mul_of_nonneg_right
    (show tail b (1-v)-(1-v)-c*velocity b (1-v) ≤ tail b (1-v) by
      linarith [hy.1,mul_nonneg hc hV]) hA
  have hP := rpow_pos_of_pos hy.1 (b-1)
  rw [score_form]
  refine add_le_add (by linarith only [hs,(le_abs_self _).trans ht])
    (mul_le_mul_of_nonneg_left ?_ hc)
  rw [div_le_iff₀ (by positivity)]
  linarith

private theorem score_scaled (b : ℝ) (hv : v ∈ Ioo (0:ℝ) 1) :
    let y := 1-v
    let a := y^(b-1)
    let z := y^(1-b)
    (scaleScore 1 b v + 4*rightScore 1 b v + 1)*(1+a)^2*y =
      a * (((1-b)+4*(1+z))*tail b y - 4*(1+b*z)*velocity b y - (1-b)*y) := by
  have hy := sub_pos.mpr hv.2
  have ha := rpow_pos_of_pos hy (b-1)
  have hid := velocity_identity b ⟨hy,sub_lt_self _ hv.1⟩
  rw [show (1-v)^b = (1-v)*(1-v)^(b-1) by rw [rpow_sub_one hy.ne',mul_div_cancel₀ _ hy.ne']] at hid
  dsimp only
  rw [score_form,contribution,show b-2 = b-1-1 by ring,rpow_sub_one hy.ne' (b-1),
    sub_self,rpow_zero,add_comm ((1-v)^(b-1)) 1,show 1-b=-(b-1) by ring,rpow_neg hy.le]
  generalize (1-v)^(b-1) = A at *
  field_simp
  linear_combination -4*(1+A)*hid

private theorem near_score (ht : t ∈ Ico (0:ℝ) 1) :
    ∃ d ∈ Ioo (0:ℝ) 1, ∀ᶠ b in 𝓝 t, ∀ v ∈ Ioo (0:ℝ) 1, 1-v < d →
      scaleScore 1 b v + 4*rightScore 1 b v ≤ 0 := by
  let K := (3-t)/2
  have hk : t*K < 1 := by
    unfold K
    nlinarith [sq_nonneg (1-t),ht.2]
  obtain ⟨z,hz,hz'⟩ := ratio_near ht hk
  let F := fun x : ℝ × ℝ ↦
    (1-x.1)+4*(1+x.2^(1-x.1))-4*(1+x.1*x.2^(1-x.1))*K
  have hc : ContinuousAt F (t,0) := by
    have hp : ContinuousAt (fun x : ℝ × ℝ ↦ x.2^(1-x.1)) (t,0) :=
      continuousAt_snd.rpow (continuousAt_const.sub continuousAt_fst) (.inr (sub_pos.mpr ht.2))
    unfold F
    fun_prop
  have hneg : F (t,0) < 0 := by
    simp only [F,K,Real.zero_rpow (sub_pos.mpr ht.2).ne']
    linarith [ht.2]
  have H := hc.eventually (gt_mem_nhds hneg)
  rw [nhds_prod_eq] at H
  obtain ⟨U,hU,V,hV,hUV⟩ := eventually_prod_iff.mp H
  obtain ⟨d,hd,hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (mem_nhdsWithin_of_mem_nhds hV)
  refine ⟨min d z,⟨lt_min hd hz.1,(min_le_right _ _).trans_lt hz.2⟩,?_⟩
  filter_upwards [hz',hU,gt_mem_nhds ht.2,lt_mem_nhds (by linarith [ht.1] : -1 < t)]
    with b hb hu hb1 hb0 v hv hv'
  let y := 1-v
  let a := y^(b-1)
  let w := y^(1-b)
  have hy : 0 < y := sub_pos.mpr hv.2
  have hy' : y < 1 := sub_lt_self _ hv.1
  have ha : 0 < a := rpow_pos_of_pos hy _
  have hw : 0 < w := rpow_pos_of_pos hy _
  have hw1 : w ≤ 1 := rpow_le_one hy.le hy'.le (sub_pos.mpr hb1).le
  have hbw : 0 ≤ 1+b*w := by nlinarith [mul_lt_mul_of_pos_right hb0 hw]
  have hf : (1-b)+4*(1+w)-4*(1+b*w)*K < 0 :=
    hUV hu (hsub ⟨hy,(lt_min_iff.mp hv').1⟩)
  have hvb := hb y ⟨hy,(lt_min_iff.mp hv').2⟩
  have h1 := mul_nonpos_of_nonpos_of_nonneg hf.le (tail_pos_local b ⟨hy,hy'⟩).le
  have h2 := mul_le_mul_of_nonneg_left hvb (mul_nonneg (by norm_num : (0:ℝ) ≤ 4) hbw)
  have h3 : ((1-b)+4*(1+w))*tail b y - 4*(1+b*w)*velocity b y - (1-b)*y ≤ 0 := by
    linarith only [h1,h2,mul_pos (sub_pos.mpr hb1) hy]
  have hh := (score_scaled b hv).trans_le (mul_nonpos_of_nonneg_of_nonpos ha.le h3)
  have hp : 0 < (1+a)^2*y := by positivity
  have hh' : scaleScore 1 b v + 4*rightScore 1 b v + 1 ≤ 0 := by
    apply nonpos_of_mul_nonpos_left _ hp
    rw [← mul_assoc]
    exact hh
  linarith only [hh']

/-- A bounded upward direction, feasible even at the lower shape boundary. -/
theorem scale_opposite_upper (ht : t ∈ Ico (-1:ℝ) 1) :
    ∃ c M : ℝ, (t = -1 → c = 0) ∧ ∀ᶠ b in 𝓝 t, ∀ v ∈ Ioo (0:ℝ) 1,
      scaleScore 1 b v + c*rightScore 1 b v ≤ M := by
  rcases lt_or_ge t 0 with h|h
  · refine ⟨0,3*(1/(-t/2)), fun _ ↦ rfl,?_⟩
    filter_upwards [lt_mem_nhds (by linarith [ht.1] : -2 < t),
      gt_mem_nhds (by linarith : t < t/2)] with b hb₀ hb v hv
    have hy : 0 < 1-v := sub_pos.mpr hv.2
    have hb' : 0 < -b := by linarith
    have ht' : 0 < -t/2 := by linarith
    apply (score_coarse (by linarith : b < 1) hv le_rfl).trans
    rw [zero_mul,add_zero]
    apply mul_le_mul (by linarith) _ (tail_pos_local (-b) ⟨hy,sub_lt_self _ hv.1⟩).le (by norm_num)
    rw [tail,ite_eq_right hb'.ne']
    exact (div_le_div_of_nonneg_right (sub_le_self _ (rpow_nonneg hy.le _)) hb'.le).trans
      (one_div_le_one_div_of_le ht' (by linarith))
  obtain ⟨d,hd,hs⟩ := near_score ⟨h,ht.2⟩
  refine ⟨4,2*(1/d)+4*(-log d),fun he ↦ by linarith,?_⟩
  filter_upwards [hs,lt_mem_nhds (by linarith : -1 < t),gt_mem_nhds ht.2] with b hb hb₀ hb₁ v hv
  have hlog := neg_pos.mpr (Real.log_neg hd.1 hd.2)
  have hd' := hd.1
  rcases lt_or_ge (1-v) d with hy|hy
  · exact (hb v hv hy).trans (by positivity)
  apply (score_coarse hb₁ hv (by norm_num : (0:ℝ)≤4)).trans
  have hu : 1-v ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩
  have ht : tail (-b) (1-v) ≤ v/(1-v) :=
    (FKMLWindows.opposite_bounds (r:=-b) (by linarith) (by linarith) hv.1.le hv.2).2
  exact add_le_add (mul_le_mul (by linarith) (ht.trans (div_le_div₀ (by norm_num) hv.2.le hd' hy))
      (tail_pos_local _ hu).le (by norm_num))
    (mul_le_mul_of_nonneg_left (neg_le_neg (log_le_log hd' hy)) (by norm_num))

end Asymptotics.FKMLContact
