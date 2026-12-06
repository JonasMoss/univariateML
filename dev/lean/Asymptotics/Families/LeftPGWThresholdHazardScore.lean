module
public import Asymptotics.Families.LeftPGWThresholdLayerBound

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftPGWThresholdHazardScore
open LeftPGWThresholdScore LeftPGWThresholdHazard

noncomputable def hScore (a u : ℝ) := (1-u*log (1+u))/a

theorem hScore_eq {a : ℝ} (ha : 0<a) (d : ℝ) :
    hScore a (exp (a*d)-1)=score a d := by
  unfold hScore score
  rw [show 1+(exp (a*d)-1)=exp (a*d) by ring,log_exp]
  field_simp [ha.ne']
  ring

theorem hScore_deriv {a u : ℝ} (hu : 0≤u) :
    HasDerivAt (hScore a) (-(log (1+u)+u/(1+u))/a) u := by
  have H := ((hasDerivAt_const u (1:ℝ)).sub
    ((hasDerivAt_id u).mul (((hasDerivAt_const u (1:ℝ)).add (hasDerivAt_id u)).log
    (by linarith : 1+u≠0)))).div_const a
  convert H using 1
  · rfl
  · simp only [id_eq,zero_add,one_mul,zero_sub,Pi.add_apply]
    ring

theorem hScore_lipschitz {a x y : ℝ} (ha : 0<a) (hx : 0≤x) (hy : 0≤y) :
    |hScore a x-hScore a y|≤(1+x+y)/a*|x-y| := by
  have hlog {v : ℝ} (hv : 0≤v) : 0≤log (1+v) ∧ log (1+v)≤v := by
    exact ⟨log_nonneg (by linarith),by linarith [log_le_sub_one_of_pos (show 0<1+v by linarith)]⟩
  have h {u v : ℝ} (hu : 0≤u) (huv : u≤v) :
      log (1+v)-log (1+u)≤v-u := by
    rw [← log_div (by linarith) (by linarith)]
    have H := log_le_sub_one_of_pos (div_pos (show 0<1+v by linarith) (show 0<1+u by linarith))
    apply H.trans
    apply (sub_le_iff_le_add).mpr
    apply (div_le_iff₀ (show 0<1+u by linarith)).mpr
    nlinarith [mul_nonneg hu (sub_nonneg.mpr huv)]
  have H {u v : ℝ} (hu : 0≤u) (huv : u≤v) :
      |hScore a u-hScore a v|≤(1+u+v)/a*|u-v| := by
    have hv := hu.trans huv
    have hg : 0≤log (1+v)-log (1+u) := sub_nonneg.mpr (log_le_log (by linarith) (by linarith))
    have he : 0≤v*log (1+v)-u*log (1+u) := sub_nonneg.mpr
      (mul_le_mul huv (sub_nonneg.mp hg) (hlog hu).1 hv)
    unfold hScore
    rw [← sub_div,show 1-u*log (1+u)-(1-v*log (1+v))=v*log (1+v)-u*log (1+u) by ring,
      abs_of_nonneg (div_nonneg he ha.le),abs_of_nonpos (sub_nonpos.mpr huv)]
    have H1 := mul_le_mul_of_nonneg_left (h hu huv) hu
    have H2 := mul_le_mul_of_nonneg_left (hlog hv).2 (sub_nonneg.mpr huv)
    rw [div_mul_eq_mul_div]
    apply (div_le_div_iff_of_pos_right ha).2
    nlinarith only [H1,H2,show 0≤v-u by linarith]
  rcases le_total x y with hxy| hyx
  · exact H hx hxy
  · rw [abs_sub_comm (hScore a x),abs_sub_comm x,show 1+x+y=1+y+x by ring]
    exact H hy hyx

#print axioms hScore_lipschitz
end Asymptotics.LeftPGWThresholdHazardScore
