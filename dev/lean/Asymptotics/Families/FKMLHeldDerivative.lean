module

public import Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood derivative along constrained FKML curves

Compare the moving inverse probability to linear test paths. The quantile
equation separates the shape contribution from the derivative of the left
endpoint, which also changes the physical span.

## Deviations
The right endpoint is fixed. Both shapes are positive and the observation
must lie strictly inside the original support.
-/

public section
noncomputable section
open Real Set Filter Topology Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {a b g : ℝ → ℝ} {t r p L y u v w : ℝ}

private def velocity (t r p L u v w : ℝ) :=
  project (u,v) (displacement t r p) + w * (1+t/r-gap t r p) / L / jac t r p

private def probe (a b g : ℝ → ℝ) (p L y z x : ℝ) :=
  gap (a x) (b x) (line p z x) - (1 + a x / b x) * (y + g x) / (L + g x)

private theorem probe_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * y / L)
    (ha : HasDerivAt a u 0) (hb : HasDerivAt b v 0) (hg : HasDerivAt g w 0)
    (h0 : a 0 = t) (h1 : b 0 = r) (h2 : g 0 = 0) (z : ℝ) :
    HasDerivAt (probe a b g p L y z)
      (jac t r p * (z - velocity t r p L u v w)) 0 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hu := line_deriv p z
  have hab := ha.div hb (by rw [h1]; exact hr.ne')
  have h₁ := hu.rpow ha (by rw [line_zero]; exact hx)
  have h₂ := (hu.const_sub 1).rpow hb (by rw [line_zero]; exact hy)
  have h := (h₁.add (hab.mul (h₂.const_sub 1))).sub
    (((hab.const_add 1).mul (hg.const_add y)).div (hg.const_add L) (by simpa [h2] using hL.ne'))
  simp only [line_zero,Pi.mul_apply,Pi.div_apply,h0,h1,h2,add_zero] at h
  have hd : y/L = r * gap t r p / (r+t) := by
    rw [he]
    field_simp
  refine HasDerivAt.congr_of_eventuallyEq ?_ (f := fun x ↦
    line p z x ^ a x + (a x / b x) * (1-(1-line p z x)^b x) -
      (1+a x/b x)*(y+g x)/(L+g x)) ?_
  · convert h using 1
    unfold velocity
    have hj := jac_pos (r := r) ht hp
    rw [mul_sub, mul_add, mul_div_cancel₀ _ hj.ne']
    have he' : y = (r * gap t r p / (r+t)) * L := (div_eq_iff hL.ne').mp hd
    rw [he']
    simp only [project,displacement,flux,numerator,jac,sub_sub_cancel,add_comm ((1-p)^(r-1)),
      add_comm r t,gap,FKMLWindows.opposite,ite_eq_right hr.ne']
    field_simp
    ring
  · have h₀ : 0 < b 0 := h1.symm ▸ hr
    filter_upwards [hb.continuousAt.eventually (lt_mem_nhds h₀)] with x hb'
    simp only [probe,gap,FKMLWindows.opposite,ite_eq_right hb'.ne']
    ring

private theorem moving_prob (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hy : y ∈ Ioo 0 L) (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * y / L)
    (ha : HasDerivAt a u 0) (hb : HasDerivAt b v 0) (hg : HasDerivAt g w 0)
    (h0 : a 0 = t) (h1 : b 0 = r) (h2 : g 0 = 0) :
    HasDerivAt (fun x ↦ trialProb (L+g x) (y+g x) (a x) (b x))
      (velocity t r p L u v w) 0 := by
  let P := fun x ↦ trialProb (L+g x) (y+g x) (a x) (b x)
  have hP : P 0 = p := by
    unfold P trialProb
    rw [h0,h1,h2,add_zero,add_zero,← he]
    exact gap_cdf_eq ht _ hp
  have htest (z : ℝ) : ∀ᶠ x in 𝓝[≠] (0:ℝ),
      (slope (probe a b g p L y z) 0 x < 0 ↔ z < slope P 0 x) ∧
      (0 < slope (probe a b g p L y z) 0 x ↔ slope P 0 x < z) := by
    have ha' := ha.continuousAt.eventually (lt_mem_nhds (show 0 < a 0 by rwa [h0]))
    have hb' := hb.continuousAt.eventually (lt_mem_nhds (show 0 < b 0 by rwa [h1]))
    have hg' := (hg.const_add y).continuousAt.eventually
      (lt_mem_nhds (show 0 < y + g 0 by simpa [h2] using hy.1))
    have hu' : ∀ᶠ x in 𝓝 (0:ℝ), line p z x ∈ Ioo (0:ℝ) 1 := by
      apply (line_deriv p z).continuousAt.eventually
      rw [line_zero]
      exact Ioo_mem_nhds hp.1 hp.2
    filter_upwards [Eventually.filter_mono nhdsWithin_le_nhds (ha'.and (hb'.and (hg'.and hu'))),
      self_mem_nhdsWithin] with x h hx
    obtain ⟨ha₀,hb₀,hg₀,hu⟩ := h
    have hdx : y + g x ∈ Ioo 0 (L + g x) := ⟨hg₀,add_lt_add_left hy.2 _⟩
    obtain ⟨hq,hg₁⟩ := trial_eq ha₀ hb₀ (hdx.1.trans hdx.2) hdx
    have hlo : probe a b g p L y z x < 0 ↔ p + x*z < P x := by
      unfold probe
      rw [sub_neg,← hg₁]
      exact (gap_strictMonoOn ha₀ _).lt_iff_lt hu hq
    have hhi : 0 < probe a b g p L y z x ↔ P x < p + x*z := by
      unfold probe
      rw [sub_pos,← hg₁]
      exact (gap_strictMonoOn ha₀ _).lt_iff_lt hq hu
    have hz : probe a b g p L y z 0 = 0 := by
      simp only [probe,line_zero,h0,h1,h2,add_zero,he,sub_self]
    rw [slope_def_field,slope_def_field,hz,hP,sub_zero,sub_zero]
    rcases lt_or_gt_of_ne (show x ≠ 0 from hx) with h|h
    · rw [div_lt_iff_of_neg h, lt_div_iff_of_neg h, lt_div_iff_of_neg h,
        div_lt_iff_of_neg h, zero_mul, hhi,hlo,mul_comm z]
      constructor <;> constructor <;> intro h' <;> linarith
    · rw [div_lt_iff₀ h, lt_div_iff₀ h, lt_div_iff₀ h,
        div_lt_iff₀ h, zero_mul, hhi,hlo,mul_comm z]
      constructor <;> constructor <;> intro h' <;> linarith
  rw [hasDerivAt_iff_tendsto_slope,tendsto_order]
  have hd := probe_deriv ht hr hL hp he ha hb hg h0 h1 h2
  constructor
  · intro z hz
    have h := (hd z).tendsto_slope.eventually
      (gt_mem_nhds (mul_neg_of_pos_of_neg (jac_pos ht hp) (sub_neg.mpr hz)))
    filter_upwards [h,htest z] with x hx h' using h'.1.mp hx
  · intro z hz
    have h := (hd z).tendsto_slope.eventually
      (lt_mem_nhds (mul_pos (jac_pos ht hp) (sub_pos.mpr hz)))
    filter_upwards [h,htest z] with x hx h' using h'.2.mp hx

/-- The derivative along any joint shape and left-endpoint perturbation. -/
theorem curve_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hy : y ∈ Ioo 0 L) (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * y / L)
    (ha : HasDerivAt a u 0) (hb : HasDerivAt b v 0) (hg : HasDerivAt g w 0)
    (h0 : a 0 = t) (h1 : b 0 = r) (h2 : g 0 = 0) :
    HasDerivAt (fun x ↦ endpointLog (a x) (b x) L y (g x))
      (project (u, v) (score t r p) + w * endpointScore t r p / L) 0 := by
  have hx := hp.1
  have hy' := sub_pos.mpr hp.2
  let P := fun x ↦ trialProb (L+g x) (y+g x) (a x) (b x)
  have hP : P 0 = p := by
    unfold P trialProb
    rw [h0,h1,h2,add_zero,add_zero,← he]
    exact gap_cdf_eq ht _ hp
  have hu : HasDerivAt P (velocity t r p L u v w) 0 :=
    moving_prob ht hr hL hy hp he ha hb hg h0 h1 h2
  have h₁ := hu.rpow (ha.sub_const 1) (by rw [hP]; exact hx)
  have h₂ := (hu.const_sub 1).rpow (hb.sub_const 1) (by rw [hP]; exact hy')
  have h₃ := ((h₁.add h₂).log (by simp only [Pi.add_apply,hP,h0,h1]; positivity)).neg
  have h₄ := ((hasDerivAt_const (0:ℝ) 1).div ha (by rw [h0]; exact ht.ne')).add
    ((hasDerivAt_const (0:ℝ) 1).div hb (by rw [h1]; exact hr.ne'))
  have h₅ := (hg.const_add L).div h₄ (by
    simp only [Pi.add_apply,Pi.div_apply,h0,h1]; positivity)
  have h := h₃.sub (h₅.log (by
    simp only [Pi.add_apply,Pi.div_apply,h0,h1,h2,add_zero]; positivity))
  simp only [hP,h0,h1,h2,Pi.div_apply,Pi.add_apply,neg_mul,zero_mul,zero_sub,add_zero,
    one_mul,show t-1-1=t-2 by ring,show r-1-1=r-2 by ring] at h
  convert h using 1
  · rfl
  simp only [velocity,project,score,component,endpointScore,FKMLFractionalDensity.score,
    numerator,flux,displacement,jac,sub_sub_cancel,add_comm ((1-p)^(r-1)),add_comm r t]
  field_simp
  ring

end Asymptotics.FKMLHeld
