module

public import Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood derivatives in both FKML shapes with fixed endpoints

At an interior observation, compare the trial quantile equation along
straight lines through its true probability. The signs of their slopes
determine the derivative of the inverse probability. This yields the full
directional derivative of the shape log likelihood.

## Deviations
Both physical endpoints are fixed. This calculation does not allow
the observation to hit a moving support boundary.
-/

@[expose] public section
noncomputable section

open Real Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {t r p L d : ℝ}

def project (w v : ℝ × ℝ) : ℝ := w.1*v.1+w.2*v.2

def trialProb (L d a b : ℝ) := cdfGap a b ((1+a/b)*d/L)

private def line (p v x : ℝ) := p + x*v

private theorem line_zero (p v : ℝ) : line p v 0 = p := by simp [line]

private theorem line_deriv (p v : ℝ) : HasDerivAt (line p v) v 0 := by
  unfold line
  simpa only [one_mul] using ((hasDerivAt_id' (0:ℝ)).mul_const v).const_add p

private def test (t r p L d : ℝ) (w : ℝ × ℝ) (v x : ℝ) :=
  gap (line t w.1 x) (line r w.2 x) (line p v x) -
    (1+line t w.1 x/line r w.2 x)*d/L

private theorem test_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * d / L) (w : ℝ × ℝ) (v : ℝ) :
    HasDerivAt (test t r p L d w v)
      (jac t r p * (v - project w (displacement t r p))) 0 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha := line_deriv t w.1
  have hb := line_deriv r w.2
  have hu := line_deriv p v
  have hab := ha.div hb (by rw [line_zero]; exact hr.ne')
  have h₁ := hu.rpow ha (by rw [line_zero]; exact hx)
  have h₂ := (hu.const_sub 1).rpow hb (by rw [line_zero]; exact hy)
  have h := (h₁.add (hab.mul (h₂.const_sub 1))).sub
    (((hab.const_add 1).mul_const d).div_const L)
  simp only [line_zero, Pi.div_apply] at h
  have hd : d/L = r * gap t r p / (r+t) := by
    rw [he]
    field_simp
  refine HasDerivAt.congr_of_eventuallyEq ?_ (f := fun x ↦
    line p v x ^ line t w.1 x + (line t w.1 x / line r w.2 x) *
      (1-(1-line p v x)^line r w.2 x) - (1+line t w.1 x/line r w.2 x)*d/L) ?_
  · convert h using 1
    rw [mul_div_assoc _ d L, hd]
    simp only [project,displacement,flux,numerator,jac,sub_sub_cancel,add_comm ((1-p)^(r-1)),
      add_comm r t,gap,FKMLWindows.opposite,ite_eq_right hr.ne']
    field_simp
    ring
  · have h0 : 0 < line r w.2 0 := by simpa only [line_zero] using hr
    filter_upwards [hb.continuousAt.eventually (lt_mem_nhds h0)] with x hb'
    simp only [test,gap,FKMLWindows.opposite,ite_eq_right hb'.ne']
    ring

private theorem trial_eq (ht : 0 < t) (hr : 0 < r) (hL : 0 < L) (hd : d ∈ Ioo 0 L) :
    trialProb L d t r ∈ Ioo (0:ℝ) 1 ∧ gap t r (trialProb L d t r) = (1+t/r)*d/L := by
  have hw : 0 < 1+t/r := by positivity
  obtain ⟨u,hu,he⟩ := solve_gap ht hr (show (1+t/r)*d/L ∈ Ioo 0 (1+t/r) from
    ⟨div_pos (mul_pos hw hd.1) hL,(div_lt_iff₀ hL).mpr (mul_lt_mul_of_pos_left hd.2 hw)⟩)
  have hc : trialProb L d t r = u := by
    unfold trialProb
    rw [← he]
    exact gap_cdf_eq ht _ hu
  rw [hc]
  exact ⟨hu,he⟩

private theorem prob_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L) (hd : d ∈ Ioo 0 L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * d / L) (w : ℝ × ℝ) :
    HasDerivAt (fun x ↦ trialProb L d (line t w.1 x) (line r w.2 x))
      (project w (displacement t r p)) 0 := by
  let A := line t w.1
  let B := line r w.2
  let P := fun x ↦ trialProb L d (A x) (B x)
  have hP : P 0 = p := by
    unfold P A B trialProb
    rw [line_zero,line_zero,← he]
    exact gap_cdf_eq ht _ hp
  have hnear (a b : ℝ) (s : Set ℝ) (hs : s ∈ 𝓝 a) :
      ∀ᶠ x in 𝓝[≠] (0:ℝ), line a b x ∈ s := by
    apply Eventually.filter_mono nhdsWithin_le_nhds
    apply (line_deriv a b).continuousAt.eventually
    rwa [line_zero]
  have htest (v : ℝ) : ∀ᶠ x in 𝓝[≠] (0:ℝ),
      (slope (test t r p L d w v) 0 x < 0 ↔ v < slope P 0 x) ∧
      (0 < slope (test t r p L d w v) 0 x ↔ slope P 0 x < v) := by
    filter_upwards [hnear t w.1 _ (Ioi_mem_nhds ht),hnear r w.2 _ (Ioi_mem_nhds hr),
      hnear p v _ (Ioo_mem_nhds hp.1 hp.2), self_mem_nhdsWithin] with x ha hb hu hx
    obtain ⟨hq,hg⟩ := trial_eq ha hb hL hd
    have hlo : test t r p L d w v x < 0 ↔ p + x*v < P x := by
      unfold test
      rw [sub_neg, ← hg]
      exact (gap_strictMonoOn ha _).lt_iff_lt hu hq
    have hhi : 0 < test t r p L d w v x ↔ P x < p + x*v := by
      unfold test
      rw [sub_pos, ← hg]
      exact (gap_strictMonoOn ha _).lt_iff_lt hq hu
    have hz : test t r p L d w v 0 = 0 := by simp only [test,line_zero,he,sub_self]
    rw [slope_def_field,slope_def_field,hz,hP,sub_zero,sub_zero]
    rcases lt_or_gt_of_ne (show x ≠ 0 from hx) with h|h
    · rw [div_lt_iff_of_neg h, lt_div_iff_of_neg h, lt_div_iff_of_neg h,
        div_lt_iff_of_neg h, zero_mul, hhi,hlo,mul_comm v]
      constructor <;> constructor <;> intro h' <;> linarith
    · rw [div_lt_iff₀ h, lt_div_iff₀ h, lt_div_iff₀ h,
        div_lt_iff₀ h, zero_mul, hhi,hlo,mul_comm v]
      constructor <;> constructor <;> intro h' <;> linarith
  rw [hasDerivAt_iff_tendsto_slope, tendsto_order]
  constructor
  · intro v hv
    have h := (test_deriv ht hr hL hp he w v).tendsto_slope.eventually
      (gt_mem_nhds (mul_neg_of_pos_of_neg (jac_pos ht hp) (sub_neg.mpr hv)))
    filter_upwards [h, htest v] with x hx h' using h'.1.mp hx
  · intro v hv
    have h := (test_deriv ht hr hL hp he w v).tendsto_slope.eventually
      (lt_mem_nhds (mul_pos (jac_pos ht hp) (sub_pos.mpr hv)))
    filter_upwards [h, htest v] with x hx h' using h'.2.mp hx

theorem trialProb_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L) (hd : d ∈ Ioo 0 L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * d / L) (w : ℝ × ℝ) :
    HasDerivAt (fun x : ℝ ↦ trialProb L d (t+x*w.1) (r+x*w.2))
      (project w (displacement t r p)) 0 :=
  prob_deriv ht hr hL hd hp he w

/-- Shape score identity in any direction, using the same log likelihood as
the endpoint chart. L and d are fixed throughout the variation. -/
theorem log_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L) (hd : d ∈ Ioo 0 L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap t r p = (1 + t / r) * d / L) (w : ℝ × ℝ) :
    HasDerivAt (fun x : ℝ ↦ endpointLog (t+x*w.1) (r+x*w.2) L d 0)
      (project w (score t r p)) 0 := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha := line_deriv t w.1
  have hb := line_deriv r w.2
  let P := fun x ↦ trialProb L d (line t w.1 x) (line r w.2 x)
  have hP : P 0 = p := by
    unfold P trialProb
    rw [line_zero,line_zero,← he]
    exact gap_cdf_eq ht _ hp
  have hu : HasDerivAt P (project w (displacement t r p)) 0 := prob_deriv ht hr hL hd hp he w
  have h₁ := hu.rpow (ha.sub_const 1) (by rw [hP]; exact hx)
  have h₂ := (hu.const_sub 1).rpow (hb.sub_const 1) (by rw [hP]; exact hy)
  have h₃ := ((h₁.add h₂).log (by simp only [Pi.add_apply,hP,line_zero]; positivity)).neg
  have h₄ := ((hasDerivAt_const (0:ℝ) 1).div ha (by rw [line_zero]; exact ht.ne')).add
    ((hasDerivAt_const (0:ℝ) 1).div hb (by rw [line_zero]; exact hr.ne'))
  have h₅ := (hasDerivAt_const (0:ℝ) L).div h₄ (by
    simp only [Pi.add_apply,Pi.div_apply,line_zero]; positivity)
  have h := h₃.sub (h₅.log (by simp only [Pi.add_apply,Pi.div_apply,line_zero]; positivity))
  simp only [hP, line_zero, Pi.div_apply, Pi.add_apply, neg_mul, zero_mul, zero_sub,
    one_mul, show t-1-1=t-2 by ring, show r-1-1=r-2 by ring] at h
  simp only [endpointLog,add_zero]
  convert h using 1
  · rfl
  simp only [project, score, component, FKMLFractionalDensity.score, numerator, flux, displacement,
    jac, sub_sub_cancel, add_comm ((1-p)^(r-1)), add_comm r t]
  field_simp
  ring

/-- Both shape equations at an interior fit. Only local optimality along
fixed-endpoint shape directions is needed. -/
theorem score_zero {n : ℕ} {p d : ℕ → ℝ} (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hd : ∀ i < n, d i ∈ Ioo 0 L) (hp : ∀ i < n, p i ∈ Ioo (0 : ℝ) 1)
    (he : ∀ i < n, gap t r (p i) = (1 + t / r) * d i / L)
    (hm : ∀ w : ℝ × ℝ, IsLocalMax (fun x : ℝ ↦ ∑ i ∈ Finset.range n,
      endpointLog (t+x*w.1) (r+x*w.2) L (d i) 0) 0) :
    ∑ i ∈ Finset.range n, score t r (p i) = 0 := by
  have h (w : ℝ × ℝ) : ∑ i ∈ Finset.range n, project w (score t r (p i)) = 0 := by
    apply (hm w).hasDerivAt_eq_zero
    exact HasDerivAt.fun_sum fun i hi ↦ log_deriv ht hr hL (hd i (Finset.mem_range.mp hi))
      (hp i (Finset.mem_range.mp hi)) (he i (Finset.mem_range.mp hi)) w
  apply Prod.ext
  · simpa [project, Prod.fst_sum] using h (1,0)
  · simpa [project, Prod.snd_sum] using h (0,1)

end Asymptotics.FKMLJoint
