module

public import Asymptotics.Families.FKMLFractionalEdge
public import Mathlib.Analysis.Calculus.LocalExtr.Basic
import all Asymptotics.Families.FKMLWindows
import Mathlib.Analysis.Calculus.Deriv.Inverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Full FKML derivative for one moving endpoint

With two positive shapes the full span is σ(1/t + 1/r). Moving the left
endpoint out by h adds h to the span and to the inward distance of each
fixed observation. Reflecting the data swaps the shapes and gives the
right endpoint calculation.

## Deviations
All derivatives are interior. The score identity at a local maximum assumes
the other endpoint and shapes can be held fixed while varying this endpoint.
-/

@[expose] public section
noncomputable section

open Set Filter Topology Real
namespace Asymptotics.FKMLFractional

variable {t r p L d : ℝ}

private theorem local_inverse (ht : 0 < t) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1)
    {s : Set ℝ} (hs : s ∈ 𝓝 p) :
    ∀ᶠ y in 𝓝 (gap t r p), cdfGap t r y ∈ s ∧ gap t r (cdfGap t r y) = y := by
  obtain ⟨a,b,hpab,hab⟩ := mem_nhds_iff_exists_Ioo_subset.mp
    (inter_mem hs (Ioo_mem_nhds hp.1 hp.2))
  obtain ⟨l,hal,hlp⟩ := exists_between hpab.1
  obtain ⟨u,hpu,hub⟩ := exists_between hpab.2
  have hl := (hab (show l ∈ Ioo a b from ⟨hal,hlp.trans hpab.2⟩)).2
  have hu := (hab (show u ∈ Ioo a b from ⟨hpab.1.trans hpu,hub⟩)).2
  have hin : Icc l u ⊆ Ioo a b := Icc_subset_Ioo hal hub
  have hc : ContinuousOn (gap t r) (Icc l u) :=
    fun x hx ↦ (gap_continuousAt t r (hab (hin hx)).2).continuousWithinAt
  have hm := gap_strictMonoOn ht r
  filter_upwards [Ioo_mem_nhds (hm hl hp hlp) (hm hp hu hpu)] with y hy
  obtain ⟨q,hq,rfl⟩ := intermediate_value_Icc (hlp.trans hpu).le hc (Ioo_subset_Icc_self hy)
  have he : cdfGap t r (gap t r q) = q := gap_cdf_eq ht r (hab (hin hq)).2
  rw [he]
  exact ⟨(hab (hin hq)).1, rfl⟩

theorem cdfGap_deriv (ht : 0 < t) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (cdfGap t r) (jac t r p)⁻¹ (gap t r p) := by
  have he : cdfGap t r (gap t r p) = p := gap_cdf_eq ht r hp
  have hc : ContinuousAt (cdfGap t r) (gap t r p) := by
    rw [ContinuousAt, he]
    exact fun _ hs ↦ (local_inverse ht r hp hs).mono (fun _ h ↦ h.1)
  apply HasDerivAt.of_local_left_inverse (f := gap t r) hc _ (jac_pos ht hp).ne'
  · exact (local_inverse ht r hp univ_mem).mono (fun _ h ↦ h.2)
  · rw [he]
    exact gap_deriv ht hp

/-- Full endpoint score multiplied by the fitted span. -/
def endpointScore (t r p : ℝ) :=
  (1 + t/r - gap t r p) * FKMLFractionalDensity.score t r p - 1

/-- Single-observation log likelihood for an outward displacement h,
at original span L and inward distance d. -/
def endpointLog (t r L d h : ℝ) :=
  FKMLFractionalDensity.logDensity t r (cdfGap t r ((1+t/r)*(d+h)/(L+h))) -
    log ((L+h)/(1/t+1/r))

theorem endpointLog_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hd : gap t r p = (1 + t / r) * d / L) :
    HasDerivAt (endpointLog t r L d) (endpointScore t r p / L) 0 := by
  let x := fun h : ℝ ↦ (1+t/r)*(d+h)/(L+h)
  have hx : x 0 = gap t r p := by simp [x, hd]
  have hi := hasDerivAt_id' (0 : ℝ)
  have hu := hi.const_add L
  have hx' : HasDerivAt x ((1+t/r-gap t r p)/L) 0 := by
    convert (((hi.const_add d).const_mul (1+t/r)).div hu (by simpa using hL.ne')) using 1
    rw [hd]
    simp only [add_zero]
    field_simp
  have hc : HasDerivAt (cdfGap t r) (jac t r p)⁻¹ (x 0) := by
    rw [hx]
    exact cdfGap_deriv ht r hp
  have hd' : HasDerivAt (FKMLFractionalDensity.logDensity t r)
      (FKMLFractionalDensity.score t r p * jac t r p) (cdfGap t r (x 0)) := by
    rw [hx, show cdfGap t r (gap t r p) = p from gap_cdf_eq ht r hp]
    exact (FKMLFractionalDensity.score_derivative ht hp).2.2
  have hσ := (hu.div_const (1/t+1/r)).log (by positivity)
  have hj := jac_pos (r := r) ht hp
  convert ((hd'.comp 0 (hc.comp 0 hx')).sub hσ) using 1
  · rfl
  simp only [add_zero]
  unfold endpointScore
  field_simp

theorem endpointLog_sum_deriv {n : ℕ} {p d : ℕ → ℝ}
    (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : ∀ i < n, p i ∈ Ioo (0 : ℝ) 1)
    (hd : ∀ i < n, gap t r (p i) = (1 + t / r) * d i / L) :
    HasDerivAt (fun h ↦ ∑ i ∈ Finset.range n, endpointLog t r L (d i) h)
      ((∑ i ∈ Finset.range n, endpointScore t r (p i)) / L) 0 := by
  rw [Finset.sum_div]
  exact HasDerivAt.fun_sum fun i hi ↦ endpointLog_deriv ht hr hL
    (hp i (Finset.mem_range.mp hi)) (hd i (Finset.mem_range.mp hi))

/-- The exact full score equation at any interior likelihood maximum. -/
theorem endpointScore_sum_zero {n : ℕ} {p d : ℕ → ℝ}
    (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : ∀ i < n, p i ∈ Ioo (0 : ℝ) 1)
    (hd : ∀ i < n, gap t r (p i) = (1 + t / r) * d i / L)
    (hm : IsLocalMax (fun h ↦ ∑ i ∈ Finset.range n, endpointLog t r L (d i) h) 0) :
    ∑ i ∈ Finset.range n, endpointScore t r (p i) = 0 := by
  exact (div_eq_zero_iff.mp (hm.hasDerivAt_eq_zero
    (endpointLog_sum_deriv ht hr hL hp hd))).resolve_right hL.ne'

/-- Replacing the interior probability by its complement interchanges
the two fitted distances. -/
theorem gap_reflect (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hd : gap t r p = (1 + t / r) * d / L) :
    gap r t (1-p) = (1 + r / t) * (L - d) / L := by
  simp only [gap, FKMLWindows.opposite, ite_eq_right hr.ne', ite_eq_right ht.ne',
    sub_sub_cancel] at hd ⊢
  field_simp at hd ⊢
  linear_combination -hd

/-- Right endpoint moves outward, keeping the left endpoint fixed. -/
def rightEndpointLog (t r L d h : ℝ) :=
  FKMLFractionalDensity.logDensity t r (cdfGap t r ((1+t/r)*d/(L+h))) -
    log ((L+h)/(1/t+1/r))

theorem rightEndpointLog_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hd : gap t r p = (1 + t / r) * d / L) :
    HasDerivAt (rightEndpointLog t r L d) (endpointScore r t (1-p) / L) 0 := by
  have hq : 1-p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, by linarith [hp.1]⟩
  apply (endpointLog_deriv hr ht hL hq (gap_reflect ht hr hL hd)).congr_of_eventuallyEq
  let x := fun h : ℝ ↦ (1+t/r)*d/(L+h)
  have hx : Tendsto x (𝓝 0) (𝓝 (gap t r p)) := by
    rw [show gap t r p = x 0 by simp [x,hd]]
    exact ContinuousAt.tendsto (continuousAt_const.div
      (continuousAt_const.add continuousAt_id) (by simpa using hL.ne'))
  filter_upwards [hx.eventually (local_inverse ht r hp (Ioo_mem_nhds hp.1 hp.2)),
    lt_mem_nhds (neg_neg_of_pos hL)] with h hh hhL
  have hL' : 0 < L+h := by linarith
  let q := cdfGap t r (x h)
  have hq' : 1-q ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hh.1.2, sub_lt_self _ hh.1.1⟩
  have he : gap r t (1-q) = (1+r/t)*(L-d+h)/(L+h) := by
    rw [show L-d+h = L+h-d by ring]
    exact gap_reflect ht hr hL' hh.2
  have he' : cdfGap r t ((1+r/t)*(L-d+h)/(L+h)) = 1-q := by
    rw [← he]
    exact gap_cdf_eq hr t hq'
  unfold rightEndpointLog endpointLog FKMLFractionalDensity.logDensity
  rw [he', sub_sub_cancel, add_comm (1/r), add_comm ((1-q) ^ (r-1))]

end Asymptotics.FKMLFractional
