module

public import UnivariateML.Family.Powbend
public import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-!
# One-sided cutoff score on the zeta face

## Deviations

We hold the exponent fixed. The score proof assumes a finite first
rank moment, and differentiating the mean at zero uses a finite second
moment. No extension of the normalizer to negative cutoffs is assumed.
-/

@[expose] public section

open Set Filter Topology Real
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Boundary

noncomputable section

variable {s w : ℝ} {n : ℕ}

theorem valid (hs : 1 < s) (hw : 0 ≤ w) : (s,w) ∈ domain :=
  hw.eq_or_lt.elim (fun h ↦ Or.inr ⟨h.symm,hs⟩) Or.inl

theorem lower_power (s w : ℝ) (k : ℕ) :
    weight (s-1,w) k = weight (s,w) k * rank k := by
  rw [weight,weight,← exp_log (rank_pos k),← exp_add]
  simp only [potential]
  congr 1
  ring

theorem derivative_atom (s w : ℝ) (k : ℕ) :
    HasDerivAt (fun u ↦ weight (s,u) k) (-weight (s-1,w) k) w := by
  rw [lower_power]
  have h := ((hasDerivAt_const w (-s * log (rank k))).sub
    ((hasDerivAt_id' w).mul_const (rank k))).exp
  simpa [weight,potential] using h

private theorem secant_aux (s : ℝ) {u v : ℝ} (hu : 0 ≤ u) (hv : u < v) (k : ℕ) :
    ‖_root_.slope (fun t ↦ weight (s,t) k) u v‖ ≤ weight (s-1,0) k := by
  obtain ⟨c,hc,he⟩ := exists_hasDerivAt_eq_slope (fun t ↦ weight (s,t) k)
    (fun t ↦ -weight (s-1,t) k) hv
    (fun t _ ↦ (derivative_atom s t k).continuousAt.continuousWithinAt)
    (fun t _ ↦ derivative_atom s t k)
  rw [slope_def_field,← he,norm_neg,Real.norm_of_nonneg (weight_pos _ _).le]
  rw [weight,weight,exp_le_exp,potential,potential]
  dsimp
  linarith [mul_nonneg (hu.trans hc.1.le) (rank_pos k).le]

theorem derivative_Z (hs : 2 < s) (hw : 0 ≤ w) :
    HasDerivWithinAt (fun u ↦ Z (s,u)) (-Z (s-1,w)) (Ici 0) w := by
  let F (u : ℝ) (k : ℕ) := _root_.slope (fun t ↦ weight (s,t) k) w u
  let L := 𝓝[Ici 0 \ {w}] w
  have h (k : ℕ) : Tendsto (fun u ↦ F u k) L (𝓝 (-weight (s-1,w) k)) :=
    hasDerivWithinAt_iff_tendsto_slope.mp (derivative_atom s w k).hasDerivWithinAt
  have hbd : ∀ᶠ u in L, ∀ k, ‖F u k‖ ≤ weight (s-1,0) k := by
    filter_upwards [self_mem_nhdsWithin] with u hu
    intro k
    rcases lt_or_gt_of_ne (show u ≠ w from hu.2) with h|h
    · unfold F
      rw [slope_comm]
      exact secant_aux s hu.1 h k
    · exact secant_aux s hw h k
  have ht := tendsto_tsum_of_dominated_convergence
    (summable_weight (valid (show 1 < s-1 by linarith) le_rfl)) h hbd
  rw [tsum_neg] at ht
  apply hasDerivWithinAt_iff_tendsto_slope.mpr
  refine ht.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with u hu
  simp only [F,slope_def_field,tsum_div_const]
  rw [(summable_weight (valid (show 1 < s by linarith) (show 0 ≤ u from hu.1))).tsum_sub
    (summable_weight (valid (by linarith) hw))]
  rfl

def mean (s w : ℝ) := Z (s-1,w) / Z (s,w)
def info (s : ℝ) := Z (s-1-1,0) / Z (s,0) - mean s 0 ^ 2

theorem derivative_mean (hs : 3 < s) :
    HasDerivWithinAt (mean s) (-info s) (Ici 0) 0 := by
  have h0 := (Z_pos (valid (show 1 < s by linarith) le_rfl)).ne'
  have h := (derivative_Z (show 2 < s-1 by linarith) le_rfl).div
    (derivative_Z (show 2 < s by linarith) le_rfl) h0
  unfold info mean
  convert h using 1
  field_simp
  ring

def total (x : Fin n → ℕ) := ∑ i, rank (x i)
def objective (s : ℝ) (x : Fin n → ℕ) (w : ℝ) := logLik x (s,w)

theorem score (hs : 2 < s) (hw : 0 ≤ w) (x : Fin n → ℕ) :
    HasDerivWithinAt (objective s x) (n * mean s w - total x) (Ici 0) w := by
  let c := ∑ i, -s * log (rank (x i))
  have he : objective s x = fun t ↦ c - t * total x - n * log (Z (s,t)) := by
    ext t
    simp [objective,logLik,logMass,potential,Finset.sum_sub_distrib,total,c,Finset.mul_sum]
  have hd := (derivative_Z hs hw).log (Z_pos (valid (by linarith) hw)).ne'
  rw [he]
  have h := ((hasDerivAt_const w c).sub
    ((hasDerivAt_id' w).mul_const (total x))).hasDerivWithinAt.sub
      (hd.const_mul (n : ℝ))
  convert h using 1
  unfold mean
  ring

theorem strict_objective (hs : 1 < s) (x : Fin n → ℕ) (hn : 0 < n) :
    StrictConcaveOn ℝ (Ici 0) (objective s x) := by
  refine ⟨convex_Ici _, ?_⟩
  intro p hp q hq hne a b ha hb hab
  have h := (strict_logLik x hn).2 (valid hs hp) (valid hs hq)
    (fun he ↦ hne (congrArg Prod.snd he)) ha hb hab
  have he : a • (s,p) + b • (s,q) = (s,a • p + b • q) := by
    ext <;> simp [← add_mul,hab]
  rw [he] at h
  exact h

theorem contact (hs : 2 < s) (x : Fin n → ℕ)
    (hm : IsMaxOn (objective s x) (Ici 0) 0) : (n : ℝ) * mean s 0 ≤ total x := by
  have h := (score hs le_rfl x).mono (Ioi_subset_Ici_self)
  apply sub_nonpos.mp
  apply le_of_tendsto ((hasDerivWithinAt_iff_tendsto_slope' (lt_irrefl _)).mp h)
  filter_upwards [self_mem_nhdsWithin] with u hu
  rw [slope_def_field]
  exact div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hm (le_of_lt hu)))
    (sub_nonneg.mpr (le_of_lt hu))

theorem positive_fit (hs : 2 < s) (x : Fin n → ℕ) (hn : 0 < n) (hw : 0 < w)
    (hm : IsMaxOn (objective s x) (Ici 0) w) :
    total x = (n : ℝ) * mean s w ∧ total x < (n : ℝ) * mean s 0 := by
  have h := strict_objective (show 1 < s by linarith) x hn
  have he := (hm.isLocalMax (Ici_mem_nhds hw)).hasDerivAt_eq_zero
    ((score hs hw.le x).hasDerivAt (Ici_mem_nhds hw))
  refine ⟨(sub_eq_zero.mp he).symm, sub_pos.mp ?_⟩
  have hlt : objective s x 0 < objective s x w := by
    apply lt_of_le_of_ne (hm le_rfl)
    intro h'
    have hm' : IsMaxOn (objective s x) (Ici 0) 0 := fun u hu ↦ (hm hu).trans h'.ge
    exact hw.ne (h.eq_of_isMaxOn hm' hm le_rfl hw.le)
  refine lt_of_lt_of_le ?_ (h.concaveOn.slope_le_of_hasDerivWithinAt le_rfl hw.le hw
    (score hs le_rfl x))
  rw [slope_def_field]
  exact div_pos (sub_pos.mpr hlt) (sub_pos.mpr hw)

end
end Asymptotics.Powbend.Boundary

end
