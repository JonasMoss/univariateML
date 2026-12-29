module

public import Asymptotics.Families.FKMLJointStationary
import Mathlib.Analysis.Calculus.Deriv.Prod
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Directional derivatives of the two shape scores

Separate direct shape variation at a fixed probability from motion of
the probability at fixed endpoints.

## Deviations
Derivatives are taken only in the open square with shapes between one third and one.
-/

@[expose] public section
noncomputable section
open Set Real Filter Topology MeasureTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

abbrev Pair := ℝ × ℝ
abbrev Frac := Ioo (1 / 2 : ℝ) 1

def raw (x : Pair × ℝ) := score x.1.1 x.1.2 x.2
def D (a b p : ℝ) := fderiv ℝ raw ((a,b),p)
def H (a b p : ℝ) (v : Pair) := D a b p (v,project v (displacement a b p))
def L (p : ℝ) := 1 + |log p| + |log (1-p)|

variable {a b p t r : ℝ}

theorem raw_smooth (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContDiffAt ℝ 1 raw ((a,b),p) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hp0 := hp.1
  have hq := sub_pos.mpr hp.2
  unfold raw score component numerator FKMLFractionalDensity.score
  fun_prop (disch := simp only [sub_sub_cancel]; positivity)

theorem raw_deriv (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasFDerivAt raw (D a b p) ((a,b),p) :=
  ((raw_smooth ha hb hp).differentiableAt one_ne_zero).hasFDerivAt

theorem cont_H (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) (v : Pair) :
    ContinuousAt (fun x : Pair × ℝ ↦ H x.1.1 x.1.2 x.2 v) ((a,b),p) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hp0 := hp.1
  have hq := sub_pos.mpr hp.2
  apply ((raw_smooth ha hb hp).continuousAt_fderiv one_ne_zero).clm_apply
    (g := fun x : Pair × ℝ ↦ (v,project v (displacement x.1.1 x.1.2 x.2)))
  apply ContDiffAt.continuousAt (𝕜 := ℝ) (n := 1)
  unfold project displacement flux numerator jac
  fun_prop (disch := simp only [sub_sub_cancel]; positivity)

theorem prob_score_deriv (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (score a b) (D a b p (0,1)) p := by
  exact (raw_deriv ha hb hp).comp_hasDerivAt p
    ((hasDerivAt_const p (a,b)).prodMk (hasDerivAt_id' p))

theorem direct_deriv (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1)
    (v : Pair) : HasDerivAt (fun x : ℝ ↦ score (a+x*v.1) (b+x*v.2) p)
      (D a b p (v,0)) 0 := by
  have h (c d : ℝ) : HasDerivAt (fun x : ℝ ↦ c+x*d) d 0 := by
    simpa using (((hasDerivAt_id' (0:ℝ)).mul_const d).const_add c)
  have hh := HasDerivAt.prodMk (HasDerivAt.prodMk (h a v.1) (h b v.2)) (hasDerivAt_const (0:ℝ) p)
  have hx : HasFDerivAt raw (D a b p) ((a+0*v.1,b+0*v.2),p) := by
    simpa using raw_deriv ha hb hp
  exact hx.comp_hasDerivAt 0 hh

theorem D_split (a b p : ℝ) (v : Pair) :
    H a b p v = D a b p (v,0) + project v (displacement a b p) • D a b p (0,1) := by
  unfold H
  rw [← map_smul,← map_add]
  simp

theorem trial_deriv {d l : ℝ} (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange)
    (hl : 0 < l) (hd : d ∈ Ioo 0 l) (v : Pair) :
    HasDerivAt (fun x : ℝ ↦ score (a+x*v.1) (b+x*v.2)
      (trialProb l d (a+x*v.1) (b+x*v.2))) (H a b (trialProb l d a b) v) 0 := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  obtain ⟨hp,he⟩ := trial_eq ha0 hb0 hl hd
  have h (c d : ℝ) : HasDerivAt (fun x : ℝ ↦ c+x*d) d 0 := by
    simpa using (((hasDerivAt_id' (0:ℝ)).mul_const d).const_add c)
  have hh := ((h a v.1).prodMk (h b v.2)).prodMk
    (trialProb_deriv ha0 hb0 hl hd hp he v)
  have hx : HasFDerivAt raw (D a b (trialProb l d a b))
      ((a+0*v.1,b+0*v.2),trialProb l d (a+0*v.1) (b+0*v.2)) := by
    simpa using raw_deriv ha hb hp
  exact hx.comp_hasDerivAt 0 hh

theorem H_smul (a b p c : ℝ) (v : Pair) : H a b p (c • v) = c • H a b p v := by
  rw [H,H,← map_smul]
  congr 1
  ext <;> simp [project]
  ring

end Asymptotics.FKMLJoint
