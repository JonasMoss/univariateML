module

public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLContactFit
public import Asymptotics.Basic.RelativeArgmax
public import Asymptotics.Face.Exponential
import Mathlib.Tactic

set_option linter.style.header false

/-! # Information projection for regular FKML fits at a contact shape, issue #142

The coordinates are scale and the two shapes. At a fixed contact endpoint,
holding location equates the scale and contact-shape increments. Holding the contact
shape fixes its increment to zero.

## Deviations
The regular opposite shape may be on the lower face.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

def cone (t : ℝ) (f : Free) : Set V :=
  {z | z 1 ≤ 0 ∧ (f.scale = false → z 0 = 0) ∧ (f.loc = false → z 0 = z 1) ∧
    (f.slow = false → z 2 = 0) ∧ (t = -1 → 0 ≤ z 2) ∧ (f.fast = false → z 1 = 0)}

theorem cone_zero (t : ℝ) (f : Free) : (0:V) ∈ cone t f := by simp [cone]

theorem cone_closed (t : ℝ) (f : Free) : IsClosed (cone t f) := by
  have hi (p : Prop) (g : V → Prop) (hg : IsClosed {z | g z}) :
      IsClosed {z | p → g z} := by
    by_cases h : p
    · simpa only [h,true_implies] using hg
    simp [h]
  have hc (j : Fin 3) : Continuous (fun z : V ↦ z j) := by fun_prop
  exact (isClosed_le (hc 1) continuous_const).inter
    ((hi (f.scale = false) _ (isClosed_eq (hc 0) continuous_const)).inter
    ((hi (f.loc = false) _ (isClosed_eq (hc 0) (hc 1))).inter
    ((hi (f.slow = false) _ (isClosed_eq (hc 2) continuous_const)).inter
      ((hi (t = -1) _ (isClosed_le continuous_const (hc 2))).inter
        (hi (f.fast = false) _ (isClosed_eq (hc 1) continuous_const))))))

theorem cone_convex (t : ℝ) (f : Free) : Convex ℝ (cone t f) := by
  intro x hx y hy a b ha hb _
  simp only [cone,mem_ofPred_eq,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
  refine ⟨add_nonpos (mul_nonpos_of_nonneg_of_nonpos ha hx.1)
    (mul_nonpos_of_nonneg_of_nonpos hb hy.1),?_,?_,?_,?_,?_⟩
  · intro h; simp [hx.2.1 h,hy.2.1 h]
  · intro h; rw [hx.2.2.1 h,hy.2.2.1 h]
  · intro h; simp [hx.2.2.2.1 h,hy.2.2.2.1 h]
  · intro h
    exact add_nonneg (mul_nonneg ha (hx.2.2.2.2.1 h)) (mul_nonneg hb (hy.2.2.2.2.1 h))
  · intro h; simp [hx.2.2.2.2.2 h,hy.2.2.2.2.2 h]

def cost (t : ℝ) (Z x : V) : ℝ :=
  (∫ u, ⟪scores t u,x⟫^2 ∂unitLaw)/2 - ⟪Z,x⟫

open Classical in
def optimum (t : ℝ) (f : Free) (Z : V) : V :=
  if h : (info t).PosDef then
    Face.argmax (cone_closed t f) (cone_zero t f) (matrixInformation h) Z
  else 0

theorem continuous_optimum (t : ℝ) (f : Free) : Continuous (optimum t f) := by
  unfold optimum
  by_cases h : (info t).PosDef
  · simp only [dite_eq_left h]
    exact (argmax_lipschitz (cone_closed t f) (cone_convex t f) (cone_zero t f)
      (matrixInformation h)).continuous
  simp only [dite_eq_right h]
  exact continuous_const

theorem optimum_mem (t : ℝ) (f : Free) (Z : V) : optimum t f Z ∈ cone t f := by
  unfold optimum
  split
  · exact (argmax_spec _ _ _ _).1
  exact cone_zero t f

variable {t : ℝ} (ht : ScoreMoments unitLaw (scores t) (info t))

include ht

theorem cost_eq (Z x : V) :
    cost t Z x = criterion (Matrix.toEuclideanCLM (𝕜:=ℝ) (info t)) Z x := by
  rw [cost,criterion,← ht.variance x,variance_eq_integral (ht.square_integrable x).aemeasurable]
  simp [ht.centered x]

theorem optimum_growth (f : Free) :
    ∃ k > (0:ℝ), ∀ Z x : V, x ∈ cone t f →
      k*‖x-optimum t f Z‖^2 ≤ cost t Z x - cost t Z (optimum t f Z) := by
  let A := matrixInformation ht.posDef
  refine ⟨A.curvature/2,half_pos A.positive,?_⟩
  intro Z x hx
  rw [cost_eq ht,cost_eq ht,optimum,dite_eq_left ht.posDef]
  obtain ⟨hu,hmin⟩ := argmax_spec (cone_closed t f) (cone_zero t f) A Z
  exact growth (cone_convex t f) A hu hx hmin

theorem optimum_min (f : Free) (Z : V) : IsMinOn (cost t Z) (cone t f) (optimum t f Z) := by
  obtain ⟨k,hk,hg⟩ := optimum_growth ht f
  intro x hx
  exact sub_nonneg.mp ((mul_nonneg hk.le (sq_nonneg _)).trans (hg Z x hx))

theorem optimum_unique (f : Free) (Z : V) {x : V} (hx : x ∈ cone t f)
    (hmin : IsMinOn (cost t Z) (cone t f) x) : x = optimum t f Z := by
  obtain ⟨k,hk,hg⟩ := optimum_growth ht f
  by_contra h
  exact (mul_pos hk (sq_pos_of_pos (norm_pos_iff.mpr (sub_ne_zero.mpr h)))).not_ge
    ((hg Z x hx).trans (sub_nonpos.mpr (hmin (optimum_mem t f Z))))

theorem optimum_stable (f : Free) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {Z x : ℕ → Ω → V} (hb : BoundedInProbability P (fun n w ↦ optimum t f (Z n w)))
    (h : ∀ R > (0:ℝ), ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      let u := optimum t f (Z i.1 i.2)
      ‖u‖ ≤ R → x i.1 i.2 ∈ cone t f ∧
        cost t (Z i.1 i.2) (x i.1 i.2) ≤ cost t (Z i.1 i.2) u + ε*(1+‖x i.1 i.2‖^2)) :
    TendstoInMeasure P (fun n w ↦ x n w - optimum t f (Z n w)) atTop (fun _ ↦ 0) := by
  obtain ⟨k,hk,hg⟩ := optimum_growth ht f
  apply tendsto_of_relative_growth (x:=x) hk hb
  intro R hR ε hε
  filter_upwards [h R hR ε hε] with i hi hu
  obtain ⟨hx,hle⟩ := hi hu
  exact (mul_le_mul_of_nonneg_right (half_le_self hk.le) (sq_nonneg _)).trans
    ((hg _ _ hx).trans (sub_le_iff_le_add'.mpr hle))

end Asymptotics.FKMLContact.Vector
