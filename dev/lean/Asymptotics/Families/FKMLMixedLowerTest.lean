module

public import Asymptotics.Families.FKMLMixedLowerStationary
public import Asymptotics.Families.FKMLCriticalHeldCost
public import Asymptotics.Families.FKMLRegularLowerSlope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A slow coordinate test in the mixed Fisher projection

The opposing shape at minus one is the only inequality in the
regular block. A short positive step and two nearby comparison
points bound the residual in this direction.

## Deviations
The quadratic comparison permits an arbitrary approximate optimum
and an endpoint charge. Its statistical hypotheses are verified later.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open FKMLCritical (projectClosed)

def space (t : ℝ) (f : Free) : Submodule ℝ V where
  carrier := {x | (f.loc = false → t * x 0 = x 1) ∧ (f.scale = false → x 0 = 0) ∧
    (f.fast = false → x 1 = 0)}
  zero_mem' := by simp
  add_mem' := by
    rintro x y ⟨ha,hb,hc⟩ ⟨hd,he,hf⟩
    exact ⟨fun h ↦ by simp [mul_add,ha h,hd h],fun h ↦ by simp [hb h,he h],
      fun h ↦ by simp [hc h,hf h]⟩
  smul_mem' := by
    rintro c x ⟨ha,hb,hc⟩
    exact ⟨fun h ↦ by simp [mul_left_comm t c,ha h],fun h ↦ by simp [hb h],fun h ↦ by simp [hc h]⟩

def face (t : ℝ) (f : Free) : TestedFace V where
  space := space t f
  coord := EuclideanSpace.proj 2
  other := 0
  dir := dir
  tangent := by simp [space,dir]
  unit := by simp [dir]
  fixed := by simp

def J (t r : ℝ) := Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)

theorem optimal (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (he : r = -1) (hf : f.slow = true) (Z : V) :
    (face t f).Optimal (J t r) Z (projectClosed ht hr f Z) := by
  have hid : (face t f).feasible = cone t r f := by
    ext x
    simp [TestedFace.feasible,face,space,cone,he,hf]
    tauto
  let H := matrixInformation (moments_closed ht hr).posDef
  obtain ⟨hx,hm⟩ := argmax_spec (cone_closed t r f) (cone_zero t r f) H Z
  rw [TestedFace.Optimal,hid]
  refine ⟨hx,fun y hy ↦ ?_⟩
  have h := variational (cone_convex _ _ _) H hx hy hm
  rw [← neg_sub,inner_neg_left,neg_nonpos]
  exact h

theorem cont (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (f : Free) :
    Continuous (projectClosed ht hr f) :=
  (argmax_lipschitz (cone_closed _ _ f) (cone_convex _ _ f) (cone_zero _ _ f)
    (matrixInformation (moments_closed ht hr).posDef)).continuous

theorem test {L : V →L[ℝ] V} (H : Information L) {B : ℝ}
    (hB : 0 < B) (hR : 0 < R) (hε : 0 < ε) :
    ∃ δ ∈ Ioc (0 : ℝ) 1, ∃ a ∈ Ioc (0 : ℝ) 1, a ≤ ε ∧
      ∀ Z X Y T : V, ‖Z‖ ≤ R → ‖Y‖ ≤ R → ‖X-Y‖ ≤ a → ‖T - Y‖ ≤ a →
      criterion L Z (X+δ • dir) ≤ criterion L Z T + B*δ^2 +
        a*(‖X+δ • dir‖^2 + ‖T‖^2) + a → -ε ≤ ⟪Z-L Y,dir⟫ := by
  let D := ‖L‖*R + R + ‖L‖
  let C := 2*D + 2*(R+2)^2 + 1
  let δ := min 1 (ε/(2*B))
  have hδ : 0 < δ := by unfold δ; positivity
  have hδ' : δ ≤ 1 := min_le_left _ _
  have hc : 0 < C := by unfold C D; positivity
  let a := min 1 (min ε (δ*ε/(2*C)))
  have ha : 0 < a := by unfold a; positivity
  have ha' : a ≤ 1 := min_le_left _ _
  have had := (le_div_iff₀ (by positivity : 0 < 2*C)).mp
    (show a ≤ δ*ε/(2*C) from (min_le_right _ _).trans (min_le_right _ _))
  have hbd := (le_div_iff₀ (by positivity : 0 < 2*B)).mp
    (show δ ≤ ε/(2*B) from min_le_right _ _)
  refine ⟨δ,⟨hδ,hδ'⟩,a,⟨ha,ha'⟩,(min_le_right _ _).trans (min_le_left _ _),?_⟩
  intro Z X Y T hZ hY hX hT h
  have hl : ‖L Y-Z‖ + ‖L‖ ≤ D :=
    add_le_add_left ((norm_sub_le _ _).trans (add_le_add
      ((L.le_opNorm _).trans (mul_le_mul_of_nonneg_left hY (norm_nonneg _))) hZ)) _
  have hd : ‖δ • dir‖ ≤ 1 := by rw [norm_smul,dir_norm,mul_one,Real.norm_of_nonneg hδ.le]; exact hδ'
  have hx₀ : ‖X+δ • dir‖ ≤ R+2 := (norm_add_le _ _).trans
    (by linarith [norm_sub_norm_le X Y])
  have ht₀ : ‖T‖ ≤ R+2 := by linarith [norm_sub_norm_le T Y]
  have hupper : criterion L Z T - criterion L Z Y ≤ D*a := by
    rw [criterion_sub H]
    have ht := (real_inner_le_norm (L (T-Y)) (T-Y)).trans
      (mul_le_mul_of_nonneg_right (L.le_opNorm _) (norm_nonneg _))
    have ht' := mul_le_of_le_one_right (by positivity : 0 ≤ ‖L‖ * ‖T - Y‖) (hT.trans ha')
    linarith only [ht,ht',real_inner_le_norm (L Y-Z) (T-Y),
      mul_le_mul hl hT (norm_nonneg _) (show 0 ≤ D by unfold D; positivity),
      show 0 ≤ ‖L‖*‖T - Y‖ by positivity]
  have hlower : -D*a - δ*⟪Z-L Y,dir⟫ ≤ criterion L Z (X+δ • dir) - criterion L Z Y := by
    rw [criterion_sub H]
    have h₁ := (real_inner_le_norm (L Y-Z) (Y-X)).trans
      (mul_le_mul ((le_add_of_nonneg_right (norm_nonneg _)).trans hl)
        ((norm_sub_rev Y X).trans_le hX) (norm_nonneg _) (by unfold D; positivity))
    have h₂ := (mul_nonneg H.positive.le (sq_nonneg _)).trans (H.lower (X+δ • dir-Y))
    rw [show X+δ • dir-Y = X-Y+δ • dir by abel] at h₂ ⊢
    rw [← neg_sub Z (L Y),inner_neg_left]
    simp only [inner_add_right,real_inner_smul_right] at h₂ ⊢
    rw [← neg_sub X Y,inner_neg_right,← neg_sub Z (L Y),inner_neg_left] at h₁
    linarith only [h₁,h₂]
  have hsmall := mul_le_mul_of_nonneg_left (add_le_add (pow_le_pow_left₀ (norm_nonneg _) hx₀ 2)
    (pow_le_pow_left₀ (norm_nonneg _) ht₀ 2)) ha.le
  apply le_of_mul_le_mul_left _ hδ
  unfold C at had
  linarith only [had,mul_le_mul_of_nonneg_right hbd hδ.le,hlower,hupper,h,hsmall]

end Asymptotics.FKMLMixed.Lower
