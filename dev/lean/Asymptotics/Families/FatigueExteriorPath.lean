module

public import Asymptotics.Families.FatigueExterior
public import Mathlib.Analysis.InnerProductSpace.PiL2
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-!
# Compact comparison sets and fixed-threshold paths

## Deviations

Only the two moving-threshold planes require a rectangle. For the
fixed-threshold plane we return a point on a prescribed sphere, which
need not lie on the straight line in physical coordinates.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.FatigueExterior

noncomputable section
local notation "W" => EuclideanSpace ℝ (Fin 3)

def point (t a b : ℝ) : W := WithLp.toLp 2 ![t,a,b]

theorem point_continuous {E : Type*} [TopologicalSpace E] {t a b : E → ℝ}
    {S : Set E} (ht : ContinuousOn t S) (ha : ContinuousOn a S) (hb : ContinuousOn b S) :
    ContinuousOn (fun z ↦ point (t z) (a z) (b z)) S := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact ht
  · exact ha
  · exact hb

theorem point_eta (z : W) : point (z 0) (z 1) (z 2) = z := by
  ext i; fin_cases i <;> rfl

theorem rectangles {A B d : ℝ} (hA : 0 < A) (hB : 0 < B) (hd : 0 < d)
    (t h R C : ℝ) :
    ∃ K : Set W, IsCompact K ∧ (∀ z ∈ K, 0 < z 1 ∧ 0 < z 2) ∧
      ∀ z : W, 0 < z 1 → 0 < z 2 → (z 1 = A ∨ z 2 = B) →
        (z 1)^2*z 2 ∈ Icc d R → t+h-z 0 ∈ Icc 0 C → z ∈ K := by
  let S := Icc d R ×ˢ Icc 0 C
  let f (x : ℝ × ℝ) := point (t+h-x.2) A (x.1/A^2)
  let g (x : ℝ × ℝ) := point (t+h-x.2) (√(x.1/B)) B
  have hc : IsCompact S := isCompact_Icc.prod isCompact_Icc
  have hf : ContinuousOn f S := point_continuous (by fun_prop) continuousOn_const (by fun_prop)
  have hg : ContinuousOn g S := point_continuous (by fun_prop) (by fun_prop) continuousOn_const
  refine ⟨f '' S ∪ g '' S,(hc.image_of_continuousOn hf).union (hc.image_of_continuousOn hg),
    ?_,?_⟩
  · rintro _ (⟨x,hx,rfl⟩|⟨x,hx,rfl⟩)
    · exact ⟨hA,div_pos (hd.trans_le hx.1.1) (by positivity : 0 < A^2)⟩
    · exact ⟨sqrt_pos.mpr (div_pos (hd.trans_le hx.1.1) hB),hB⟩
  intro z ha hb hold hu hw
  rcases hold with rfl|rfl
  · refine Or.inl ⟨(_, _),⟨hu,hw⟩,?_⟩
    change point (t+h-(t+h-z 0)) (z 1) ((z 1)^2*z 2/(z 1)^2) = z
    rw [sub_sub_cancel,mul_div_cancel_left₀ _ (by positivity),point_eta]
  · refine Or.inr ⟨(_, _),⟨hu,hw⟩,?_⟩
    change point (t+h-(t+h-z 0)) (√((z 1)^2*z 2/z 2)) (z 2) = z
    rw [sub_sub_cancel,mul_div_cancel_right₀ _ hb.ne',sqrt_sq ha.le,point_eta]

theorem blend_pos {s u v : ℝ} (hs : s ∈ Icc (0 : ℝ) 1) (hu : 0 < u) (hv : 0 < v) :
    0 < (1-s)*u+s*v := by
  rcases hs.1.eq_or_lt with he|he
  · simpa [← he] using hu
  · exact add_pos_of_nonneg_of_pos (mul_nonneg (sub_nonneg.mpr hs.2) hu.le) (mul_pos he hv)

def total (x : ℕ → ℝ) (n : ℕ) (a b : ℝ) :=
  ∑ i ∈ Finset.range n, UnivariateML.Fatigue.logDensity a b (x i)

/-- Transfer a competitive objective value to the boundary by interpolating
in the two coefficients of the Gaussian transformation. -/
theorem sphere {t A B a b r e : ℝ} (hA : 0 < A) (hB : 0 < B) (ha : 0 < a) (hb : 0 < b)
    (hr : 0 < r) (hd : r ≤ dist (point t a b) (point t A B))
    {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) {n : ℕ} (he : 0 ≤ e)
    (hf : total x n A B ≤ total x n a b + e) :
    ∃ c d : ℝ, dist (point t c d) (point t A B) = r ∧
      total x n A B ≤ total x n c d + e := by
  let u (s : ℝ) := (1-s)*left A B + s*left a b
  let v (s : ℝ) := (1-s)*right A B + s*right a b
  let z (s : ℝ) := point t (shape (u s) (v s)) (v s/u s)
  let S := Icc (0:ℝ) 1
  have hu (s) (hs : s ∈ S) : 0 < u s := blend_pos hs (left_pos hA hB) (left_pos ha hb)
  have hv (s) (hs : s ∈ S) : 0 < v s := blend_pos hs (right_pos hA hB) (right_pos ha hb)
  have hc : ContinuousOn (fun s ↦ v s/u s) S :=
    ContinuousOn.div (by unfold v; fun_prop) (by unfold u; fun_prop) (fun s hs ↦ (hu s hs).ne')
  have hz : ContinuousOn z S := by
    refine point_continuous continuousOn_const ?_ hc
    exact continuousOn_const.div ((show ContinuousOn u S by unfold u; fun_prop).mul
      (continuous_sqrt.comp_continuousOn hc)) fun s hs ↦
        (mul_pos (hu s hs) (sqrt_pos.mpr (div_pos (hv s hs) (hu s hs)))).ne'
  have h0 : z 0 = point t A B := by simp [z,u,v,(inverse hA hB).1,(inverse hA hB).2]
  have h1 : z 1 = point t a b := by simp [z,u,v,(inverse ha hb).1,(inverse ha hb).2]
  have hdC : ContinuousOn (fun s ↦ dist (z s) (point t A B)) S :=
    (continuous_id.dist continuous_const).comp_continuousOn hz
  obtain ⟨s,hs,heq⟩ := intermediate_value_Icc zero_le_one hdC (show r ∈
      Icc (dist (z 0) (point t A B)) (dist (z 1) (point t A B)) by
        rw [h0,h1,dist_self]; exact ⟨hr.le,hd⟩)
  refine ⟨_,_,heq,?_⟩
  have hl : (1-s)*total x n A B+s*total x n a b ≤
      total x n (shape (u s) (v s)) (v s/u s) := by
    unfold total
    rw [Finset.mul_sum,Finset.mul_sum,← Finset.sum_add_distrib]
    refine Finset.sum_le_sum fun i _ ↦ ?_
    rw [recover_kernel (hu s hs) (hv s hs) (hx i), ← kernel_eq hA hB (hx i),
      ← kernel_eq ha hb (hx i)]
    exact kernel_concave (left_pos hA hB) (right_pos hA hB) (left_pos ha hb)
      (right_pos ha hb) (hx i) hs
  linarith only [hl,mul_le_mul_of_nonneg_left hf hs.1,
    mul_le_of_le_one_left he hs.2]

end
end Asymptotics.FatigueExterior
end
