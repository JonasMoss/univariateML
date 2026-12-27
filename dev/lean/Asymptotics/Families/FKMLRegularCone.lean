module

public import Asymptotics.Families.FKMLRegularGlobal
public import Asymptotics.Face.Comparison
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The regular FKML tangent cone and its Gaussian optimizer

## Deviations
Issue #114. Holds are in the physical FKML chart. The limiting vector
uses standardized location, log scale and untransformed shapes.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

structure Holds where
  loc : Option ℝ
  scale : Option ℝ
  left : Option ℝ
  right : Option ℝ

def Holds.set (b : Holds) := holds b.loc b.scale b.left b.right

def slot (i : Fin 4) (m : Option ℝ) (edge : Prop) : Set ScoreSpace :=
  {v | (∀ a, m = some a → v i = 0) ∧ (edge → 0 ≤ v i)}

def cone (q : Chart) (b : Holds) :=
  (slot 0 b.loc False ∩ slot 1 b.scale False) ∩
  (slot 2 b.left (q.2.1 = -1) ∩ slot 3 b.right (q.2.2 = -1))

variable {q z : Chart} {b : Holds} {m : Option ℝ}

private theorem slot_closed (i : Fin 4) (o : Option ℝ) (e : Prop) :
    IsClosed (slot i o e) := by
  have hc : Continuous (fun v : ScoreSpace ↦ v i) := PiLp.continuous_apply _ _ _
  unfold slot
  rw [ofPred_and, ofPred_forall, ofPred_forall]
  refine IsClosed.inter (isClosed_iInter fun a ↦ ?_) (isClosed_iInter fun _ ↦ ?_)
  · rw [ofPred_forall]
    exact isClosed_iInter fun _ ↦ isClosed_eq hc continuous_const
  exact isClosed_le continuous_const hc

private theorem slot_convex (i : Fin 4) (o : Option ℝ) (e : Prop) :
    Convex ℝ (slot i o e) := by
  intro x hx y hy a c ha hc _
  constructor
  · intro r hr
    simp [hx.1 r hr, hy.1 r hr]
  · intro he
    simpa using add_nonneg (mul_nonneg ha (hx.2 he)) (mul_nonneg hc (hy.2 he))

theorem cone_closed (q : Chart) (b : Holds) : IsClosed (cone q b) :=
  ((slot_closed _ _ _).inter (slot_closed _ _ _)).inter
    ((slot_closed _ _ _).inter (slot_closed _ _ _))

theorem cone_convex (q : Chart) (b : Holds) : Convex ℝ (cone q b) :=
  ((slot_convex _ _ _).inter (slot_convex _ _ _)).inter
    ((slot_convex _ _ _).inter (slot_convex _ _ _))

theorem cone_zero (q : Chart) (b : Holds) : (0 : ScoreSpace) ∈ cone q b := by
  simp [cone, slot]

private theorem forced {x y a : ℝ} (hx : x ∈ allowed m) (hy : y ∈ allowed m)
    (he : m = some a) : x = y := by
  subst m
  exact (show x = a from hx).trans (show y = a from hy).symm

theorem scaled_mem (hq : q ∈ domain) (hm : q ∈ b.set) (hz : z ∈ domain ∩ b.set)
    {t : ℝ} (ht : 0 ≤ t) : t • offset q z ∈ cone q b := by
  refine ⟨⟨⟨?_, False.elim⟩, ⟨?_, False.elim⟩⟩, ⟨⟨?_, ?_⟩, ⟨?_, ?_⟩⟩⟩
  · intro a he
    simp [offset, forced hz.2.1.1 hm.1.1 he]
  · intro a he
    simp [offset, forced hz.2.1.2 hm.1.2 he, hq.1.ne']
  · intro a he
    simp [offset, forced hz.2.2.1 hm.2.1 he]
  · intro he
    simpa [offset, he] using mul_nonneg ht (sub_nonneg.mpr hz.1.2.1.1)
  · intro a he
    simp [offset, forced hz.2.2.2 hm.2.2 he]
  · intro he
    simpa [offset, he] using mul_nonneg ht (sub_nonneg.mpr hz.1.2.2.1)

private theorem allowed_step {x y : ℝ} (hx : x ∈ allowed m)
    (he : ∀ a, m = some a → y = x) : y ∈ allowed m := by
  cases m with
  | none => exact mem_univ _
  | some a => rwa [he a rfl]

theorem move_held (hm : q ∈ b.set) {v : ScoreSpace} (hv : v ∈ cone q b) (t : ℝ) :
    move q (t • v) ∈ b.set := by
  refine ⟨⟨allowed_step hm.1.1 ?_, allowed_step hm.1.2 ?_⟩,
    allowed_step hm.2.1 ?_, allowed_step hm.2.2 ?_⟩
  · intro a he; simp [move, hv.1.1.1 a he]
  · intro a he; simp [move, hv.1.2.1 a he]
  · intro a he; simp [move, hv.2.1.1 a he]
  · intro a he; simp [move, hv.2.2.1 a he]

private theorem shape_recovery {a : ℝ} (ha : a ∈ Ico (-1 : ℝ) (1 / 2)) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ x : ℝ, |x| ≤ R → (a = -1 → 0 ≤ x) →
      a + (√(n : ℝ))⁻¹ * x ∈ Icc (-1 : ℝ) 1 := by
  have ht : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ht.eventually_lt_const (show 0 < 1-a by linarith [ha.2]),
    ht.eventually_lt_const (show 0 < (if a = -1 then 1 else a+1) by
      split
      · norm_num
      · rename_i hn
        linarith [lt_of_le_of_ne ha.1 (Ne.symm hn)])] with n hu hl x hx he
  have hd : |(√(n : ℝ))⁻¹ * x| ≤ R / √(n : ℝ) := by
    rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (√(n : ℝ))⁻¹), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right hx (by positivity)
  rw [abs_le] at hd
  refine ⟨?_, by linarith⟩
  by_cases h : a = -1
  · exact h.ge.trans (le_add_of_nonneg_right (mul_nonneg (by positivity) (he h)))
  rw [ite_eq_right h] at hl
  linarith

variable (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include ha hb

theorem recover (hs : 0 < q.1.2) (hm : q ∈ b.set) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ v ∈ cone q b, ‖v‖ ≤ R →
      move q ((√(n : ℝ))⁻¹ • v) ∈ domain ∩ b.set := by
  filter_upwards [shape_recovery ha R, shape_recovery hb R] with n h₁ h₂ v hv hr
  have h (i : Fin 4) : |v i| ≤ R := (PiLp.norm_apply_le v i).trans hr
  exact ⟨⟨mul_pos hs (exp_pos _), h₁ _ (h 2) hv.2.1.2, h₂ _ (h 3) hv.2.2.2⟩,
    move_held hm hv _⟩

theorem coercivity : ∃ k > 0, ∀ v : ScoreSpace,
    k * ‖v‖ ^ 2 ≤ ⟪fisherOperator q v, v⟫ := by
  have hpos (v : ScoreSpace) (hv : v ≠ 0) : 0 < ⟪fisherOperator q v, v⟫ := by
    rw [real_inner_comm, fisherOperator, Matrix.inner_toEuclideanCLM]
    simpa using (information_posDef ha hb).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  exact exists_quadratic_lower_bound _ hpos

def fisherInfo (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) : Face.Information (fisherOperator q) where
  symmetric u v := (information_inner_comm (information_posDef ha hb).isHermitian u v).trans
    (real_inner_comm _ _)
  curvature := (coercivity ha hb).choose
  positive := (coercivity ha hb).choose_spec.1
  lower := (coercivity ha hb).choose_spec.2

def optimizer (b : Holds) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :=
  Face.argmax (cone_closed q b) (cone_zero q b) (fisherInfo ha hb)

theorem optimizer_continuous (b : Holds) : Continuous (optimizer b ha hb) :=
  (Face.argmax_lipschitz (cone_closed q b) (cone_convex q b) (cone_zero q b)
    (fisherInfo ha hb)).continuous

end Asymptotics.FKMLRegular
