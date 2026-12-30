module

public import Asymptotics.Families.GKTailDifferential
public import Asymptotics.Families.GKTailGrowth
import all Asymptotics.Families.GKConsistency

set_option linter.style.header false

/-!
# A polynomial bound for the g-and-k score and Hessian

The inverse and all shape derivatives used in the score have polynomial
growth. On compact subsets of the extended domain the same is true for
positive and negative powers of the expansion factor. The score formula
then yields a continuous Hessian with a polynomial envelope.

## Deviations

The bound is uniform on each compact chart at fixed skew. We do not
bound derivatives in skew.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}


private theorem grow_ub {f : ℝ → ℝ} (hf : UB f) (z : ℝ → V → ℝ) :
    Grow K (fun x q ↦ f (z x q)) := by
  obtain ⟨m, h⟩ := hf
  exact Grow.bound (M := m) fun _ _ _ ↦ h _

private theorem times {a b : ℝ → ℝ} {z : ℝ → V → ℝ}
    (h : Grow K (fun x q ↦ a (z x q) / b (z x q)))
    (hg : Grow K (fun x q ↦ b (z x q))) (hp : ∀ t, 0 < b t) :
    Grow K (fun x q ↦ a (z x q)) := by
  apply (h.mul hg).mono
  intro x q _
  rw [div_mul_cancel₀ _ (hp _).ne']

private theorem shape_grow (g : ℝ) {z : ℝ → V → ℝ} (hz : Grow K z) :
    Grow K (fun x q ↦ (GK.shape g).B (z x q)) ∧
    Grow K (fun x q ↦ (GK.shape g).D (z x q)) ∧
    Grow K (fun x q ↦ (GK.shape g).L (z x q)) ∧
    Grow K (fun x q ↦ (GK.shape g).P (z x q)) ∧
    Grow K (fun x q ↦ (jet g).dD (z x q)) ∧
    Grow K (fun x q ↦ (jet g).d2D (z x q)) ∧
    Grow K (fun x q ↦ (jet g).dP (z x q)) ∧
    Grow K (fun x q ↦ (jet g).d2P (z x q)) := by
  have hd : Grow K (fun x q ↦ (GK.shape g).D (z x q)) := by
    apply ((Grow.const (2:ℝ)).add ((Grow.const (2 * |g|)).mul hz.norm)).mono
    intro x q _
    rw [Real.norm_eq_abs, abs_of_pos ((GK.regular g).monoD _)]
    exact (GKConsistency.slope_bound g _).trans (le_abs_self _)
  have hr : Grow K (fun x q ↦ GQuantileBounds.R (z x q)) :=
    (Grow.const (1:ℝ)).add hz.norm
  have hm : Grow K (fun x q ↦ M (GK.shape g) 0 (z x q)) := by simpa [M] using hd
  let b := (jet_bounds g).1
  have untimes (f : ℝ → ℝ) (hf : UB (fun y ↦ f y / M (GK.shape g) 0 y /
      GQuantileBounds.R y)) : Grow K (fun x q ↦ f (z x q)) :=
    times (a := f) (times (a := fun y ↦ f y / M (GK.shape g) 0 y)
      (grow_ub hf z) hr GQuantileBounds.R_pos) hm (M_pos' (by norm_num) g)
  refine ⟨untimes _ b.B, hd, ?_, times (a := (GK.shape g).P) (grow_ub b.P z) hr
    GQuantileBounds.R_pos, untimes _ b.D1, untimes _ b.D2, grow_ub b.P1 z, grow_ub b.P2 z⟩
  apply (hz.pow 2).mono
  intro x q _
  dsimp only [GK.shape]
  rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (log_nonneg (by nlinarith)),
    abs_of_nonneg (sq_nonneg _)]
  linarith [log_le_sub_one_of_pos (by positivity : 0 < 1 + z x q ^ 2)]

theorem scale_grow (hc : IsCompact K) (hs : K ⊆ dom C) :
    Grow K (fun _ q ↦ ((par C q).1.2)⁻¹) := by
  have h := (par_cont C).fst.snd.continuousOn (s := K)
  exact Grow.compact hc (h.inv₀ fun q hq ↦ (show par C q ∈ Ext from hs hq).1.ne')

theorem Z_grow (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) : Grow K (Z C g) := by
  have hx : Grow K (fun x _ ↦ x) :=
    ⟨1, fun x _ _ ↦ by rw [pow_one, Real.norm_eq_abs]; unfold R; linarith⟩
  have hm := Grow.compact hc (par_cont C).fst.fst.continuousOn
  have h := (hx.sub hm).mul (scale_grow hc hs)
  apply ((Grow.const (1:ℝ)).add ((Grow.const (50:ℝ)).mul (h.pow 2))).mono
  intro x q hq
  have hb := inv_bound (hs hq) g (Z C g x q)
  rw [Z, eval (hs hq), div_eq_mul_inv] at hb
  exact hb.trans (le_abs_self _)

private theorem grow_exp {z : ℝ → V → ℝ} (g : ℝ) (hz : Grow K z)
    {k : V → ℝ} (hc : IsCompact K) (hk : Continuous k) :
    Grow K (fun x q ↦ exp (k q * (GK.shape g).L (z x q))) := by
  obtain ⟨m, hm⟩ := hc.exists_bound_of_continuousOn hk.continuousOn
  obtain ⟨n, hn⟩ := exists_nat_gt m
  apply (((Grow.const (1:ℝ)).add (hz.pow 2)).pow n).mono
  intro x q hq
  have hl : 0 ≤ (GK.shape g).L (z x q) := log_nonneg (by nlinarith)
  have h := exp_le_exp.mpr (mul_le_mul_of_nonneg_right
    ((le_abs_self (k q)).trans ((hm q hq).trans hn.le)) hl)
  rw [exp_nat_mul] at h
  dsimp only [GK.shape] at h
  rw [exp_log (by positivity)] at h
  rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
  exact h.trans (le_abs_self _)

private theorem M_grow {z : ℝ → V → ℝ} (g : ℝ) (hs : K ⊆ dom C) :
    Grow K (fun x q ↦ (M (GK.shape g) (par C q).2 (z x q))⁻¹) := by
  refine Grow.bound (M := 1000) (fun x q hq ↦ ?_)
  have h := (show par C q ∈ Ext from hs hq).2
  rw [Real.norm_eq_abs, abs_of_pos (inv_pos.mpr (M_pos' h _ _)),
    inv_le_iff_one_le_mul₀ (M_pos' h _ _)]
  linarith [M_lower h g (z x q)]

theorem grow_inv_jac (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) :
    Grow K (fun x q ↦ (J C g x q)⁻¹) := by
  have he := grow_exp g (Z_grow hc hs g) hc (par_cont C).snd.neg
  have hm := M_grow (z := Z C g) g hs
  apply (((scale_grow hc hs).mul he).mul hm).mono
  intro x q _
  simp [J, jac, M, neg_mul, exp_neg, mul_comm, mul_assoc]

private theorem grow_dZ (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) :
    Grow K (dZ C g) := by
  have hz := Z_grow hc hs g
  obtain ⟨hb, _, hl, _⟩ := shape_grow g hz
  have he := grow_exp g hz hc (par_cont C).snd
  have ht := Grow.compact hc (par_cont C).fst.snd.continuousOn
  exact (grow_inv_jac hc hs g).neg.smul (((Grow.const C.a).add
    ((he.mul hb).smul (Grow.const C.b))).add
      ((((ht.mul he).mul hl).mul hb).smul (Grow.const C.c)))

private theorem smooth_Z (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) : Smooth K (Z C g) := by
  have h1 : Grow K (fun x q ↦ innerSL ℝ (dZ C g x q)) :=
    (grow_dZ hc hs g).mono (fun _ _ _ ↦ (innerSL_apply_norm _ _).le)
  refine ⟨Z_grow hc hs g, fun q hq ↦ inv_data (hs hq) g, _, h1, ?_, ?_,
    fun x q hq ↦ deriv_Z g x (hs hq)⟩
  · intro q hq
    have hi : Continuous (fun x ↦ Z C g x q) := inv_data (hs hq) g
    have hb := (GK.regular g).contB
    have hl := (GK.regular g).contL
    have hd := (GK.regular g).contD
    have ht := (GK.regular g).contP
    have hj : Continuous (fun x ↦ J C g x q) := by unfold J jac; fun_prop
    have hj' := hj.inv₀ (fun x ↦ (pos_jac (hs hq) g (Z C g x q)).ne')
    exact (innerSL ℝ).continuous.comp (hj'.neg.smul
      (show Continuous (fun x ↦ delta C g (Z C g x q) q) by unfold delta; fun_prop))
  · intro x
    have hi := (cont_Z C g x).mono hs
    have hb := (GK.regular g).contB
    have hl := (GK.regular g).contL
    have hd := (GK.regular g).contD
    have ht := (GK.regular g).contP
    have hp := par_cont C
    have hj : ContinuousOn (J C g x) K := by unfold J jac; fun_prop
    have hj' := hj.inv₀ (fun q hq ↦ (pos_jac (hs hq) g (Z C g x q)).ne')
    have hL := hl.comp_continuousOn hi
    have hB := hb.comp_continuousOn hi
    have hE := (hp.snd.continuousOn.mul hL).rexp
    exact (innerSL ℝ).continuous.comp_continuousOn (hj'.neg.smul
      ((continuousOn_const.add ((hE.mul hB).smul continuousOn_const)).add
        ((((hp.fst.snd.continuousOn.mul hE).mul hL).mul hB).smul continuousOn_const)))

theorem smooth_grad (hc : IsCompact K) (hs : K ⊆ dom C) (g : ℝ) :
    Smooth K (grad C g) := by
  have hz := smooth_Z hc hs g
  obtain ⟨hb, hd, hl, hp, hd1, hd2, hp1, hp2⟩ := shape_grow g hz.grow
  have hD := continuous_iff_continuousAt.mpr (fun z ↦ ((jet g).secondD z).continuousAt)
  have hP := continuous_iff_continuousAt.mpr (fun z ↦ ((jet g).secondP z).continuousAt)
  have b := hz.comp (GK.deriv_B g) (GK.regular g).contD hb hd
  have l := hz.comp (GK.deriv_L g) (GK.regular g).contP hl hp
  have D := hz.comp (jet g).firstD hD hd hd1
  have P := hz.comp (jet g).firstP hP hp hp1
  have dD := hz.comp (jet g).secondD (jet_bounds g).2.1 hd1 hd2
  have dP := hz.comp (jet g).secondP (jet_bounds g).2.2 hp1 hp2
  have S := Smooth.linear (Grow.compact hc (par_cont C).fst.snd.continuousOn) (deriv_s C)
  have k := Smooth.linear (Grow.compact hc (par_cont C).snd.continuousOn) (deriv_k C)
  have si := S.inv (fun _ q hq ↦ (show par C q ∈ Ext from hs hq).1) (scale_grow hc hs)
  have E := (k.mul l).exp (grow_exp g hz.grow hc (par_cont C).snd)
  have m := D.add (k.mul (P.mul b))
  have mi := m.inv (fun x q hq ↦ M_pos' (show par C q ∈ Ext from hs hq).2 g _)
    (M_grow g hs)
  have ji := ((S.mul E).mul m).inv (fun _ _ hq ↦ pos_jac (hs hq) g _)
    (grow_inv_jac hc hs g)
  have dz := ji.neg.smul (((Smooth.const C.a).add ((E.mul b).smul (Smooth.const C.b))).add
    ((((S.mul E).mul l).mul b).smul (Smooth.const C.c)))
  have dm := dD.add (k.mul ((dP.mul b).add (P.mul D)))
  have A := (k.mul P).add (dm.mul mi)
  have h := (((hz.neg.sub A).smul dz).sub (si.smul (Smooth.const C.b))).sub
    ((l.add ((P.mul b).mul mi)).smul (Smooth.const C.c))
  unfold grad
  simpa only [Jet.α, Jet.dM, dZ, delta, J, jac, M, div_eq_mul_inv] using h

end
end Asymptotics.GKTail.Regular
end
