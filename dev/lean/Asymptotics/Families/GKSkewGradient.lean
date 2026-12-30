module

public import Asymptotics.Families.GKSkewDerivative
import all Asymptotics.Families.GKTailGradient

set_option linter.style.header false

/-!
# A polynomial bound through the second likelihood derivative

The logistic argument is the product of the fitted skew and the latent
coordinate. The bounded logistic variable and its polynomial derivatives
give the same growth control as in the fixed-skew model.

## Deviations

Growth is controlled uniformly on compact subsets of the open extension.
The exponent of the polynomial is not optimized.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

theorem scale_grow (hc : IsCompact K) (hs : K ⊆ dom C) :
    Grow K (fun _ q ↦ ((par C q).1.2)⁻¹) := by
  have h := (par_cont C).fst.snd.continuousOn (s := K)
  exact Grow.compact hc (h.inv₀ fun q hq ↦ (show par C q ∈ Ext from hs hq).1.ne')

theorem Z_grow (hc : IsCompact K) (hs : K ⊆ dom C) : Grow K (Z C) := by
  have hx : Grow K (fun x _ ↦ x) :=
    ⟨1, fun x _ _ ↦ by rw [pow_one, Real.norm_eq_abs]; unfold R; linarith⟩
  have hm := Grow.compact hc (par_cont C).fst.fst.continuousOn
  have h := (hx.sub hm).mul (scale_grow hc hs)
  apply ((Grow.const (1:ℝ)).add ((Grow.const (50:ℝ)).mul (h.pow 2))).mono
  intro x q hq
  have hb := inv_bound (hs hq) (skew C q) (Z C x q)
  rw [Z, eval (hs hq), div_eq_mul_inv] at hb
  exact hb.trans (le_abs_self _)


private theorem M_grow (hs : K ⊆ dom C) :
    Grow K (fun x q ↦ (M (GK.shape (skew C q)) (par C q).2 (Z C x q))⁻¹) := by
  refine Grow.bound (M := 1000) (fun x q hq ↦ ?_)
  have h := (show par C q ∈ Ext from hs hq).2
  rw [Real.norm_eq_abs, abs_of_pos (inv_pos.mpr (M_pos' h _ _)),
    inv_le_iff_one_le_mul₀ (M_pos' h _ _)]
  linarith [M_lower h (skew C q) (Z C x q)]

theorem grow_inv_jac (hc : IsCompact K) (hs : K ⊆ dom C) :
    Grow K (fun x q ↦ (J C x q)⁻¹) := by
  have he := GKTail.Regular.grow_exp 0 (Z_grow hc hs) hc (par_cont C).snd.neg
  apply (((scale_grow hc hs).mul he).mul (M_grow hs)).mono
  intro x q _
  simp [J, jac, M, neg_mul, exp_neg, mul_comm, mul_assoc, shape_L]

private theorem grow_dZ (hc : IsCompact K) (hs : K ⊆ dom C) : Grow K (dZ C) := by
  have hz := Z_grow hc hs
  obtain ⟨_, _, hl, _⟩ := GKTail.Regular.shape_grow 0 hz
  have he := GKTail.Regular.grow_exp 0 hz hc (par_cont C).snd
  have ht := Grow.compact hc (par_cont C).fst.snd.continuousOn
  have hu := grow_logistic (K := K) (fun x q ↦ skew C q * Z C x q)
  have hf := (Grow.const (1 / 5:ℝ)).add ((Grow.const (8 / 5:ℝ)).mul hu)
  have hb := hz.mul hf
  have hv := (Grow.const (8 / 5:ℝ)).mul (hu.mul ((Grow.const (1:ℝ)).sub hu))
  have h := (grow_inv_jac hc hs).neg.smul ((((Grow.const C.a).add
    ((he.mul hb).smul (Grow.const C.b))).add
      ((((ht.mul he).mul hl).mul hb).smul (Grow.const C.c))).add
        ((((ht.mul he).mul hz).mul hz).mul hv |>.smul (Grow.const C.e)))
  unfold dZ
  simpa only [delta, shape_B, shape_L, factor, slope, bell] using h

set_option maxHeartbeats 500000 in
-- The two continuity assertions compose the full skew derivative with the inverse.
private theorem smooth_Z (hc : IsCompact K) (hs : K ⊆ dom C) : Smooth K (Z C) := by
  have h1 : Grow K (fun x q ↦ innerSL ℝ (dZ C x q)) :=
    (grow_dZ hc hs).mono (fun _ _ _ ↦ (innerSL_apply_norm _ _).le)
  have hp := par_cont C
  have hg := skew_cont C
  let j (r : V × ℝ) :=
    jac (GK.shape (skew C r.1)) (par C r.1).1.2 (par C r.1).2 r.2
  have hj : Continuous j := by
    unfold j jac
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  have hd : Continuous (fun r : V × ℝ ↦ delta C r.2 r.1) := by
    dsimp only [delta, GK.shape, slope, bell, logistic]
    fun_prop (disch := intros; positivity)
  refine ⟨Z_grow hc hs, fun q hq ↦ inv_data (hs hq) (skew C q), _, h1, ?_, ?_,
    fun x q hq ↦ deriv_Z x (hs hq)⟩
  · intro q hq
    have hi : Continuous (fun x ↦ (q, Z C x q)) :=
      continuous_const.prodMk (inv_data (hs hq) (skew C q))
    have hji := (hj.comp hi).inv₀ (fun x ↦ (pos_jac (hs hq) (skew C q) (Z C x q)).ne')
    have hh := (innerSL ℝ).continuous.comp (hji.neg.smul (hd.comp hi))
    simp only [Function.comp_def, j] at hh
    exact hh
  · intro x
    have hi : ContinuousOn (fun q ↦ (q, Z C x q)) K :=
      continuousOn_id.prodMk ((cont_Z C x).mono hs)
    have hji := (hj.comp_continuousOn hi).inv₀
      (fun q hq ↦ (pos_jac (hs hq) (skew C q) (Z C x q)).ne')
    have hh := (innerSL ℝ).continuous.comp_continuousOn (hji.neg.smul (hd.comp_continuousOn hi))
    simp only [Function.comp_def, j] at hh
    exact hh

theorem smooth_grad (hc : IsCompact K) (hs : K ⊆ dom C) : Smooth K (grad C) := by
  have hz := smooth_Z hc hs
  obtain ⟨_, _, hl, hp, _, _, hp1, hp2⟩ := GKTail.Regular.shape_grow 0 hz.grow
  have hP := continuous_iff_continuousAt.mpr
    (fun z ↦ ((GKTail.Regular.jet 0).secondP z).continuousAt)
  have l := hz.comp (GK.deriv_L 0) (GK.regular 0).contP hl hp
  have P := hz.comp (GKTail.Regular.jet 0).firstP hP hp hp1
  have dP := hz.comp (GKTail.Regular.jet 0).secondP
    (GKTail.Regular.jet_bounds 0).2.2 hp1 hp2
  have S := Smooth.linear (Grow.compact hc (par_cont C).fst.snd.continuousOn) (deriv_s C)
  have k := Smooth.linear (Grow.compact hc (par_cont C).snd.continuousOn) (deriv_k C)
  have g := Smooth.linear (Grow.compact hc (skew_cont C).continuousOn) (deriv_g C)
  have si := S.inv (fun _ q hq ↦ (show par C q ∈ Ext from hs hq).1) (scale_grow hc hs)
  have E := (k.mul l).exp (GKTail.Regular.grow_exp 0 hz.grow hc (par_cont C).snd)
  obtain ⟨f, s, h, t⟩ := smooth_factors (g.mul hz)
  have b := hz.mul f
  have m := h.add (k.mul (P.mul b))
  have hm := M_grow hs
  have hj := grow_inv_jac hc hs
  simp only [J, jac, M, shape_B, shape_D, shape_L, shape_P] at hm hj
  have mi := m.inv (fun x q hq ↦ by
    have hw := M_pos' (show par C q ∈ Ext from hs hq).2 (skew C q) (Z C x q)
    rwa [M, shape_D, shape_P, shape_B] at hw) hm
  have ji := ((S.mul E).mul m).inv (fun x q hq ↦ by
    have hw := pos_jac (hs hq) (skew C q) (Z C x q)
    rwa [jac, shape_L, shape_D, shape_P, shape_B] at hw) hj
  have dz := ji.neg.smul ((((Smooth.const C.a).add ((E.mul b).smul (Smooth.const C.b))).add
    ((((S.mul E).mul l).mul b).smul (Smooth.const C.c))).add
      (((((S.mul E).mul hz).mul hz).mul s).smul (Smooth.const C.e)))
  have dt := (g.smul dz).add (hz.smul (Smooth.const C.e))
  have db := (hz.smul (s.smul dt)).add (f.smul dz)
  have dm := (t.smul dt).add ((k.smul ((P.smul db).add (b.smul (dP.smul dz)))).add
    ((P.mul b).smul (Smooth.const C.c)))
  have hg := (hz.neg.smul dz).sub (((si.smul (Smooth.const C.b)).add
    ((k.smul (P.smul dz)).add (l.smul (Smooth.const C.c)))).add (mi.smul dm))
  unfold grad
  simpa only [dZ, delta, J, jac, shape_L, shape_D, shape_B, shape_P] using hg

end
end Asymptotics.GKSkew.Regular
end
