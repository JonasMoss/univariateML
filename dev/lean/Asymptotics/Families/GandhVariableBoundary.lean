module

public import Asymptotics.Families.GandhVariableLimit
public import Asymptotics.Families.GandhBoundaryTaylor
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Calculus.ContDiff.Operations
import Mathlib.Tactic

/-!
# The Tukey score with variable skew at a zero tail

Work within the set of parameters supporting each observation.
An arbitrarily small positive increase in the tail then yields
exponential growth and the information identities, including the case
of a moving support boundary.

## Deviations

The tail is nonnegative, and scale is strictly positive.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable.Boundary

noncomputable section

variable {p q u v : E} {x z : ℝ}

open GandhBoundary (N W integrable_W W_sq)
open RealInnerProductSpace

theorem inv_eval (hu : pack u ∈ domain) (z : ℝ) :
    Z (quantile (pack u) z) u = z :=
  GandhTail.inv_eval (p := (pack u).1) hu (u 3) z

def feasible (x : ℝ) := {u : E | pack u ∈ domain ∧ x ∈ range (quantile (pack u))}

theorem jpos (z : ℝ) (hu : pack u ∈ domain) : 0 < J (u 3) (u 2) z :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hu.2 ((Gandh.regular (u 3)).monoP _))

theorem dz_within (hu : u ∈ feasible x) :
    HasFDerivWithinAt (Z x) (dZ (Z x u) u) (feasible x) u := by
  let z := Z x u
  let A := ContinuousLinearMap.fst ℝ E ℝ
  let C := ContinuousLinearMap.snd ℝ E ℝ
  let F := fun r : E × ℝ ↦ (r.1, quantile (pack r.1) r.2)
  let G := fun v : E ↦ (v, Z x v)
  have hc : ContinuousWithinAt G (feasible x) u := by
    have ht : ContinuousWithinAt (Z x) (feasible x) u :=
      (cont_latent hu.1 hu.2).comp (x := u) (f := fun v : E ↦ (x, pack v))
        ((continuous_const.prodMk cont_pack).continuousWithinAt) (fun _ h ↦ ⟨trivial, h.1⟩)
    exact continuousWithinAt_id.prodMk ht
  have h0 := ((pr 0).comp A).hasFDerivAt (x := G u)
  have h1 := ((pr 1).comp A).hasFDerivAt (x := G u)
  have h2 := ((pr 2).comp A).hasFDerivAt (x := G u)
  have hz := C.hasFDerivAt (x := G u)
  have h3 := ((pr 3).comp A).hasFDerivAt (x := G u)
  have hB := derivB h3 hz
  have hL := (Gandh.deriv_L (u 3) z).comp_hasFDerivAt (G u) hz
  have hf := (A.hasFDerivAt (x := G u)).prodMk
    (h0.add ((h1.mul ((h2.mul hL).exp)).mul hB))
  let R : E × ℝ →L[ℝ] E × ℝ := A.prod ((dZ z u).comp A +
    (jac (Gandh.shape (u 3)) (u 1) (u 2) z)⁻¹ • C)
  have he : F ∘ G =ᶠ[𝓝[feasible x] u] (fun v ↦ (v, x)) := by
    filter_upwards [self_mem_nhdsWithin] with v hv
    exact Prod.ext rfl (GandhTail.eval_inv (p := (pack v).1) (g := v 3) hv.2)
  have hD := HasFDerivWithinAt.of_comp_of_leftInverse (f := F) (f'symm := R)
    (t := univ) (by rw [nhdsWithin_univ]; exact hc) hf.hasFDerivWithinAt
    ((hasFDerivAt_id u).prodMk (hasFDerivAt_const x u)).hasFDerivWithinAt he
  have hs : 0 < u 1 := hu.1.1
  have hj := jpos z hu.1
  have l := hD (by
    rintro ⟨v, a⟩
    refine Prod.ext rfl ?_
    simp only [R, ContinuousLinearMap.prod_apply, add_apply,
      ContinuousLinearMap.comp_apply, smul_apply, smul_eq_mul, dZ_apply]
    rw [show jac (Gandh.shape (u 3)) (u 1) (u 2) z =
      u 1 * exp (u 2 * (z^2/2)) * J (u 3) (u 2) z from rfl]
    simp [A, C, G, pr, Gandh.shape, z, exp_neg]
    dsimp only [z] at hj
    field_simp
    unfold J B
    ring) hu
  have h := C.hasFDerivAt.comp_hasFDerivWithinAt u l
  refine h.congr_fderiv ?_
  ext v
  simp [R, A, C, z]

theorem derivB_within {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X]
    {f k : X → ℝ} {F K : X →L[ℝ] ℝ} {u : X} {s : Set X}
    (hf : HasFDerivWithinAt f F s u) (hk : HasFDerivWithinAt k K s u) :
    HasFDerivWithinAt (fun v ↦ B (f v) (k v))
      (exp (f u * k u) • K + G (f u) (k u) • F) s u := by
  have h := hk.mul ((a0 (f u * k u)).differentiableAt.hasDerivAt.comp_hasFDerivWithinAt u
    (hf.mul hk))
  simp only [B, UnivariateML.GandhSkew.dslope_eq]
  refine h.congr_fderiv ?_
  ext v
  simp [G, d1, ← slope1 (f u * k u)]
  ring

theorem ell_feasible (hu : u ∈ feasible x) :
    ell x u = -((Z x u)^2/2) - log (u 1) - u 2 * ((Z x u)^2/2) -
      log (J (u 3) (u 2) (Z x u)) := by
  have hs : 0 < u 1 := hu.1.1
  have h : f x (pack u) =
      exp (score (Gandh.shape (u 3)) (u 1) (u 2) (Z x u)) := by
    exact ite_eq_left hu.2
  rw [ell, h, log_exp, score, show jac (Gandh.shape (u 3)) (u 1) (u 2) (Z x u) =
    u 1 * exp (u 2 * ((Z x u)^2/2)) * J (u 3) (u 2) (Z x u) from rfl,
    log_mul (mul_pos hs (exp_pos _)).ne' (jpos _ hu.1).ne',
    log_mul hs.ne' (exp_pos _).ne', log_exp]
  ring

theorem ell_within (hu : u ∈ feasible x) :
    HasFDerivWithinAt (ell x) (innerSL ℝ (grad x u)) (feasible x) u := by
  rw [dual_grad]
  have h1 := (pr 1).hasFDerivAt.hasFDerivWithinAt (s := feasible x) (x := u)
  have h2 := (pr 2).hasFDerivAt.hasFDerivWithinAt (s := feasible x) (x := u)
  have hz := dz_within hu
  have h3 := (pr 3).hasFDerivAt.hasFDerivWithinAt (s := feasible x) (x := u)
  have hb := derivB_within h3 hz
  have hl := (Gandh.deriv_L (u 3) (Z x u)).comp_hasFDerivWithinAt u hz
  have hg := (h3.mul hz).exp
  have hj := hg.add (h2.mul (hz.mul hb))
  have h := ((hl.neg.sub (h1.log hu.1.1.ne')).sub
    (h2.mul hl)).sub (hj.log (jpos _ hu.1).ne')
  refine (h.congr_fderiv ?_).congr (fun _ h ↦ ell_feasible h) (ell_feasible hu)
  · ext v
    simp [du, slope, directH, directG, jg, jz, pr, Gandh.shape, J, B]
    ring

def S (w : E × ℝ) : E :=
  (InnerProductSpace.toDual ℝ E).symm (du w.2 w.1)

def T (w : E × ℝ) : E →L[ℝ] E :=
  (fderiv ℝ S w).comp ((ContinuousLinearMap.id ℝ E).prod (dZ w.2 w.1))

theorem coord_smooth (i : Fin 4) :
    ContDiff ℝ 1 (fun w : E × ℝ ↦ w.1 i) :=
  (pr i).contDiff.comp contDiff_fst

theorem base_smooth : ContDiff ℝ 1 (fun w : E × ℝ ↦ B (w.1 3) w.2) := by
  have h : ContDiff ℝ 1 d0 := contDiff_iff_contDiffAt.mpr fun x ↦ (a0 x).contDiffAt
  simp only [B, UnivariateML.GandhSkew.dslope_eq]
  exact contDiff_snd.mul (h.comp ((coord_smooth 3).mul contDiff_snd))

theorem G_smooth : ContDiff ℝ 1 (fun w : E × ℝ ↦ G (w.1 3) w.2) := by
  have h : ContDiff ℝ 1 d1 := contDiff_iff_contDiffAt.mpr fun x ↦ (a1 x).contDiffAt
  exact (contDiff_snd.pow 2).mul (h.comp ((coord_smooth 3).mul contDiff_snd))

theorem j_smooth : ContDiff ℝ 1 (fun w : E × ℝ ↦ J (w.1 3) (w.1 2) w.2) :=
  ((coord_smooth 3).mul contDiff_snd).exp.add
    ((coord_smooth 2).mul (contDiff_snd.mul base_smooth))

theorem dz_smooth (hu : pack u ∈ domain) (z : ℝ) :
    ContDiffAt ℝ 1 (fun w : E × ℝ ↦ dZ w.2 w.1) (u, z) := by
  have ht := (coord_smooth 2).contDiffAt (x := (u, z))
  have hb := base_smooth.contDiffAt (x := (u, z))
  have hG := G_smooth.contDiffAt (x := (u, z))
  have hj := (j_smooth).contDiffAt.inv (x := (u, z)) (jpos z hu).ne'
  have hs := (coord_smooth 1).contDiffAt.inv (x := (u, z)) (show 0 < u 1 from hu.1).ne'
  have hy : ContDiffAt ℝ 1 Prod.snd (u, z) := contDiffAt_snd
  have hl := (hy.pow 2).div_const 2
  exact hj.neg.smul ((((((ht.mul hl).neg.exp.mul hs).smul contDiffAt_const).add
    ((hb.mul hs).smul contDiffAt_const)).add ((hl.mul hb).smul contDiffAt_const)).add
      (hG.smul contDiffAt_const))

theorem S_smooth (hu : pack u ∈ domain) (z : ℝ) : ContDiffAt ℝ 1 S (u, z) := by
  have ht := (coord_smooth 2).contDiffAt (x := (u, z))
  have hb := base_smooth.contDiffAt (x := (u, z))
  have hG := G_smooth.contDiffAt (x := (u, z))
  have hj := (j_smooth).contDiffAt.inv (x := (u, z)) (jpos z hu).ne'
  have hs := (coord_smooth 1).contDiffAt.inv (x := (u, z)) (show 0 < u 1 from hu.1).ne'
  have hy : ContDiffAt ℝ 1 Prod.snd (u, z) := contDiffAt_snd
  have hl := (hy.pow 2).div_const 2
  have hz := dz_smooth hu z
  apply (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.contDiff.contDiffAt.comp
    (f := fun w : E × ℝ ↦ du w.2 w.1) (u, z)
  have hg := (coord_smooth 3).contDiffAt (x := (u, z))
  have he := (hg.mul hy).exp
  have hjz := (hg.mul he).add (ht.mul (hb.add (hy.mul he)))
  have h₁ := ((((contDiffAt_const (c := (1 : ℝ))).add ht).mul hy).add (hjz.mul hj)).neg
  have h₂ := (hl.add ((hy.mul hb).mul hj)).neg
  have hjg := (hy.mul he).add (ht.mul (hy.mul hG))
  exact ((((h₁.smul hz).add (hs.neg.smul contDiffAt_const)).add (h₂.smul contDiffAt_const)).add
    ((hjg.mul hj).neg.smul contDiffAt_const))

theorem T_cont (hu : pack u ∈ domain) (z : ℝ) : ContinuousAt T (u, z) :=
  ((S_smooth hu z).continuousAt_fderiv (by norm_num)).clm_comp
    ((ContinuousLinearMap.prodL (𝕜 := ℝ) (E := E) (F := E) (G := ℝ) ℝ).continuousAt.comp
      (f := fun w : E × ℝ ↦ (ContinuousLinearMap.id ℝ E, dZ w.2 w.1)) (x := (u, z))
      (continuousAt_const.prodMk (dz_smooth hu z).continuousAt))

theorem grad_within (hu : u ∈ feasible x) :
    HasFDerivWithinAt (grad x) (T (u, Z x u)) (feasible x) u := by
  have he := ((S_smooth hu.1 (Z x u)).differentiableAt (by norm_num)).hasFDerivAt
  exact he.comp_hasFDerivWithinAt u
    ((hasFDerivAt_id u).hasFDerivWithinAt.prodMk (dz_within hu))

theorem T_interior (hu : u ∈ O) (x : ℝ) : H x u = T (u, Z x u) := by
  have he := ((S_smooth (pack_mem hu) (Z x u)).differentiableAt
    (by norm_num)).hasFDerivAt
  exact (he.comp u ((hasFDerivAt_id u).prodMk (deriv_Z hu x))).fderiv

theorem S_at (hu : pack u ∈ domain) (z : ℝ) : grad (quantile (pack u) z) u = S (u, z) := by
  rw [grad, inv_eval hu]
  rfl

theorem T_at (hu : u ∈ O) (z : ℝ) : H (quantile (pack u) z) u = T (u, z) := by
  rw [T_interior hu, inv_eval (pack_mem hu)]

def raiseTail (u : E) (t : ℝ) : E := u + t • EuclideanSpace.single (2 : Fin 4) (1 : ℝ)

theorem raiseTail_mem (hu : pack u ∈ domain) {t : ℝ} (ht : 0 < t) : raiseTail u t ∈ O := by
  have hs : 0 < u 1 := hu.1
  have hh : 0 ≤ u 2 := hu.2
  simp [O, raiseTail, hs, add_pos_of_nonneg_of_pos hh ht]

theorem raiseTail_tends (u : E) : Tendsto (raiseTail u) (𝓝[>] 0) (𝓝 u) := by
  have hc : Continuous (raiseTail u) := by unfold raiseTail; fun_prop
  simpa [raiseTail] using hc.continuousWithinAt (x := 0) (s := Ioi 0) |>.tendsto

theorem growth (hp : pack p ∈ domain) :
    ∃ r > 0, (∀ v ∈ Metric.closedBall p r, 0 < v 1) ∧
    ∃ C : ℝ, 0 ≤ C ∧ ∀ u ∈ Metric.ball p r, pack u ∈ domain →
      ∀ z, ‖S (u, z)‖ ≤ W C z ∧ ‖T (u, z)‖ ≤ W C z ∧ ‖dZ z u‖ ≤ W C z := by
  have ho : IsOpen {v : E | 0 < v 1} := isOpen_lt continuous_const (pr 1).continuous
  obtain ⟨r, hr, hs⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (ho.mem_nhds (x := p) hp.1)
  have hσ : ∀ v ∈ Metric.closedBall p r, 0 < v 1 := fun _ h ↦ hs h
  have hc := isCompact_closedBall p r
  have hl := localBounds (K := Metric.closedBall p r ∩ O) hc hσ inter_subset_left
  have hh := smooth_gradient hl inter_subset_right
  obtain ⟨A, ha, hA⟩ := hh.bound
  obtain ⟨B, hb, hB⟩ := hh.der.bound
  obtain ⟨C, hc', hC⟩ := (smooth_Z hl inter_subset_right).der.bound
  refine ⟨r, hr, hσ, A+B+C, by positivity, fun u hu hd z ↦ ?_⟩
  have near : ∀ᶠ t in 𝓝[>] (0 : ℝ), raiseTail u t ∈ Metric.closedBall p r ∩ O := by
    filter_upwards [(raiseTail_tends u).eventually (Metric.isOpen_ball.mem_nhds hu),
      self_mem_nhdsWithin] with t h h'
    exact ⟨Metric.ball_subset_closedBall h, raiseTail_mem hd h'⟩
  have ht : Tendsto (fun t ↦ (raiseTail u t, z)) (𝓝[>] 0) (𝓝 (u, z)) :=
    (raiseTail_tends u).prodMk_nhds tendsto_const_nhds
  have hs' := (S_smooth hd z).continuousAt.norm.tendsto.comp ht
  have ht' := (T_cont hd z).norm.tendsto.comp ht
  have hd' := (dz_smooth hd z).continuousAt.norm.tendsto.comp ht
  refine ⟨le_of_tendsto hs' ?_, le_of_tendsto ht' ?_, le_of_tendsto hd' ?_⟩
  · filter_upwards [near] with t hu'
    have h := hA (quantile (pack (raiseTail u t)) z) _ hu'
    rw [S_at (pack_mem hu'.2), inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith
  · filter_upwards [near] with t hu'
    have h := hB (quantile (pack (raiseTail u t)) z) _ hu'
    rw [← H, T_at hu'.2, inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith
  · filter_upwards [near] with t hu'
    have h := hC (quantile (pack (raiseTail u t)) z) _ hu'
    rw [(deriv_Z hu'.2 _).fderiv, inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith

theorem S_cont (hp : pack p ∈ domain) : Continuous (fun z ↦ S (p, z)) :=
  continuous_iff_continuousAt.mpr fun z ↦ (S_smooth hp z).continuousAt.comp
    (continuousAt_const.prodMk continuousAt_id)

theorem H_cont (hp : pack p ∈ domain) : Continuous (fun z ↦ T (p, z)) :=
  continuous_iff_continuousAt.mpr fun z ↦ (T_cont hp z).comp
    (continuousAt_const.prodMk continuousAt_id)

theorem outer_cont : Continuous (scoreOuter (d := 4)) :=
  ((ContinuousLinearMap.smulRightL ℝ E E).continuous.comp
    (innerSL ℝ).continuous).clm_apply continuous_id

theorem interior_id (hp : p ∈ O) :
    (∫ z, S (p, z) ∂N) = 0 ∧
    (∫ z, T (p, z) ∂N) = -(∫ z, scoreOuter (S (p, z)) ∂N) := by
  let _ : IsProbabilityMeasure (ν (pack p)) :=
    GandhTail.prob (p := (pack p).1) (pack_mem hp) (p 3)
  obtain ⟨ρ, hρ, hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_O.mem_nhds hp)
  have hc := isCompact_closedBall p ρ
  have h0 := Metric.mem_closedBall_self (x := p) hρ.le
  have hs := smooth_gradient (interiorBounds hc hsub) hsub
  obtain ⟨W, hW, hw⟩ := domination hc hsub h0
  have hm (q) (hq : q ∈ Metric.closedBall p ρ) : Measurable (fun x ↦ ell x q) :=
    (GandhTail.cont_x (p := (pack q).1) (pack_mem (hsub hq)) (q 3)).measurable.log
  have hid : ScoreIdentities (ν (pack p)) (fun x ↦ grad x p) (fun x ↦ H x p) := by
    refine dominatedScore (fun x q ↦ exp (ell x q - ell x p)) grad H
      (Metric.closedBall_mem_nhds p hρ) ?_ ?_ (fun _ h ↦ (hs.toMild.cont_x h).measurable)
      (hs.der.cont_x h0).measurable (fun _ h ↦ normalized hp (hsub h))
      (fun _ _ _ ↦ (exp_pos _).le) ?_ (fun x q h ↦ (hs.diff x q h).hasFDerivAt) hW ?_
    · simp
    · exact fun q h ↦ ((hm q h).sub (hm p h0)).exp
    · exact fun x _ h ↦ ((deriv_ell (hsub h) x).sub_const (ell x p)).exp
    · exact fun x q h ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans (hw x q h)
  have h₁ := hid.centered
  have h₂ := hid.mean
  have hq : AEMeasurable (quantile (pack p)) N :=
    (GandhTail.Q_cont (pack p).1 (pack p).2).measurable.aemeasurable (μ := N)
  have hg := hs.toMild.cont_x h0
  have hh : Continuous (fun x ↦ H x p) := hs.der.cont_x h0
  change (∫ x, grad x p ∂N.map (quantile (pack p))) = 0 at h₁
  change (∫ x, H x p ∂N.map (quantile (pack p))) =
    -(∫ x, scoreOuter (grad x p) ∂N.map (quantile (pack p))) at h₂
  have ho : Continuous (fun x ↦ scoreOuter (grad x p)) := outer_cont.comp hg
  rw [integral_map hq hg.aestronglyMeasurable] at h₁
  rw [integral_map hq hh.aestronglyMeasurable,
    integral_map hq ho.aestronglyMeasurable] at h₂
  simpa only [S_at (pack_mem hp), T_at hp] using And.intro h₁ h₂

theorem identities (hp : pack p ∈ domain) :
    ScoreIdentities N (fun z ↦ S (p, z)) (fun z ↦ T (p, z)) := by
  obtain ⟨r, hr, _, C, _, h⟩ := growth hp
  have h0 := h p (Metric.mem_ball_self hr) hp
  have ht := raiseTail_tends p
  have hnear : ∀ᶠ t in 𝓝[>] (0 : ℝ), raiseTail p t ∈ Metric.ball p r ∩ O := by
    filter_upwards [ht.eventually (Metric.ball_mem_nhds _ hr), self_mem_nhdsWithin] with t hv hw
    exact ⟨hv, raiseTail_mem hp hw⟩
  have hs (z) := (S_smooth hp z).continuousAt.tendsto.comp
    (ht.prodMk_nhds (tendsto_const_nhds (x := z)))
  have hc (z) := (T_cont hp z).tendsto.comp
    (ht.prodMk_nhds (tendsto_const_nhds (x := z)))
  have h₁ : Tendsto (fun t ↦ ∫ z, S (raiseTail p t, z) ∂N) (𝓝[>] 0) (𝓝 (∫ z, S (p, z) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W C)
      (hnear.mono fun _ ht ↦ (S_cont (pack_mem ht.2)).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ fun z ↦ (h _ ht.1 (pack_mem ht.2) z).1)
      (integrable_W C) (ae_of_all _ hs)
  have h₂ : Tendsto (fun t ↦ ∫ z, T (raiseTail p t, z) ∂N) (𝓝[>] 0) (𝓝 (∫ z, T (p, z) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W C)
      (hnear.mono fun _ ht ↦ (H_cont (pack_mem ht.2)).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ fun z ↦ (h _ ht.1 (pack_mem ht.2) z).2.1)
      (integrable_W C) (ae_of_all _ hc)
  have bound (w) (hw : w ∈ Metric.ball p r) (hp' : pack w ∈ domain) (z) :
      ‖scoreOuter (S (w, z))‖ ≤ W (2*C) z := by
    rw [norm_scoreOuter, ← W_sq]
    exact pow_le_pow_left₀ (norm_nonneg _) (h _ hw hp' z).1 _
  have h₃ : Tendsto (fun t ↦ ∫ z, scoreOuter (S (raiseTail p t, z)) ∂N) (𝓝[>] 0)
      (𝓝 (∫ z, scoreOuter (S (p, z)) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W (2*C))
      (hnear.mono fun _ ht ↦ (outer_cont.comp (S_cont (pack_mem ht.2))).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ (bound _ ht.1 (pack_mem ht.2)))
      (integrable_W _) (ae_of_all _ fun z ↦ outer_cont.continuousAt.tendsto.comp (hs z))
  refine ⟨(integrable_W C).mono' (S_cont hp).aestronglyMeasurable
    (ae_of_all _ fun z ↦ (h0 z).1),
    (integrable_W (2*C)).mono' (outer_cont.comp (S_cont hp)).aestronglyMeasurable
      (ae_of_all _ (bound _ (Metric.mem_ball_self hr) hp)),
    (integrable_W C).mono' (H_cont hp).aestronglyMeasurable (ae_of_all _ fun z ↦ (h0 z).2.1),
    tendsto_nhds_unique_of_eventuallyEq h₁ tendsto_const_nhds ?_,
    tendsto_nhds_unique_of_eventuallyEq h₂ h₃.neg ?_⟩
  · exact hnear.mono fun _ ht ↦ (interior_id ht.2).1
  · exact hnear.mono fun _ ht ↦ (interior_id ht.2).2

theorem flux_constant (hu : pack u ∈ domain) (v : E)
    (h : ∀ z, ⟪grad (quantile (pack u) z) u, v⟫ = 0) :
    ∀ z, flux u v z = flux u v 0 := by
  have hd (z : ℝ) : HasDerivAt (flux u v) 0 z := by
    have he := h z
    have hz : Z (quantile (pack u) z) u = z :=
        inv_eval hu z
    rw [direction, hz, dZ_apply] at he
    change slope (u 3) (u 2) z * (-(J (u 3) (u 2) z)⁻¹ * numerator u v z) +
      (-(u 1)⁻¹) * v 1 + directH (u 3) (u 2) z * v 2 +
      directG (u 3) (u 2) z * v 3 = 0 at he
    unfold slope directH directG at he
    have hj := jpos z hu
    have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L (u 3) z
    have hh := hl.neg.exp.mul ((deriv_num z u v).div (deriv_J (u 3) (u 2) z) hj.ne')
    convert hh using 1 <;> try rfl
    simp only [Pi.neg_apply, Pi.div_apply]
    field_simp at he ⊢
    linear_combination exp (-(z^2/2)) * he
  exact fun z ↦ is_const_of_deriv_eq_zero
    (fun z ↦ (hd z).differentiableAt) (fun z ↦ (hd z).deriv) z 0

theorem flux_vanishes (hu : pack u ∈ domain) (v : E)
    (h : ∀ z, flux u v z = flux u v 0) : ∀ z, numerator u v z = 0 := by
  have h0 : flux u v 0 = 0 := by
    by_contra hn
    have ha := abs_pos.mpr hn
    obtain ⟨r, hr, _, C, _, hm⟩ := growth hu
    have hbound (z : ℝ) : |numerator u v z / J (u 3) (u 2) z| ≤
        exp (C * (1+|z|)) * ‖v‖ := by
      have ht := (hm u (Metric.mem_ball_self hr) hu z).2.2
      have hi := ((dZ z u).le_opNorm v).trans
        (mul_le_mul_of_nonneg_right ht (norm_nonneg _))
      rw [Real.norm_eq_abs, dZ_apply, neg_mul, abs_neg, mul_comm] at hi
      rw [div_eq_mul_inv]
      exact hi
    let b := C + ‖v‖ + (C+1)^2/2 - log |flux u v 0|
    let z := |b| + 1
    have hf : |flux u v 0| ≤ exp (-(z^2/2) + C*(1+|z|) + ‖v‖) := by
      rw [← h z, flux, abs_mul, abs_of_pos (exp_pos _), exp_add, exp_add, mul_assoc]
      exact mul_le_mul_of_nonneg_left ((hbound z).trans
        (mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp ‖v‖]) (exp_pos _).le))
          (exp_pos _).le
    have hl := log_le_log ha hf
    rw [log_exp] at hl
    have hh : |z| ≤ b := by
      unfold b
      linarith [sq_nonneg (|z|-(C+1)), sq_abs z]
    unfold z at hh
    linarith [le_abs_self b, le_abs_self (|b|+1)]
  intro z
  have he := (h z).trans h0
  rw [flux, mul_eq_zero] at he
  exact (div_eq_zero_iff.mp (he.resolve_left (exp_pos _).ne')).resolve_right (jpos _ hu).ne'

theorem rank (hu : pack u ∈ domain) (v : E)
    (h : ∀ᵐ z ∂N, ⟪S (u, z), v⟫ = 0) : v = 0 := by
  have hv : (fun z ↦ ⟪S (u, z), v⟫) =ᵐ[volume] fun _ ↦ 0 :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hz := Measure.eq_of_ae_eq hv ((S_cont hu).inner continuous_const) continuous_const
  have hq (z) : ⟪grad (quantile (pack u) z) u, v⟫ = 0 := by
    rw [S_at hu]
    exact congrFun hz z
  have hn := flux_vanishes hu v (flux_constant hu v hq)
  exact coefficients hu.1 hn

def I (p : E) :=
  scoreCovariance N (fun x ↦ S (p, x))

theorem moments (hp : pack p ∈ domain) :
    ScoreMoments N (fun x ↦ S (p, x)) (I p) ∧
      (∫ x, T (p, x) ∂N) =
        -Matrix.toEuclideanCLM (𝕜 := ℝ) (I p) := by
  have hd := S_cont hp
  have hi := identities hp
  have hi' (i : Fin 4) : MemLp (fun x ↦ S (p, x) i) 2 N :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp
      hd).aestronglyMeasurable)).mpr (hi.coord_sq i)
  have hm (i : Fin 4) : (∫ x, S (p, x) i ∂N) = 0 := by
    have h := congrArg (fun v : E ↦ v i) hi.centered
    change pr i (∫ x, S (p, x) ∂N) = 0 at h
    rw [← (pr i).integral_comp_comm hi.integrable] at h
    exact h
  constructor
  · apply ScoreMoments.of_projections hd.measurable
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      exact memLp_finsetSum _ fun i _ ↦ (hi' i).mul_const (v i)
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      rw [integral_finsetSum _ (fun i _ ↦ ((hi' i).integrable (by norm_num)).mul_const (v i))]
      simp [MeasureTheory.integral_mul_const, hm]
    · exact rank hp
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [I, scoreCovariance, covariance_eq_sub (hi' i) (hi' j),
      hm i, zero_mul, sub_zero]
    rfl


end
end Asymptotics.GandhVariable.Boundary
end
