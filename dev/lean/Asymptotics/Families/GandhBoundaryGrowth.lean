module

public import Asymptotics.Families.GandhBoundaryInverse

/-!
# Bounds uniform down to zero tail

The score and Hessian grow at most exponentially in the underlying
normal coordinate, uniformly over bounded coefficients with scale
bounded away from zero. Interior bounds pass to zero by continuity
in the normal coordinate representation.

## Deviations

These bounds do not assert uniformity in x across a moving endpoint.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

variable {K : Set E}

private theorem coord (hc : IsCompact K) (g : ℝ) (i : Fin 3) :
    Smooth g (K ∩ O) (fun _ u ↦ u i) := by
  obtain ⟨C,hC⟩ := hc.exists_bound_of_continuousOn (pr i).continuous.continuousOn
  exact Smooth.of_deriv (Mild.bounded g
    ((pr i).continuous.comp continuous_snd).continuousOn C (fun _ u hu ↦ hC u hu.1))
    (Mild.const g _ (pr i)) (fun _ _ _ ↦ (pr i).hasFDerivAt)

private theorem scaleInv (hc : IsCompact K) (hs : ∀ u ∈ K, 0 < u 1) (g : ℝ) :
    Mild g (K ∩ O) (fun _ u ↦ (u 1)⁻¹) := by
  have h := (pr 1).continuous.continuousOn.inv₀ (s := K) (fun u hu ↦ (hs u hu).ne')
  obtain ⟨C,hC⟩ := hc.exists_bound_of_continuousOn h
  exact Mild.bounded g (h.comp continuousOn_snd (fun _ hu ↦ hu.2.1)) C (fun _ u hu ↦ hC u hu.1)

private theorem invJ (hc : IsCompact K)
    (_hs : ∀ u ∈ K, 0 < u 1) (g : ℝ) :
    Mild g (K ∩ O) (fun x u ↦ (J g (u 2) (Z g x u))⁻¹) := by
  have hz := mild_normal (show K ∩ O ⊆ O from inter_subset_right) g
  have hj := (mild_linear_exp (show K ∩ O ⊆ O from inter_subset_right) g).add
    ((coord hc g 2).toMild.mul (hz.mul (mild_b (show K ∩ O ⊆ O from inter_subset_right) g)))
  refine ⟨hj.cont.inv₀ (fun _ h ↦ (J_pos _ _ h.2.2).ne'),|g|,abs_nonneg _,fun x u hu ↦ ?_⟩
  rw [Real.norm_of_nonneg (inv_pos.mpr (J_pos _ _ hu.2)).le]
  have hlo : exp (g * Z g x u) ≤ J g (u 2) (Z g x u) :=
    le_add_of_nonneg_right (mul_nonneg hu.2.2.le ((Gandh.regular g).monoP _))
  rw [← one_div]
  refine (one_div_le_one_div_of_le (exp_pos _) hlo).trans ?_
  · rw [one_div,← exp_neg,exp_le_exp]
    have h := neg_le_abs (g * Z g x u)
    rw [abs_mul] at h
    linarith [abs_nonneg g]

private theorem tailExp (hc : IsCompact K)
    (_hs : ∀ u ∈ K, 0 < u 1) (g : ℝ) :
    Mild g (K ∩ O) (fun x u ↦ exp (-(u 2 * ((Z g x u)^2/2)))) := by
  have hz := (mild_normal (show K ∩ O ⊆ O from inter_subset_right) g).cont
  have ht := (coord hc g 2).cont
  refine Mild.bounded g (ht.mul ((hz.pow 2).div_const _)).neg.rexp 1 ?_
  intro x u hu
  rw [Real.norm_of_nonneg (exp_pos _).le,exp_le_one_iff]
  exact neg_nonpos.mpr (mul_nonneg hu.2.2.le (by positivity))

private theorem inverse (hc : IsCompact K)
    (hs : ∀ u ∈ K, 0 < u 1) (g : ℝ) : Smooth g (K ∩ O) (Z g) := by
  have hz := mild_normal (show K ∩ O ⊆ O from inter_subset_right) g
  have hi := scaleInv hc hs g
  have hb := mild_b (show K ∩ O ⊆ O from inter_subset_right) g
  refine Smooth.of_deriv hz (A := fun x u ↦ dZ g (Z g x u) u) ?_ (fun x _ hu ↦ deriv_Z hu.2 g x)
  have h2 : Mild g (K ∩ O) (fun x u ↦ (Z g x u)^2 / 2) := by
    simp_rw [pow_two,div_eq_mul_inv]
    exact (hz.mul hz).mul (Mild.const _ _ _)
  exact (invJ hc hs g).neg.smul
    (((((tailExp hc hs g).mul hi).smul (Mild.const _ _ (pr 0))).add
      ((hb.mul hi).smul (Mild.const _ _ (pr 1)))).add
        ((h2.mul hb).smul (Mild.const _ _ (pr 2))))

private theorem score_smooth (hc : IsCompact K)
    (hs : ∀ u ∈ K, 0 < u 1) (g : ℝ) :
    Smooth g (K ∩ O) (grad g) := by
  have hz := inverse hc hs g
  have ht := coord hc g 2
  have hσ := (coord hc g 1).inverse (scaleInv hc hs g)
    (fun _ _ hu ↦ hu.2.1.ne')
  have hK : K ∩ O ⊆ O := inter_subset_right
  have he := ((Smooth.const g (K ∩ O) g).mul hz).exp_of (mild_linear_exp hK g)
  have hb : Smooth g (K ∩ O) (fun x u ↦ B g (Z g x u)) := by
    apply Smooth.of_deriv (mild_b hK g) (he.toMild.smul hz.der)
    exact fun x u hu ↦ (Gandh.deriv_B g _).comp_hasFDerivAt u (hz.diff x u hu).hasFDerivAt
  have hj : Smooth g (K ∩ O) (fun x u ↦ (J g (u 2) (Z g x u))⁻¹) :=
    (he.add (ht.mul (hz.mul hb))).inverse (invJ hc hs g)
      (fun _ _ hu ↦ (J_pos _ _ hu.2).ne')
  have hT := (ht.mul hz.sq.half).neg.exp_of (tailExp hc hs g)
  have hd : Smooth g (K ∩ O) (fun x u ↦ dZ g (Z g x u) u) :=
    hj.neg.smul ((((hT.mul hσ).smul (Smooth.const _ _ (pr 0))).add
      ((hb.mul hσ).smul (Smooth.const _ _ (pr 1)))).add
        ((hz.sq.half.mul hb).smul (Smooth.const _ _ (pr 2))))
  have hjz := ((Smooth.const g (K ∩ O) g).mul he).add (ht.mul (hb.add (hz.mul he)))
  have hslope := ((((Smooth.const g (K ∩ O) (1:ℝ)).add ht).mul hz).add (hjz.mul hj)).neg
  have hH := (hz.sq.half.add ((hz.mul hb).mul hj)).neg
  have hdu : Smooth g (K ∩ O) (fun x u ↦ du g (Z g x u) u) :=
    ((hslope.smul hd).add (hσ.neg.smul (Smooth.const _ _ (pr 1)))).add
      (hH.smul (Smooth.const _ _ (pr 2)))
  exact hdu.linear (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.toContinuousLinearMap

def raiseTail (u : E) (t : ℝ) : E := u + t • EuclideanSpace.single (2 : Fin 3) (1:ℝ)

theorem raiseTail_mem (hu : pack u ∈ D) {t : ℝ} (ht : 0 < t) : raiseTail u t ∈ O := by
  have hs : 0 < u 1 := hu.1
  have hh : 0 ≤ u 2 := hu.2
  simp [O,raiseTail,hs,add_pos_of_nonneg_of_pos hh ht]

theorem raiseTail_tends (u : E) : Tendsto (raiseTail u) (𝓝[>] 0) (𝓝 u) := by
  have hc : Continuous (raiseTail u) := by unfold raiseTail; fun_prop
  simpa [raiseTail] using hc.continuousWithinAt (x := 0) (s := Ioi 0) |>.tendsto

def W (C z : ℝ) := exp (C * (1 + |z|))

theorem growth (hp : pack p ∈ D) (g : ℝ) :
    ∃ r > 0, (∀ v ∈ Metric.closedBall p r, 0 < v 1) ∧
    ∃ C : ℝ, 0 ≤ C ∧ ∀ u ∈ Metric.ball p r, pack u ∈ D →
      ∀ z, ‖S g (u,z)‖ ≤ W C z ∧ ‖T g (u,z)‖ ≤ W C z ∧ ‖dZ g z u‖ ≤ W C z := by
  have ho : IsOpen {v : E | 0 < v 1} := isOpen_lt continuous_const (pr 1).continuous
  obtain ⟨r,hr,hs⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (ho.mem_nhds (x := p) hp.1)
  have hσ : ∀ v ∈ Metric.closedBall p r, 0 < v 1 := fun _ h ↦ hs h
  have hc := isCompact_closedBall p r
  have hh := score_smooth hc hσ g
  obtain ⟨A,ha,hA⟩ := hh.bound
  obtain ⟨B,hb,hB⟩ := hh.der.bound
  obtain ⟨C,hc',hC⟩ := (inverse hc hσ g).der.bound
  refine ⟨r,hr,hσ,A+B+C,by positivity,fun u hu hd z ↦ ?_⟩
  have near : ∀ᶠ t in 𝓝[>] (0:ℝ), raiseTail u t ∈ Metric.closedBall p r ∩ O := by
    filter_upwards [(raiseTail_tends u).eventually (Metric.isOpen_ball.mem_nhds hu),
      self_mem_nhdsWithin] with t h h'
    exact ⟨Metric.ball_subset_closedBall h,raiseTail_mem hd h'⟩
  have ht : Tendsto (fun t ↦ (raiseTail u t,z)) (𝓝[>] 0) (𝓝 (u,z)) :=
    (raiseTail_tends u).prodMk_nhds tendsto_const_nhds
  have hs' := (S_smooth hd g z).continuousAt.norm.tendsto.comp ht
  have ht' := (T_cont hd g z).norm.tendsto.comp ht
  have hd' := (dz_smooth hd g z).continuousAt.norm.tendsto.comp ht
  refine ⟨le_of_tendsto hs' ?_,le_of_tendsto ht' ?_,le_of_tendsto hd' ?_⟩
  · filter_upwards [near] with t hu'
    have h := hA (Q g (pack (raiseTail u t)) z) _ hu'
    rw [S_at (pack_mem hu'.2),Z,inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith
  · filter_upwards [near] with t hu'
    have h := hB (Q g (pack (raiseTail u t)) z) _ hu'
    rw [← H,T_at hu'.2,Z,inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith
  · filter_upwards [near] with t hu'
    have h := hC (Q g (pack (raiseTail u t)) z) _ hu'
    rw [(deriv_Z hu'.2 _ _).fderiv,Z,inv_eval (pack_mem hu'.2)] at h
    refine h.trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_right ?_ (by positivity)))
    linarith

end
end Asymptotics.GandhBoundary
end
