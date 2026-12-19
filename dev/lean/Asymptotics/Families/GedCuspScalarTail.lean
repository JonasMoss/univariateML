module
public import Asymptotics.Families.GedCuspLocationLimit
public import Asymptotics.Chaining.ScalarShellTail
import all Asymptotics.Families.GedCuspLocationLimit
import all Asymptotics.Chaining.L2PathShell
import all Asymptotics.Chaining.ScalarShellTail

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit
local notation "U" => EuclideanSpace ℝ (Fin 1)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem location_shell_tail {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) :
    ∃ C : ℝ≥0∞, C<∞ ∧ ∀ r, 0<r → r≤1 → ∀ n (a : ℝ), 0<a →
      P {w | ¬ ∀ u, |Chaining.empiricalProcess sample
        (Chaining.shellClass (criterion p) (fun x ↦ scoreField p x (Held.scalar p.1)) (Held.scalar p.1) r)
        n u w|<a} ≤ C*(Lmod p r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
  let := law_isProbabilityMeasure hp
  let θ : InteriorPoint U := ⟨univ,isOpen_univ,Held.scalar p.1,mem_univ _⟩
  have hℓ (q : U) : Measurable (fun x ↦ criterion p x q) := measurable_logDensity _
  have hcont (x : ℝ) : ContinuousOn (criterion p x) (Metric.closedBall θ.truth 1) := by
    change ContinuousOn (fun q : U ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-
      (|x-q 0|/p.2.1)^p.2.2) _
    exact (continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub (PiLp.continuous_apply 2 _ 0)).abs.div_const _))).continuousOn
  have hmeas : Measurable (fun z : ℝ × U ↦ scoreField p z.1 z.2) := by
    have hm1 : Measurable (fun z : ℝ × U ↦ (z.2 0,z.1)) :=
      (((PiLp.continuous_apply 2 _ 0).measurable.comp measurable_snd).prodMk measurable_fst)
    exact Held.measurable_scalar.comp ((location_score_joint_measurable p.2.1 p.2.2).comp hm1)
  have hS (q : U) (_ : q∈Metric.closedBall θ.truth 1) :
      MemLp (fun x ↦ scoreField p x q) 2 (law p) := by
    apply memLp_piLp_iff.mpr
    intro i
    simpa [scoreField,Held.scalar] using (score_shift_bounds hp hv hv1 (q 0)).1
  have hLp (r : ℝ) (hr : 0<r) (_ : r≤1) (q : U) (hq : q∈Metric.closedBall θ.truth r) :
      (∫ x,‖scoreField p x q-scoreField p x θ.truth‖^2 ∂law p)≤(Lmod p r : ℝ)^2 := by
    simp_rw [norm_coord,PiLp.sub_apply,sq_abs]
    rw [Lmod_sq hp hv hv1 hr.le]
    change scoreError p (q 0)≤radiusError p r
    apply le_csSup (radius_bdd hp hv hv1 hr.le)
    refine ⟨_,?_,rfl⟩
    simpa [Metric.mem_closedBall,dist_eq_norm,norm_coord,θ,Held.scalar] using hq
  have hpath (x : ℝ) (q q' : U) (_ : q∈Metric.closedBall θ.truth 1) (_ : q'∈Metric.closedBall θ.truth 1) :
      criterion p x q-criterion p x q'-⟪scoreField p x θ.truth,q-q'⟫ =
        ∫ t,⟪scoreField p x (q'+t • (q-q'))-scoreField p x θ.truth,q-q'⟫ ∂Chaining.unitPath := by
    let d := q 0-q' 0
    have he (t : ℝ) : ⟪scoreField p x (q'+t • (q-q'))-scoreField p x θ.truth,q-q'⟫ =
        (locationScore (q' 0+t*d,p.2.1,p.2.2) x-locationScore p x)*d := by
      simp only [inner_sub_left,scoreField,scalar_inner,PiLp.sub_apply,PiLp.add_apply,PiLp.smul_apply]
      change locationScore (q' 0+t*d,p.2.1,p.2.2) x*d-locationScore p x*d = _
      ring
    simp_rw [he,integral_mul_const,scoreField,scalar_inner,PiLp.sub_apply]
    by_cases hd : d=0
    · have hq : q 0=q' 0 := sub_eq_zero.mp hd
      simp [criterion,d,hd,hq]
    have h := location_unitPath_residual hp (s := q' 0) hd x
    have hdq : q' 0+d=q 0 := by dsimp [d]; ring
    rw [h,hdq]
    change criterion p x q-criterion p x q'-locationScore p x*d =
      ((logDensity x (q 0,p.2.1,p.2.2)-logDensity x (q' 0,p.2.1,p.2.2))/d-locationScore p x)*d
    unfold criterion
    field_simp
  have H := Chaining.shell_fields_of_path_score_two (ν := law p) (θ := θ.truth)
    (ρ := 1) (by norm_num) (criterion p) (scoreField p) hℓ hcont hmeas hS
    (Lmod p) hLp hpath
  refine Chaining.scalar_shell_tail sample _ (Lmod p) 1 ?_
    (fun r hr hρ ↦ (H r hr hρ).1)
    (fun r hr hρ ↦ (H r hr hρ).2.1)
    (fun r hr hρ ↦ (H r hr hρ).2.2.1)
    (fun r hr hρ ↦ (H r hr hρ).2.2.2)
  intro r x
  simp [Chaining.shellClass,Chaining.shellResidual,Chaining.scalarShellZero]
end Asymptotics.GedSubunit
end
