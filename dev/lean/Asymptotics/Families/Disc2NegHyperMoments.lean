module

public import Asymptotics.Families.Disc2NegHyperExpansion
public import Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.Disc2NegHyperExpansion
import all Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.NbinomHeldProb
import all Asymptotics.Families.RateupHyperFaceScore
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Tactic
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.Disc2NegHyperMoments
open RateupHyperFaceScore (falling falling_succ falling_zero_succ falling_nat)

noncomputable def par (r p : ℝ) : NbinomRegular.Parameter := !₂[r,p]
noncomputable def mass (r p : ℝ) (k : ℕ) := NbinomRegular.mass (par r p) k
noncomputable def rising (r : ℝ) (j : ℕ) := ∏ i∈Finset.range j,(r+(i:ℝ))

theorem par_mem {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) :
    par r p∈NbinomRegular.domain := ⟨hr,hp⟩

theorem mass_formula {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (k : ℕ) :
    mass r p k=rising r k*p^r*(1-p)^k/(k.factorial:ℝ) := by
  unfold mass NbinomRegular.mass NbinomRegular.logDensity NbinomHeldProb.logMass
  change exp ((∑ j∈Finset.range k,log (r+j))+r*log p+k*log (1-p)-log k.factorial)=_
  have hprod : exp (∑ j∈Finset.range k,log (r+(j:ℝ)))=rising r k := by
    unfold rising
    rw [← Real.log_prod (f:=fun j : ℕ ↦ r+(j:ℝ)) (fun j _ ↦ (show 0<r+(j:ℝ) by positivity).ne'),
      exp_log (Finset.prod_pos fun _ _ ↦ by positivity)]
  rw [exp_sub,exp_add,exp_add,hprod,exp_log (by positivity : (0:ℝ)<k.factorial),
    rpow_def_of_pos hp.1,mul_comm (log p) r,exp_nat_mul,exp_log (sub_pos.mpr hp.2)]
theorem rising_succ (r : ℝ) (k : ℕ) : rising r (k+1)=r*rising (r+1) k := by
  unfold rising
  rw [Finset.prod_range_succ']
  simp only [Nat.cast_succ,Nat.cast_zero,add_zero]
  rw [mul_comm _ r]
  congr 1
  apply Finset.prod_congr rfl
  intro j _
  ring

/-- Factorial moment recursion for the actual normalized shifted NB
failure count. -/
theorem mass_shift {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (k : ℕ) :
    mass r p (k+1)*((k:ℝ)+1)=r*(1-p)/p*mass (r+1) p k := by
  rw [mass_formula hr hp,mass_formula (by positivity : 0<r+1) hp,rising_succ,Nat.factorial_succ,
    Nat.cast_mul,Nat.cast_succ,pow_succ,rpow_add hp.1,rpow_one]
  field_simp [hp.1.ne',show (k:ℝ)+1≠0 by positivity]

/-- All factorial moments, with exact normalization via the size-shift
recursion. This includes arbitrarily high polynomial envelopes. -/
theorem factorial_moment {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (j : ℕ) :
    HasSum (fun k : ℕ ↦ mass r p k*falling (k:ℝ) j)
      (rising r j*((1-p)/p)^j) := by
  induction j generalizing r with
  | zero =>
    simpa [rising,falling,mass] using NbinomRegular.mass_normalized (par_mem hr hp)
  | succ j ih =>
    have H := (ih (r:=r+1) (by positivity)).mul_left (r*(1-p)/p)
    have he (k : ℕ) : mass r p (k+1)*falling ((k+1:ℕ):ℝ) (j+1)=
        (r*(1-p)/p)*(mass (r+1) p k*falling (k:ℝ) j) := by
      rw [Nat.cast_succ,falling_succ,← mul_assoc,mass_shift hr hp,mul_assoc]
    have hsum : HasSum (fun k : ℕ ↦ mass r p (k+1)*falling ((k+1:ℕ):ℝ) (j+1))
      (rising r (j+1)*((1-p)/p)^(j+1)) := by
      simp_rw [he]
      convert H using 1
      rw [rising_succ,pow_succ]
      ring
    rw [← hasSum_nat_add_iff' 1]
    simpa [Finset.sum_range_one,falling_zero_succ] using hsum

theorem falling_nonneg (k j : ℕ) : 0≤falling (k:ℝ) j := by
  rw [falling_nat]
  positivity

theorem factorial_integrable {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (j : ℕ) :
    Integrable (fun k : ℕ ↦ falling (k:ℝ) j) (NbinomRegular.law (par r p)) := by
  let ν := NbinomRegular.law (par r p)
  change Integrable (fun k : ℕ ↦ falling (k:ℝ) j) ν
  rw [← Measure.sum_smul_dirac ν]
  apply integrable_sum_dirac (fun _ ↦ measure_ne_top _ _)
  have H := (factorial_moment hr hp j).summable
  convert H using 1
  ext k
  rw [Real.norm_of_nonneg (falling_nonneg k j),← measureReal_def,NbinomRegular.singleton (par_mem hr hp)]
  rfl

theorem integral_factorial {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (j : ℕ) :
    (∫ k : ℕ,falling (k:ℝ) j ∂NbinomRegular.law (par r p))=rising r j*((1-p)/p)^j := by
  have H := DiscreteCommon.hasSum_integral_mass (mass r p)
    (NbinomRegular.singleton (par_mem hr hp)) (factorial_integrable hr hp j)
  exact H.unique (factorial_moment hr hp j)


theorem integral_poly {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (c : Fin 5→ℝ) :
    (∫ k : ℕ, ∑ j : Fin 5,c j*falling (k:ℝ) j.val ∂NbinomRegular.law (par r p)) =
      ∑ j : Fin 5,c j*(rising r j.val*((1-p)/p)^j.val) := by
  rw [integral_finsetSum _ (fun j _ ↦ (factorial_integrable hr hp j.val).const_mul _)]
  simp_rw [integral_const_mul,integral_factorial hr hp]

theorem scoreT_formula (r y : ℕ) {p : ℝ} (hp : 0<p) (hq : p<1) :
    Disc2NegHyperExpansion.scoreT r y p=
      (r:ℝ)*y-(r:ℝ)*((r:ℝ)-1)*(1-p)/(2*p)-p*falling (y:ℝ) 2/(2*(1-p)) := by
  unfold Disc2NegHyperExpansion.scoreT Disc2NegHyperExpansion.linear
  simp_rw [← Finset.sum_div,Finset.sum_neg_distrib,RateupHyperFaceScore.sum_nat_cast]
  rw [RateupHyperFaceScore.falling_two,Nat.cast_add]
  field_simp [hp.ne',(sub_pos.mpr hq).ne']
  ring

noncomputable def scoreP (r p : ℝ) (y : ℕ) := r/p-(y:ℝ)/(1-p)

noncomputable def coeff0 (r p u v : ℝ) := r/p*u-r*(r-1)*(1-p)/(2*p)*v
noncomputable def coeff1 (r p u v : ℝ) := -u/(1-p)+r*v
noncomputable def coeff2 (p v : ℝ) := -p/(2*(1-p))*v

noncomputable def direction (r p u v : ℝ) (y : ℕ) :=
  coeff0 r p u v+coeff1 r p u v*y+coeff2 p v*falling (y:ℝ) 2

theorem direction_eq (r y : ℕ) {p : ℝ} (hp : p∈Ioo 0 1) (u v : ℝ) :
    direction r p u v y=scoreP r p y*u+Disc2NegHyperExpansion.scoreT r y p*v := by
  rw [scoreT_formula r y hp.1 hp.2]
  unfold direction coeff0 coeff1 coeff2 scoreP
  ring

theorem direction_mean {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (u v : ℝ) :
    (∫ y, direction r p u v y ∂NbinomRegular.law (par r p))=0 := by
  let c : Fin 5→ℝ := ![coeff0 r p u v,coeff1 r p u v,coeff2 p v,0,0]
  have H := integral_poly hr hp c
  have hf (y : ℕ) : (∑ j : Fin 5,c j*falling (y:ℝ) j.val)=direction r p u v y := by
    simp [Fin.sum_univ_succ,c,falling,Finset.prod_range_succ,direction] <;> ring
  simp_rw [hf] at H
  rw [H]
  simp [Fin.sum_univ_succ,c,rising,Finset.prod_range_succ,coeff0,coeff1,coeff2]
  field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
  ring

/-- Full information in (success fraction, inverse total population)
coordinates. The off-diagonal term is not zero in this chart. -/
theorem direction_second {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (u v : ℝ) :
    (∫ y,(direction r p u v y)^2 ∂NbinomRegular.law (par r p)) =
      r/(p^2*(1-p))*(u+(1-p)*v)^2+r*(r+1)/(2*p^2)*v^2 := by
  let A := coeff0 r p u v
  let B := coeff1 r p u v
  let C := coeff2 p v
  let c : Fin 5→ℝ := ![A^2,2*A*B+B^2,2*A*C+B^2+4*B*C+2*C^2,
    2*B*C+4*C^2,C^2]
  have H := integral_poly hr hp c
  have hf (y : ℕ) : (∑ j : Fin 5,c j*falling (y:ℝ) j.val)=(direction r p u v y)^2 := by
    simp [Fin.sum_univ_succ,c,falling,Finset.prod_range_succ,direction,A,B,C]
    ring
  simp_rw [hf] at H
  rw [H]
  simp [Fin.sum_univ_succ,c,A,B,C,rising,Finset.prod_range_succ,coeff0,coeff1,coeff2]
  field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
  ring

theorem info_pos {r p u v : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1)
    (h : (u,v)≠(0,0)) :
    0<r/(p^2*(1-p))*(u+(1-p)*v)^2+r*(r+1)/(2*p^2)*v^2 := by
  have hA : 0<r/(p^2*(1-p)) := div_pos hr (mul_pos (sq_pos_of_pos hp.1) (sub_pos.mpr hp.2))
  have hB : 0<r*(r+1)/(2*p^2) := div_pos (by positivity) (mul_pos (by norm_num) (sq_pos_of_pos hp.1))
  by_cases hv : v=0
  · have hu : u≠0 := by intro h'; exact h (Prod.ext h' hv)
    simp [hv,mul_pos hA (sq_pos_of_ne_zero hu)]
  · exact add_pos_of_nonneg_of_pos (mul_nonneg hA.le (sq_nonneg _)) (mul_pos hB (sq_pos_of_ne_zero hv))


theorem rising_nat (r y : ℕ) : rising r y=(r.ascFactorial y:ℝ) := by
  unfold rising
  rw [Nat.ascFactorial_eq_prod_range,Nat.cast_prod]
  push_cast
  rfl

/-- The zero-width chart component is exactly the normalized
negative-binomial log mass, with its integer stopping count. -/
theorem face_mass {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (y : ℕ) :
    Disc2NegHyperExpansion.logCell r y p 0=log (mass r p y) := by
  rw [Disc2NegHyperExpansion.face,mass_formula (by exact_mod_cast hr) hp,rising_nat,
    Nat.ascFactorial_eq_factorial_mul_choose',Nat.cast_mul,Real.rpow_natCast]
  have hchoose : (r+y-1).choose y=(r+y-1).choose (r-1) :=
    Nat.choose_symm_of_eq_add (by omega)
  rw [hchoose,show (y.factorial:ℝ)*((r+y-1).choose (r-1):ℝ)*p^r*(1-p)^y/y.factorial=
    ((r+y-1).choose (r-1):ℝ)*p^r*(1-p)^y by field_simp (disch := positivity)]
  have hc : 0<((r+y-1).choose (r-1):ℝ) := by exact_mod_cast Nat.choose_pos (by omega : r-1≤r+y-1)
  rw [log_mul (mul_ne_zero hc.ne' (pow_ne_zero _ hp.1.ne')) (pow_ne_zero _ (sub_pos.mpr hp.2).ne'),
    log_mul hc.ne' (pow_ne_zero _ hp.1.ne'),log_pow,log_pow]

theorem hessian_identity (r : ℕ) (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (u v : ℝ) :
    (∫ y : ℕ,RateupHyperFaceScore.cellQuad (r+y) p r (u,v) ∂NbinomRegular.law (par r p)) =
      r/(p^2*(1-p))*(u+(1-p)*v)^2+r*(r+1)/(2*p^2)*v^2 := by
  let R := (r:ℝ)
  let q := 1-p
  let c : Fin 5→ℝ := ![R/p^2*u^2-falling R 2/p^2*u*v+
    (1/p^2-1)*RateupHyperFaceScore.squareSum R*v^2,
    u^2/q^2-R^2*v^2,
    u*v/q^2+((1/q^2-1)/2-R)*v^2,
    ((1/q^2-1)/3)*v^2,0]
  have H := integral_poly (r:=R) (show 0<R by unfold R; exact_mod_cast hr) hp c
  have he (y : ℕ) : (∑ j : Fin 5,c j*falling (y:ℝ) j.val) =
      RateupHyperFaceScore.cellQuad (r+y) p r (u,v) := by
    simp [Fin.sum_univ_succ,c,R,q,RateupHyperFaceScore.cellQuad,RateupHyperFaceScore.quadPP,
      RateupHyperFaceScore.quadPT,RateupHyperFaceScore.quadTT,RateupHyperFaceScore.squareSum,
      RateupHyperFaceScore.falling_one,RateupHyperFaceScore.falling_two,RateupHyperFaceScore.falling_three,falling,Finset.prod_range_succ]
    push_cast
    field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
    ring
  simp_rw [he] at H
  rw [H]
  simp [Fin.sum_univ_succ,c,R,q,rising,RateupHyperFaceScore.squareSum,falling,Finset.prod_range_succ]
  field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
  ring


theorem polynomial_integrable {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (c : Fin 5→ℝ) :
    Integrable (fun k : ℕ ↦ ∑ j : Fin 5,c j*falling (k:ℝ) j.val)
      (NbinomRegular.law (par r p)) :=
  integrable_finsetSum _ (fun j _ ↦ (factorial_integrable hr hp j.val).const_mul _)

theorem direction_sq_integrable {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) (u v : ℝ) :
    Integrable (fun y ↦ (direction r p u v y)^2) (NbinomRegular.law (par r p)) := by
  let A := coeff0 r p u v
  let B := coeff1 r p u v
  let C := coeff2 p v
  let c : Fin 5→ℝ := ![A^2,2*A*B+B^2,2*A*C+B^2+4*B*C+2*C^2,
    2*B*C+4*C^2,C^2]
  have hf (y : ℕ) : (∑ j : Fin 5,c j*falling (y:ℝ) j.val)=(direction r p u v y)^2 := by
    simp [Fin.sum_univ_succ,c,falling,Finset.prod_range_succ,direction,A,B,C]
    ring
  exact (polynomial_integrable hr hp c).congr (ae_of_all _ hf)

theorem hessian_integrable (r : ℕ) (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1) (u v : ℝ) :
    Integrable (fun y : ℕ ↦ RateupHyperFaceScore.cellQuad (r+y) p r (u,v))
      (NbinomRegular.law (par r p)) := by
  let R := (r:ℝ)
  let q := 1-p
  let c : Fin 5→ℝ := ![R/p^2*u^2-falling R 2/p^2*u*v+
    (1/p^2-1)*RateupHyperFaceScore.squareSum R*v^2,
    u^2/q^2-R^2*v^2,
    u*v/q^2+((1/q^2-1)/2-R)*v^2,
    ((1/q^2-1)/3)*v^2,0]
  have he (y : ℕ) : (∑ j : Fin 5,c j*falling (y:ℝ) j.val) =
      RateupHyperFaceScore.cellQuad (r+y) p r (u,v) := by
    simp [Fin.sum_univ_succ,c,R,q,RateupHyperFaceScore.cellQuad,RateupHyperFaceScore.quadPP,
      RateupHyperFaceScore.quadPT,RateupHyperFaceScore.quadTT,RateupHyperFaceScore.squareSum,
      falling,Finset.prod_range_succ]
    push_cast
    field_simp [hp.1.ne',(sub_pos.mpr hp.2).ne']
    ring
  exact (polynomial_integrable (r:=R) (show 0<R by unfold R; exact_mod_cast hr) hp c).congr (ae_of_all _ he)

open RealInnerProductSpace Matrix
open scoped InnerProductSpace NNReal
local notation "E" => EuclideanSpace ℝ (Fin 2)

noncomputable def orthScore (r p : ℝ) (y : ℕ) : E :=
  WithLp.toLp 2 ![direction r p 1 0 y,direction r p (-(1-p)) 1 y]

noncomputable def orthInfoP (r p : ℝ) := r/(p^2*(1-p))
noncomputable def orthInfoT (r p : ℝ) := r*(r+1)/(2*p^2)
noncomputable def orthInfo (r p : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![orthInfoP r p,orthInfoT r p]

theorem orth_projection (r p : ℝ) (y : ℕ) (t : E) :
    ⟪orthScore r p y,t⟫=direction r p (t 0-(1-p)*t 1) (t 1) y := by
  simp [orthScore,PiLp.inner_apply,Fin.sum_univ_two,direction,coeff0,coeff1,coeff2]
  ring

theorem orth_score_moments {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) :
    ScoreMoments (NbinomRegular.law (par r p)) (orthScore r p) (orthInfo r p) := by
  have hP : 0<orthInfoP r p := div_pos hr (mul_pos (sq_pos_of_pos hp.1) (sub_pos.mpr hp.2))
  have hT : 0<orthInfoT r p := div_pos (by positivity) (mul_pos (by norm_num) (sq_pos_of_pos hp.1))
  have hc (t : E) : (∫ y,⟪orthScore r p y,t⟫ ∂NbinomRegular.law (par r p))=0 := by
    simp_rw [orth_projection]
    exact direction_mean hr hp _ _
  refine ⟨?_,Measurable.of_discrete,?_,hc,?_⟩
  · rw [orthInfo,Matrix.posDef_diagonal_iff]
    intro i
    fin_cases i <;> assumption
  · intro t
    apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
    simp_rw [orth_projection]
    exact direction_sq_integrable hr hp _ _
  · intro t
    rw [variance_of_integral_eq_zero Measurable.of_discrete.aemeasurable (hc t)]
    simp_rw [orth_projection]
    rw [direction_second hr hp,real_inner_comm t ((Matrix.toEuclideanCLM (𝕜:=ℝ) (orthInfo r p)) t),Matrix.inner_toEuclideanCLM]
    simp [orthInfo,orthInfoP,orthInfoT,Matrix.mulVec_diagonal,dotProduct,Fin.sum_univ_two]
    ring

#print axioms orth_score_moments
#print axioms hessian_identity
#print axioms face_mass
#print axioms direction_second
#print axioms direction_mean
#print axioms factorial_moment
#print axioms integral_factorial
end Asymptotics.Disc2NegHyperMoments
end
