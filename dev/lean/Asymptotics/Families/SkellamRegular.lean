module

public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.ExpFamily.DataTransform
public import UnivariateML.Family.Discrete3Skellam
import all UnivariateML.Family.Discrete3Skellam
import Asymptotics.Face.NBinomUnconditional
import Mathlib.Analysis.Normed.Ring.InfiniteSum
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.SkellamRegular

open UnivariateML.Discrete3Skellam hiding domain mass

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}
def fullDomain : Set Parameter := {p | 0 ≤ p 0 ∧ 0 ≤ p 1}

def signed : ℕ ≃ ℤ := Equiv.intEquivNat.symm

noncomputable def mass (p : Parameter) (k : ℕ) : ℝ :=
  UnivariateML.Discrete3Skellam.mass (signed k) (p 0,p 1)

theorem mass_pos {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 < mass p k :=
  UnivariateML.Discrete3Skellam.mass_pos _ hp.1 hp.2

def pairEquiv : ℕ × ℕ ≃ ℕ × ℕ where
  toFun q := (q.2+(signed q.1).toNat,q.2+(-signed q.1).toNat)
  invFun q := (signed.symm ((q.1:ℤ)-(q.2:ℤ)),min q.1 q.2)
  left_inv q := by
    rcases q with ⟨k,j⟩
    simp only [Equiv.symm_apply_apply]
    have h : ((j+(signed k).toNat:ℕ):ℤ)-((j+(-signed k).toNat:ℕ):ℤ) = signed k := by omega
    simp only [h,Equiv.symm_apply_apply,Prod.mk.injEq,true_and]
    by_cases hk : 0 ≤ signed k
    · have h : (-signed k).toNat = 0 := by omega
      simp [h]
    · have h : (signed k).toNat = 0 := by omega
      simp [h]
  right_inv q := by
    rcases q with ⟨a,b⟩
    simp only [Equiv.apply_symm_apply,Prod.mk.injEq]
    omega

theorem mass_normalized {p : Parameter} (hp : p ∈ fullDomain) : HasSum (mass p) 1 := by
  have ha := poisson_hasSum hp.1
  have hb := poisson_hasSum hp.2
  have hs := ha.summable.mul_of_nonneg hb.summable (poisson_nonneg hp.1) (poisson_nonneg hp.2)
  have h := ha.mul hb hs
  rw [one_mul] at h
  have hh := pairEquiv.hasSum_iff.mpr h
  apply hh.prod_fiberwise
  intro k
  exact (mass_summable (signed k) (p := (p 0,p 1)) ⟨hp.1,hp.2⟩).hasSum

noncomputable def law (p : Parameter) : Measure ℕ := by
  classical
  exact if p ∈ fullDomain then Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k)
    else Measure.dirac 0

theorem law_eq {p : Parameter} (hp : p ∈ fullDomain) :
    law p = Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (mass p k) • Measure.dirac k) := by
  simp [law,hp]

theorem mass_nonneg {p : Parameter} (hp : p ∈ fullDomain) (k : ℕ) : 0 ≤ mass p k :=
  UnivariateML.Discrete3Skellam.mass_nonneg _ ⟨hp.1,hp.2⟩

theorem domain_subset_full : domain ⊆ fullDomain := fun _ hp ↦ ⟨hp.1.le,hp.2.le⟩

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ fullDomain
  · rw [law_eq hp]
    exact (mass_normalized hp).isProbabilityMeasure_sum_dirac (mass_nonneg hp)
  · simp [law,hp]
    infer_instance

theorem singleton {p : Parameter} (hp : p ∈ fullDomain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_nonneg hp k)]

noncomputable def logDensity (k : ℕ) (p : Parameter) := Real.log (mass p k)

theorem exp_logDensity {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Real.exp (logDensity k p) = mass p k := Real.exp_log (mass_pos hp k)

theorem encode_nat (n : ℕ) : signed.symm (Int.ofNat n) = 2*n := by
  change Equiv.natSumNatEquivNat (Sum.inl n) = _
  rw [Equiv.natSumNatEquivNat_apply]
  rfl

theorem encode_negSucc (n : ℕ) : signed.symm (Int.negSucc n) = 2*n+1 := by
  change Equiv.natSumNatEquivNat (Sum.inr n) = _
  rw [Equiv.natSumNatEquivNat_apply]
  rfl

theorem encode_le (x : ℤ) : signed.symm x ≤ 2*x.natAbs+1 := by
  cases x with
  | ofNat n => rw [encode_nat]; simp
  | negSucc n => rw [encode_negSucc]; simp

theorem signed_abs_le (k : ℕ) : (signed k).natAbs ≤ k+1 := by
  have h (x : ℤ) : x.natAbs ≤ signed.symm x+1 := by
    cases x with
    | ofNat n => rw [encode_nat]; simp; omega
    | negSucc n => rw [encode_negSucc]; simp; omega
  simpa only [Equiv.symm_apply_apply] using h (signed k)

theorem pair_encode_bound (q : ℕ × ℕ) :
    (pairEquiv.symm q).1 ≤ 2*(q.1+q.2)+1 := by
  change signed.symm ((q.1:ℤ)-(q.2:ℤ)) ≤ _
  have h := encode_le ((q.1:ℤ)-(q.2:ℤ))
  omega

theorem poisson_sq_summable {r : ℝ} (hr : 0 ≤ r) :
    Summable (fun k : ℕ ↦ poissonMass r k*(k:ℝ)^2) := by
  have h := integrable_poissonMeasure_iff.mp (Face.NBinom.integrable_power (Real.toNNReal r) 2)
  simpa [poissonMass,Real.coe_toNNReal _ hr,Real.norm_of_nonneg (sq_nonneg _)] using h

theorem count_memLp {p : Parameter} (hp : p ∈ fullDomain) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (law p) := by
  have ha := poisson_hasSum hp.1
  have hb := poisson_hasSum hp.2
  let f (q : ℕ × ℕ) := poissonMass (p 0) q.1*poissonMass (p 1) q.2
  have hsum : Summable (fun q : ℕ × ℕ ↦ f q*((pairEquiv.symm q).1:ℝ)^2) := by
    have h0 := ha.summable.mul_of_nonneg hb.summable (poisson_nonneg hp.1) (poisson_nonneg hp.2)
    have h1 := (poisson_sq_summable hp.1).mul_of_nonneg hb.summable
      (fun k ↦ mul_nonneg (poisson_nonneg hp.1 k) (sq_nonneg _)) (poisson_nonneg hp.2)
    have h2 := ha.summable.mul_of_nonneg (poisson_sq_summable hp.2)
      (poisson_nonneg hp.1) (fun k ↦ mul_nonneg (poisson_nonneg hp.2 k) (sq_nonneg _))
    refine Summable.of_nonneg_of_le (fun q ↦ mul_nonneg (mul_nonneg (poisson_nonneg hp.1 _) (poisson_nonneg hp.2 _)) (sq_nonneg _))
      (fun q ↦ ?_) (((h0.mul_left 12).add (h1.mul_left 12)).add (h2.mul_left 12))
    have hq : ((pairEquiv.symm q).1:ℝ) ≤ 2*((q.1:ℝ)+q.2)+1 := by exact_mod_cast pair_encode_bound q
    have hsq : ((pairEquiv.symm q).1:ℝ)^2 ≤ 12*(1+(q.1:ℝ)^2+(q.2:ℝ)^2) := by
      have h := pow_le_pow_left₀ (Nat.cast_nonneg _) hq 2
      nlinarith [sq_nonneg ((q.1:ℝ)-(q.2:ℝ)),sq_nonneg (2*(q.1:ℝ)-1),sq_nonneg (2*(q.2:ℝ)-1)]
    have hh := mul_le_mul_of_nonneg_left hsq (show 0 ≤ f q from mul_nonneg (poisson_nonneg hp.1 _) (poisson_nonneg hp.2 _))
    unfold f at hh ⊢
    convert hh using 1 <;> ring
  have h := pairEquiv.summable_iff.mpr hsum
  have h' : Summable (fun q : ℕ × ℕ ↦ f (pairEquiv q)*(q.1:ℝ)^2) := by
    apply h.congr
    intro q
    change f (pairEquiv q)*((pairEquiv.symm (pairEquiv q)).1:ℝ)^2 = _
    rw [Equiv.symm_apply_apply]
  have h'' := h'.prod
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [law_eq hp,integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simp_rw [ENNReal.toReal_ofReal (mass_nonneg hp _),Real.norm_of_nonneg (sq_nonneg _)]
  convert h'' using 1
  ext k
  unfold mass UnivariateML.Discrete3Skellam.mass
  rw [← tsum_mul_right]
  rfl

theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law p) := by
  rw [law_eq (domain_subset_full hp),integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simp_rw [ENNReal.toReal_ofReal (mass_pos hp _).le]
  have h1 := DiscreteCommon.hasSum_integral_mass _ (singleton (domain_subset_full hp))
    ((count_memLp (domain_subset_full hp)).integrable (by norm_num))
  have h2 : Summable (fun k : ℕ ↦ Real.exp (-(k:ℝ))) := by
    simp_rw [show ∀ k : ℕ, -(k:ℝ) = (k:ℝ)*(-1) by intro k; ring, Real.exp_nat_mul]
    exact summable_geometric_of_lt_one (Real.exp_pos _).le (Real.exp_lt_one_iff.mpr (by norm_num))
  refine Summable.of_nonneg_of_le (fun k ↦ mul_nonneg (mass_pos hp k).le (norm_nonneg _))
    (fun k ↦ ?_) (h1.summable.add h2)
  have hq := mass_pos hp k
  have hle : mass p k ≤ 1 := by
    rw [← (mass_normalized (domain_subset_full hp)).tsum_eq]
    simpa using (mass_normalized (domain_subset_full hp)).summable.sum_le_tsum ({k} : Finset ℕ) (fun j _ ↦ (mass_pos hp j).le)
  have hh := Real.log_le_sub_one_of_pos (div_pos (Real.exp_pos (-(k:ℝ))) hq)
  rw [Real.log_div (Real.exp_pos _).ne' hq.ne', Real.log_exp] at hh
  have hh' := mul_le_mul_of_nonneg_right hh hq.le
  have he : Real.exp (-(k:ℝ))/mass p k*mass p k = Real.exp (-(k:ℝ)) := by field_simp
  unfold logDensity
  rw [Real.norm_of_nonpos (Real.log_nonpos hq.le hle)]
  rw [sub_mul,sub_mul,he,one_mul] at hh'
  nlinarith

noncomputable def radial (k : ℕ) (t : ℝ) := ∑' j : ℕ, t^j/(j.factorial:ℝ)/((j+k).factorial:ℝ)

private theorem radial_eq (k : ℕ) (t : ℝ) : radial k t = radialSeries k t := rfl

theorem radial_pos (k : ℕ) {t : ℝ} (ht : 0 ≤ t) : 0 < radial k t := by
  rw [radial_eq]
  unfold radialSeries
  have h := (radialTerm_summable k t).le_tsum 0 (fun j _ ↦ by unfold radialTerm; positivity)
  exact (show 0 < radialTerm k 0 t by unfold radialTerm; positivity).trans_le h

theorem mass_factor (p : Parameter) (k : ℕ) :
    mass p k = Real.exp (-(p 0+p 1))*radial (signed k).natAbs (p 0*p 1)*
      ((p 0)^(signed k).toNat*(p 1)^(-(signed k)).toNat) := by
  unfold mass
  rw [radial_eq]
  apply mass_signed_factor
  omega

theorem mass_0 (p : Parameter) :
    mass p (signed.symm 0) = Real.exp (-(p 0+p 1))*radial 0 (p 0*p 1) := by
  rw [mass_factor,Equiv.apply_symm_apply]
  simp

theorem mass_1 (p : Parameter) :
    mass p (signed.symm 1) = Real.exp (-(p 0+p 1))*p 0*radial 1 (p 0*p 1) := by
  rw [mass_factor,Equiv.apply_symm_apply]
  norm_num
  ring

theorem mass_neg1 (p : Parameter) :
    mass p (signed.symm (-1)) = Real.exp (-(p 0+p 1))*p 1*radial 1 (p 0*p 1) := by
  rw [mass_factor,Equiv.apply_symm_apply]
  norm_num
  ring

theorem mass_2 (p : Parameter) :
    mass p (signed.symm 2) = Real.exp (-(p 0+p 1))*(p 0)^2*radial 2 (p 0*p 1) := by
  rw [mass_factor,Equiv.apply_symm_apply]
  norm_num
  ring

noncomputable def firstMasses (p : Parameter) : ℝ × ℝ × ℝ × ℝ :=
  (mass p (signed.symm 0),mass p (signed.symm 1),mass p (signed.symm (-1)),mass p (signed.symm 2))

noncomputable def recover (q : ℝ × ℝ × ℝ × ℝ) : Parameter :=
  let u := q.2.1/q.2.2.1
  let a := q.2.1/(q.1-q.2.2.2/u)
  WithLp.toLp 2 ![a,a/u]

theorem ratio_recover {p : Parameter} (hp : p ∈ domain) :
    (firstMasses p).2.1/(firstMasses p).2.2.1 = p 0/p 1 := by
  unfold firstMasses
  dsimp only
  rw [mass_1,mass_neg1]
  field_simp [Real.exp_ne_zero,(radial_pos 1 (mul_nonneg hp.1.le hp.2.le)).ne',hp.2.ne']

theorem denominator_recover {p : Parameter} (hp : p ∈ domain) :
    (firstMasses p).1-(firstMasses p).2.2.2/(p 0/p 1) =
      Real.exp (-(p 0+p 1))*radial 1 (p 0*p 1) := by
  unfold firstMasses
  dsimp only
  rw [mass_0,mass_2]
  have h := radialSeries_ode 0 (p 0*p 1)
  norm_num at h
  simp_rw [← radial_eq] at h
  rw [show Real.exp (-(p 0+p 1))*(p 0)^2*radial 2 (p 0*p 1)/(p 0/p 1) =
    Real.exp (-(p 0+p 1))*(p 0*p 1*radial 2 (p 0*p 1)) by field_simp [hp.1.ne',hp.2.ne'] ]
  rw [← mul_sub,show radial 0 (p 0*p 1)-p 0*p 1*radial 2 (p 0*p 1)=radial 1 (p 0*p 1) by linarith]

theorem recover_mass {p : Parameter} (hp : p ∈ domain) : recover (firstMasses p) = p := by
  unfold recover
  dsimp only
  rw [ratio_recover hp,denominator_recover hp]
  change WithLp.toLp 2 ![mass p (signed.symm 1)/(Real.exp (-(p 0+p 1))*radial 1 (p 0*p 1)),
    mass p (signed.symm 1)/(Real.exp (-(p 0+p 1))*radial 1 (p 0*p 1))/(p 0/p 1)] = p
  rw [mass_1]
  ext i
  fin_cases i
  · change Real.exp (-(p 0+p 1))*p 0*radial 1 (p 0*p 1)/
      (Real.exp (-(p 0+p 1))*radial 1 (p 0*p 1)) = p 0
    field_simp [Real.exp_ne_zero,(radial_pos 1 (mul_nonneg hp.1.le hp.2.le)).ne']
  · change Real.exp (-(p 0+p 1))*p 0*radial 1 (p 0*p 1)/
      (Real.exp (-(p 0+p 1))*radial 1 (p 0*p 1))/(p 0/p 1) = p 1
    field_simp [Real.exp_ne_zero,(radial_pos 1 (mul_nonneg hp.1.le hp.2.le)).ne',hp.1.ne',hp.2.ne']

theorem recover_continuousAt {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt recover (firstMasses p) := by
  have h1 : (firstMasses p).2.2.1 ≠ 0 := (mass_pos hp _).ne'
  have hu := continuous_snd.fst.continuousAt.div continuous_snd.snd.fst.continuousAt h1
  have hu0 : (firstMasses p).2.1/(firstMasses p).2.2.1 ≠ 0 := by
    rw [ratio_recover hp]
    exact (div_pos hp.1 hp.2).ne'
  have hd : (firstMasses p).1-(firstMasses p).2.2.2/((firstMasses p).2.1/(firstMasses p).2.2.1) ≠ 0 := by
    rw [ratio_recover hp,denominator_recover hp]
    exact (mul_pos (Real.exp_pos _) (radial_pos 1 (mul_nonneg hp.1.le hp.2.le))).ne'
  have ha := continuous_snd.fst.continuousAt.div
    (continuous_fst.continuousAt.sub (continuous_snd.snd.snd.continuousAt.div hu hu0)) hd
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact ha
  · exact ha.div hu hu0

theorem mass_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p →
      ∃ j ∈ ({signed.symm 0,signed.symm 1,signed.symm (-1),signed.symm 2}:Finset ℕ),
        δ ≤ |mass q j-mass p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have h0 := hn (signed.symm 0) (by simp)
  have h1 := hn (signed.symm 1) (by simp)
  have h2 := hn (signed.symm (-1)) (by simp)
  have h3 := hn (signed.symm 2) (by simp)
  have hh : dist (firstMasses q) (firstMasses p) < δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨h0,h1,h2,h3⟩
  have hr := h hh
  rw [recover_mass hp,recover_mass hq] at hr
  exact (not_lt_of_ge hdist) hr

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation hp hε
  apply DiscreteCommon.excludes_of_count_law sample
    (fun q hq ↦ by rw [show DiscreteCommon.mass logDensity q = mass q from funext (exp_logDensity hq)]; exact mass_normalized (domain_subset_full hq))
    hp (integrable_logDensity hp) (fun k ↦ by rw [DiscreteCommon.mass,exp_logDensity hp,singleton (domain_subset_full hp)])
    ({signed.symm 0,signed.symm 1,signed.symm (-1),signed.symm 2}:Finset ℕ) hd
  intro q hq
  obtain ⟨j,hj,hj'⟩ := h q hq.1 hq.2
  exact ⟨hq.1,j,hj,by simpa only [DiscreteCommon.mass,exp_logDensity hq.1,exp_logDensity hp] using hj'⟩

theorem isOpen_domain : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1))

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,isOpen_domain,p,hp⟩

noncomputable def radius (p : Parameter) : ℝ := min (p 0/2) (p 1/2)

theorem radius_pos {p : Parameter} (hp : p ∈ domain) : 0 < radius p :=
  lt_min (half_pos hp.1) (half_pos hp.2)

theorem ball_subset {p : Parameter} (hp : p ∈ domain) :
    Metric.closedBall p (radius p) ⊆ domain := by
  intro q hq
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans (min_le_right _ _ : radius p ≤ p 1/2))
  exact ⟨by linarith [h0.1,hp.1],by linarith [h1.1,hp.2]⟩

theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p (radius p)) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample (radius p) (radius_pos hp)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro q hq
  exact ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p (radius p) ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample ε hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨ball_subset hp hq.1,hq.2⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := Metric.closedBall p (radius p))
    (slack := fun _ _ ↦ 0) (confined hp sample) (compact_separation hp sample)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))


noncomputable def R (k : ℕ) (x : ℝ) := radial (k+1) x / radial k x
noncomputable def T (k : ℕ) (x : ℝ) := radial (k+2) x / radial k x - (R k x)^2

theorem radial_deriv (k : ℕ) (x : ℝ) : HasDerivAt (radial k) (radial (k+1) x) x := by
  simp_rw [radial_eq]
  exact radialSeries_deriv k x

theorem radial_mono (k : ℕ) {x : ℝ} (hx : 0 ≤ x) : radial (k+1) x ≤ radial k x := by
  simp_rw [radial_eq]
  apply (radialTerm_summable (k+1) x).tsum_le_tsum _ (radialTerm_summable k x)
  intro j
  rw [factorial_ratio j k]
  have h : 0 ≤ radialTerm (k+1) j x := by unfold radialTerm; positivity
  nlinarith [mul_nonneg h (Nat.cast_nonneg (α := ℝ) j),mul_nonneg h (Nat.cast_nonneg (α := ℝ) k)]

theorem R_bounds (k : ℕ) {x : ℝ} (hx : 0 ≤ x) : 0 ≤ R k x ∧ R k x ≤ 1 := by
  exact ⟨div_nonneg (radial_pos _ hx).le (radial_pos _ hx).le,
    (div_le_one (radial_pos _ hx)).mpr (radial_mono k hx)⟩

theorem T_bound (k : ℕ) {x : ℝ} (hx : 0 ≤ x) : |T k x| ≤ 1 := by
  have h0 := R_bounds k hx
  have h1 : 0 ≤ radial (k+2) x / radial k x :=
    div_nonneg (radial_pos _ hx).le (radial_pos _ hx).le
  have h2 : radial (k+2) x / radial k x ≤ 1 :=
    (div_le_one (radial_pos _ hx)).mpr ((radial_mono (k+1) hx).trans (radial_mono k hx))
  have h3 := pow_le_pow_left₀ h0.1 h0.2 2
  rw [T,abs_le]
  constructor <;> nlinarith [sq_nonneg (R k x)]

theorem R_deriv (k : ℕ) {x : ℝ} (hx : 0 ≤ x) : HasDerivAt (R k) (T k x) x := by
  have h := (radial_deriv (k+1) x).div (radial_deriv k x) (radial_pos _ hx).ne'
  convert h using 1 <;> first | rfl | (unfold T R; field_simp [(radial_pos k hx).ne'])

theorem log_radial_deriv (k : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    HasDerivAt (fun x ↦ Real.log (radial k x)) (R k x) x :=
  (radial_deriv k x).log (radial_pos _ hx).ne'

theorem logDensity_formula {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    logDensity k p = -(p 0+p 1)+(signed k).toNat*Real.log (p 0)+
      (-(signed k)).toNat*Real.log (p 1)+Real.log (radial (signed k).natAbs (p 0*p 1)) := by
  rw [logDensity,mass_factor]
  have hR := radial_pos (signed k).natAbs (mul_nonneg hp.1.le hp.2.le)
  have ha := pow_pos hp.1 (signed k).toNat
  have hb := pow_pos hp.2 (-(signed k)).toNat
  rw [Real.log_mul (mul_pos (Real.exp_pos _) hR).ne' (mul_pos ha hb).ne',
    Real.log_mul (Real.exp_ne_zero _) hR.ne',Real.log_exp,Real.log_mul ha.ne' hb.ne',Real.log_pow,Real.log_pow]
  ring

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

noncomputable def score (k : ℕ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![-1+(signed k).toNat/(p 0)+p 1*R (signed k).natAbs (p 0*p 1),
    -1+(-(signed k)).toNat/(p 1)+p 0*R (signed k).natAbs (p 0*p 1)]

noncomputable def hessianMatrix (k : ℕ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-((signed k).toNat:ℝ)/(p 0)^2+(p 1)^2*T (signed k).natAbs (p 0*p 1),
     R (signed k).natAbs (p 0*p 1)+p 0*p 1*T (signed k).natAbs (p 0*p 1);
     R (signed k).natAbs (p 0*p 1)+p 0*p 1*T (signed k).natAbs (p 0*p 1),
     -((-(signed k)).toNat:ℝ)/(p 1)^2+(p 0)^2*T (signed k).natAbs (p 0*p 1)]

noncomputable def hessian (k : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter := op (hessianMatrix k p)

theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0*v 0+A i 1*v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem logDensity_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (logDensity k) (innerSL ℝ (score k p)) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h := (((h0.add h1).neg.add ((h0.log hp.1.ne').const_mul ((signed k).toNat:ℝ))).add
    ((h1.log hp.2.ne').const_mul ((-(signed k)).toNat:ℝ))).add
    ((log_radial_deriv (signed k).natAbs (mul_nonneg hp.1.le hp.2.le)).comp_hasFDerivAt p (h0.mul h1))
  refine (h.congr_of_eventuallyEq (Filter.Eventually.mono (isOpen_domain.mem_nhds hp)
    (fun q hq ↦ logDensity_formula hq k))).congr_fderiv ?_
  ext v
  simp [score,PiLp.inner_apply,Fin.sum_univ_two,smul_apply,div_eq_mul_inv]
  ring

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (score k) (hessian k p) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have hi0 := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p h0
  have hi1 := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p h1
  have hr := (R_deriv (signed k).natAbs (mul_nonneg hp.1.le hp.2.le)).comp_hasFDerivAt p (h0.mul h1)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (((hi0.const_mul ((signed k).toNat:ℝ)).const_add (-1:ℝ)).add (h1.mul hr))
    change HasFDerivAt (fun q : Parameter ↦ -1+((signed k).toNat:ℝ)/(q 0)+q 1*R (signed k).natAbs (q 0*q 1)) _ p
    have he := h.congr_of_eventuallyEq (show (fun q : Parameter ↦ -1+((signed k).toNat:ℝ)/(q 0)+q 1*R (signed k).natAbs (q 0*q 1)) =ᶠ[𝓝 p] _ from
      Eventually.of_forall fun q ↦ by simp [Function.comp_apply,div_eq_mul_inv])
    refine he.congr_fderiv ?_
    ext v
    simp [hessian,op_apply,hessianMatrix,smul_apply,_root_.zpow_neg, inv_pow,div_eq_mul_inv,
      Function.comp_apply]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (((hi1.const_mul ((-(signed k)).toNat:ℝ)).const_add (-1:ℝ)).add (h0.mul hr))
    change HasFDerivAt (fun q : Parameter ↦ -1+((-(signed k)).toNat:ℝ)/(q 1)+q 0*R (signed k).natAbs (q 0*q 1)) _ p
    have he := h.congr_of_eventuallyEq (show (fun q : Parameter ↦ -1+((-(signed k)).toNat:ℝ)/(q 1)+q 0*R (signed k).natAbs (q 0*q 1)) =ᶠ[𝓝 p] _ from
      Eventually.of_forall fun q ↦ by simp [Function.comp_apply,div_eq_mul_inv])
    refine he.congr_fderiv ?_
    ext v
    simp [hessian,op_apply,hessianMatrix,smul_apply,_root_.zpow_neg, inv_pow,div_eq_mul_inv,
      Function.comp_apply]
    ring

noncomputable def A (p : Parameter) : ℝ := 1+2*p 0+2*p 1+2/(p 0)+2/(p 1)

theorem A_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) :
    1 ≤ A p ∧ ∀ i : Fin 2, q i ≤ A p ∧ (q i)⁻¹ ≤ A p := by
  have hq' := ball_subset hp hq
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans (min_le_right _ _ : radius p ≤ p 1/2))
  have hI0 : (q 0)⁻¹ ≤ 2/p 0 := by
    have h := (inv_le_inv₀ hq'.1 (half_pos hp.1)).mpr (show p 0/2 ≤ q 0 by linarith [h0.1])
    simpa [show (p 0/2)⁻¹ = 2/p 0 by field_simp [hp.1.ne']] using h
  have hI1 : (q 1)⁻¹ ≤ 2/p 1 := by
    have h := (inv_le_inv₀ hq'.2 (half_pos hp.2)).mpr (show p 1/2 ≤ q 1 by linarith [h1.1])
    simpa [show (p 1/2)⁻¹ = 2/p 1 by field_simp [hp.2.ne']] using h
  unfold A
  have h00 := div_nonneg (by norm_num : 0 ≤ (2:ℝ)) hp.1.le
  have h11 := div_nonneg (by norm_num : 0 ≤ (2:ℝ)) hp.2.le
  refine ⟨by linarith [hp.1,hp.2],fun i ↦ ?_⟩
  fin_cases i
  · change q 0 ≤ _ ∧ (q 0)⁻¹ ≤ _
    constructor <;> linarith [hp.1,hp.2,h0.2]
  · change q 1 ≤ _ ∧ (q 1)⁻¹ ≤ _
    constructor <;> linarith [hp.1,hp.2,h1.2]

noncomputable def B (p : Parameter) (k : ℕ) : ℝ := A p*(k+3)
noncomputable def D (p : Parameter) (k : ℕ) : ℝ := (A p)^2*(k+3)

theorem score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 2) :
    ‖score k q i‖ ≤ B p k := by
  have hq' := ball_subset hp hq
  obtain ⟨hA,h⟩ := A_bound hp hq
  have hAn : 0 ≤ A p := by linarith
  have hR := R_bounds (signed k).natAbs (mul_nonneg hq'.1.le hq'.2.le)
  have hn0 : ((signed k).toNat:ℝ) ≤ (k:ℝ)+1 := by
    have hh := signed_abs_le k
    exact_mod_cast (show (signed k).toNat ≤ k+1 by omega)
  have hn1 : ((-(signed k)).toNat:ℝ) ≤ (k:ℝ)+1 := by
    have hh := signed_abs_le k
    exact_mod_cast (show (-(signed k)).toNat ≤ k+1 by omega)
  have hb0 : ((signed k).toNat:ℝ)/q 0 ≤ ((k:ℝ)+1)*A p := by
    rw [div_eq_mul_inv]
    exact mul_le_mul hn0 (h 0).2 (inv_nonneg.mpr hq'.1.le) (by positivity)
  have hb1 : ((-(signed k)).toNat:ℝ)/q 1 ≤ ((k:ℝ)+1)*A p := by
    rw [div_eq_mul_inv]
    exact mul_le_mul hn1 (h 1).2 (inv_nonneg.mpr hq'.2.le) (by positivity)
  have hr0 : q 0*R (signed k).natAbs (q 0*q 1) ≤ A p := by
    simpa using mul_le_mul (h 0).1 hR.2 hR.1 hAn
  have hr1 : q 1*R (signed k).natAbs (q 0*q 1) ≤ A p := by
    simpa using mul_le_mul (h 1).1 hR.2 hR.1 hAn
  fin_cases i
  · change |-1+((signed k).toNat:ℝ)/q 0+q 1*R (signed k).natAbs (q 0*q 1)| ≤ B p k
    rw [abs_le]
    unfold B
    constructor <;> nlinarith [div_nonneg (Nat.cast_nonneg (α := ℝ) (signed k).toNat) hq'.1.le,
      mul_nonneg hq'.2.le hR.1, mul_nonneg (Nat.cast_nonneg (α := ℝ) k) hAn]
  · change |-1+((-(signed k)).toNat:ℝ)/q 1+q 0*R (signed k).natAbs (q 0*q 1)| ≤ B p k
    rw [abs_le]
    unfold B
    constructor <;> nlinarith [div_nonneg (Nat.cast_nonneg (α := ℝ) (-(signed k)).toNat) hq'.2.le,
      mul_nonneg hq'.1.le hR.1, mul_nonneg (Nat.cast_nonneg (α := ℝ) k) hAn]

theorem hessian_entry_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i j : Fin 2) :
    ‖hessianMatrix k q i j‖ ≤ D p k := by
  have hq' := ball_subset hp hq
  obtain ⟨hA,h⟩ := A_bound hp hq
  have hAn : 0 ≤ A p := by linarith
  have hqpos (i : Fin 2) : 0 < q i := by fin_cases i; exact hq'.1; exact hq'.2
  have hR := R_bounds (signed k).natAbs (mul_nonneg hq'.1.le hq'.2.le)
  have hT := T_bound (signed k).natAbs (mul_nonneg hq'.1.le hq'.2.le)
  have hn (x : ℕ) (hx : x ≤ (signed k).natAbs) : (x:ℝ) ≤ (k:ℝ)+1 := by
    exact_mod_cast hx.trans (signed_abs_le k)
  have ht0 : (signed k).toNat ≤ (signed k).natAbs := by omega
  have ht1 : (-(signed k)).toNat ≤ (signed k).natAbs := by omega
  have hl (i : Fin 2) (x : ℕ) (hx : x ≤ (signed k).natAbs) :
      (x:ℝ)/(q i)^2 ≤ ((k:ℝ)+1)*(A p)^2 := by
    rw [div_eq_mul_inv,← inv_pow]
    exact mul_le_mul (hn x hx) (pow_le_pow_left₀ (inv_nonneg.mpr (hqpos i).le) (h i).2 2)
      (sq_nonneg _) (by positivity)
  have hs (i : Fin 2) : (q i)^2 ≤ (A p)^2 := pow_le_pow_left₀ (hqpos i).le (h i).1 2
  have hpq : q 0*q 1 ≤ (A p)^2 := by simpa [pow_two] using mul_le_mul (h 0).1 (h 1).1 hq'.2.le hAn
  have hh (c : ℝ) (hc : 0 ≤ c) (hc' : c ≤ (A p)^2) :
      |c*T (signed k).natAbs (q 0*q 1)| ≤ (A p)^2 := by
    rw [abs_mul,abs_of_nonneg hc]
    simpa using mul_le_mul hc' hT (abs_nonneg _) (sq_nonneg _)
  have h00 : |-((signed k).toNat:ℝ)/(q 0)^2+(q 1)^2*T (signed k).natAbs (q 0*q 1)| ≤ D p k := by
    refine (abs_add_le _ _).trans ?_
    rw [neg_div,abs_neg,abs_of_nonneg (div_nonneg (Nat.cast_nonneg _) (sq_nonneg _))]
    unfold D
    nlinarith [hl 0 _ ht0,hh _ (sq_nonneg _) (hs 1),sq_nonneg (A p)]
  have h11 : |-((-(signed k)).toNat:ℝ)/(q 1)^2+(q 0)^2*T (signed k).natAbs (q 0*q 1)| ≤ D p k := by
    refine (abs_add_le _ _).trans ?_
    rw [neg_div,abs_neg,abs_of_nonneg (div_nonneg (Nat.cast_nonneg _) (sq_nonneg _))]
    unfold D
    nlinarith [hl 1 _ ht1,hh _ (sq_nonneg _) (hs 0),sq_nonneg (A p)]
  have h01 : |R (signed k).natAbs (q 0*q 1)+q 0*q 1*T (signed k).natAbs (q 0*q 1)| ≤ D p k := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_of_nonneg hR.1]
    unfold D
    have hA2 : 1 ≤ (A p)^2 := by nlinarith
    nlinarith [hR.2,hh _ (mul_nonneg hq'.1.le hq'.2.le) hpq,
      mul_nonneg (sq_nonneg (A p)) (Nat.cast_nonneg (α := ℝ) k)]
  fin_cases i <;> fin_cases j
  · exact h00
  · exact h01
  · exact h01
  · exact h11

theorem B_nonneg {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 ≤ B p k := by
  have hA := (A_bound hp (Metric.mem_closedBall_self (radius_pos hp).le)).1
  unfold B
  positivity

theorem D_nonneg {p : Parameter} (_hp : p ∈ domain) (k : ℕ) : 0 ≤ D p k := by
  unfold D
  positivity

theorem B_memLp (p u : Parameter) (hu : u ∈ domain) : MemLp (B p) 2 (law u) := by
  unfold B
  exact ((count_memLp (domain_subset_full hu)).add (memLp_const 3)).const_mul _

theorem D_integrable (p u : Parameter) (hu : u ∈ domain) : Integrable (D p) (law u) := by
  unfold D
  exact (((count_memLp (domain_subset_full hu)).integrable (by norm_num)).add (integrable_const 3)).const_mul _

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖hessian k q‖ ≤ 4*D p k := by
  let E := D p k
  have hE : 0 ≤ E := D_nonneg hp k
  have h (i j : Fin 2) : ‖hessianMatrix k q i j‖ ≤ E :=
    hessian_entry_bound hp hq k i j
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hr (i : Fin 2) : ‖hessian k q v i‖ ≤ 2*E*‖v‖ := by
    rw [hessian,op_apply]
    refine (norm_add_le _ _).trans ?_
    rw [norm_mul,norm_mul]
    have hb (j : Fin 2) := mul_le_mul (h i j) (PiLp.norm_apply_le v j) (norm_nonneg _) hE
    linarith [hb 0,hb 1]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) := pow_le_pow_left₀ (norm_nonneg _) (hr i) 2
  change _ ≤ (4*E*‖v‖)^2
  nlinarith [hh 0,hh 1,sq_nonneg (E*‖v‖)]

theorem norm_score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖score k q‖ ≤ 2*B p k := by
  have h (i : Fin 2) : ‖score k q i‖ ≤ B p k :=
    score_bound hp hq k i
  apply (sq_le_sq₀ (norm_nonneg _) (by linarith [B_nonneg hp k])).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) := pow_le_pow_left₀ (norm_nonneg _) (h i) 2
  nlinarith [hh 0,hh 1,sq_nonneg (B p k)]

open scoped Matrix.Norms.Elementwise in
theorem hessian_continuousOn (k : ℕ) : ContinuousOn (hessian k) domain := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have h0 := (pr 0).continuous.continuousOn (s := domain)
  have h1 := (pr 1).continuous.continuousOn (s := domain)
  have hR : ContinuousOn (R (signed k).natAbs) (Ici 0) :=
    fun x hx ↦ (R_deriv _ hx).continuousAt.continuousWithinAt
  have hT : ContinuousOn (T (signed k).natAbs) (Ici 0) := by
    unfold T
    have h (j : ℕ) : Continuous (radial j) := continuous_iff_continuousAt.mpr fun x ↦ (radial_deriv j x).continuousAt
    exact ((h _).continuousOn.div (h _).continuousOn (fun x hx ↦ (radial_pos _ hx).ne')).sub (hR.pow 2)
  have hmap : MapsTo (fun p : Parameter ↦ p 0*p 1) domain (Ici (0:ℝ)) :=
    fun p hp ↦ mul_nonneg hp.1.le hp.2.le
  have hr := hR.comp (h0.mul h1) hmap
  have ht := hT.comp (h0.mul h1) hmap
  have hi0 := (h0.pow 2).inv₀ (fun p hp ↦ pow_ne_zero _ hp.1.ne')
  have hi1 := (h1.pow 2).inv₀ (fun p hp ↦ pow_ne_zero _ hp.2.ne')
  have h00 := (hi0.const_mul (-((signed k).toNat:ℝ))).add ((h1.pow 2).mul ht)
  have h11 := (hi1.const_mul (-((-(signed k)).toNat:ℝ))).add ((h0.pow 2).mul ht)
  have h01 := hr.add ((h0.mul h1).mul ht)
  fin_cases i <;> fin_cases j
  · exact h00.congr (fun q _ ↦ by simp [hessianMatrix,div_eq_mul_inv])
  · exact h01
  · exact h01
  · exact h11.congr (fun q _ ↦ by simp [hessianMatrix,div_eq_mul_inv])

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  ⟨radius p,radius_pos hp,ball_subset hp,fun k q hq ↦ logDensity_deriv (ball_subset hp hq) k,
    fun k q hq ↦ score_deriv (ball_subset hp hq) k,
    fun k ↦ (hessian_continuousOn k).mono (ball_subset hp),
    fun _ _ ↦ Measurable.of_discrete,fun k ↦ 4*D p k,(D_integrable p p hp).const_mul 4,
    fun k q hq ↦ norm_hessian_bound hp hq k⟩

noncomputable def ref (p : Parameter) : Parameter := WithLp.toLp 2 ![2*p 0,2*p 1]

theorem ref_mem {p : Parameter} (hp : p ∈ domain) : ref p ∈ domain := by
  exact ⟨by change 0 < 2*p 0; linarith [hp.1],by change 0 < 2*p 1; linarith [hp.2]⟩

noncomputable def Rconst (p : Parameter) : ℝ := Real.exp (2*p 0+2*p 1)

theorem mass_domination {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    mass q k ≤ Rconst p * mass (ref p) k := by
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans (min_le_right _ _ : radius p ≤ p 1/2))
  have hq' := ball_subset hp hq
  have ha : q 0 ∈ Icc 0 (2*p 0) := ⟨hq'.1.le,by linarith [h0.2,hp.1]⟩
  have hb : q 1 ∈ Icc 0 (2*p 1) := ⟨hq'.2.le,by linarith [h1.2,hp.2]⟩
  unfold mass UnivariateML.Discrete3Skellam.mass Rconst
  rw [← tsum_mul_left]
  apply (mass_summable (signed k) (p := (q 0,q 1)) ⟨ha.1,hb.1⟩).tsum_le_tsum _
    ((mass_summable (signed k) (p := ((ref p) 0,(ref p) 1)) ⟨(ref_mem hp).1.le,(ref_mem hp).2.le⟩).mul_left _)
  intro j
  have h := mul_le_mul (poisson_rect_bound ha (j+(signed k).toNat))
    (poisson_rect_bound hb (j+(-(signed k)).toNat))
    (poisson_nonneg hb.1 _) (mul_nonneg (Real.exp_pos _).le (poisson_nonneg (by linarith [hp.1]) _))
  change _ ≤ Real.exp (2*p 0+2*p 1)*(poissonMass (2*p 0) (j+(signed k).toNat)*
    poissonMass (2*p 1) (j+(-(signed k)).toNat))
  rw [Real.exp_add]
  convert h using 1 <;> ring

noncomputable def LR (u w : Parameter) (k : ℕ) : ℝ :=
  Real.exp (logDensity k w-logDensity k u)

theorem LR_eq {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) (k : ℕ) :
    LR u w k = mass w k/mass u k := by
  rw [LR,Real.exp_sub,exp_logDensity hu,exp_logDensity hw]

theorem law_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    law w = (law u).withDensity (fun k ↦ ENNReal.ofReal (LR u w k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_eq (domain_subset_full hw),law_eq (domain_subset_full hu),withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,Measure.sum_smul_dirac_singleton,Measure.sum_smul_dirac_singleton,
    ← ENNReal.ofReal_mul (show 0 ≤ LR u w k from (Real.exp_pos _).le),LR_eq hu hw]
  congr 1
  field_simp [(mass_pos hu k).ne']

theorem ratio_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    LR (ref p) q k ≤ Rconst p := by
  rw [LR_eq (ref_mem hp) (ball_subset hp hq)]
  exact (div_le_iff₀ (mass_pos (ref_mem hp) k)).mpr (mass_domination hp hq k)

theorem integral_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) (f : ℕ → ℝ) :
    (∫ k, f k ∂law w) = ∫ k, LR u w k * f k ∂law u := by
  rw [law_ratio hu hw,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ LR u w k from (Real.exp_pos _).le),smul_eq_mul]

theorem ratio_integral_one {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    (∫ k, LR u w k ∂law u) = 1 := by
  have h := integral_ratio hu hw (fun _ ↦ (1:ℝ))
  simpa using h.symm

noncomputable def ratioDeriv (u w : Parameter) (k : ℕ) : Parameter →L[ℝ] ℝ :=
  LR u w k • innerSL ℝ (score k w)

theorem ratio_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) :
    HasFDerivAt (fun q ↦ LR u q k) (ratioDeriv u w k) w :=
  ((logDensity_deriv hw k).sub_const (logDensity k u)).exp

noncomputable def weightedDeriv (u w : Parameter) (k : ℕ) (i : Fin 2) : Parameter →L[ℝ] ℝ :=
  LR u w k • (score k w i • innerSL ℝ (score k w) + (pr i).comp (hessian k w))

theorem weighted_deriv {u w : Parameter} (hw : w ∈ domain) (k : ℕ) (i : Fin 2) :
    HasFDerivAt (fun q ↦ LR u q k * score k q i) (weightedDeriv u w k i) w := by
  have h := (ratio_deriv (u := u) hw k).mul ((pr i).hasFDerivAt.comp w (score_deriv hw k))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [ratioDeriv,weightedDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem ratioDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖ratioDeriv (ref p) q k‖ ≤ Rconst p * (2*B p k) := by
  unfold ratioDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le),innerSL_apply_norm]
  exact mul_le_mul (ratio_bound hp hq k) (norm_score_bound hp hq k) (norm_nonneg _) (show 0 ≤ Rconst p from (Real.exp_pos _).le)

theorem weightedDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) (i : Fin 2) :
    ‖weightedDeriv (ref p) q k i‖ ≤ Rconst p*(2*(B p k)^2+4*D p k) := by
  have hS := score_bound hp hq k i
  change ‖score k q i‖ ≤ B p k at hS
  have hN := norm_score_bound hp hq k
  have hH := norm_hessian_bound hp hq k
  have hprod := mul_le_mul hS hN (norm_nonneg _) (B_nonneg hp k)
  have hproj : ‖pr i‖ ≤ 1 := by
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro v
    simpa using PiLp.norm_apply_le v i
  have hc : ‖(pr i).comp (hessian k q)‖ ≤ 4*D p k :=
    (ContinuousLinearMap.opNorm_comp_le _ _).trans (by
      simpa using mul_le_mul hproj hH (norm_nonneg _) zero_le_one)
  have hsum : ‖score k q i • innerSL ℝ (score k q) + (pr i).comp (hessian k q)‖ ≤
      2*(B p k)^2+4*D p k := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    nlinarith only [hprod,hc]
  unfold weightedDeriv
  rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) q k from (Real.exp_pos _).le)]
  exact mul_le_mul (ratio_bound hp hq k) hsum (norm_nonneg _) (show 0 ≤ Rconst p from (Real.exp_pos _).le)

theorem ratioDeriv_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (ratioDeriv (ref p) p) (law (ref p)) := by
  have h := (((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num)).const_mul 2).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ ratioDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)

theorem weightedDeriv_integrable {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    Integrable (fun k ↦ weightedDeriv (ref p) p k i) (law (ref p)) := by
  have h := (((B_memLp p (ref p) (ref_mem hp)).integrable_sq.const_mul 2).add
    ((D_integrable p (ref p) (ref_mem hp)).const_mul 4)).const_mul (Rconst p)
  exact h.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ weightedDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem ratioDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ k, ratioDeriv (ref p) p k ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (LR (ref p) p) (law (ref p)) := by
    apply (integrable_const (Rconst p)).mono' Measurable.of_discrete.aestronglyMeasurable
    exact ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
      exact ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k) (F' := fun q k ↦ ratioDeriv (ref p) q k)
    (bound := fun k ↦ Rconst p*(2*B p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ ratioDeriv_bound hp hq k)
    ((((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num)).const_mul 2).const_mul _)
    (ae_of_all _ fun k q hq ↦ ratio_deriv (ball_subset hp hq) k)
  have he : (fun q ↦ ∫ k, LR (ref p) q k ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with q hq
    exact ratio_integral_one (ref_mem hp) (ball_subset hp hq)
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

def axis (i : Fin 2) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)

theorem inner_axis (v : Parameter) (i : Fin 2) : ⟪v,axis i⟫_ℝ = v i := by
  simp [PiLp.inner_apply,axis,Finset.sum_ite_eq]

theorem score_mean_coord {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ k, score k p i ∂law p) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (ratioDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (ratioDeriv_integrable hp)] at h
  have he : (∫ k, score k p i ∂law p) = ∫ k, LR (ref p) p k * score k p i ∂law (ref p) :=
    integral_ratio (ref_mem hp) hp _
  rw [he]
  simpa [ratioDeriv,smul_apply,inner_axis] using h

theorem weightedDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ k, weightedDeriv (ref p) p k i ∂law (ref p)) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (fun k ↦ LR (ref p) p k * score k p i) (law (ref p)) := by
    have h := ((B_memLp p (ref p) (ref_mem hp)).integrable (by norm_num)).const_mul (Rconst p)
    apply h.mono' Measurable.of_discrete.aestronglyMeasurable
    refine ae_of_all _ fun k ↦ ?_
    rw [norm_mul,Real.norm_of_nonneg (show 0 ≤ LR (ref p) p k from (Real.exp_pos _).le)]
    exact mul_le_mul (ratio_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
      (score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)
      (norm_nonneg _) (show 0 ≤ Rconst p from (Real.exp_pos _).le)
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law (ref p)) (F := fun q k ↦ LR (ref p) q k * score k q i)
    (F' := fun q k ↦ weightedDeriv (ref p) q k i)
    (bound := fun k ↦ Rconst p*(2*(B p k)^2+4*D p k)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k q hq ↦ weightedDeriv_bound hp hq k i)
    ((((B_memLp p (ref p) (ref_mem hp)).integrable_sq.const_mul 2).add
        ((D_integrable p (ref p) (ref_mem hp)).const_mul 4)).const_mul _)
    (ae_of_all _ fun k q hq ↦ weighted_deriv (ball_subset hp hq) k i)
  have he : (fun q ↦ ∫ k, LR (ref p) q k * score k q i ∂law (ref p)) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hS] with q hq
    rw [← integral_ratio (ref_mem hp) (ball_subset hp hq),score_mean_coord (ball_subset hp hq) i]
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun k ↦ score k p i) 2 (law p) :=
  (B_memLp p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i)

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun k ↦ ⟪score k p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ score k p i,fun k ↦ score k p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem score_projection_constant {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ k : ℕ, ⟪score k p,v⟫_ℝ = c) : v = 0 := by
  let C := |c+v 0+v 1|+|p 1*v 0+p 0*v 1|
  have hb (n : ℕ) (i : Fin 2) : (n:ℝ)*(|v i|/p i) ≤ C := by
    have hr := R_bounds n (mul_nonneg hp.1.le hp.2.le)
    have he (x : ℝ) (hx : x = c+v 0+v 1-R n (p 0*p 1)*(p 1*v 0+p 0*v 1)) : |x| ≤ C := by
      rw [hx]
      refine (abs_sub _ _).trans ?_
      rw [abs_mul,abs_of_nonneg hr.1]
      have hh := mul_le_mul_of_nonneg_right hr.2 (abs_nonneg (p 1*v 0+p 0*v 1))
      unfold C
      linarith
    fin_cases i
    · change (n:ℝ)*(|v 0|/p 0) ≤ C
      have hh := h (signed.symm (n:ℤ))
      simp only [score,PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply,Equiv.apply_symm_apply,
        Int.toNat_natCast,Int.toNat_of_nonpos (show -(n:ℤ) ≤ 0 by omega),Nat.cast_zero,
        zero_div,add_zero,Int.natAbs_natCast,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons] at hh
      have ht : (n:ℝ)*v 0/p 0 = c+v 0+v 1-R n (p 0*p 1)*(p 1*v 0+p 0*v 1) := by
        rw [show (n:ℝ)*v 0/p 0 = (n:ℝ)/p 0*v 0 by ring]
        linear_combination hh
      have h' := he _ ht
      rw [abs_div,abs_mul,abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),abs_of_pos hp.1] at h'
      simpa [mul_div_assoc] using h'
    · change (n:ℝ)*(|v 1|/p 1) ≤ C
      have hh := h (signed.symm (-(n:ℤ)))
      simp only [score,PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply,Equiv.apply_symm_apply,
        Int.toNat_natCast,Int.toNat_of_nonpos (show -(n:ℤ) ≤ 0 by omega),Nat.cast_zero,
        zero_div,add_zero,Int.natAbs_neg,Int.natAbs_natCast,neg_neg,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons] at hh
      have ht : (n:ℝ)*v 1/p 1 = c+v 0+v 1-R n (p 0*p 1)*(p 1*v 0+p 0*v 1) := by
        rw [show (n:ℝ)*v 1/p 1 = (n:ℝ)/p 1*v 1 by ring]
        linear_combination hh
      have h' := he _ ht
      rw [abs_div,abs_mul,abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),abs_of_pos hp.2] at h'
      simpa [mul_div_assoc] using h'
  ext i
  change v i = 0
  by_contra hv
  have hi : 0 < p i := by fin_cases i; exact hp.1; exact hp.2
  have hpos : 0 < |v i|/p i := div_pos (abs_pos.mpr hv) hi
  obtain ⟨n,hn⟩ := exists_nat_gt (C/(|v i|/p i))
  exact ((div_lt_iff₀ hpos).mp hn).not_ge (hb n i)

theorem information_posDef {p : Parameter} (hp : p ∈ domain) : (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score k p,v⟫_ℝ;law p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score k p,v⟫_ℝ = ∫ x, ⟪score x p,v⟫_ℝ ∂law p := by
    apply he
    intro hz
    have hh := singleton (domain_subset_full hp) k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos hp k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp h))

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ k, ⟪score k p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply]
  rw [integral_add (((score_memLp hp 0).integrable (by norm_num)).mul_const _)
    (((score_memLp hp 1).integrable (by norm_num)).mul_const _),
    integral_mul_const,integral_mul_const,score_mean_coord hp 0,score_mean_coord hp 1]
  simp

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,score_projection_memLp hp,score_mean hp,score_variance hp⟩

theorem hessian_axis (p : Parameter) (k : ℕ) (i j : Fin 2) :
    hessian k p (axis j) i = hessianMatrix k p i j := by
  rw [hessian,op_apply]
  fin_cases j <;> simp [axis]

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ domain) (i j : Fin 2) :
    Integrable (fun k ↦ hessianMatrix k p i j) (law p) :=
  (D_integrable p p hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ hessian_entry_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k i j)

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ domain) (i j : Fin 2) :
    (∫ k, hessianMatrix k p i j ∂law p) = -(information p i j) := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedDeriv_integrable hp i)] at h
  have he (k : ℕ) : weightedDeriv (ref p) p k i (axis j) =
      LR (ref p) p k*(score k p i*score k p j+hessianMatrix k p i j) := by
    change LR (ref p) p k * (score k p i * ⟪score k p,axis j⟫_ℝ +
      hessian k p (axis j) i) = _
    rw [inner_axis,hessian_axis]
  simp_rw [he] at h
  have he' := integral_ratio (ref_mem hp) hp (fun k ↦ score k p i*score k p j+hessianMatrix k p i j)
  rw [← he'] at h
  have hc := covariance_eq_sub (score_memLp hp i) (score_memLp hp j)
  rw [score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero] at hc
  change information p i j = (∫ k, score k p i * score k p j ∂law p) at hc
  have hsum : (∫ k, score k p i * score k p j + hessianMatrix k p i j ∂law p) =
      (∫ k, score k p i * score k p j ∂law p) + ∫ k, hessianMatrix k p i j ∂law p :=
    integral_add ((score_memLp hp i).integrable_mul (score_memLp hp j))
      (hessian_entry_integrable hp i j)
  rw [hsum,← hc] at h
  change information p i j + (∫ k, hessianMatrix k p i j ∂law p) = 0 at h
  linarith

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ k, hessian k p ∂law p) = -op (information p) := by
  have hi : Integrable (fun k ↦ hessian k p) (law p) :=
    ((D_integrable p p hp).const_mul 4).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) k)
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ k, hessian k p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ k, (hessian k p v) i ∂law p) = _
  simp_rw [hessian,op_apply]
  rw [integral_add ((hessian_entry_integrable hp i 0).mul_const _)
    ((hessian_entry_integrable hp i 1).mul_const _),integral_mul_const,integral_mul_const,
    hessian_entry_mean hp i 0,hessian_entry_mean hp i 1]
  simp [op_apply]
  ring

/-- Skellam in its finite strictly positive rate coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent hp sample m hm
  have hs := scoreMoments hp
  have h := (localLikelihood hp).efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  Held.coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    (confined hp sample) (compact_separation hp sample) e m hm


theorem avoid_count_vanishes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (k : ℕ) :
    Tendsto (fun n ↦ P {ω | ∀ i < n, sample.obs i ω ≠ k}) atTop (𝓝 0) := by
  have hprob (n : ℕ) : P {ω | ∀ i < n, sample.obs i ω ≠ k} =
      (1-ENNReal.ofReal (mass p k))^n := by
    have h := sample.independent.measure_inter_preimage_eq_mul (Finset.range n)
      (sets := fun _ ↦ ({k}ᶜ : Set ℕ)) (fun _ _ ↦ (measurableSet_singleton k).compl)
    have he : {ω | ∀ i < n, sample.obs i ω ≠ k} =
        ⋂ i ∈ Finset.range n, sample.obs i ⁻¹' ({k}ᶜ : Set ℕ) := by ext ω; simp
    rw [he,h]
    have hm (i : ℕ) : P (sample.obs i ⁻¹' ({k}ᶜ : Set ℕ)) =
        1-ENNReal.ofReal (mass p k) := by
      have hh := (sample.law i).measure_eq (p := fun j ↦ j≠k) (measurableSet_singleton k).compl
      change P (sample.obs i ⁻¹' ({k}ᶜ : Set ℕ)) = law p {k}ᶜ at hh
      rw [hh,measure_compl (measurableSet_singleton k) (measure_ne_top _ _),measure_univ,
        law_eq (domain_subset_full hp),Measure.sum_smul_dirac_singleton]
    simp_rw [hm]
    simp
  simp_rw [hprob]
  apply ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one
  exact ENNReal.sub_lt_self ENNReal.one_ne_top (by simp) (ENNReal.ofReal_pos.mpr (mass_pos hp k)).ne'

theorem boundary_mass_zero {q : Parameter} (hq : q ∈ fullDomain) (hn : q ∉ domain) :
    mass q (signed.symm 1) = 0 ∨ mass q (signed.symm (-1)) = 0 := by
  have h : q 0 = 0 ∨ q 1 = 0 := by
    by_contra! h
    exact hn ⟨lt_of_le_of_ne hq.1 h.1.symm,lt_of_le_of_ne hq.2 h.2.symm⟩
  rcases h with h|h
  · left
    rw [mass,Equiv.apply_symm_apply,h]
    exact mass_zero_left (by norm_num) _
  · right
    rw [mass,Equiv.apply_symm_apply,h,← mass_reflection (-1) (q 0,0)]
    exact mass_zero_left (by norm_num) _

theorem full_fit_to_interior {Ω F : Type*} [MeasurableSpace Ω] [MeasurableSpace F]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (f : F → Parameter) (t : F) (ht : f t = p)
    (m : EstimatorSequence Ω F)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, mass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability sample (fun k z ↦ logDensity k (f z)) (f ⁻¹' domain) m := by
  have hpos := avoid_count_vanishes hp sample (signed.symm 1)
  have hneg := avoid_count_vanishes hp sample (signed.symm (-1))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞)))
    (by simpa only [add_zero] using (hm.add hpos).add hneg) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    ({ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, mass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))} ∪
      {ω | ∀ i < n, sample.obs i ω ≠ signed.symm 1}) ∪
      {ω | ∀ i < n, sample.obs i ω ≠ signed.symm (-1)}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro ω hbad
  by_contra! hgood
  simp only [mem_union,mem_setOf_eq,not_or,not_not,not_forall] at hgood
  obtain ⟨⟨hfit,⟨i,hi,hpos⟩⟩,⟨j,hj,hneg⟩⟩ := hgood
  let w := f (m.estimate n ω)
  have hw : w ∈ domain := by
    by_contra hw
    have hzero : (∏ j ∈ Finset.range n, mass w (sample.obs j ω)) = 0 := by
      rcases boundary_mass_zero hfit.1 hw with h|h
      · exact Finset.prod_eq_zero (Finset.mem_range.mpr hi) (hpos ▸ h)
      · exact Finset.prod_eq_zero (Finset.mem_range.mpr hj) (hneg ▸ h)
    have hpos : 0 < ∏ j ∈ Finset.range n, mass (f t) (sample.obs j ω) :=
      Finset.prod_pos fun j _ ↦ by rw [ht]; exact mass_pos hp _
    have hmax := hfit.2 (show t ∈ f ⁻¹' fullDomain by change f t ∈ fullDomain; rw [ht]; exact domain_subset_full hp)
    change _ ≤ ∏ j ∈ Finset.range n, mass w (sample.obs j ω) at hmax
    rw [hzero] at hmax
    exact hpos.not_ge hmax
  apply hbad
  refine ⟨hw,?_⟩
  intro z hz
  have h := hfit.2 (domain_subset_full hz)
  change (∏ i ∈ Finset.range n, mass (f z) (sample.obs i ω)) ≤
    ∏ i ∈ Finset.range n, mass w (sample.obs i ω) at h
  simp_rw [← exp_logDensity hz,← exp_logDensity hw,← Real.exp_sum] at h
  exact Real.exp_le_exp.mp h

theorem full_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, mass z (sample.obs i ω))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  mle_limit hp sample m (full_fit_to_interior hp sample id p rfl m hm)

theorem held_full_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        mass (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) (sample.obs i ω))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  held_mle_limit hp sample e m
    (full_fit_to_interior hp sample _ (Held.freeTruth e p) (by simp [Held.chart]) m hm)

/-- Parameter-independent coding of the signed observations. -/
noncomputable def signedLaw (p : Parameter) : Measure ℤ := (law p).map signed

noncomputable instance (p : Parameter) : IsProbabilityMeasure (signedLaw p) :=
  (Measure.isProbabilityMeasure_map_iff (by exact Measurable.of_discrete.aemeasurable)).mpr (inferInstance : IsProbabilityMeasure (law p))

theorem signedLaw_singleton {p : Parameter} (hp : p ∈ fullDomain) (k : ℤ) :
    (signedLaw p).real {k} = UnivariateML.Discrete3Skellam.mass k (p 0,p 1) := by
  rw [signedLaw,measureReal_def,Measure.map_apply Measurable.of_discrete (measurableSet_singleton k),
    show signed ⁻¹' {k} = {signed.symm k} by ext j; simp [Equiv.eq_symm_apply]]
  rw [← measureReal_def,singleton hp]
  simp [mass]

theorem signedLaw_map_back (p : Parameter) : (signedLaw p).map signed.symm = law p := by
  rw [signedLaw,Measure.map_map Measurable.of_discrete Measurable.of_discrete]
  simp [Function.comp_def]

noncomputable def encodeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Parameter}
    (sample : IIDSample P (signedLaw p)) : IIDSample P (law p) :=
  ⟨fun i ↦ signed.symm ∘ sample.obs i,
    (sample.mapObservations (e := signed.symm) Measurable.of_discrete).independent,
    fun i ↦ signedLaw_map_back p ▸ (sample.mapObservations (e := signed.symm) Measurable.of_discrete).law i⟩

theorem encoded_mass {p : Parameter} (k : ℤ) :
    mass p (signed.symm k) = UnivariateML.Discrete3Skellam.mass k (p 0,p 1) := by
  simp [mass]

/-- All-free limit on the actual closed rate quadrant with signed observations,
rather than on an encoded observation space. -/
theorem signed_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (signedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        UnivariateML.Discrete3Skellam.mass (sample.obs i ω) (z 0,z 1))
        fullDomain (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply full_mle_limit hp (encodeSample sample) m
  simpa only [encodeSample,Function.comp_apply,encoded_mass] using hm

theorem signed_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (signedLaw p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,
        UnivariateML.Discrete3Skellam.mass (sample.obs i ω)
          (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z 0,
           Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z 1))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  apply held_full_mle_limit hp (encodeSample sample) e m
  simpa only [encodeSample,Function.comp_apply,encoded_mass] using hm

end Asymptotics.SkellamRegular
end
