module

public import Asymptotics.Families.NbinomHeldProb
import all Asymptotics.Families.NbinomHeldProb
public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.NbinomRegular

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def domain : Set Parameter := {p | 0 < p 0 ∧ p 1 ∈ Ioo 0 1}

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter where
  domain := domain
  isOpen_domain := (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0)).inter
    (isOpen_Ioo.preimage (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1))
  truth := p
  truth_mem := hp

noncomputable def law (p : Parameter) : Measure ℕ := by
  classical
  exact if h : p ∈ domain then NbinomHeldProb.law (p 1) (p 0) h.1 else Measure.dirac 0

theorem law_eq {p : Parameter} (hp : p ∈ domain) :
    law p = NbinomHeldProb.law (p 1) (p 0) hp.1 := by
  unfold law
  exact dif_pos hp

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) := by
  by_cases hp : p ∈ domain
  · rw [law_eq hp]
    exact NbinomHeldProb.law_probability hp.2 hp.1
  · unfold law
    rw [dif_neg hp]
    infer_instance

noncomputable def logDensity (k : ℕ) (p : Parameter) : ℝ :=
  NbinomHeldProb.logMass (p 1) k (p 0)

noncomputable def mass (p : Parameter) (k : ℕ) : ℝ := Real.exp (logDensity k p)

theorem mass_pos (p : Parameter) (k : ℕ) : 0 < mass p k := Real.exp_pos _

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  rw [law_eq hp,measureReal_def,NbinomHeldProb.law_singleton hp.2 hp.1]
  change (ENNReal.ofReal (mass p k)).toReal = mass p k
  exact ENNReal.toReal_ofReal (mass_pos p k).le

theorem mass_normalized {p : Parameter} (hp : p ∈ domain) : HasSum (mass p) 1 := by
  have h := DiscreteCommon.hasSum_integral_mass (mass p) (singleton hp)
    (f := fun _ ↦ (1:ℝ)) (integrable_const 1)
  simpa using h

theorem count_memLp {p : Parameter} (hp : p ∈ domain) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (law p) := by
  rw [law_eq hp]
  exact NbinomHeldProb.count_memLp hp.2 hp.1

theorem log_factorial_bound (k : ℕ) :
    0 ≤ Real.log (k.factorial : ℝ) ∧ Real.log (k.factorial : ℝ) ≤ (k : ℝ)^2 := by
  have hk : (1 : ℝ) ≤ k.factorial := by exact_mod_cast Nat.factorial_pos k
  refine ⟨Real.log_nonneg hk,?_⟩
  clear hk
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Nat.factorial_succ,Nat.cast_mul,Real.log_mul (by positivity) (by positivity),Nat.cast_succ]
    have h := Real.log_le_sub_one_of_pos (show 0 < (k:ℝ)+1 by positivity)
    nlinarith [Nat.cast_nonneg (α := ℝ) k]

theorem integrable_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun k ↦ logDensity k p) (law p) := by
  have hk := (count_memLp hp).integrable (by norm_num)
  have hk2 := (count_memLp hp).integrable_sq
  let A := |Real.log (p 0)|+p 0
  have hA : 0 ≤ A := add_nonneg (abs_nonneg _) hp.1.le
  have hsum (k : ℕ) : |∑ j ∈ Finset.range k, Real.log (p 0+(j:ℝ))| ≤
      (k:ℝ)*(A+k) := by
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    calc
      _ ≤ ∑ _ ∈ Finset.range k, (A+k) := by
        apply Finset.sum_le_sum
        intro j hj
        have hj' : (j:ℝ) ≤ k := by exact_mod_cast (Finset.mem_range.mp hj).le
        have hlow := Real.log_le_log hp.1 (show p 0 ≤ p 0+j by linarith [Nat.cast_nonneg (α := ℝ) j])
        have hu := Real.log_le_sub_one_of_pos (show 0 < p 0+j by linarith [hp.1,Nat.cast_nonneg (α := ℝ) j])
        rw [abs_le]
        constructor <;> dsimp [A] <;> linarith [neg_abs_le (Real.log (p 0)),abs_nonneg (Real.log (p 0)),hp.1,Nat.cast_nonneg (α := ℝ) k]
      _ = _ := by simp [nsmul_eq_mul]; ring
  have h1 : Integrable (fun k ↦ ∑ j ∈ Finset.range k, Real.log (p 0+(j:ℝ))) (law p) := by
    have hi : Integrable (fun k : ℕ ↦ (k:ℝ)*(A+k)) (law p) := by
      apply ((hk.mul_const A).add hk2).congr
      exact ae_of_all _ fun k ↦ by simp [Pi.add_apply]; ring
    exact hi.mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ hsum k)
  have hf : Integrable (fun k : ℕ ↦ Real.log (k.factorial : ℝ)) (law p) :=
    hk2.mono' Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (log_factorial_bound k).1]
      exact (log_factorial_bound k).2)
  unfold logDensity NbinomHeldProb.logMass
  exact ((h1.add (integrable_const _)).add (hk.mul_const _)).sub hf

theorem mass_ratio_one {p : Parameter} (hp : p ∈ domain) :
    mass p 1 / mass p 0 = p 0*(1-p 1) := by
  unfold mass
  rw [← Real.exp_sub]
  have he : logDensity 1 p-logDensity 0 p = Real.log (p 0)+Real.log (1-p 1) := by
    unfold logDensity NbinomHeldProb.logMass
    norm_num [Finset.sum_range_succ]
    ring
  rw [he,Real.exp_add,Real.exp_log hp.1,Real.exp_log (sub_pos.mpr hp.2.2)]

theorem mass_ratio_two {p : Parameter} (hp : p ∈ domain) :
    2*mass p 2 / mass p 1 = (p 0+1)*(1-p 1) := by
  unfold mass
  rw [mul_div_assoc,← Real.exp_sub]
  have he : logDensity 2 p-logDensity 1 p =
      Real.log (p 0+1)+Real.log (1-p 1)-Real.log 2 := by
    unfold logDensity NbinomHeldProb.logMass
    norm_num [Finset.sum_range_succ]
    ring
  rw [he,Real.exp_sub,Real.exp_add,Real.exp_log (by linarith [hp.1] : 0 < p 0+1),
    Real.exp_log (sub_pos.mpr hp.2.2),Real.exp_log (by norm_num : 0 < (2:ℝ))]
  ring

noncomputable def firstMasses (p : Parameter) : ℝ × ℝ × ℝ :=
  (mass p 0,mass p 1,mass p 2)

noncomputable def recover (q : ℝ × ℝ × ℝ) : Parameter :=
  let u := q.2.1/q.1
  let v := 2*q.2.2/q.2.1
  WithLp.toLp 2 ![u/(v-u), 1+u-v]

theorem recover_mass {p : Parameter} (hp : p ∈ domain) :
    recover (firstMasses p) = p := by
  unfold recover firstMasses
  dsimp only
  rw [mass_ratio_one hp,mass_ratio_two hp]
  ext i
  fin_cases i
  · change p 0*(1-p 1)/((p 0+1)*(1-p 1)-p 0*(1-p 1)) = p 0
    field_simp [(sub_pos.mpr hp.2.2).ne']
    ring
  · change 1+p 0*(1-p 1)-(p 0+1)*(1-p 1) = p 1
    ring

theorem recover_continuousAt {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt recover (firstMasses p) := by
  have hu : (firstMasses p).1 ≠ 0 := (mass_pos p 0).ne'
  have hv : (firstMasses p).2.1 ≠ 0 := (mass_pos p 1).ne'
  have hd : 2*(firstMasses p).2.2/(firstMasses p).2.1 -
      (firstMasses p).2.1/(firstMasses p).1 ≠ 0 := by
    change 2*mass p 2/mass p 1-mass p 1/mass p 0 ≠ 0
    rw [mass_ratio_one hp,mass_ratio_two hp]
    have he : (p 0+1)*(1-p 1)-p 0*(1-p 1) = 1-p 1 := by ring
    rw [he]
    exact (sub_pos.mpr hp.2.2).ne'
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact (continuous_snd.fst.continuousAt.div continuous_fst.continuousAt hu).div
      ((continuous_snd.snd.continuousAt.const_mul 2).div continuous_snd.fst.continuousAt hv |>.sub
        (continuous_snd.fst.continuousAt.div continuous_fst.continuousAt hu)) hd
  · exact (continuous_const.continuousAt.add (continuous_snd.fst.continuousAt.div continuous_fst.continuousAt hu)).sub
      ((continuous_snd.snd.continuousAt.const_mul 2).div continuous_snd.fst.continuousAt hv)

theorem mass_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p →
      ∃ j ∈ Finset.range 3, δ ≤ |mass q j-mass p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have h0 := hn 0 (by decide)
  have h1 := hn 1 (by decide)
  have h2 := hn 2 (by decide)
  have hd : dist (firstMasses q) (firstMasses p) < δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨h0,h1,h2⟩
  have hh := h hd
  rw [recover_mass hp,recover_mass hq] at hh
  exact (not_lt_of_ge hdist) hh

theorem excludes_away {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  obtain ⟨d,hd,h⟩ := mass_separation hp hε
  exact DiscreteCommon.excludes_of_count_law sample
    (fun q hq ↦ mass_normalized hq) hp (integrable_logDensity hp) (singleton hp)
    (Finset.range 3) hd (fun q hq ↦ ⟨hq.1,h q hq.1 hq.2⟩)

noncomputable def score (k : ℕ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![NbinomHeldProb.scalarScore (p 1) (p 0) k,p 0/(p 1)-(k:ℝ)/(1-p 1)]

noncomputable def hessianMatrix (k : ℕ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-NbinomHeldProb.curvature (p 0) k, (p 1)⁻¹;
     (p 1)⁻¹, -p 0/(p 1)^2-(k:ℝ)/(1-p 1)^2]

noncomputable def hessian (k : ℕ) (p : Parameter) : Parameter →L[ℝ] Parameter := op (hessianMatrix k p)

theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0*v 0+A i 1*v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem logDensity_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (logDensity k) (innerSL ℝ (score k p)) p := by
  have hr := (pr 0).hasFDerivAt (x := p)
  have hprob := (pr 1).hasFDerivAt (x := p)
  have hterm (j : ℕ) : HasFDerivAt (fun w : Parameter ↦ Real.log (w 0+(j:ℝ)))
      ((p 0+j)⁻¹ • pr 0) p :=
    ((hr.add_const (j:ℝ)).log (ne_of_gt (add_pos_of_pos_of_nonneg hp.1 (Nat.cast_nonneg _))))
  have h := (((HasFDerivAt.fun_sum (u := Finset.range k) (fun j _ ↦ hterm j)).add
    (hr.mul (hprob.log hp.2.1.ne'))).add
    (((hasFDerivAt_const (1:ℝ) p).sub hprob).log (sub_pos.mpr hp.2.2).ne' |>.const_mul (k:ℝ))).sub_const
      (Real.log k.factorial)
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score,NbinomHeldProb.scalarScore,PiLp.inner_apply,Fin.sum_univ_two,smul_apply,
    ContinuousLinearMap.sum_apply,sub_apply]
  rw [← Finset.sum_mul]
  ring

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    HasFDerivAt (score k) (hessian k p) p := by
  have hr := (pr 0).hasFDerivAt (x := p)
  have hprob := (pr 1).hasFDerivAt (x := p)
  have hi := (hasDerivAt_inv hp.2.1.ne').comp_hasFDerivAt p hprob
  have h1 := (hasFDerivAt_const (1:ℝ) p).sub hprob
  have hI := (hasDerivAt_inv (sub_pos.mpr hp.2.2).ne').comp_hasFDerivAt p h1
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hterm (j : ℕ) : HasFDerivAt (fun w : Parameter ↦ (w 0+(j:ℝ))⁻¹)
        (-(p 0+j)^(-2:ℤ) • pr 0) p := by
      have h := (hasDerivAt_inv (show p 0+(j:ℝ) ≠ 0 from (add_pos_of_pos_of_nonneg hp.1 (Nat.cast_nonneg _)).ne')).comp_hasFDerivAt p
        (hr.add_const (j:ℝ))
      apply h.congr_fderiv
      apply ContinuousLinearMap.ext
      intro v
      simp [_root_.zpow_neg,smul_apply,inv_pow]
    have h := (HasFDerivAt.fun_sum (u := Finset.range k) (fun j _ ↦ hterm j)).add
      (hprob.log hp.2.1.ne')
    change HasFDerivAt (fun w : Parameter ↦ NbinomHeldProb.scalarScore (w 1) (w 0) k) _ p
    refine h.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = hessian k p v 0
    simp [hessian,op_apply,hessianMatrix,NbinomHeldProb.curvature,smul_apply,
      ContinuousLinearMap.sum_apply,Finset.sum_neg_distrib,Finset.sum_mul]
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (hr.mul hi).sub (hI.const_mul (k:ℝ))
    change HasFDerivAt (fun w : Parameter ↦ w 0/(w 1)-(k:ℝ)/(1-w 1)) _ p
    refine h.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = hessian k p v 1
    simp [hessian,op_apply,hessianMatrix,smul_apply,sub_apply]
    field_simp [hp.2.1.ne',(sub_pos.mpr hp.2.2).ne']
    ring

def box (a R b c : ℝ) : Set Parameter := {q | a ≤ q 0 ∧ q 0 ≤ R ∧ b ≤ q 1 ∧ q 1 ≤ c}

noncomputable def scoreUpper (a R b c : ℝ) (k : ℕ) : ℝ :=
  k*(a⁻¹+(1-c)⁻¹)+|Real.log b|+R/b

noncomputable def hessianUpper (a R b c : ℝ) (k : ℕ) : ℝ :=
  k*((a⁻¹)^2+((1-c)⁻¹)^2)+b⁻¹+R/b^2

theorem score_bound {a R b c : ℝ} (ha : 0 < a) (hb : 0 < b) (hc : c < 1)
    {q : Parameter} (hq : q ∈ box a R b c) (k : ℕ) (i : Fin 2) :
    ‖score k q i‖ ≤ scoreUpper a R b c k := by
  have hr := ha.trans_le hq.1
  have hp := hb.trans_le hq.2.2.1
  have hp1 := hq.2.2.2.trans_lt hc
  have hR := hr.trans_le hq.2.1
  have hk : 0 ≤ (k:ℝ) := Nat.cast_nonneg _
  have hi : (1-q 1)⁻¹ ≤ (1-c)⁻¹ :=
    (inv_le_inv₀ (sub_pos.mpr hp1) (sub_pos.mpr hc)).mpr (by linarith [hq.2.2.2])
  fin_cases i
  · change |NbinomHeldProb.scalarScore (q 1) (q 0) k| ≤ _
    have h := NbinomHeldProb.scalarScore_bound (q 1) ha hq.1 k
    have hl : |Real.log (q 1)| ≤ |Real.log b| := by
      rw [abs_of_nonpos (Real.log_neg hp hp1).le,abs_of_nonpos (Real.log_neg hb (hq.2.2.1.trans_lt hp1)).le]
      exact neg_le_neg (Real.log_le_log hb hq.2.2.1)
    unfold scoreUpper
    linarith [mul_nonneg hk (inv_nonneg.mpr (sub_pos.mpr hc).le),
      div_nonneg hR.le hb.le]
  · change |q 0/q 1-(k:ℝ)/(1-q 1)| ≤ _
    have h1 : q 0/q 1 ≤ R/b := (div_le_div_of_nonneg_right hq.2.1 hp.le).trans
      (div_le_div_of_nonneg_left hR.le hb hq.2.2.1)
    have h2 : (k:ℝ)/(1-q 1) ≤ k*(1-c)⁻¹ := by
      rw [div_eq_mul_inv]
      exact mul_le_mul_of_nonneg_left hi hk
    refine (abs_sub _ _).trans ?_
    rw [abs_of_nonneg (div_nonneg hr.le hp.le),abs_of_nonneg (div_nonneg hk (sub_pos.mpr hp1).le)]
    unfold scoreUpper
    linarith [mul_nonneg hk (inv_nonneg.mpr ha.le),abs_nonneg (Real.log b)]

theorem hessian_entry_bound {a R b c : ℝ} (ha : 0 < a) (hb : 0 < b) (hc : c < 1)
    {q : Parameter} (hq : q ∈ box a R b c) (k : ℕ) (i j : Fin 2) :
    ‖hessianMatrix k q i j‖ ≤ hessianUpper a R b c k := by
  have hr := ha.trans_le hq.1
  have hp := hb.trans_le hq.2.2.1
  have hp1 := hq.2.2.2.trans_lt hc
  have hR := hr.trans_le hq.2.1
  have hk : 0 ≤ (k:ℝ) := Nat.cast_nonneg _
  have hi : (1-q 1)⁻¹ ≤ (1-c)⁻¹ :=
    (inv_le_inv₀ (sub_pos.mpr hp1) (sub_pos.mpr hc)).mpr (by linarith [hq.2.2.2])
  have h00 : |-NbinomHeldProb.curvature (q 0) k| ≤ hessianUpper a R b c k := by
    obtain ⟨hn,h⟩ := NbinomHeldProb.curvature_bound ha hq.1 k
    rw [abs_neg,abs_of_nonneg hn]
    unfold hessianUpper
    linarith [mul_nonneg hk (sq_nonneg ((1-c)⁻¹)),inv_nonneg.mpr hb.le,div_nonneg hR.le (sq_nonneg b)]
  have h01 : |(q 1)⁻¹| ≤ hessianUpper a R b c k := by
    rw [abs_of_nonneg (inv_nonneg.mpr hp.le)]
    have h := (inv_le_inv₀ hp hb).mpr hq.2.2.1
    unfold hessianUpper
    linarith [mul_nonneg hk (add_nonneg (sq_nonneg a⁻¹) (sq_nonneg ((1-c)⁻¹))),
      div_nonneg hR.le (sq_nonneg b)]
  have h11 : |-q 0/(q 1)^2-(k:ℝ)/(1-q 1)^2| ≤ hessianUpper a R b c k := by
    rw [neg_div,sub_eq_add_neg,← neg_add,abs_neg,abs_of_nonneg (add_nonneg (div_nonneg hr.le (sq_nonneg _)) (div_nonneg hk (sq_nonneg _)))]
    have h1 : q 0/(q 1)^2 ≤ R/b^2 := (div_le_div_of_nonneg_right hq.2.1 (sq_nonneg _)).trans
      (div_le_div_of_nonneg_left hR.le (sq_pos_of_pos hb) (pow_le_pow_left₀ hb.le hq.2.2.1 2))
    have h2 : (k:ℝ)/(1-q 1)^2 ≤ k*((1-c)⁻¹)^2 := by
      rw [div_eq_mul_inv,← inv_pow]
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (inv_nonneg.mpr (sub_pos.mpr hp1).le) hi 2) hk
    unfold hessianUpper
    linarith [mul_nonneg hk (sq_nonneg a⁻¹),inv_nonneg.mpr hb.le]
  fin_cases i <;> fin_cases j
  · exact h00
  · exact h01
  · exact h01
  · exact h11

noncomputable def radius (p : Parameter) : ℝ := min (p 0/2) (min (p 1/2) ((1-p 1)/2))

theorem radius_pos {p : Parameter} (hp : p ∈ domain) : 0 < radius p :=
  lt_min (half_pos hp.1) (lt_min (half_pos hp.2.1) (half_pos (sub_pos.mpr hp.2.2)))

theorem ball_box {p : Parameter} (hp : p ∈ domain) {q : Parameter}
    (hq : q ∈ Metric.closedBall p (radius p)) :
    q ∈ box (p 0/2) (2*p 0) (p 1/2) ((1+p 1)/2) := by
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h0 := abs_le.mp ((h 0).trans (min_le_left _ _ : radius p ≤ p 0/2))
  have h1 := abs_le.mp ((h 1).trans ((min_le_right _ _).trans (min_le_left _ _) : radius p ≤ p 1/2))
  have h2 := abs_le.mp ((h 1).trans ((min_le_right _ _).trans (min_le_right _ _) : radius p ≤ (1-p 1)/2))
  exact ⟨by linarith [h0.1],by linarith [h0.2,hp.1],by linarith [h1.1],by linarith [h2.2]⟩

theorem ball_subset {p : Parameter} (hp : p ∈ domain) :
    Metric.closedBall p (radius p) ⊆ domain := by
  intro q hq
  have h := ball_box hp hq
  exact ⟨(half_pos hp.1).trans_le h.1,
    (half_pos hp.2.1).trans_le h.2.2.1,
    h.2.2.2.trans_lt (by linarith [hp.2.2])⟩

noncomputable def B (p : Parameter) (k : ℕ) :=
  scoreUpper (p 0/2) (2*p 0) (p 1/2) ((1+p 1)/2) k

noncomputable def D (p : Parameter) (k : ℕ) :=
  hessianUpper (p 0/2) (2*p 0) (p 1/2) ((1+p 1)/2) k

theorem B_nonneg {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 ≤ B p k := by
  have h1 := hp.1
  have h2 := hp.2.1
  have h3 : 0 < 1-(1+p 1)/2 := by linarith [hp.2.2]
  unfold B scoreUpper
  positivity

theorem D_nonneg {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 ≤ D p k := by
  have h1 := hp.1
  have h2 := hp.2.1
  unfold D hessianUpper
  positivity

theorem B_memLp (p u : Parameter) (hu : u ∈ domain) :
    MemLp (B p) 2 (law u) := by
  unfold B scoreUpper
  exact ((count_memLp hu).mul_const _ |>.add (memLp_const _)).add (memLp_const _)

theorem D_integrable (p u : Parameter) (hu : u ∈ domain) :
    Integrable (D p) (law u) := by
  unfold D hessianUpper
  exact (((count_memLp hu).integrable (by norm_num)).mul_const _ |>.add (integrable_const _)).add
    (integrable_const _)

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    ‖hessian k q‖ ≤ 4*D p k := by
  let E := D p k
  have hE : 0 ≤ E := D_nonneg hp k
  have h (i j : Fin 2) : ‖hessianMatrix k q i j‖ ≤ E :=
    hessian_entry_bound (half_pos hp.1) (half_pos hp.2.1) (by linarith [hp.2.2]) (ball_box hp hq) k i j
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
    score_bound (half_pos hp.1) (half_pos hp.2.1) (by linarith [hp.2.2]) (ball_box hp hq) k i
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
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousOn (s := domain)
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn (s := domain)
  have hprob := h1.inv₀ (fun q hq ↦ hq.2.1.ne')
  have hterm (j : ℕ) : ContinuousOn (fun q : Parameter ↦ (q 0+(j:ℝ))^(-2:ℤ)) domain :=
    by
      have h := ((h0.add_const (j:ℝ)).pow 2).inv₀ (fun q hq ↦
        pow_ne_zero _ (add_pos_of_pos_of_nonneg hq.1 (Nat.cast_nonneg _)).ne')
      apply h.congr
      intro q _
      simp [_root_.zpow_neg,Pi.pow_apply]
  have hcurv : ContinuousOn (fun q : Parameter ↦ NbinomHeldProb.curvature (q 0) k) domain :=
    continuousOn_finsetSum _ fun j _ ↦ hterm j
  have hp2 := (h1.pow 2).inv₀ (fun q hq ↦ pow_ne_zero _ hq.2.1.ne')
  have hq2 := ((continuousOn_const (c := (1:ℝ)) (s := domain)).sub h1 |>.pow 2).inv₀
    (fun q hq ↦ pow_ne_zero _ (sub_pos.mpr hq.2.2).ne')
  have h11 := h0.neg.mul hp2 |>.sub (hq2.const_mul (k:ℝ))
  fin_cases i <;> fin_cases j
  · exact hcurv.neg
  · exact hprob
  · exact hprob
  · apply h11.congr
    intro q _
    simp [hessianMatrix,div_eq_mul_inv,Pi.neg_apply,Pi.mul_apply,Pi.sub_apply]

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian := by
  refine ⟨radius p,radius_pos hp,ball_subset hp,fun k q hq ↦ logDensity_deriv (ball_subset hp hq) k,
    fun k q hq ↦ score_deriv (ball_subset hp hq) k,
    fun k ↦ (hessian_continuousOn k).mono (ball_subset hp),
    fun _ _ ↦ Measurable.of_discrete,fun k ↦ 4*D p k,(D_integrable p p hp).const_mul 4,
    fun k q hq ↦ norm_hessian_bound hp hq k⟩

noncomputable def ref (p : Parameter) : Parameter := WithLp.toLp 2 ![2*p 0,p 1/2]

theorem ref_mem {p : Parameter} (hp : p ∈ domain) : ref p ∈ domain := by
  exact ⟨by change 0 < 2*p 0; linarith [hp.1],half_pos hp.2.1,by change p 1/2 < 1; linarith [hp.2.2]⟩

noncomputable def LR (u w : Parameter) (k : ℕ) : ℝ :=
  Real.exp (logDensity k w-logDensity k u)

theorem law_ratio {u w : Parameter} (hu : u ∈ domain) (hw : w ∈ domain) :
    law w = (law u).withDensity (fun k ↦ ENNReal.ofReal (LR u w k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_eq hw,law_eq hu,withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,NbinomHeldProb.law_singleton hw.2 hw.1,NbinomHeldProb.law_singleton hu.2 hu.1,
    ← ENNReal.ofReal_mul (show 0 ≤ LR u w k from (Real.exp_pos _).le)]
  unfold LR logDensity
  rw [← Real.exp_add]
  congr 2
  ring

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

noncomputable def Rconst (p : Parameter) : ℝ := Real.exp (-(2*p 0)*Real.log (p 1/2))

theorem ratio_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (k : ℕ) :
    LR (ref p) q k ≤ Rconst p := by
  have hb := ball_box hp hq
  have hq' := ball_subset hp hq
  have hsum : (∑ j ∈ Finset.range k,Real.log (q 0+(j:ℝ))) ≤
      ∑ j ∈ Finset.range k,Real.log (2*p 0+(j:ℝ)) :=
    Finset.sum_le_sum fun j _ ↦ Real.log_le_log
      (add_pos_of_pos_of_nonneg hq'.1 (Nat.cast_nonneg _)) (by linarith [hb.2.1])
  have hlog : Real.log (1-q 1) ≤ Real.log (1-p 1/2) :=
    Real.log_le_log (sub_pos.mpr hq'.2.2) (by linarith [hb.2.2.1])
  have hmul := mul_le_mul_of_nonneg_left hlog (Nat.cast_nonneg k : (0:ℝ) ≤ k)
  have hterm := mul_nonpos_of_nonneg_of_nonpos hq'.1.le (Real.log_neg hq'.2.1 hq'.2.2).le
  unfold LR Rconst logDensity NbinomHeldProb.logMass
  apply Real.exp_le_exp.mpr
  simp only [ref,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons]
  linarith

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
  have hS := score_bound (half_pos hp.1) (half_pos hp.2.1) (by linarith [hp.2.2]) (ball_box hp hq) k i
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
      (score_bound (half_pos hp.1) (half_pos hp.2.1) (by linarith [hp.2.2])
        (ball_box hp (Metric.mem_closedBall_self (radius_pos hp).le)) k i)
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
    (ae_of_all _ fun k ↦ score_bound (half_pos hp.1) (half_pos hp.2.1) (by linarith [hp.2.2])
      (ball_box hp (Metric.mem_closedBall_self (radius_pos hp).le)) k i)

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
  have h0 := h 0
  have h1 := h 1
  have h2 := h 2
  simp [score,NbinomHeldProb.scalarScore,PiLp.inner_apply,Fin.sum_univ_two,
    Finset.sum_range_succ] at h0 h1 h2
  have h01 : v 0/(p 0)-v 1/(1-p 1) = 0 := by
    linear_combination h1-h0
  have h12 : v 0/(p 0+1)-v 1/(1-p 1) = 0 := by
    linear_combination h2-h1
  field_simp [hp.1.ne',(sub_pos.mpr hp.2.2).ne'] at h01
  field_simp [(show 0 < p 0+1 by linarith [hp.1]).ne',(sub_pos.mpr hp.2.2).ne'] at h12
  have hv1 : v 1 = 0 := by linarith only [h01,h12]
  have hv0 : v 0 = 0 := by
    simp only [hv1,mul_zero,sub_zero] at h01
    exact (mul_eq_zero.mp h01).resolve_right (sub_pos.mpr hp.2.2).ne'
  ext i
  fin_cases i <;> assumption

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
    have hh := singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos p k).ne' hh.symm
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
    (ae_of_all _ fun k ↦ hessian_entry_bound (half_pos hp.1) (half_pos hp.2.1)
      (by linarith [hp.2.2]) (ball_box hp (Metric.mem_closedBall_self (radius_pos hp).le)) k i j)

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

/-- All-free size and probability, with positive finite size and probability
strictly between zero and one. The finite-prefix margin excludes every
joint path to the Poisson or degenerate faces. -/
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

def fullDomain : Set Parameter := {p | 0 ≤ p 0 ∧ 0 < p 1 ∧ p 1 ≤ 1}

noncomputable def fullMass (p : Parameter) (k : ℕ) : ℝ := by
  classical
  exact if p ∈ domain then mass p k else if k=0 then 1 else 0

theorem domain_subset_full : domain ⊆ fullDomain := fun _ hp ↦ ⟨hp.1.le,hp.2.1,hp.2.2.le⟩

theorem fullMass_interior {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    fullMass p k = mass p k := by
  unfold fullMass
  simp [hp]

theorem zero_sample_vanishes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ∀ i < n, sample.obs i ω = 0}) atTop (𝓝 0) := by
  let s : IIDSample P (NbinomHeldProb.law (p 1) (p 0) hp.1) :=
    ⟨sample.obs,sample.independent,fun i ↦ law_eq hp ▸ sample.law i⟩
  exact NbinomHeldProb.all_zero_vanishes hp.2 hp.1 s

/-- The physical domain includes the atom at zero. Its zero likelihood on
a sample with a positive count excludes both boundary parameterizations
without ever taking a real logarithm of zero. -/
theorem full_fit_to_interior {Ω F : Type*} [MeasurableSpace Ω] [MeasurableSpace F]
    {P : Measure Ω} {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (f : F → Parameter) (t : F) (ht : f t = p)
    (m : EstimatorSequence Ω F)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability sample (fun k z ↦ logDensity k (f z)) (f ⁻¹' domain) m := by
  have hz := zero_sample_vanishes hp sample
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hz) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    {ω | ¬ (m.estimate n ω ∈ f ⁻¹' fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω))
        (f ⁻¹' fullDomain) (m.estimate n ω))} ∪ {ω | ∀ i < n, sample.obs i ω = 0}) ?_).trans
      (measure_union_le _ _)
  intro ω hbad
  by_contra! hgood
  simp only [mem_union,mem_setOf_eq,not_or,not_not,not_forall] at hgood
  obtain ⟨hfit,⟨i,hi,hne⟩⟩ := hgood
  let w := f (m.estimate n ω)
  have hw : w ∈ domain := by
    by_contra hw
    have hzero : (∏ j ∈ Finset.range n, fullMass w (sample.obs j ω)) = 0 := by
      apply Finset.prod_eq_zero (Finset.mem_range.mpr hi)
      unfold fullMass
      simp [hw,hne]
    have hpos : 0 < ∏ j ∈ Finset.range n, fullMass (f t) (sample.obs j ω) :=
      Finset.prod_pos fun j _ ↦ by rw [ht,fullMass_interior hp]; exact mass_pos _ _
    have hmax := hfit.2 (show t ∈ f ⁻¹' fullDomain by change f t ∈ fullDomain; rw [ht]; exact domain_subset_full hp)
    change _ ≤ ∏ j ∈ Finset.range n, fullMass w (sample.obs j ω) at hmax
    rw [hzero] at hmax
    exact hpos.not_ge hmax
  apply hbad
  refine ⟨hw,?_⟩
  intro z hz
  have h := hfit.2 (domain_subset_full hz)
  change (∏ i ∈ Finset.range n, fullMass (f z) (sample.obs i ω)) ≤
    ∏ i ∈ Finset.range n, fullMass w (sample.obs i ω) at h
  simp_rw [fullMass_interior hz,fullMass_interior hw,mass,← Real.exp_sum] at h
  exact Real.exp_le_exp.mp h

theorem full_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n, fullMass z (sample.obs i ω))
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
        fullMass (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) (sample.obs i ω))
        ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' fullDomain)
        (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  held_mle_limit hp sample e m
    (full_fit_to_interior hp sample _ (Held.freeTruth e p) (by simp [Held.chart]) m hm)

end Asymptotics.NbinomRegular
end
