module

public import Asymptotics.Families.Sichel
public import Asymptotics.Families.CountTiltPoisson
public import Asymptotics.Families.CountTiltNatural
public import Asymptotics.Families.CountTiltChart
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Regular Sichel likelihood in index, χ, ψ coordinates

The latent sufficient statistic admits a local exponential moment. The
count Hessian is consequently dominated even after division by rare
cell probabilities. Differentiating the five-cell recurrence gives full
information rank, using positivity of the same Hankel matrix as in recovery.

## Deviations

The result is pointwise at every finite index and strictly positive χ and ψ.
It requires a measurable estimator maximizing with probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open UnivariateML.Sichel
open scoped ENNReal InnerProductSpace

namespace Asymptotics.SichelRegular

noncomputable section

abbrev E := EuclideanSpace ℝ (Fin 3)

def coeff (p : E) : Coeff := (p 0,p 1,p 2)
def vector (x : Coeff) : E := !₂[x.1,x.2.1,x.2.2]
def parameter (p : E) := param (coeff p)
def admissible := parameter ⁻¹' domain
def radius (p : E) := min (p 1) (p 2) / 16
def stat (w : ℝ) : E := !₂[Real.log w,-w⁻¹/2,-w/2]
def latent (p : E) (w : ℝ) :=
  CountTilt.tilt p (radius p) (-Real.log w) (stat w)
def observations (p : E) :=
  CountTilt.relative p (CountTilt.cells base id (latent p))
def logDensity (k : ℕ) (p : E) := Sichel.logDensity k (coeff p)
def score (p : E) := CountTilt.score (law (parameter p)) (observations p)
def information (p : E) :=
  scoreCovariance (law (parameter p)) (fun k ↦ score p k p)

variable {p q : E}

theorem radius_pos (hp : p ∈ admissible) : 0 < radius p := by
  change 0 < p 1 ∧ 0 < p 2 at hp
  exact div_pos (lt_min hp.1 hp.2) (by norm_num)

theorem ball_subset (hp : p ∈ admissible) :
    Metric.ball p (radius p) ⊆ admissible := by
  intro q hq
  have hq' := Metric.mem_ball.mp hq
  rw [dist_eq_norm] at hq'
  have h (i : Fin 3) : p i - q i < radius p := by
    have h1 := (PiLp.norm_apply_le (q-p) i).trans_lt hq'
    rw [PiLp.sub_apply,Real.norm_eq_abs] at h1
    linarith [(abs_lt.mp h1).1]
  change 0 < q 1 ∧ 0 < q 2
  change 0 < p 1 ∧ 0 < p 2 at hp
  unfold radius at h
  constructor
  · linarith [h 1,min_le_left (p 1) (p 2),hp.1]
  · linarith [h 2,min_le_right (p 1) (p 2),hp.2]

theorem stat_measurable : Measurable stat := by
  change Measurable (WithLp.toLp 2 ∘ (fun w : ℝ ↦ ![Real.log w,-w⁻¹/2,-w/2]))
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;>
    simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.isValue, Fin.mk_one,
      Fin.reduceFinMk,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val] <;> fun_prop

theorem weight_eq (p : E) (w : ℝ) :
    CountTilt.weight (-Real.log w) (stat w) p = weight (parameter p) w := by
  simp [CountTilt.weight,stat,PiLp.inner_apply,Fin.sum_univ_succ,
    weight,parameter,param,coeff]
  ring_nf

private theorem norm_stat {w : ℝ} (hw : 0 < w) : ‖stat w‖ ≤ 2*(w+w⁻¹) := by
  have hi := inv_pos.mpr hw
  have hl : Real.log w ^ 2 ≤ (w+w⁻¹)^2 := by
    have h1 := Real.log_le_sub_one_of_pos hw
    have h2 := Real.log_le_sub_one_of_pos hi
    rw [Real.log_inv] at h2
    exact sq_le_sq' (by linarith) (by linarith)
  rw [EuclideanSpace.norm_eq, Real.sqrt_le_iff]
  refine ⟨by positivity,?_⟩
  simp [stat,Fin.sum_univ_succ,Real.norm_eq_abs,sq_abs]
  nlinarith only [hl,mul_nonneg hw.le hi.le,sq_nonneg w,sq_nonneg w⁻¹]

theorem latent_family (hp : p ∈ admissible) :
    CountTilt.Family base p (Metric.ball p (radius p)) (latent p) := by
  apply CountTilt.tilt_family (radius_pos hp) (Real.measurable_log.neg) stat_measurable
  let t : Parameter := ⟨p 0,p 1/2,p 2/2⟩
  change 0 < p 1 ∧ 0 < p 2 at hp
  have ht : t ∈ domain := ⟨half_pos hp.1,half_pos hp.2⟩
  change Integrable (fun w ↦ CountTilt.weight (-Real.log w) (stat w) p *
    Real.exp (2 * radius p * ‖stat w‖)) base
  simp_rw [weight_eq]
  apply (integrable_weight ht).mono'
    (((weight_measurable _).mul
      ((measurable_const.mul stat_measurable.norm).exp)).aestronglyMeasurable)
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
  change 0 < w at hw
  simp only [Pi.mul_apply]
  rw [Real.norm_of_nonneg (mul_nonneg (weight_pos _ _).le (Real.exp_pos _).le),
    weight,weight,← Real.exp_add,Real.exp_le_exp]
  have h1 : 4 * radius p ≤ p 1/4 := by unfold radius; linarith [min_le_left (p 1) (p 2)]
  have h2 : 4 * radius p ≤ p 2/4 := by unfold radius; linarith [min_le_right (p 1) (p 2)]
  have h3 := mul_le_mul_of_nonneg_left (norm_stat hw)
    (mul_nonneg (by norm_num : (0:ℝ) ≤ 2) (radius_pos hp).le)
  dsimp [t,parameter,param,coeff]
  linarith [mul_le_mul_of_nonneg_right h1 (inv_pos.mpr hw).le,mul_le_mul_of_nonneg_right h2 hw.le]

theorem regular (hp : p ∈ admissible) :
    CountTilt.Regular (law (parameter p)) p (Metric.ball p (radius p))
      (observations p) logDensity := by
  change parameter p ∈ domain at hp
  let _ := isProbability hp
  have hq : ∀ {q}, q ∈ Metric.ball p (radius p) → parameter q ∈ domain :=
    fun h ↦ ball_subset hp h
  have hpos : ∀ᵐ w ∂base, 0 < id w := ae_restrict_mem measurableSet_Ioi
  refine CountTilt.regular_of_poisson (f := fun q ↦ mass (parameter q))
    (Z := fun q ↦ Z (parameter q)) Metric.isOpen_ball (Metric.mem_ball_self (radius_pos hp))
    (latent_family hp) measurable_id hpos (fun q h ↦ Z_pos (hq h))
    (fun q h ↦ mass_pos (hq h)) ?_ (singleton hp) ?_
  swap
  · intro q h k
    rw [mass_eq (hq h),div_mul_cancel₀ _ (Z_pos (hq h)).ne']
    apply integral_congr_ae
    exact ae_of_all _ fun w ↦ by
      change UnivariateML.MixedPoisson.pmf w k * CountTilt.weight (-Real.log w) (stat w) q = _
      rw [weight_eq,mul_comm]
  · intro q h
    let _ := mix_probability (hq h)
    exact UnivariateML.MixedPoisson.normalized measurable_id (mix_ae_pos (parameter q))

theorem score_rank (hp : p ∈ admissible) (v : E) (hv : ∀ k, ⟪score p k p, v⟫_ℝ = 0) :
    v = 0 := by
  let _ := isProbability (p := parameter p) hp
  let r (t : ℝ) := p + t • v
  have hr : HasDerivAt r v 0 := by
    simpa [r] using (((hasDerivAt_id' (0:ℝ)).smul_const v).const_add p)
  have hr0 : r 0 = p := by simp [r]
  have hnear : ∀ᶠ t in 𝓝 0, r t ∈ admissible := by
    have h := hr.continuousAt
    rw [ContinuousAt,hr0] at h
    exact (h.eventually (Metric.ball_mem_nhds _ (radius_pos hp))).mono
      fun _ ht ↦ ball_subset hp ht
  have hcell (k : ℕ) : HasDerivAt (fun t ↦ cell (parameter (r t)) k) 0 0 := by
    have hlog := (regular hp).log_deriv k p (Metric.mem_ball_self (radius_pos hp))
    have hd := hlog.comp_hasDerivAt_of_eq (0:ℝ) hr hr0.symm
    change HasDerivAt (logDensity k ∘ r) ⟪score p k p, v⟫_ℝ 0 at hd
    rw [hv k] at hd
    have he := hd.exp.const_mul (k.factorial:ℝ)
    rw [mul_zero,mul_zero] at he
    apply he.congr_of_eventuallyEq
    filter_upwards [hnear] with t ht
    exact congrArg (fun x ↦ (k.factorial:ℝ)*x) (Real.exp_log (mass_pos ht k)).symm
  have hcoord (i : Fin 3) : HasDerivAt (fun t ↦ r t i) (v i) 0 :=
    (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 3) i).hasFDerivAt.comp_hasDerivAt _ hr
  have hk (j : ℕ) (_ : j < 3) :
      v 1 * cell (parameter p) j + 2 * v 0 * cell (parameter p) (j+1) +
        (-v 2) * cell (parameter p) (j+2) = 0 := by
    have hL := (((hcoord 1).mul (hcell j)).add
      (((hcoord 0).const_mul 2).mul (hcell (j+1)))).sub ((hcoord 2).mul (hcell (j+2)))
    have hR := ((hcell (j+2)).const_mul 2).sub ((hcell (j+1)).const_mul (2*((j:ℝ)+1)))
    have he := (hL.congr_of_eventuallyEq
      (hnear.mono fun t ht ↦ (recurrence ht j).symm)).unique hR
    simp only [hr0,mul_zero,add_zero,sub_zero] at he
    linarith
  obtain ⟨h1,h0,h2⟩ := cell_kernel (p := parameter p) hp hk
  ext i
  fin_cases i
  · exact (mul_eq_zero.mp h0).resolve_left (by norm_num)
  · exact h1
  · exact neg_eq_zero.mp h2

theorem moments (hp : p ∈ admissible) :
    ScoreMoments (law (parameter p)) (fun k ↦ score p k p) (information p) := by
  let _ := isProbability (p := parameter p) hp
  apply (regular hp).moments _ (score_rank hp)
  intro n hn
  have he := singleton hp n
  rw [measureReal_def,hn,ENNReal.toReal_zero] at he
  exact (mass_pos hp n).ne' he.symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem vector_coeff (p : E) : vector (coeff p) = p := by
  ext i
  fin_cases i <;> simp [vector,coeff]

theorem continuous_coeff : Continuous coeff := by unfold coeff; fun_prop

theorem continuous_vector : Continuous vector := by
  change Continuous (WithLp.toLp 2 ∘ (fun x : Coeff ↦ ![x.1,x.2.1,x.2.2]))
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;>
    simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.isValue, Fin.mk_one,
      Fin.reduceFinMk,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val] <;> fun_prop

theorem mle_limit (hp : p ∈ admissible) (sample : IIDSample P (law (parameter p)))
    (m : EstimatorSequence Ω E) (hm : MaximizesInProbability sample logDensity admissible m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let _ := isProbability (p := parameter p) hp
  have hc := CountTilt.chart_consistent (x := coeff p) (D := param ⁻¹' domain)
    (ℓ := Sichel.logDensity) hp
    (fun _ hd hx m hm ↦ Sichel.consistent hd hx sample m hm)
    continuous_coeff.measurable continuous_vector.continuousAt
    (by rw [vector_coeff]) vector_coeff m hm
  rw [vector_coeff] at hc
  have h := regular hp
  obtain ⟨L⟩ := h.local_likelihood
  have hs := moments hp
  have hm' := hm.restrict h.openSet h.mem (ball_subset hp) hc
  exact ⟨hc,(L.efficient m hs.posDef h.mean_hessian hs.measurable_score
    hs.square_integrable hs.centered hs.variance hc hm'.tendsto_failure_isMaxOn).2⟩

/-- Every subset of the three reported coordinates may be held. -/
theorem held_mle_limit {k : ℕ} (hp : p ∈ admissible)
    (sample : IIDSample P (law (parameter p))) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let _ := isProbability (p := parameter p) hp
  let A := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  have hA : Continuous A := by unfold A Held.chart; fun_prop
  have hg : Continuous (Held.freeTruth e ∘ vector) := by
    have he : Held.freeTruth e = (Held.includeCoordinates e).adjoint := by
      ext z i
      exact (Held.includeCoordinates_adjoint_apply e z i).symm
    rw [he]
    exact Continuous.comp (ContinuousLinearMap.continuous _) continuous_vector
  have hc := CountTilt.chart_consistent (x := coeff p) (D := param ⁻¹' domain)
    (ℓ := Sichel.logDensity) hp
    (fun _ hd hx m hm ↦ Sichel.consistent hd hx sample m hm)
    (continuous_coeff.comp hA).measurable hg.continuousAt
    (by simp [A,vector_coeff,Held.chart])
    (by intro z; simp only [Function.comp_apply,vector_coeff]; ext j; exact Held.chart_free e p z j)
    m hm
  simp only [Function.comp_apply,vector_coeff] at hc
  have h := regular hp
  obtain ⟨L⟩ := h.local_likelihood
  exact Held.coordinate_mle_limit_of_consistent L h.mean_hessian (moments hp) (ball_subset hp)
    e hc hm

end
end Asymptotics.SichelRegular
end
