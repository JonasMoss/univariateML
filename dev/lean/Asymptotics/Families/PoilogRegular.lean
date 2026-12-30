module

public import Asymptotics.Families.PoilogTilt
public import Asymptotics.Families.CountTiltChart
public import Asymptotics.Families.CountTiltCompose
import Asymptotics.Families.CountTiltMoments
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Pointwise Poisson-lognormal limits at positive log scale

The likelihood uses the reported log location and log standard deviation.
The information is nonsingular because the first two factorial moments
have independent derivatives there. We justify differentiating them by
summing the shifted latent envelopes.

## Deviations

The fit may include zero scale. The truth here has positive scale and
the estimator must maximize with probability tending to one.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open UnivariateML.Poilog
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PoilogRegular

noncomputable section

def neighborhood (p : E) : Set E :=
  {q | q ∈ interiorSet ∧ natural q ∈ Metric.ball (natural p) (radius p) ∧
    CountTilt.cost natural q < CountTilt.cost natural p + 1}

def weights (p : E) (k : ℕ) :=
  CountTilt.pull natural (CountTilt.cost natural p) (cell p k)

def observations (p : E) := CountTilt.relative p (weights p)
def logDensity (k : ℕ) (p : E) := Poilog.logDensity k (coeff p)
def score (p : E) := CountTilt.score (law (coeff p)) (observations p)
def information (p : E) := scoreCovariance (law (coeff p)) (fun k ↦ score p k p)

variable {p q : E}

theorem natural_smooth (hp : p ∈ interiorSet) : ContDiffAt ℝ 2 natural p := by
  change 0 < p 1 at hp
  apply (contDiffAt_piLp 2).mpr
  have hd (i : Fin 2) : ContDiffAt ℝ 2 (fun x : E ↦ x i) p :=
    contDiffAt_piLp_apply 2
  intro i
  fin_cases i
  · change ContDiffAt ℝ 2 (fun x : E ↦ x 0/(x 1)^2) p
    exact (hd 0).div ((hd 1).pow 2) (by change (p 1)^2 ≠ 0; positivity)
  · change ContDiffAt ℝ 2 (fun x : E ↦ -1/(2*(x 1)^2)) p
    exact (contDiffAt_const (c := (-1:ℝ))).div
      ((contDiffAt_const (c := (2:ℝ))).mul ((hd 1).pow 2)) (by change 2*(p 1)^2 ≠ 0; positivity)

theorem neighborhood_open (p : E) : IsOpen (neighborhood p) := by
  apply isOpen_iff_mem_nhds.mpr
  intro q hq
  have hc := natural_smooth hq.1
  exact Filter.inter_mem (interior_open.mem_nhds hq.1) (Filter.inter_mem
    (hc.continuousAt.eventually (Metric.isOpen_ball.mem_nhds hq.2.1))
    ((CountTilt.cost_continuousAt hc).eventually (gt_mem_nhds hq.2.2)))

theorem mem_neighborhood (hp : p ∈ interiorSet) : p ∈ neighborhood p :=
  ⟨hp,Metric.mem_ball_self (radius_pos hp),lt_add_one _⟩

theorem neighborhood_subset (p : E) : neighborhood p ⊆ admissible :=
  fun q hq ↦ (show 0 < q 1 from hq.1).le

theorem weights_valid (hp : p ∈ interiorSet) (k : ℕ) :
    CountTilt.Valid p (neighborhood p) (weights p k) := by
  apply (cell_valid hp k).pull
  intro q hq
  refine ⟨hq.2.1,natural_smooth hq.1,?_⟩
  have hc := hq.2.2
  unfold CountTilt.cost at *
  linarith

theorem weights_value (p : E) (hq : q ∈ interiorSet) (k : ℕ) :
    (weights p k).val q = mass (coeff q) k * Z q := cell_value p hq k

theorem weights_summable (hp : p ∈ interiorSet) (j : ℕ) :
    Summable (fun k ↦ factorialRatio j k * (weights p (k + j)).bound) := by
  apply ((cell_summable hp j).mul_left (4*(CountTilt.cost natural p)^2)).congr
  intro k
  simp only [weights, CountTilt.pull]
  ring

theorem regular (hp : p ∈ interiorSet) :
    CountTilt.Regular (law (coeff p)) p (neighborhood p) (observations p) logDensity := by
  refine CountTilt.regular_of_cells (f := fun q ↦ mass (coeff q)) (Z := Z)
    (neighborhood_open p) (mem_neighborhood hp) (weights_valid hp) ?_ (fun q h ↦ Z_pos h.1)
    (fun q _ ↦ mass_pos _) (fun q _ ↦ UnivariateML.MixedPoisson.normalized
      (measurable_rate _) (UnivariateML.Poilog.rate_pos _)) (singleton _)
    (fun q h ↦ weights_value p h.1)
  apply (weights_summable hp 0).congr
  intro k
  have hn : 0 < (k.factorial : ℝ) := by positivity
  simp [factorialRatio,hn.ne']

def moment (j : ℕ) (q : E) := Real.exp (j*q 0 + (j*q 1)^2/2)

theorem weight_sum (p : E) (j : ℕ) (hq : q ∈ interiorSet) :
    HasSum (fun k ↦ factorialRatio j k * (weights p (k + j)).val q) (moment j q * Z q) := by
  refine ((factorialMoment (coeff q) j).mul_right (Z q)).congr_fun ?_
  intro k
  rw [weights_value p hq,← mul_assoc]
  rfl

private theorem moment_direction (hp : p ∈ interiorSet)
    (v : E) (c : ℝ) (hc : ∀ k, ⟪(weights p k).grad p, v⟫_ℝ = c * (weights p k).val p)
    (j : ℕ) : (j:ℝ)*v 0 + (j*p 1)*(j*v 1) = 0 := by
  let r (t : ℝ) := p + t • v
  have hr0 : r 0 = p := by simp [r]
  have hd (i : ℕ) : HasDerivAt (fun t ↦ moment i (r t) * Z (r t))
      (c * (moment i p * Z p)) 0 :=
    CountTilt.sum_deriv (neighborhood_open p) (mem_neighborhood hp) (weights_valid hp)
      (fun k ↦ show 0 ≤ factorialRatio i k by unfold factorialRatio; positivity)
      i (weights_summable hp i) (fun q hq ↦ weight_sum p i hq.1)
      (fun q hq ↦ mul_pos (Real.exp_pos _) (Z_pos hq.1)) v hc
  have hZ : HasDerivAt (fun t ↦ Z (r t)) (c * Z p) 0 := by
    simpa [moment] using hd 0
  have hr (i : Fin 2) : HasDerivAt (fun t ↦ r t i) (v i) 0 := by
    simpa [r] using (((hasDerivAt_id' (0:ℝ)).mul_const (v i)).const_add (p i))
  have hM : HasDerivAt (fun t ↦ moment j (r t))
      (moment j p * ((j:ℝ)*v 0+(j*p 1)*(j*v 1))) 0 := by
    have h := (((hr 0).const_mul (j:ℝ)).add
      ((((hr 1).const_mul (j:ℝ)).pow 2).div_const 2)).exp
    convert h using 1
    · rfl
    simp only [hr0,moment,Pi.add_apply,Pi.pow_apply]
    ring
  have he := (hM.mul hZ).unique (hd j)
  rw [hr0] at he
  have hh : (moment j p * Z p) * ((j:ℝ)*v 0+(j*p 1)*(j*v 1)) = 0 := by linarith
  exact (mul_eq_zero.mp hh).resolve_left (mul_pos (Real.exp_pos _) (Z_pos hp)).ne'

theorem score_rank (hp : p ∈ interiorSet) (v : E) (hv : ∀ k, ⟪score p k p, v⟫_ℝ = 0) :
    v = 0 := by
  have hpos (k : ℕ) : 0 < (weights p k).val p := by
    rw [weights_value p hp]
    exact mul_pos (mass_pos _ _) (Z_pos hp)
  obtain ⟨c,hc⟩ := CountTilt.gradient_ratio (A := weights p) (regular hp) hpos v hv
  have h1 := moment_direction hp v c hc 1
  have h2 := moment_direction hp v c hc 2
  norm_num at h1 h2
  have hm : p 1 * v 1 = 0 := by linarith
  have h0 : v 0 = 0 := by linarith
  have hs := (mul_eq_zero.mp hm).resolve_left (show 0 < p 1 from hp).ne'
  ext i
  fin_cases i
  · exact h0
  · exact hs

theorem moments (hp : p ∈ interiorSet) :
    ScoreMoments (law (coeff p)) (fun k ↦ score p k p) (information p) := by
  apply (regular hp).moments _ (score_rank hp)
  intro n hn
  have he := singleton (coeff p) n
  rw [measureReal_def,hn,ENNReal.toReal_zero] at he
  exact (mass_pos _ _).ne' he.symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem vector_coeff (p : E) : vector (coeff p) = p := by
  ext i
  fin_cases i <;> simp [vector,coeff]

theorem continuous_coeff : Continuous coeff := by unfold coeff; fun_prop

theorem continuous_vector : Continuous vector := by
  change Continuous (WithLp.toLp 2 ∘ (fun x : Parameter ↦ ![x.1,x.2]))
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;>
    simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.isValue, Fin.mk_one,
      Matrix.cons_val_zero,Matrix.cons_val_one] <;> fun_prop

theorem mle_limit (hp : p ∈ interiorSet) (sample : IIDSample P (law (coeff p)))
    (m : EstimatorSequence Ω E) (hm : MaximizesInProbability sample logDensity admissible m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := CountTilt.chart_consistent (x := coeff p) (D := domain)
    (ℓ := Poilog.logDensity) (show 0 < p 1 from hp).le
    (fun _ hd hx m hm ↦ Poilog.consistent hd hx sample m hm)
    continuous_coeff.measurable continuous_vector.continuousAt
    (by rw [vector_coeff]) vector_coeff m hm
  rw [vector_coeff] at hc
  have h := regular hp
  obtain ⟨L⟩ := h.local_likelihood
  have hs := moments hp
  have hm' := hm.restrict h.openSet h.mem (neighborhood_subset p) hc
  exact ⟨hc,(L.efficient m hs.posDef h.mean_hessian hs.measurable_score
    hs.square_integrable hs.centered hs.variance hc hm'.tendsto_failure_isMaxOn).2⟩

/-- Either log location or log scale may be held. -/
theorem held_mle_limit {k : ℕ} (hp : p ∈ interiorSet)
    (sample : IIDSample P (law (coeff p))) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let A := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  have hA : Continuous A := by unfold A Held.chart; fun_prop
  have hg : Continuous (Held.freeTruth e ∘ vector) := by
    have he : Held.freeTruth e = (Held.includeCoordinates e).adjoint := by
      ext z i
      exact (Held.includeCoordinates_adjoint_apply e z i).symm
    rw [he]
    exact Continuous.comp (ContinuousLinearMap.continuous _) continuous_vector
  have hc := CountTilt.chart_consistent (x := coeff p) (D := domain)
    (ℓ := Poilog.logDensity) (show 0 < p 1 from hp).le
    (fun _ hd hx m hm ↦ Poilog.consistent hd hx sample m hm)
    (continuous_coeff.comp hA).measurable hg.continuousAt
    (by simp [A,vector_coeff,Held.chart])
    (by intro z; simp only [Function.comp_apply,vector_coeff]; ext j; exact Held.chart_free e p z j)
    m hm
  simp only [Function.comp_apply,vector_coeff] at hc
  have h := regular hp
  obtain ⟨L⟩ := h.local_likelihood
  exact Held.coordinate_mle_limit_of_consistent L h.mean_hessian (moments hp)
    (neighborhood_subset p) e hc hm

end
end Asymptotics.PoilogRegular
end
