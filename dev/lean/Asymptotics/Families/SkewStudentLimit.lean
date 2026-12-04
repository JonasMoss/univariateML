module

public import Asymptotics.Families.SkewStudentMoments
public import Asymptotics.Families.FiniteNear
import all Asymptotics.Families.FiniteNear
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

/-! # Skew Student all-free and held regular likelihood limits -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewStudentCDF

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def fitInterior : Set V := {p | 0 < p 1 ∧ 1 < p 3}

theorem fitInterior_open : IsOpen fitInterior :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3))

theorem fitInterior_subset : fitInterior ⊆ fitDomain := fun p hp ↦ ⟨hp.1,hp.2.le⟩

def fitParameter (p : V) (hp : p∈fitInterior) : InteriorPoint V :=
  ⟨fitInterior,fitInterior_open,p,hp⟩

theorem localFit {p : V} (hp : p∈fitInterior) :
    Nonempty (LocalLikelihood (ν := law p) (fitParameter p hp) logDensity gradient hessian) := by
  have hp' := fitDomain_subset (fitInterior_subset hp)
  obtain ⟨h⟩ := localLikelihood hp'
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (fitInterior_open.mem_nhds hp)
  let s := min h.radius (r/2)
  have hs : 0<s := lt_min h.radius_pos (half_pos hr)
  have hsub : Metric.closedBall p s ⊆ Metric.closedBall p h.radius :=
    Metric.closedBall_subset_closedBall (min_le_left _ _)
  refine ⟨⟨s,hs,?_,fun x q hq ↦ h.deriv_log x q (hsub hq),
    fun x q hq ↦ h.deriv_gradient x q (hsub hq),
    fun x ↦ (h.continuous_hessian x).mono hsub,
    fun q hq ↦ h.measurable_hessian q (hsub hq),
    h.envelope,h.integrable_envelope,fun x q hq ↦ h.bound x q (hsub hq)⟩⟩
  exact (Metric.closedBall_subset_ball (show s<r from (min_le_right _ _).trans_lt (by linarith))).trans hball

theorem near_restrict {ν : Measure ℝ} {ℓ : ℝ → V → ℝ} {D A : Set V} {p : V}
    (hA : IsOpen A) (hp : p ∈ A) (hsub : A ⊆ D) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate p)
    (hfit : FiniteNear.NearMaximizes sample ℓ D m) : FiniteNear.NearMaximizes sample ℓ A m := by
  intro ε hε
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hA.mem_nhds hp)
  have hnear := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hh := hfit ε hε
  have ht : Tendsto (fun n ↦ P {w | r ≤ dist (m.estimate n w) p} +
    P {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) atTop (𝓝 0) := by simpa using hnear.add hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) p} ∪
    {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at h
  exact hw ⟨hball (Metric.mem_ball.mpr h.1),fun q hq ↦ h.2.2 q (hsub hq)⟩

theorem consistent_near {p : V} (hp : p ∈ fitDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ fitDomain ∧
      meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := fitDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩
    · simp
    · simp
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

theorem near_mle_consistent {p : V} (hp : p ∈ fitDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : FiniteNear.NearMaximizes sample logDensity fitDomain m) :
    Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hfit 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,?_⟩
    have hh := h.2 p hp
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

/-- Full all-free regular skew Student limit in reported xi, omega, alpha and raw df.
The near-maximizer loss is o_P(1) in the total log likelihood. -/
theorem near_mle_limit {p : V} (hp : p ∈ fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : FiniteNear.NearMaximizes sample logDensity fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hp' := fitDomain_subset (fitInterior_subset hp)
  have hcons := near_mle_consistent (fitInterior_subset hp) sample m hfit
  obtain ⟨hl⟩ := localFit hp
  have hfit' := near_restrict fitInterior_open hp fitInterior_subset sample m hcons hfit
  exact ⟨hcons,(FiniteNear.efficient_near hl m (information_posDef hp')
    (mean_hessian hp') (gradient_measurable hp') (score_projection_memLp hp')
    (score_projection_mean hp') (score_variance hp') hcons hfit').2⟩

theorem mle_limit {p : V} (hp : p ∈ fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply near_mle_limit hp sample m
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩



noncomputable def slice {k : ℕ} (e : Fin k ↪ Fin 4) (p : V) :
    EuclideanSpace ℝ (Fin k) → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem slice_truth {k : ℕ} (e : Fin k ↪ Fin 4) (p : V) :
    slice e p (Held.freeTruth e p)=p := by simp [slice,Held.chart]

theorem slice_isometry {k : ℕ} (e : Fin k ↪ Fin 4) (p : V) : Isometry (slice e p) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem slice_limit {p : V} {D O : Set V} (ho : IsOpen O) (hp : p∈O) (hpD : p∈D)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (hOD : slice e p ⁻¹' O ⊆ slice e p ⁻¹' D)
    (hl : LocalLikelihood (ν := law p) (⟨O,ho,p,hp⟩ : InteriorPoint V) logDensity gradient hessian)
    (hmean : (∫ x,hessian x p ∂law p) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (information p))
    (hmoment : ScoreMoments (law p) (fun x ↦ gradient x p) (information p))
    (hE : ∀ r>0, ∃ δ>0, Excludes P (meanGap sample logDensity p) (D \ Metric.ball p r) δ)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hmax : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' D) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let t := Held.freeTruth e p
  let f := slice e p
  let K := D ∩ Metric.ball p 1
  have hcons : Consistent P m.estimate t := by
    have ht : f t ∈ D := by change slice e p (Held.freeTruth e p) ∈ D; rw [slice_truth]; exact hpD
    apply Held.consistent_of_excludes (L := fun x q ↦ logDensity x q)
      (domain := D) (K := K) (f := f) (truth := t) sample (slice_isometry e p) ht ?_ ?_ m hmax
    · change ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x q) (slice e p (Held.freeTruth e p))) (D \ K) δ
      rw [slice_truth]
      obtain ⟨δ,hδ,h⟩ := hE 1 one_pos
      refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
      intro q hq
      exact ⟨hq.1,fun h' ↦ hq.2 ⟨hq.1,h'⟩⟩
    · intro ε hε
      change ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x q) (slice e p (Held.freeTruth e p))) (K ∩ {θ | ε ≤ dist θ (slice e p (Held.freeTruth e p))}) δ
      rw [slice_truth]
      obtain ⟨δ,hδ,h⟩ := hE ε hε
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩
  have htO : t ∈ f ⁻¹' O := by change slice e p (Held.freeTruth e p) ∈ O; rw [slice_truth]; exact hp
  have hopen : IsOpen (f ⁻¹' O) := ho.preimage (slice_isometry e p).continuous
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hopen.mem_nhds htO)
  have hbad := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hmax' : MaximizesInProbability sample (fun x z ↦ logDensity x (f z))
      (f ⁻¹' O) m := by
    have htend : Tendsto (fun n ↦ P {w | r ≤ dist (m.estimate n w) t} +
      P {w | ¬ (m.estimate n w ∈ f ⁻¹' D ∧ IsMaxOn
        (sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n w)
        (f ⁻¹' D) (m.estimate n w))}) atTop (𝓝 0) := by
      simpa using hbad.add hmax
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htend
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) t} ∪
      {w | ¬ (m.estimate n w ∈ f ⁻¹' D ∧ IsMaxOn
        (sampleLogLikelihood sample (fun x z ↦ logDensity x (f z)) n w)
        (f ⁻¹' D) (m.estimate n w))}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at hh
    exact hw ⟨hball (Metric.mem_ball.mpr hh.1), hh.2.2.on_subset hOD⟩
  have hfin := Held.mle_limit_of_consistent hl hmean hmoment
    (Held.includeCoordinates e) (Held.includeCoordinates_isometry e) t m hcons hmax'
  rw [Held.includeCoordinates_information] at hfin
  exact hfin

theorem held_limit_interior {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  have hp' := fitDomain_subset (fitInterior_subset hp)
  obtain ⟨hl⟩ := localFit hp
  exact slice_limit fitInterior_open hp (fitInterior_subset hp) sample e
    (preimage_mono fitInterior_subset) hl (mean_hessian hp') (scoreMoments hp')
    (fun r hr ↦ excludes_outside_ball (fitInterior_subset hp) sample hr) m hfit


/-- With df held, it may be any positive value, including below the
free-df lower bound. Restrict a finite inverse-df confinement domain
to the exact fixed-df slice. -/
theorem held_df_limit {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (he : (3:Fin 4)∉range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let T := max 1 (p 3)⁻¹
  have hT : 1≤T := le_max_left _ _
  have hpT : p∈boundedFitDomain T := ⟨hp,le_max_right _ _⟩
  have hsub : slice e p ⁻¹' physicalDomain ⊆ slice e p ⁻¹' boundedFitDomain T := by
    intro z hz
    refine ⟨hz,?_⟩
    change (slice e p z 3)⁻¹≤T
    rw [show slice e p z 3=p 3 from Held.chart_held e p z he]
    exact le_max_right _ _
  have hEq : slice e p ⁻¹' physicalDomain = slice e p ⁻¹' boundedFitDomain T :=
    le_antisymm hsub (preimage_mono (boundedFitDomain_subset T))
  obtain ⟨hl⟩ := localLikelihood hp
  apply slice_limit physicalDomain_open hp hpT sample e hsub hl (mean_hessian hp) (scoreMoments hp)
    (fun r hr ↦ excludes_outside_ball_bounded hT hpT sample hr) m
  rwa [← hEq]

def free_alpha : Fin 3 ↪ Fin 4 := ⟨![0,1,3], by decide⟩

theorem hold_alpha {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_alpha p z))
      (slice free_alpha p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_alpha p) ∧
      Efficient P m.estimate (Held.freeTruth free_alpha p) ((information p).submatrix free_alpha free_alpha) := by
  exact held_limit_interior hp sample free_alpha m hfit

def free_alpha_nu : Fin 2 ↪ Fin 4 := ⟨![0,1], by decide⟩

theorem hold_alpha_nu {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_alpha_nu p z))
      (slice free_alpha_nu p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_alpha_nu p) ∧
      Efficient P m.estimate (Held.freeTruth free_alpha_nu p) ((information p).submatrix free_alpha_nu free_alpha_nu) := by
  apply held_df_limit hp sample free_alpha_nu _ m hfit
  rintro ⟨i,hi⟩
  fin_cases i <;> norm_num [free_alpha_nu] at hi

def free_alpha_nu_xi : Fin 1 ↪ Fin 4 := ⟨![1], by decide⟩

theorem hold_alpha_nu_xi {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_alpha_nu_xi p z))
      (slice free_alpha_nu_xi p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_alpha_nu_xi p) ∧
      Efficient P m.estimate (Held.freeTruth free_alpha_nu_xi p) ((information p).submatrix free_alpha_nu_xi free_alpha_nu_xi) := by
  apply held_df_limit hp sample free_alpha_nu_xi _ m hfit
  rintro ⟨i,hi⟩
  fin_cases i <;> norm_num [free_alpha_nu_xi] at hi

def free_alpha_xi : Fin 2 ↪ Fin 4 := ⟨![1,3], by decide⟩

theorem hold_alpha_xi {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_alpha_xi p z))
      (slice free_alpha_xi p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_alpha_xi p) ∧
      Efficient P m.estimate (Held.freeTruth free_alpha_xi p) ((information p).submatrix free_alpha_xi free_alpha_xi) := by
  exact held_limit_interior hp sample free_alpha_xi m hfit

def free_nu : Fin 3 ↪ Fin 4 := ⟨![0,1,2], by decide⟩

theorem hold_nu {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_nu p z))
      (slice free_nu p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_nu p) ∧
      Efficient P m.estimate (Held.freeTruth free_nu p) ((information p).submatrix free_nu free_nu) := by
  apply held_df_limit hp sample free_nu _ m hfit
  rintro ⟨i,hi⟩
  fin_cases i <;> norm_num [free_nu] at hi

def free_nu_xi : Fin 2 ↪ Fin 4 := ⟨![1,2], by decide⟩

theorem hold_nu_xi {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_nu_xi p z))
      (slice free_nu_xi p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_nu_xi p) ∧
      Efficient P m.estimate (Held.freeTruth free_nu_xi p) ((information p).submatrix free_nu_xi free_nu_xi) := by
  apply held_df_limit hp sample free_nu_xi _ m hfit
  rintro ⟨i,hi⟩
  fin_cases i <;> norm_num [free_nu_xi] at hi

def free_omega : Fin 3 ↪ Fin 4 := ⟨![0,2,3], by decide⟩

theorem hold_omega {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_omega p z))
      (slice free_omega p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_omega p) ∧
      Efficient P m.estimate (Held.freeTruth free_omega p) ((information p).submatrix free_omega free_omega) := by
  exact held_limit_interior hp sample free_omega m hfit

def free_xi : Fin 3 ↪ Fin 4 := ⟨![1,2,3], by decide⟩

theorem hold_xi {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice free_xi p z))
      (slice free_xi p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth free_xi p) ∧
      Efficient P m.estimate (Held.freeTruth free_xi p) ((information p).submatrix free_xi free_xi) := by
  exact held_limit_interior hp sample free_xi m hfit

end Asymptotics.SkewStudentCDF
