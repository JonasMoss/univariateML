module

public import Asymptotics.Families.FKMLJointGainOracle
public import Asymptotics.Families.FKMLJointLinear
public import Asymptotics.Families.FKMLJointTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reduction of the full fractional FKML fit to one score expansion

We allow errors relative to one plus the scaled shape displacement, including
along the path used for the log likelihood gain. The endpoint estimates
enter the entire path. The shape equations give tightness before we use
the Taylor estimate for the gain.

## Deviations
The empirical score expansion along the fitted segment is a hypothesis.
The gain comparison uses the canonical sample log likelihoods. Convergence
of the two optimized gains jointly with the Gaussian block is separate.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def fluctuation (t r : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  shapeShift t r n (toChart t r (Q n w))

def ScoreExpansion (s : IIDSample P unitLaw) (t r : ℝ) (Q : ℕ → Ω → Chart) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P, ∀ x ∈ Icc (0:ℝ) 1,
    ‖(√(i.1:ℝ))⁻¹ • vec (∑ j ∈ Finset.range i.1, fittedScore t r
        (shapePath t r (toChart t r (Q i.1 i.2)) x) (s.obs j i.2)) -
      (normalizedScore s (central t r) i.1 i.2 -
        x • op (info t r) (fluctuation t r Q i.1 i.2))‖ ≤
      ε * (1 + ‖fluctuation t r Q i.1 i.2‖)

variable {s : IIDSample P unitLaw} {Q : ℕ → Ω → Chart}

theorem expansion_at_fit (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (h : Maximizes (leftGaps s t r) Q) (he : ScoreExpansion s t r Q) :
    ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      ‖normalizedScore s (central t r) i.1 i.2 - op (info t r) (fluctuation t r Q i.1 i.2)‖ ≤
        ε * (1 + ‖fluctuation t r Q i.1 i.2‖) := by
  intro ε hε
  filter_upwards [global_score_zero s ht hr h,he ε hε] with i hi hi'
  have hv : vec 0 = 0 := by ext j; fin_cases j <;> rfl
  simpa only [shapePath_one,hi,hv,smul_zero,one_smul,zero_sub,norm_neg] using
    hi' 1 ⟨zero_le_one,le_rfl⟩

omit [IsProbabilityMeasure P] in
theorem fluctuation_measurable (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fluctuation t r Q n) P := by
  have hv : Continuous vec := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp [continuous_fst,continuous_snd]
  exact (aemeasurable_const (b := √(n:ℝ))).smul (hv.measurable.comp_aemeasurable
    ((hm n).snd.sub aemeasurable_const))

theorem global_joint (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (he : ScoreExpansion s t r Q) : JointLimit t r P Q (fluctuation t r Q) :=
  joint_of_expansion s ht hr hm h (fluctuation_measurable hm) (expansion_at_fit ht hr h he)

theorem shape_tight (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (he : ScoreExpansion s t r Q) : BoundedInProbability P (fluctuation t r Q) :=
  boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure (influence_clt s ht hr)
    (fluctuation_measurable hm) (linearize s ht hr (expansion_at_fit ht hr h he)))

def quadratic (t r : ℝ) (v : V) := ⟪op (info t r) v,v⟫ / 2

omit [IsProbabilityMeasure P] in
theorem shape_gain_of_control (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hc : ∀ᶠ i in highProbability P, likelihood s t r i.1 i.2 (truth t r) ≤
      likelihood s t r i.1 i.2 (toChart t r (Q i.1 i.2)))
    (htight : BoundedInProbability P (fluctuation t r Q))
    (hs : ∀ᶠ i in highProbability P,
      ⟪vec (∑ j ∈ Finset.range i.1, fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)),
        fluctuation t r Q i.1 i.2⟫ = 0)
    (he : ScoreExpansion s t r Q) :
    Tendsto (fun i ↦ shapeGain s t r i.1 i.2 (toChart t r (Q i.1 i.2)) -
      quadratic t r (fluctuation t r Q i.1 i.2)) (highProbability P) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [Metric.tendsto_nhds]
  intro δ hδ
  apply highProbability_of_bounded htight
  intro R hR
  let ε := δ / (4 * (1 + R) * R)
  have hε : 0 < ε := by unfold ε; positivity
  filter_upwards [hc,he ε hε,hs,
    hlim.eventually (localSet_mem ht hr),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hs ha hq hn hv
  rw [Real.dist_eq,sub_zero]
  have hf := supported ht0 hr0 s hi
  let v := fluctuation t r Q i.1 i.2
  let Z := normalizedScore s (central t r) i.1 i.2
  let L := shapeGain s t r i.1 i.2 (toChart t r (Q i.1 i.2))
  have h1 : |L - (⟪Z,v⟫ - quadratic t r v)| ≤ ε * (1 + ‖v‖) * ‖v‖ :=
    shape_gain_taylor s ht0 hr0 hq hf hn hs
  have hfit := hs 1 ⟨zero_le_one,le_rfl⟩
  rw [shapePath_one,one_smul] at hfit
  have h2 := (abs_real_inner_le_norm _ v).trans
    (mul_le_mul_of_nonneg_right hfit (norm_nonneg _))
  rw [inner_sub_left,real_inner_smul_left,ha,mul_zero,zero_sub,abs_neg,inner_sub_left] at h2
  have h3 : ε * (1 + ‖v‖) * ‖v‖ ≤ ε * (1 + R) * R := by
    change ‖v‖ ≤ R at hv
    gcongr
  have h4 : ε * (1 + R) * R = δ / 4 := by unfold ε; field_simp
  change |L - quadratic t r v| < δ
  unfold quadratic at h1 ⊢
  rw [abs_lt]
  constructor <;> linarith only [(abs_le.mp h1).1,(abs_le.mp h1).2,
    (abs_le.mp h2).1,(abs_le.mp h2).2,h3,h4,hδ]

theorem shape_gain_limit (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (he : ScoreExpansion s t r Q) :
    Tendsto (fun i ↦ shapeGain s t r i.1 i.2 (toChart t r (Q i.1 i.2)) -
      quadratic t r (fluctuation t r Q i.1 i.2)) (highProbability P) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := consistent_of_maximizes ht hr _ h
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  refine shape_gain_of_control ht hr hlim ?_ (shape_tight ht hr hm h he) ?_ he
  · filter_upwards [h,hlim.eventually (localSet_mem ht hr)] with i hi hq
    exact isMaxOn_toChart s ht0 hr0 hq hi.2 (mem_of_mem_nhds (localSet_mem ht hr))
  · filter_upwards [global_score_zero s ht hr h] with i hi
    have hv : vec 0 = 0 := by ext j; fin_cases j <;> rfl
    rw [hi,hv,inner_zero_left]

/-- Total log likelihood gain in the endpoint chart, evaluated on the
strict support event on which both logarithms are finite. -/
def totalGain (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (∑ i ∈ Finset.range n, log (densityAt t r (s.obs i w) q)) -
    ∑ i ∈ Finset.range n, log (densityAt t r (s.obs i w) (truth t r))

omit [IsProbabilityMeasure P] in
theorem total_split (s : IIDSample P unitLaw) (t r : ℝ) (Q : ℕ → Ω → Chart)
    (n : ℕ) (w : Ω) :
    totalGain s t r n w (Q n w) =
      shapeGain s t r n w (Q n w) + fittedGain s t r Q n w := by
  have hd (p : ℝ) : inside (inside p) = inside p := ite_eq_left (inside_mem p)
  simp only [totalGain,shapeGain,shapePath,zero_smul,add_zero,fittedGain,fixedGain,
    Finset.sum_sub_distrib,densityAt,hd]
  ring

theorem global_gain (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (he : ScoreExpansion s t r Q) :
    Tendsto (fun i ↦ totalGain s t r i.1 i.2 (toChart t r (Q i.1 i.2)) -
      (quadratic t r (fluctuation t r Q i.1 i.2) + oracleGain s ht hr i.1 i.2))
        (highProbability P) (𝓝 0) := by
  have hh := (shape_gain_limit ht hr hm h he).add (global_gain_oracle s ht hr hm h)
  rw [add_zero] at hh
  refine hh.congr fun i ↦ ?_
  rw [total_split s t r (fun n w ↦ toChart t r (Q n w))]
  ring

end Asymptotics.FKMLJoint
