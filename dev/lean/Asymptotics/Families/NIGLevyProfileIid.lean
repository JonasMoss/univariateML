module

public import Asymptotics.Basic.ClosedGraphTransfer
public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Families.NIGLevyProfile
public import Asymptotics.Families.NIGLevyJoint
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint Lévy tempering limits for consistent base fits

For the exact rate profile, the normalized rate, exponent and doubled
gain have a single Lévy driver. Any auxiliary statistic with a joint
product limit against the normalized sum remains independent of the
three limiting coordinates. An indicator distinguishes exact rate zero.

## Deviations

The theorem assumes consistency of the fitted shape, location shift
and noise, and maximization over rate with probability tending to one.
The comparison fixes those three fitted coordinates on both sides.
It does not prove their consistency or identify a global branch.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.NIGLevyProfile
open NIGContinuationIGLaw
open NIGLevyJoint (total)

abbrev Base := ℝ × ℝ × ℝ

variable {h : ℝ} {n : ℕ}

/-- Base coordinates are shape, threshold shift and noise. -/
def fits (y : Fin n → ℝ) (b : Base) (a : ℝ) : Prop :=
  0 < b.1 ∧ 0 ≤ b.2.2 ∧ (b.2.2 = 0 → ∀ i, b.2.1 < y i) ∧ a ∈ domain b.2.2 ∧
    IsMaxOn (logLik (fun i ↦ y i - b.2.1) b.1 b.2.2) (domain b.2.2) a

noncomputable def report (y : Fin n → ℝ) (b : Base) (a : ℝ) :=
  ((n : ℝ)^2 * a, n * eta b.1 b.2.2 a,
    2 * ((n : ℝ) * contrast b.1 b.2.2 (average (fun i ↦ y i - b.2.1)) a),
    if a = 0 then (1 : ℝ) else 0)

noncomputable def target (h T : ℝ) :=
  (h / (2*T^2), h / T, h / T, (0 : ℝ))

theorem report_eq {y : Fin n → ℝ} {b : Base} {a : ℝ} (hn : 0 < n) (hf : fits y b a) :
    report y b a =
      let L := logLik (fun i ↦ y i - b.2.1) b.1 b.2.2
      ((n : ℝ)^2 * a, n * eta b.1 b.2.2 a, 2 * (L a - L 0),
        if a = 0 then (1 : ℝ) else 0) := by
  dsimp only
  rw [logLik_diff hn _ hf.1 hf.2.1 hf.2.2.2.1 (fun hz i ↦ sub_pos.mpr (hf.2.2.1 hz i))]
  rfl

theorem report_limit {u : ℕ → ℕ} {b : ℕ → Base} {Y : ∀ j, Fin (u j) → ℝ} {a : ℕ → ℝ}
    {T : ℝ} (hh : 0 < h) (hT : 0 < T) (hu : Tendsto u atTop atTop)
    (hs : Tendsto (fun j ↦ (∑ i, Y j i) / (u j : ℝ) ^ 2) atTop (𝓝 T))
    (hb : Tendsto b atTop (𝓝 (h, 0, 0))) (hf : ∀ j, fits (Y j) (b j) (a j)) :
    Tendsto (fun j ↦ report (Y j) (b j) (a j)) atTop (𝓝 (target h T)) := by
  obtain ⟨hp,ht⟩ := sample_limits hu hb.fst_nhds hb.snd_nhds.snd_nhds
    hb.snd_nhds.fst_nhds Y a hs hh hT (.of_forall fun j ↦ (hf j).2)
  have he := ht.fst_nhds.prodMk_nhds (ht.snd_nhds.fst_nhds.prodMk_nhds
    (ht.snd_nhds.snd_nhds.prodMk_nhds (tendsto_const_nhds (x := (0 : ℝ)))))
  apply he.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0),hp] with j hn hj
  rw [report_eq hn (hf j),ite_eq_right hj.1.ne']

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {Q : Measure E} [IsProbabilityMeasure Q]

noncomputable def data (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) (i : Fin n) :=
  s.obs i.val ω

omit [IsProbabilityMeasure P] in
theorem report_meas (s : IIDSample P (law h 0)) (n : ℕ) {b : Ω → Base} {a : Ω → ℝ}
    (hb : AEMeasurable b P) (ha : AEMeasurable a P) :
    AEMeasurable (fun ω ↦ report (data s n ω) (b ω) (a ω)) P := by
  have hy (i : Fin n) : AEMeasurable (fun ω ↦ data s n ω i) P := (s.law i.val).aemeasurable
  have hi : Measurable (fun a : ℝ ↦ if a = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun measurable_id measurable_const)
      measurable_const measurable_const
  unfold report contrast average eta
  refine AEMeasurable.prodMk ?_ (AEMeasurable.prodMk ?_ (AEMeasurable.prodMk ?_
    (hi.comp_aemeasurable ha))) <;> fun_prop

/-- Transfer any deterministic profile approximation that remains
valid along successful subsequences to the joint iid experiment. -/
theorem joint_of_report_limit (hh : 0 < h)
    (success : ∀ {n : ℕ}, (Fin n → ℝ) → Base → ℝ → Prop)
    (hreport : ∀ {u : ℕ → ℕ} {b : ℕ → Base} {Y : ∀ j, Fin (u j) → ℝ} {a : ℕ → ℝ}
      {T : ℝ}, 0 < T → Tendsto u atTop atTop →
      Tendsto (fun j ↦ (∑ i, Y j i) / (u j : ℝ) ^ 2) atTop (𝓝 T) →
      Tendsto b atTop (𝓝 (h, 0, 0)) → (∀ j, success (Y j) (b j) (a j)) →
      Tendsto (fun j ↦ report (Y j) (b j) (a j)) atTop (𝓝 (target h T)))
    (s : IIDSample P (law h 0))
    (U : ℕ → Ω → E) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hlim : letI := NIGLevyLaw.probability hh
      TendstoInDistribution (fun n ω ↦ (total s n ω, U n ω)) atTop id
        (fun _ ↦ P) ((law h 0).prod Q))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ success (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ ((total s n ω, U n ω), report (data s n ω) (b n ω) (a n ω)))
      atTop (fun z : ℝ × E ↦ (z,target h z.1)) (fun _ ↦ P) ((law h 0).prod Q) := by
  let _ := NIGLevyLaw.probability hh
  have ht := hlim.prodMk_of_tendstoInMeasure_const _ _ _ hb hbm
  apply limit_of_successful_sequences ht (fun n ↦ (hlim.forall_aemeasurable n).prodMk
    (report_meas s n (hbm n) (ham n))) (by unfold target; fun_prop) hf
  have hp : MeasurePreserving Prod.fst ((law h 0).prod Q) (law h 0) := measurePreserving_fst
  filter_upwards [hp.quasiMeasurePreserving.ae (NIGLevyLaw.positive_side h)]
    with z hz u ω hu hw hs
  apply hs.fst_nhds.prodMk_nhds
  refine hreport (Y := fun j ↦ data s (u j) (ω j)) hz hu ?_ hs.snd_nhds hw
  apply hs.fst_nhds.fst_nhds.congr
  intro j
  simp only [data,total,div_eq_inv_mul,Fin.sum_univ_eq_sum_range
    (fun i ↦ s.obs i (ω j)) (u j)]

theorem joint (hh : 0 < h) (s : IIDSample P (law h 0))
    (U : ℕ → Ω → E) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hlim : letI := NIGLevyLaw.probability hh
      TendstoInDistribution (fun n ω ↦ (total s n ω, U n ω)) atTop id
        (fun _ ↦ P) ((law h 0).prod Q))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fits (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ ((total s n ω, U n ω), report (data s n ω) (b n ω) (a n ω)))
      atTop (fun z : ℝ × E ↦ (z,target h z.1)) (fun _ ↦ P) ((law h 0).prod Q) :=
  joint_of_report_limit hh fits (fun ht hu hs hb hf ↦ report_limit hh ht hu hs hb hf)
    s U b a hlim hb hbm ham hf

/-- The same theorem for any Gaussian score block, in particular either
location mask at the Lévy corner. -/
theorem score_joint (hh : 0 < h) (s : IIDSample P (law h 0))
    {d : ℕ} {S : ℝ → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments (law h 0) S J) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fits (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ ((total s n ω,normalizedScore s S n ω),
      report (data s n ω) (b n ω) (a n ω))) atTop (fun z ↦ (z,target h z.1))
      (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 J)) :=
  joint hh s (normalizedScore s S) b a (NIGLevyJoint.joint hh s mom) hb hbm ham hf

/-- Exact selection of a zero rate vanishes. This includes the Lévy
face and the skew-Cauchy side of the oriented chart. -/
theorem zero_probability (hh : 0 < h) (s : IIDSample P (law h 0))
    (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fits (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | a n ω = 0}) atTop (𝓝 0) := by
  let _ := NIGLevyLaw.probability hh
  have hs := score_joint hh s (NIGLevyScore.scoreMoments hh) b a hb hbm ham hf
  have hc := hs.continuous_comp continuous_snd.snd.snd.snd
  have hprob := BinaryDecision.indicator_tendsto (fun n ω ↦ a n ω = 0)
    (fun _ ↦ False) (P := P) (μ := (law h 0).prod (multivariateGaussian 0
      (NIGLevyScore.information h))) hc
  simpa using hprob

end Asymptotics.NIGLevyProfile
