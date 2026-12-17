module
public import Asymptotics.Basic.IIDMixing
public import Asymptotics.Basic.ScoreNorm
public import Asymptotics.Families.SkewTHalfRace
public import Asymptotics.Families.SkewTHalfMoments
public import Asymptotics.Families.LeftLayerRaceVariation
import all Asymptotics.Families.HalfTNormalInformation

set_option linter.style.header false

/-! # Independence of the half-Student score and the smoothing race

The scale score is monotone. Adding a suitable multiple of the scale score
also makes the shape score monotone, both for finite degrees of freedom and
at the normal face. These two increasing functions bound the cumulative
variation of the vector score in exponential time. Their integrability
follows from the score moments, even at the Cauchy face.

## Deviations

The result concerns the score at the true parameters. A likelihood fit
requires its own expansion and any necessary projection at the boundaries.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfJoint
open Twopiece4GedPathLaw SkewTHalfRace SkewTHalfQuantile SkewTHalfMoments
open HalfStudentFiniteTruth (Q)
open LeftLayerSmallSplice
open LeftGammaJointRace (stdSample odd even even_meas odd_meas even_law even_odd_law)
local notation "Vec" => EuclideanSpace ℝ (Fin 2)
variable {b t : ℝ}

private noncomputable def slope (t : ℝ) := if t = 0 then 1 / 2 else t⁻¹ / 2

private theorem increasing (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {x y : ℝ} (hx : 0 ≤ x) (hxy : x ≤ y) :
    score b t x 0 ≤ score b t y 0 ∧
    score b t x 1 + slope t * score b t x 0 ≤ score b t y 1 + slope t * score b t y 0 := by
  have hz := div_nonneg hx hb.le
  have hz' := div_le_div_of_nonneg_right hxy hb.le
  have h2 := pow_le_pow_left₀ hz hz' 2
  by_cases ht0 : t = 0
  · have h4 := pow_le_pow_left₀ hz hz' 4
    simp only [score, slope, ite_eq_left ht0, HalfTMin.standardScore,
      HalfTNormalInformation.scaleScore, HalfTNormalInformation.shapeScore]
    constructor
    · change (x/b)^2 - 1 ≤ (y/b)^2 - 1
      linarith only [h2]
    · change ((x/b)^4 - 2*(x/b)^2 - 1) / 4 + 1/2 * ((x/b)^2 - 1) ≤
        ((y/b)^4 - 2*(y/b)^2 - 1) / 4 + 1/2 * ((y/b)^2 - 1)
      linarith only [h4]
  let ν := t⁻¹
  have hν : 0 < ν := inv_pos.mpr (lt_of_le_of_ne ht.1 (Ne.symm ht0))
  let w (z : ℝ) := (z/b)^2 / (ν + (z/b)^2)
  have hw : w x ≤ w y := by
    unfold w
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left h2 hν.le]
  have hl := log_le_log (show 0 < ν + (x/b)^2 by positivity) (add_le_add_right h2 ν)
  let k := HalfTMin.constantVector ν 1
  have h0 (z : ℝ) : score b t z 0 = -1 + w z * (ν + 1) := by
    simp only [score, ite_eq_right ht0, HalfTMin.nuisanceScore, HalfTMin.finiteScore, sub_zero]
    change -1 + w z * (ν + 1) + log (ν + (z/b)^2) * 0 = _
    ring
  have h1 (z : ℝ) : score b t z 1 + slope t * score b t z 0 =
      k - ν/2 + log (ν + (z/b)^2) * (ν^2/2) := by
    rw [h0]
    simp only [score, slope, ite_eq_right ht0, HalfTMin.nuisanceScore, HalfTMin.finiteScore,
      sub_zero]
    change k + w z * (-(ν + 1) * ν / 2) + log (ν + (z/b)^2) * (ν^2/2) +
      ν/2 * (-1 + w z * (ν + 1)) = _
    ring
  constructor
  · rw [h0, h0]
    exact add_le_add_right (mul_le_mul_of_nonneg_right hw (by positivity)) _
  · rw [h1, h1]
    exact add_le_add_right (mul_le_mul_of_nonneg_right hl (by positivity)) _

private noncomputable def variation (b t x : ℝ) :=
  (1 + 2 * slope t) * (score b t x 0 - score b t 0 0) + (score b t x 1 - score b t 0 1)

private theorem norm_le (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {x y : ℝ} (hx : 0 ≤ x) (hxy : x ≤ y) :
    ‖score b t y - score b t x‖ ≤ variation b t y - variation b t x := by
  let z := score b t y - score b t x
  obtain ⟨h0, h1⟩ := increasing hb ht hx hxy
  have hz : 0 ≤ z 0 := sub_nonneg.mpr h0
  have hK : 0 ≤ slope t := by unfold slope; split <;> positivity [ht.1]
  have hL : 0 ≤ z 1 + slope t * z 0 := by
    simp only [z, PiLp.sub_apply]
    linarith only [h1]
  have hN : ‖z‖ ≤ z 0 + |z 1| := by
    have h := EuclideanSpace.real_norm_sq_eq z
    rw [Fin.sum_univ_two] at h
    nlinarith only [norm_nonneg z, hz, abs_nonneg (z 1), sq_abs (z 1), h,
      mul_nonneg hz (abs_nonneg (z 1))]
  have ha : |z 1| ≤ z 1 + 2 * slope t * z 0 := by
    rw [abs_le]
    constructor <;> linarith only [hL, mul_nonneg hK hz]
  refine hN.trans ((add_le_add_right ha (z 0)).trans_eq ?_)
  simp only [z, PiLp.sub_apply, variation]
  ring

private theorem clock_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    HasLaw (invClock b t) (Q b t) (expMeasure 1) :=
  ⟨(invClock_measurable hb ht).aemeasurable, invClock_law hb ht⟩

noncomputable def bulk (b t : ℝ) (n : ℕ) (x : ℕ → ℝ) :=
  finNormalizedScore (score b t) (obs b t n x)

private theorem bulk_splice (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    TendstoInMeasure stdExpSpace
      (fun n w ↦ bulk b t n (smallSplice n w) - bulk b t n (odd w)) atTop (fun _ ↦ 0) := by
  let _ := HalfStudentFiniteTruth.probability hb ht
  let f := score b t ∘ invClock b t
  let g := variation b t ∘ invClock b t
  have h {s u : ℝ} (hs : s ≤ u) : ‖f u - f s‖ ≤ g u - g s :=
    norm_le hb ht (invClock_nonneg hb ht s) (invClock_mono hb ht hs)
  have hg : Monotone g := fun _ _ hsu ↦ sub_nonneg.mp ((norm_nonneg _).trans (h hsu))
  have h₀ (u : ℝ) : 0 ≤ g u := by
    have h' := norm_le hb ht le_rfl (invClock_nonneg hb ht u)
    simpa [g, variation] using (norm_nonneg _).trans h'
  have hscore (i : Fin 2) : Integrable (fun x ↦ score b t x i) (Q b t) :=
    ((memLp_piLp_iff.mp (scoreMoments hb ht).memLp) i).integrable (by norm_num)
  have hi : Integrable g (expMeasure 1) := by
    apply (clock_law hb ht).integrable_comp
    exact (((hscore 0).sub (integrable_const _)).const_mul _).add
      ((hscore 1).sub (integrable_const _))
  exact LeftLayerRaceVariation.splice hg h₀ hi (f := f) h

theorem bulk_measurable (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (n : ℕ) :
    Measurable (bulk b t n) := by
  have h := (scoreMoments hb ht).measurable_score
  have h' := obs_measurable hb ht n
  unfold bulk finNormalizedScore
  fun_prop

theorem bulk_clt (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    TendstoInDistribution (bulk b t) atTop id (fun _ ↦ stdExpSpace)
      (multivariateGaussian 0 (info b t)) := by
  let s : IIDSample stdExpSpace (Q b t) :=
    { obs := fun i ↦ invClock b t ∘ stdSample.obs i
      independent := stdSample.independent.comp (fun _ ↦ invClock b t)
        (fun _ ↦ invClock_measurable hb ht)
      law := fun i ↦ (clock_law hb ht).comp (stdSample.law i) }
  refine ⟨fun n ↦ (bulk_measurable hb ht n).aemeasurable, aemeasurable_id, ?_⟩
  apply ((scoreMoments hb ht).clt s).tendsto.congr
  intro n
  apply Subtype.ext
  let F (y : Fin n → ℝ) := finNormalizedScore (score b t) y
  have hF : Measurable F := by
    have h := (scoreMoments hb ht).measurable_score
    unfold F finNormalizedScore
    fun_prop
  have hsym (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) : F (y ∘ σ) = F y :=
    congrArg ((sqrt n)⁻¹ • ·) (Equiv.sum_comp σ (fun i ↦ score b t (y i)))
  have he : normalizedScore s (score b t) n = fun x ↦ F (fun i ↦ s.obs i.val x) :=
    funext (normalizedScore_eq_fin s (score b t) n)
  change stdExpSpace.map (normalizedScore s (score b t) n) = stdExpSpace.map (bulk b t n)
  rw [he]
  exact iid_law hb ht s hF hsym

variable {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [CompleteSpace E] [MeasurableSpace E] [BorelSpace E] {Y : (ℕ → ℝ) → E}

/-- Any fixed measurable observable can depend on the whole clock sequence. -/
theorem joint (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hY : Measurable Y) :
    TendstoInDistribution (fun n x ↦ (Y x, bulk b t n x)) atTop
      (fun p : (ℕ → ℝ) × Vec ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (multivariateGaussian 0 (info b t))) := by
  refine IIDMixing.joint_of_splice_inMeasure (U := smallSplice) (V := even) (W := odd)
    (fun n ↦ ⟨small_meas n, small_law n⟩) ⟨even_meas, even_law⟩ odd_meas
    even_odd_law ?_ (bulk_measurable hb ht) (bulk_clt hb ht) (bulk_splice hb ht) hY
  refine ae_of_all _ fun w ↦ tendsto_pi_nhds.mpr fun i ↦ ?_
  apply tendsto_const_nhds.congr'
  filter_upwards [prefix_tends.eventually (eventually_gt_atTop i)] with n hn
  exact (ite_eq_left hn).symm

/-- The score can be evaluated on any realization of the clocks, while the
edge observable can use the rest of that probability space. -/
theorem joint_coupled {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {X : Ω → (ℕ → ℝ)}
    (hX : MeasurePreserving X P stdExpSpace) {A : ℕ → Ω → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) P)
    (h : TendstoInMeasure P A atTop (fun w ↦ Y (X w))) :
    TendstoInDistribution (fun n w ↦ (A n w, bulk b t n (X w))) atTop
      (fun p : (ℕ → ℝ) × Vec ↦ (Y p.1, p.2))
      (fun _ ↦ P) (stdExpSpace.prod (multivariateGaussian 0 (info b t))) := by
  have hJ := joint hb ht hY
  have hL : TendstoInDistribution (fun n w ↦ (Y (X w), bulk b t n (X w))) atTop
      (fun p : (ℕ → ℝ) × Vec ↦ (Y p.1, p.2))
      (fun _ ↦ P) (stdExpSpace.prod (multivariateGaussian 0 (info b t))) := by
    refine ⟨fun n ↦ ((hY.prodMk (bulk_measurable hb ht n)).comp hX.measurable).aemeasurable,
      hJ.aemeasurable_limit, hJ.tendsto.congr fun n ↦ Subtype.ext ?_⟩
    change stdExpSpace.map (fun x ↦ (Y x, bulk b t n x)) =
      P.map ((fun x ↦ (Y x, bulk b t n x)) ∘ X)
    rw [← Measure.map_map (hY.prodMk (bulk_measurable hb ht n)) hX.measurable, hX.map_eq]
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hL ?_ (fun n ↦
    (hA n).prodMk ((bulk_measurable hb ht n).comp hX.measurable).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine (tendstoInMeasure_iff_norm.mp h ε hε).congr fun n ↦ ?_
  congr 1
  ext w
  simp only [mem_ofPred_eq, Pi.sub_apply, Pi.zero_apply, sub_zero, Prod.norm_def,
    Prod.fst_sub, Prod.snd_sub,
    sub_self, norm_zero, max_eq_left (norm_nonneg _)]

theorem joint_moving (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {A : ℕ → (ℕ → ℝ) → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) stdExpSpace)
    (h : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ A n x) atTop (𝓝 (Y x))) :
    TendstoInDistribution (fun n x ↦ (A n x, bulk b t n x)) atTop
      (fun p : (ℕ → ℝ) × Vec ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (multivariateGaussian 0 (info b t))) := by
  refine joint_coupled hb ht (MeasurePreserving.id stdExpSpace) hY hA ?_
  exact tendstoInMeasure_of_tendsto_ae (fun n ↦ (hA n).aestronglyMeasurable) h

/-- An auxiliary uniform variable can carry the conditional distribution of
a chosen optimizer given the sorted sample. -/
theorem joint_prod (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {A : ℕ → ((ℕ → ℝ) × unitInterval) → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) (stdExpSpace.prod volume))
    (h : TendstoInMeasure (stdExpSpace.prod volume) A atTop (fun z ↦ Y z.1)) :
    TendstoInDistribution (fun n z ↦ (A n z, bulk b t n z.1)) atTop
      (fun p : (ℕ → ℝ) × Vec ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace.prod volume) (stdExpSpace.prod (multivariateGaussian 0 (info b t))) :=
  joint_coupled hb ht measurePreserving_fst hY hA h

end Asymptotics.SkewTHalfJoint
end
