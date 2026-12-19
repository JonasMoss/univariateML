module

public import Asymptotics.Families.HuberTailGeometry
public import Asymptotics.Families.HuberTailDrift
import all Asymptotics.Families.RateupCompactCusp
import all UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # The normal Huber likelihood on a closed tail interval

## Deviations

The standardized location and Gaussian scale are held fixed. The
search covers shifts at or above a fixed lower bound and the exact
normal face. Finitely many initial rows may be set to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous radius radius_pos radius_limit near width_near best best_max outcome)

variable {b : ℕ → ℝ} {T u v : ℝ}
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open UnivariateML.LocScaleHuber

/-- Log gain of a finite cutoff over the specified normal truth. -/
def gain (c z : ℝ) :=
  HuberRegular.logDensity z (WithLp.toLp 2 ![0,1,c]) -
    (-log (sqrt (2*π)) - z^2/2)

theorem gain_eq {c : ℝ} (hc : 0 < c) (z : ℝ) :
    gain c z = bump c z - log (Z c) := by
  have hp : 0 < sqrt (2*π) := by positivity
  rw [normalizer_identity hc,log_div (normalizer_pos hc).ne' hp.ne']
  simp [gain,HuberRegular.logDensity,HuberRegular.z,loss_identity hc]
  ring

def likelihood (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (n : ℕ) (ω : Ω) : Paths :=
  let K := (good_eventually hb T).choose
  ⟨fun s ↦ ∑ i ∈ Finset.range n, (row b T K n s (sample.obs i ω) - log (mass b T K n s)),
    continuous_finsetSum _ fun i _ ↦ (row_cont b T K n (sample.obs i ω)).sub
      ((mass_cont hT b K n).log fun s ↦ (mass_pos hT b K n s).ne')⟩

omit [IsProbabilityMeasure P] in
theorem likelihood_zero (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (n : ℕ) (ω : Ω) {s : Window} (hs : width T s = 0) :
    likelihood hb hT sample n ω s = 0 := by
  simp [likelihood,mass,row_zero hs]

omit [IsProbabilityMeasure P] in
theorem likelihood_eq (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    ∀ᶠ n in atTop, ∀ (ω : Ω) (s : Window), 0 < width T s →
      likelihood hb hT sample n ω s =
        ∑ i ∈ Finset.range n,gain (cutoff (b n) (shift (width T s))) (sample.obs i ω) := by
  filter_upwards [(good_eventually hb T).choose_spec.2] with n hg ω s hs
  have hc := hg.cut _ hs (width_bounds hT s).2
  simp only [likelihood,ContinuousMap.coe_mk,mass,row_eq hT hg hs,level,max_eq_right hc,
    gain_eq (zero_lt_one.trans_le hc),Z]

theorem likelihood_limit (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance T) Q ∧
      TendstoInDistribution (likelihood hb hT sample) atTop
        (fun f : Paths ↦ f + CubicGaussian.penalty T 12) (fun _ ↦ P) (Q : Measure Paths) := by
  let K := (good_eventually hb T).choose
  obtain ⟨hK,hk⟩ := (good_eventually hb T).choose_spec
  obtain ⟨Q,hQ,hm⟩ := centered_limit hb hT hK hk sample
  have hd : TendstoInMeasure P (fun n (_ : Ω) ↦ driftPath b hT K n)
      atTop (fun _ ↦ CubicGaussian.penalty T 12) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ drift_uniform hb hT hK hk)
  refine ⟨Q,hm,?_⟩
  apply (hQ.add_of_tendstoInMeasure_const hd (fun _ ↦ aemeasurable_const)).congr
  · intro n
    filter_upwards with ω
    ext s
    simp [likelihood,RateupCompactCusp.centeredPath,driftPath,bias,mean,K,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  · exact EventuallyEq.rfl

end
end Asymptotics.HuberTail
end
