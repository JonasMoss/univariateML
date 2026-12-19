module

public import Asymptotics.Families.HuberCoreRefit
public import Asymptotics.Families.HuberCoreLikelihood
public import Asymptotics.Families.HuberProfile
import all UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # Profiling location and effective scale at the Laplace face

Maximize the total Huber log likelihood at every squared cutoff and
subtract the best Laplace log likelihood on the same nuisance region.
Uniform stability of the gain applies to both optimizers.

## Deviations

Observations are standardized at Laplace truth. The width window is
bounded in cube-root units and the deterministic compact search regions
must eventually lie in a fixed root-n neighborhood of the truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open GB2Cubic (Window Paths step lo width width_bounds step_nonneg scaled_width)
open HuberProfile (Search)
noncomputable section

variable {T : ℝ}

/-- The second component of p is the effective Laplace scale. -/
def jointLog (T : ℝ) (n : ℕ) (x : ℕ → ℝ) (s : Window) (p : ℝ × ℝ) :=
  ∑ i ∈ Finset.range n, (-log 2 - log p.2 - |(x i - p.1)/p.2| +
    D T n s ((x i - p.1)/p.2))

theorem jointLog_sharp (T : ℝ) (n : ℕ) (x : ℕ → ℝ) (p : ℝ × ℝ) :
    jointLog T n x lo p =
      ∑ i ∈ Finset.range n, (-log 2 - log p.2 - |(x i - p.1)/p.2|) := by
  simp [jointLog,D]

theorem jointLog_smooth (n : ℕ) (x : ℕ → ℝ) (s : Window) {p : ℝ × ℝ} (hp : 0 < p.2)
    {ε : ℝ} (hε : 0 < ε) (he : ε ^ 2 = step n * width T s) :
    jointLog T n x s p =
      ∑ i ∈ Finset.range n, HuberRegular.logDensity (x i) (WithLp.toLp 2 ![p.1,p.2*ε,ε]) := by
  unfold jointLog D
  apply Finset.sum_congr rfl
  intro i _
  rw [← he,original_contrast hε]
  simp only [HuberRegular.logDensity,HuberRegular.z,
    Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,sub_zero]
  change _ + (-log (ε * UnivariateML.LocScaleHuber.normalizer ε) -
    UnivariateML.Huber.rho ε ((x i - p.1)/p.2/ε) - (-log 2 - |(x i - p.1)/p.2|)) =
    -log (p.2*ε * UnivariateML.LocScaleHuber.normalizer ε) -
    UnivariateML.Huber.rho ε ((x i - p.1)/(p.2*ε))
  rw [div_mul_eq_div_div, mul_assoc,log_mul hp.ne'
    (mul_pos hε (UnivariateML.LocScaleHuber.normalizer_pos hε)).ne']
  ring

theorem joint_D (hT : 0 < T) (n : ℕ) :
    Continuous (fun z : Window × ℝ ↦ D T n z.1 z.2) := by
  apply continuous_iff_continuousAt.mpr
  intro z
  have ht : Tendsto (fun y : Window × ℝ ↦ D T n y.1 y.2 - D T n y.1 z.2)
      (𝓝 z) (𝓝 0) := by
    have h := ((continuous_snd.tendsto z).sub_const z.2).abs
    simp only [sub_self,abs_zero] at h
    refine squeeze_zero_norm (fun y ↦ ?_) h
    simp only [Real.norm_eq_abs,D,contrast,sub_sub_sub_cancel_left]
    rw [abs_sub_comm]
    exact spatial (scaled_width hT n y.1) _ _
  simpa only [ContinuousAt,Function.comp_apply,sub_add_cancel,zero_add] using
    ht.add (((D_cont hT n z.2).comp continuous_fst).tendsto z)

private theorem compose_D {Y : Type*} [TopologicalSpace Y] {f : Window → ℝ → ℝ}
    (hf : Continuous (fun z : Window × ℝ ↦ f z.1 z.2)) {s : Y → Window} {z : Y → ℝ}
    (hs : Continuous s) (hz : Continuous z) :
    Continuous (fun y ↦ f (s y) (z y)) :=
  hf.comp (hs.prodMk hz)

private theorem joint_cont_aux {Y : Type*} [TopologicalSpace Y] (hT : 0 < T) (n : ℕ)
    {x : Y → ℕ → ℝ} {s : Y → Window} {p : Y → ℝ × ℝ}
    (hx : Continuous x) (hs : Continuous s) (hp : Continuous p) (hb : ∀ y, 0 < (p y).2) :
    Continuous (fun y ↦ jointLog T n (x y) (s y) (p y)) := by
  unfold jointLog
  apply continuous_finsetSum
  intro i _
  have hn (y) := (hb y).ne'
  have hz : Continuous (fun y ↦ (x y i - (p y).1)/(p y).2) :=
    (((continuous_apply i).comp hx).sub hp.fst).div hp.snd hn
  apply Continuous.add
  · apply Continuous.sub
    · exact continuous_const.sub (hp.snd.log hn)
    exact hz.abs
  exact compose_D (f := D T n) (joint_D hT n) hs hz

theorem joint_cont (hT : 0 < T) (n : ℕ) (K : Search) :
    Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ jointLog T n z.1 z.2.1 z.2.2) :=
  joint_cont_aux hT n continuous_fst continuous_snd.fst
    (continuous_subtype_val.comp continuous_snd.snd) (fun z ↦ K.pos _ z.2.2.property)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def profiled (hT : 0 < T) (sample : IIDSample P law) (K : ℕ → Search)
    (n : ℕ) (ω : Ω) : Paths :=
  HuberProfile.profile (K n) (jointLog T n) (joint_cont hT n (K n)) (fun i ↦ sample.obs i ω)

theorem profiled_meas (hT : 0 < T) (sample : IIDSample P law) (K : ℕ → Search) (n : ℕ) :
    AEMeasurable (profiled hT sample K n) P :=
  (HuberProfile.profile_meas (K n) (jointLog T n) (joint_cont hT n (K n))).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (sample.law i).aemeasurable)

theorem profile_error [IsProbabilityMeasure P] (hT : 0 < T) (sample : IIDSample P law)
    {K : ℕ → Search} (hK : HuberProfile.Local K) :
    TendstoInMeasure P (fun n ω ↦ profiled hT sample K n ω - likelihood hT sample n ω)
      atTop (fun _ ↦ 0) := by
  obtain ⟨R,hR,hk⟩ := hK
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (uniform_gain hT sample hR hε) (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hk] with n hn
  apply measure_mono
  intro ω hw
  by_contra he
  have h : dist (profiled hT sample K n ω) (likelihood hT sample n ω) < ε := by
    apply HuberProfile.profile_close
    intro p hp s
    rw [jointLog_sharp,jointLog,Finset.sum_add_distrib,add_sub_cancel_left]
    exact lt_of_not_ge fun h ↦ he ⟨_,_,_,(hn p hp).1,(hn p hp).2,
      ⟨scaled_width hT n s,mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg n)⟩,h⟩
  rw [dist_eq_norm] at h
  exact h.not_ge (by simpa only [mem_ofPred_eq,dist_zero_right] using hw)

end
end Asymptotics.HuberCore
end
