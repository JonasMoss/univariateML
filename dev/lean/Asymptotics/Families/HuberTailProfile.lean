module

public import Asymptotics.Families.HuberProfile
public import Asymptotics.Families.HuberTailRefit
import all UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # Profiling the Huber tail likelihood against the fitted normal

Maximize the total likelihood at each cutoff and subtract the maximum
of the normal likelihood on the same location and scale region. The
resulting curve differs uniformly from the fixed-nuisance gain by a
term vanishing in probability.

## Deviations

Standard normal truth, a fixed lower shift and deterministic compact
nuisance regions within a bounded root-n neighborhood. The region may
depend on sample size. Inactive initial rows use the normal likelihood.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open GB2Cubic (Window Paths width width_lo width_continuous lo)
open HuberProfile (Search)
noncomputable section

variable {b : ℕ → ℝ} {T : ℝ}
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem raw_joint {a : ℝ} (ha : 0 < a) :
    Continuous (fun z : ℝ × ℝ ↦ raw a z.1 z.2) := by
  apply continuous_iff_continuousAt.mpr
  intro z
  by_cases hu : 0 < z.1
  · have hc : ContinuousAt (fun w : ℝ × ℝ ↦
        LeftHuberNormalMoments.bump (cutoff a (shift w.1)) w.2) z := by
      unfold LeftHuberNormalMoments.bump cutoff shift
      fun_prop (disch := exact hu.ne')
    refine hc.congr ?_
    filter_upwards [(continuous_fst.tendsto z).eventually (lt_mem_nhds hu)] with w hw
    simp [raw,hw]
  have hδ : z.1 < exp (-(a*(|z.2|-a))/3) := (le_of_not_gt hu).trans_lt (exp_pos _)
  have hd : Continuous (fun w : ℝ × ℝ ↦ exp (-(a*(|w.2|-a))/3)) := by fun_prop
  refine (continuousAt_const (y := (0:ℝ))).congr ?_
  filter_upwards [(continuous_fst.tendsto z).eventually_lt (hd.tendsto z) hδ] with w hw
  by_cases hp : 0 < w.1
  · have hh := (log_lt_iff_lt_exp hp).mpr hw
    have hz : |w.2| ≤ cutoff a (shift w.1) := by
      unfold cutoff shift
      rw [← sub_le_iff_le_add',le_div_iff₀ ha]
      linarith
    simp [raw,hp,LeftHuberNormalMoments.bump,max_eq_right (sub_nonpos.mpr hz)]
  simp [raw,hp]

theorem row_joint (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) :
    Continuous (fun z : Window × ℝ ↦ row b T K n z.1 z.2) := by
  by_cases h : Good (b n) T n K
  · simp only [row,ite_eq_left h]
    exact (raw_joint h.pos).comp (((width_continuous T).comp continuous_fst).prodMk continuous_snd)
  simp only [row,ite_eq_right h]
  exact continuous_const

/-- Total log likelihood, including the Gaussian normalizing constant. -/
def jointLog (hb : Base b) (_hT : 0 < T) (n : ℕ) (x : ℕ → ℝ) (s : Window) (p : ℝ × ℝ) :=
  let K := (good_eventually hb T).choose
  ∑ i ∈ Finset.range n,
    (-log p.2 - log (sqrt (2*π)) - ((x i - p.1)/p.2)^2/2 +
      (row b T K n s ((x i - p.1)/p.2) - log (mass b T K n s)))

theorem joint_cont (hb : Base b) (hT : 0 < T) (n : ℕ) (K : Search) :
    Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ jointLog hb hT n z.1 z.2.1 z.2.2) := by
  let M := (good_eventually hb T).choose
  have hp (z : (ℕ → ℝ) × Window × K.region) : 0 < z.2.2.val.2 := K.pos _ z.2.2.property
  apply continuous_finsetSum
  intro i _
  have hr : Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦
      (z.1 i - z.2.2.val.1)/z.2.2.val.2) := by fun_prop (disch := exact fun z ↦ (hp z).ne')
  have hσ : Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ z.2.2.val.2) := by fun_prop
  have hs : Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ z.2.1) := by fun_prop
  have hm := (mass_cont hT b M n).log fun s ↦ (mass_pos hT b M n s).ne'
  exact ((((hσ.log (fun z ↦ (hp z).ne')).neg.sub continuous_const).sub
    ((hr.pow 2).div_const 2)).add
    (((row_joint b T M n).comp (hs.prodMk hr)).sub (hm.comp hs)))

theorem joint_sharp (hb : Base b) (hT : 0 < T) (n : ℕ) (x : ℕ → ℝ) (p : ℝ × ℝ) :
    jointLog hb hT n x lo p =
      ∑ i ∈ Finset.range n, (-log p.2 - log (sqrt (2*π)) - ((x i - p.1)/p.2)^2/2) := by
  simp [jointLog,mass,row_zero (width_lo T)]

open UnivariateML.LocScaleHuber LeftHuberNormalExperiment in
/-- All positive widths eventually give the ordinary normalized Huber
likelihood at their moving finite cutoff, for every admissible pair. -/
theorem joint_finite (hb : Base b) (hT : 0 < T) :
    ∀ᶠ n in atTop, ∀ (x : ℕ → ℝ) (p : ℝ × ℝ) (s : Window), 0 < p.2 → 0 < width T s →
      jointLog hb hT n x s p =
        logLikelihood (fun i : Fin n ↦ x i) (cutoff (b n) (shift (width T s))) p.1 p.2 := by
  filter_upwards [(good_eventually hb T).choose_spec.2] with n hg x p s hp hs
  let c := cutoff (b n) (shift (width T s))
  have hc := hg.cut _ hs (GB2Cubic.width_bounds hT s).2
  have hc' : 0 < c := zero_lt_one.trans_le hc
  have hm : mass b T (good_eventually hb T).choose n s = normalizer c / sqrt (2*π) := by
    rw [mass,row_eq hT hg hs,level,max_eq_right hc]
    exact normalizer_identity hc'
  have hπ : 0 < sqrt (2*π) := by positivity
  simp only [jointLog,hm,row_eq hT hg hs,level,max_eq_right hc,logLikelihood,Finset.sum_range]
  apply Finset.sum_congr rfl
  intro i _
  rw [loss_identity hc',log_div (normalizer_pos hc').ne' hπ.ne',
    log_mul hp.ne' (normalizer_pos hc').ne']
  unfold c
  ring

theorem joint_gain (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) (n : ℕ)
    (ω : Ω) (p : ℝ × ℝ) (s : Window) :
    jointLog hb hT n (fun i ↦ sample.obs i ω) s p -
      jointLog hb hT n (fun i ↦ sample.obs i ω) lo p =
        refitted hb hT sample n ω (1/p.2) (-p.1/p.2) s := by
  rw [joint_sharp]
  simp only [jointLog,Finset.sum_add_distrib,add_sub_cancel_left,refitted,ContinuousMap.coe_mk]
  apply Finset.sum_congr rfl
  intro i _
  rw [show (sample.obs i ω - p.1) / p.2 = 1 / p.2 * sample.obs i ω + -p.1 / p.2 by ring]

def profiled (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (K : ℕ → Search) (n : ℕ) (ω : Ω) : Paths :=
  HuberProfile.profile (K n) (jointLog hb hT n) (joint_cont hb hT n (K n))
    (fun i ↦ sample.obs i ω)

theorem profiled_meas (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (K : ℕ → Search) (n : ℕ) : AEMeasurable (profiled hb hT sample K n) P :=
  (HuberProfile.profile_meas (K n) _ (joint_cont hb hT n (K n))).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (sample.law i).aemeasurable)

variable [IsProbabilityMeasure P]

theorem profile_error (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    {K : ℕ → Search} (hK : HuberProfile.Local K) :
    TendstoInMeasure P (fun n ω ↦ profiled hb hT sample K n ω - likelihood hb hT sample n ω)
      atTop (fun _ ↦ 0) := by
  obtain ⟨R,hR,hk⟩ := hK
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have h := tendstoInMeasure_iff_norm.mp
    (refitBound_limit hb (shift T) (show 0 ≤ 2*R by positivity) sample) ε hε
  simp only [sub_zero] at h ⊢
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hk,refitted_locScale_uniform hb hT hR sample] with n hn hu
  apply measure_mono
  intro ω hw
  change ε ≤ ‖profiled hb hT sample K n ω - likelihood hb hT sample n ω‖ at hw
  rw [← dist_eq_norm] at hw
  change ε ≤ ‖refitBound b (shift T) (2*R) sample n ω‖
  apply le_of_not_gt
  intro he
  apply hw.not_gt
  apply HuberProfile.profile_close
  intro p hp s
  rw [joint_gain]
  have hh := hu ω p.1 p.2 (hn p hp).1 (hn p hp).2
  have hl := hh.trans_lt ((le_abs_self _).trans_lt he)
  rw [← dist_eq_norm] at hl
  rw [← Real.dist_eq]
  exact (ContinuousMap.dist_lt_iff hε).mp hl s

end
end Asymptotics.HuberTail
end
