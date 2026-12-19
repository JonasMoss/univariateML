module

public import Asymptotics.Families.HuberCoreHalfLine
public import Asymptotics.Families.HuberCoreChoice
import all Asymptotics.Families.HuberCoreShellChart

set_option linter.style.header false

/-! # Matching unrestricted Huber winners to the core windows

For an entire window of cutoffs below one, every window trial is
a closure chart trial, with exactly the same likelihood. A global
winner in the window therefore optimizes the unrestricted profile.
Subtracting the best face value identifies the reported gain.

## Deviations

Standardized Laplace truth. The matching identity only requires that
the chart winner be inside the stated window.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open GB2Cubic (Field Window Paths cap cap_pos sectionPath section_continuous Solved
  width width_bounds width_surj step_cube step_pos step_nonneg step_limit outcome)

open HuberRegular (cut shape chartDomain chartLog)
open Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {s : IIDSample P law} {T M : ℝ} {n : ℕ} {ω : Ω}

def ab (q : V) := (q 0, exp (q 1))

def scaled (n : ℕ) (q : V) := cut (q 2) ^ 2 / GB2Cubic.step n

def FaceValue (s : IIDSample P law) (n : ℕ) (ω : Ω) (v : ℝ) :=
  ∃ q ∈ chartDomain, q 2 = 0 ∧ v = score s n ω q ∧
    ∀ p ∈ chartDomain, p 2 = 0 → score s n ω p ≤ v

def rowLog (s : IIDSample P law) (T : ℝ) (n : ℕ) (ω : Ω) :=
  jointLog T n (fun i ↦ s.obs i ω)

def prof (s : IIDSample P law) {T : ℝ} (hT : 0 < T) :=
  HuberWindow.curve s (L := jointLog T) (fun n ↦ joint_cont hT n _)

omit [IsProbabilityMeasure P] in
theorem row_eq {q : V} (hq : q ∈ chartDomain) (ht : q 2 < 1)
    (hc : cut (q 2) ≤ 1) {t : Window}
    (he : GB2Cubic.step n * width T t = cut (q 2) ^ 2) :
    rowLog s T n ω t (ab q) = score s n ω q := by
  unfold rowLog jointLog score sampleLogLikelihood
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [ab,D,log_exp,he,chart_log hq ht hc]

omit [IsProbabilityMeasure P] in
private theorem lift_trial (s : IIDSample P law) (n : ℕ) (ω : Ω)
    (hT : 0 < T) (hn : GB2Cubic.step n * T ≤ 1) (t : Window)
    (p : ℝ × ℝ) (hp : 0 < p.2) :
    ∃ q ∈ chartDomain, rowLog s T n ω t p = score s n ω q ∧ (t = GB2Cubic.lo → q 2 = 0) := by
  let a := sqrt (GB2Cubic.step n * width T t)
  have ha : a ∈ Icc (0:ℝ) 1 := ⟨sqrt_nonneg _,Real.sqrt_le_one.mpr
    ((mul_le_mul_of_nonneg_left (width_bounds hT t).2 (step_nonneg n)).trans hn)⟩
  have hs : shape a ∈ Ico (0:ℝ) 1 ∧ cut (shape a) = a := by
    rcases ha.1.eq_or_lt with h|h
    · rw [← h]; norm_num [shape,cut]
    exact ⟨⟨(HuberRegular.shape_mem h).1.le,(HuberRegular.shape_mem h).2⟩,
      HuberRegular.cut_shape h⟩
  let q : V := WithLp.toLp 2 ![p.1,log p.2,shape a]
  have hq : q ∈ chartDomain := ⟨hs.1.1,hs.1.2.le⟩
  have hc : cut (q 2) = a := hs.2
  refine ⟨q,hq,?_,?_⟩
  · have he : ab q = p := Prod.ext rfl (exp_log hp)
    rw [← he]
    exact row_eq hq hs.1.2 (hc.trans_le ha.2) (by rw [hc]; exact
      (Real.sq_sqrt (GB2Cubic.scaled_width hT n t)).symm)
  intro he
  change shape a = 0
  simp [a,he,shape]

omit [IsProbabilityMeasure P] in
theorem match_trial {q : V} (hw : Wins s n ω q) (hi : Within n M q) (hn : 0 < n)
    (hT : 0 < T) (hm : M ≤ T) (hs : GB2Cubic.step n * T ≤ 1) :
    ∃ t : Window, width T t = scaled n q ∧ rowLog s T n ω t (ab q) = score s n ω q ∧
      HuberWindow.Wins (rowLog s T n ω) (t,ab q) := by
  obtain ⟨ht,hc,_,_,hu⟩ := hi
  have h : scaled n q ∈ Icc 0 T :=
    ⟨div_nonneg (sq_nonneg _) (step_nonneg _),
      ((div_le_iff₀ (step_pos hn)).mpr (by rwa [mul_comm M])).trans hm⟩
  obtain ⟨t,he⟩ := width_surj hT h
  have he' : rowLog s T n ω t (ab q) = score s n ω q :=
    row_eq hw.1 ht hc (by rw [he,scaled,mul_div_cancel₀ _ (step_pos hn).ne'])
  refine ⟨t,he,he',exp_pos _,?_⟩
  intro u p hp
  obtain ⟨z,hz,hz',_⟩ := lift_trial s n ω hT hs u p hp
  exact hz'.trans_le ((hw.2 z hz).trans he'.ge)

omit [IsProbabilityMeasure P] in
theorem match_gain {q : V} {v : ℝ} (hw : Wins s n ω q) (hi : Within n M q) (hn : 0 < n)
    (hT : 0 < T) (hm : M ≤ T) (hs : GB2Cubic.step n * T ≤ 1)
    (hv : FaceValue s n ω v)
    (he : HuberWindow.Exact (rowLog s T n ω) (prof s hT n ω)) :
    ∃ t, IsMaxOn (prof s hT n ω) univ t ∧
      outcome T (prof s hT n ω) t = (scaled n q,score s n ω q - v) := by
  obtain ⟨t,ht,ht',h⟩ := match_trial hw hi hn hT hm hs
  obtain ⟨p,hp,hz,hv,hmax⟩ := hv
  have heq : rowLog s T n ω GB2Cubic.lo (ab p) = v := by
    rw [hv]
    exact row_eq hp (by rw [hz]; exact one_pos) (by simp [hz,cut]) (by simp [hz,cut])
  have hf : HuberWindow.Fits (rowLog s T n ω GB2Cubic.lo) (ab p) := by
    refine ⟨exp_pos _,fun a ha ↦ ?_⟩
    obtain ⟨r,hr,hr',hr₀⟩ := lift_trial s n ω hT hs GB2Cubic.lo a ha
    exact hr'.trans_le ((hmax r hr (hr₀ rfl)).trans heq.ge)
  have hg := he.2 t (ab q) _ ⟨h.1,h.2 t⟩ hf
  refine ⟨t,isMaxOn_iff.mpr fun u _ ↦ ?_,Prod.ext ht (hg.trans (congrArg₂ (· - ·) ht' heq))⟩
  obtain ⟨a,ha⟩ := he.1 u
  rw [he.2 u a _ ha hf,hg]
  exact sub_le_sub (h.2 u a ha.1) le_rfl

end
end Asymptotics.HuberCore
end
