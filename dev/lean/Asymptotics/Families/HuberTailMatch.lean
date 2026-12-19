module

public import Asymptotics.Families.HuberTailGlobalRates
public import Asymptotics.Families.HuberWindowFit
public import Asymptotics.Families.GB2CubicNested

set_option linter.style.header false

/-! # Correspondence of normal Huber windows and closure trials

Width zero represents the exact normal law. Every positive width
represents a finite cutoff and eventually all these cutoffs exceed
one. The chart then uses ordinary scale, including at the normal face.

## Deviations

The window is fixed and the identities are eventual in sample size.
The reference law is the standard normal.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberTail
noncomputable section

open scoped ENNReal
open HuberFaceScore Face
open HuberRegular (shape cut chartDomain)
open GB2Cubic (Window Paths lo width width_bounds width_lo width_surj cap cap_pos
  Field sectionPath outcome)
local notation "N" => gaussianReal 0 1
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b : ℕ → ℝ} {T : ℝ} {n : ℕ} {s : IIDSample P N} {ω : Ω}

def ab (q : V) := (q 0, exp (q 1))

def scaled (b : ℕ → ℝ) (n : ℕ) (q : V) :=
  if q 2 = 1 then 0 else exp (-(b n * (cut (q 2) - b n))/3)

def FaceValue (s : IIDSample P N) (n : ℕ) (ω : Ω) (v : ℝ) :=
  ∃ q ∈ chartDomain, q 2 = 1 ∧ v = score s n ω q ∧
    ∀ p ∈ chartDomain, p 2 = 1 → score s n ω p ≤ v

def rowLog (hb : Base b) (hT : 0 < T) (s : IIDSample P N) (n : ℕ) (ω : Ω) :=
  jointLog hb hT n (fun i ↦ s.obs i ω)

def prof (hb : Base b) (hT : 0 < T) (s : IIDSample P N) :=
  HuberWindow.curve s (L := jointLog hb hT) (fun n ↦ joint_cont hb hT n _)

def Ready (hb : Base b) (hT : 0 < T) (s : IIDSample P N) (n : ℕ) :=
  0 < b n ∧ ∀ t, 0 < width T t →
    1 ≤ cutoff (b n) (shift (width T t)) ∧ ∀ ω m σ,
      jointGain hb hT s n ω m σ t = sharpGain LocScale.Normal.loss s n ω m σ +
        ∑ i ∈ Finset.range n, gain (cutoff (b n) (shift (width T t))) ((s.obs i ω - m)/σ)

omit [IsProbabilityMeasure P] in
theorem ready (hb : Base b) (hT : 0 < T) (s : IIDSample P N) :
    ∀ᶠ n in atTop, Ready hb hT s n := by
  filter_upwards [(good_eventually hb T).choose_spec.2,refitted_eq hb hT s]
    with n hg hh
  refine ⟨hg.pos,fun t ht ↦ ⟨hg.cut _ ht (width_bounds hT t).2,?_⟩⟩
  intro ω m σ
  rw [jointGain,hh _ _ _ _ ht]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  congr 1
  ring

variable {hb : Base b} {hT : 0 < T}

omit [IsProbabilityMeasure P] in
theorem row_truth (hb : Base b) (hT : 0 < T) (s : IIDSample P N) (n : ℕ) (ω : Ω) :
    rowLog hb hT s n ω lo (0,1) = score s n ω truth := by
  unfold rowLog score sampleLogLikelihood
  rw [joint_sharp]
  simp [truth_log]

omit [IsProbabilityMeasure P] in
theorem row_face (hb : Base b) (hT : 0 < T) (s : IIDSample P N) (n : ℕ) (ω : Ω)
    {q : V} (hq : q 2 = 1) {t : Window} (ht : width T t = 0) :
    rowLog hb hT s n ω t (ab q) = score s n ω q := by
  suffices rowLog hb hT s n ω t (ab q) - score s n ω truth =
      score s n ω q - score s n ω truth by linarith only [this]
  rw [chart_gain_face s n ω hq,← row_truth hb hT]
  unfold rowLog ab
  rw [joint_diff hb hT,jointGain_zero hb hT s n ω _ _ ht]

omit [IsProbabilityMeasure P] in
theorem row_finite (hr : Ready hb hT s n) {q : V} (hq : q 2 ∈ Ioo (0 : ℝ) 1)
    {t : Window} (ht : 0 < width T t) (he : cut (q 2) = cutoff (b n) (shift (width T t))) :
    rowLog hb hT s n ω t (ab q) = score s n ω q := by
  suffices rowLog hb hT s n ω t (ab q) - score s n ω truth =
      score s n ω q - score s n ω truth by linarith only [this]
  rw [chart_gain s n ω hq ((hr.2 t ht).1.trans he.ge),← row_truth hb hT,he]
  unfold rowLog ab
  rw [joint_diff hb hT,(hr.2 t ht).2]

omit [IsProbabilityMeasure P] in
theorem lift_trial (hr : Ready hb hT s n) (ω : Ω) (t : Window)
    (p : ℝ × ℝ) (hp : 0 < p.2) :
    ∃ q ∈ chartDomain, rowLog hb hT s n ω t p = score s n ω q ∧ (t = lo → q 2 = 1) := by
  rcases (width_bounds hT t).1.eq_or_lt with h|h
  · let q : V := WithLp.toLp 2 ![p.1,log p.2,1]
    have he : ab q = p := Prod.ext rfl (exp_log hp)
    exact ⟨q,⟨zero_le_one,le_rfl⟩,he ▸ row_face hb hT s n ω (q := q) rfl h.symm,fun _ ↦ rfl⟩
  let a := cutoff (b n) (shift (width T t))
  have ha : 0 < a := one_pos.trans_le (hr.2 t h).1
  let q : V := WithLp.toLp 2 ![p.1,log p.2,shape a]
  have hs := HuberRegular.shape_mem ha
  have he : ab q = p := Prod.ext rfl (exp_log hp)
  refine ⟨q,⟨hs.1.le,hs.2.le⟩,?_,?_⟩
  · rw [← he]
    exact row_finite hr (q := q) hs h (HuberRegular.cut_shape ha)
  intro ht
  rw [ht,width_lo] at h
  exact (lt_irrefl _ h).elim


omit [IsProbabilityMeasure P] in
theorem match_trial {q : V} (hw : Wins s n ω q) (hi : Within b n (shift T) q)
    (hr : Ready hb hT s n) :
    ∃ t : Window, width T t = scaled b n q ∧ rowLog hb hT s n ω t (ab q) = score s n ω q ∧
      HuberWindow.Wins (rowLog hb hT s n ω) (t,ab q) := by
  have hx : ∃ t : Window, width T t = scaled b n q ∧
      rowLog hb hT s n ω t (ab q) = score s n ω q := by
    rcases hi with h|⟨hq,_,h⟩
    · exact ⟨lo,by simp [scaled,h],row_face hb hT s n ω h (width_lo T)⟩
    have he : scaled b n q = exp (-(b n * (cut (q 2) - b n))/3) := ite_eq_right hq.2.ne
    have ht : scaled b n q ∈ Icc 0 T := by
      rw [he]
      refine ⟨(exp_pos _).le,(le_log_iff_exp_le hT).mp ?_⟩
      unfold shift at h
      linarith
    obtain ⟨t,ht'⟩ := width_surj hT ht
    refine ⟨t,ht',row_finite hr hq (by rw [ht',he]; positivity) ?_⟩
    rw [ht',he,shift,log_exp,cutoff]
    have := hr.1
    field_simp
    ring
  obtain ⟨t,ht,he⟩ := hx
  refine ⟨t,ht,he,exp_pos _,?_⟩
  intro u p hp
  obtain ⟨z,hz,hz',_⟩ := lift_trial hr ω u p hp
  exact hz'.trans_le ((hw.2 z hz).trans he.ge)

omit [IsProbabilityMeasure P] in
theorem match_gain {q : V} {v : ℝ} (hw : Wins s n ω q) (hi : Within b n (shift T) q)
    (hr : Ready hb hT s n) (hv : FaceValue s n ω v)
    (he : HuberWindow.Exact (rowLog hb hT s n ω) (prof hb hT s n ω)) :
    ∃ t, IsMaxOn (prof hb hT s n ω) univ t ∧
      outcome T (prof hb hT s n ω) t = (scaled b n q,score s n ω q - v) := by
  obtain ⟨t,ht,ht',h⟩ := match_trial hw hi hr
  obtain ⟨p,hp,hz,hv,hmax⟩ := hv
  have heq : rowLog hb hT s n ω lo (ab p) = v :=
    (row_face hb hT s n ω hz (width_lo T)).trans hv.symm
  have hf : HuberWindow.Fits (rowLog hb hT s n ω lo) (ab p) := by
    refine ⟨exp_pos _,fun a ha ↦ ?_⟩
    obtain ⟨r,hr',he',hr₀⟩ := lift_trial hr ω lo a ha
    exact he'.trans_le ((hmax r hr' (hr₀ rfl)).trans heq.ge)
  have hg := he.2 t (ab q) _ ⟨h.1,h.2 t⟩ hf
  refine ⟨t,isMaxOn_iff.mpr fun u _ ↦ ?_,Prod.ext ht (hg.trans (congrArg₂ (· - ·) ht' heq))⟩
  obtain ⟨a,ha⟩ := he.1 u
  rw [he.2 u a _ ha hf,hg]
  exact sub_le_sub (h.2 u a ha.1) le_rfl

end
end Asymptotics.HuberTail
end
