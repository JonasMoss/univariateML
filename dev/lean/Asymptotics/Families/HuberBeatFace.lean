module

public import Asymptotics.Families.HuberFaceBarrier
public import Asymptotics.Families.HuberProfileFit
import all Asymptotics.LocScale.Normal

set_option linter.style.header false

/-! # A finite Huber cutoff beats the entire fitted face

A bounded nuisance search suffices to beat the unrestricted fitted
endpoint with probability tending to one. First bound the score. A
fixed box now captures every face fit competitive with truth. Profile
inside that box and use the strict positivity of the limiting gain.

## Deviations

Standardized truth and fixed cutoff window. The comparison is against
all location and scale choices at the true face. No localization of the
joint Huber maximizer is assumed or concluded.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberProfile
noncomputable section

open HuberFaceScore Face GB2Cubic

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ} {T : ℝ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ

def box (R : ℝ) (hR : 0 < R) (n : ℕ) : Search :=
  let r := min (R / sqrt n) (1/2)
  have hr : 0 ≤ r := by unfold r; positivity
  { region := Icc (-r) r ×ˢ Icc (1-r) (1+r)
    compact := isCompact_Icc.prod isCompact_Icc
    ne := ⟨(0,1), ⟨neg_nonpos.mpr hr, hr⟩, sub_le_self _ hr, le_add_of_nonneg_right hr⟩
    pos := fun p hp ↦ lt_of_lt_of_le
      (by have : r ≤ 1/2 := min_le_right _ _; linarith : 0 < 1-r) hp.2.1 }

theorem local_box (R : ℝ) (hR : 0 < R) : Local (box R hR) := by
  refine ⟨R,hR.le,.of_forall fun n p hp ↦ ?_⟩
  let r := min (R / sqrt n) (1/2)
  change p ∈ Icc (-r) r ×ˢ Icc (1-r) (1+r) at hp
  have h : r ≤ R / sqrt n := min_le_left _ _
  refine ⟨(abs_le.mpr hp.1).trans h,le_trans (abs_le.mpr ?_) h⟩
  constructor <;> linarith only [hp.2.1,hp.2.2]

/-- A finite trial strictly beats even an attained unrestricted face maximum. -/
def Beats (T : ℝ) (L : Window → ℝ × ℝ → ℝ) :=
  ∃ (t : Window) (p q : ℝ × ℝ), 0 < width T t ∧ 0 < p.2 ∧ 0 < q.2 ∧
    L lo q < L t p ∧ ∀ y : ℝ × ℝ, 0 < y.2 → L lo y ≤ L lo q

private theorem compare (hT : 0 < T) (K : Search)
    (L : (ℕ → ℝ) → Window → ℝ × ℝ → ℝ)
    (hc : Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ L z.1 z.2.1 z.2.2))
    (x : ℕ → ℝ) (hw : ¬ ∀ t, profile K L hc x t ≤ 0)
    (hmem : ∀ y : ℝ × ℝ, 0 < y.2 → L x lo (0,1) ≤ L x lo y → y ∈ K.region) :
    Beats T (L x) := by
  obtain ⟨t,h⟩ := not_forall.mp hw
  have ht' : 0 < width T t := by
    by_contra! h'
    have hh := (width_strict hT).injective
      (((width_bounds hT t).1.antisymm h').symm.trans (width_lo T).symm)
    exact h (by rw [hh,profile_lo])
  obtain ⟨p,hp,ep,_⟩ := attained K L hc x t
  obtain ⟨q,hq,eq,mq⟩ := attained K L hc x lo
  refine ⟨t,p,q,ht',K.pos _ hp,K.pos _ hq,?_,?_⟩
  · change ¬ maximum K L x t - maximum K L x lo ≤ 0 at h
    rw [ep,eq] at h
    exact sub_pos.mp (lt_of_not_ge h)
  intro y hy
  rcases le_total (L x lo (0,1)) (L x lo y) with h|h
  · exact mq y (hmem y hy h)
  exact h.trans (mq _ (hmem (0,1) one_pos le_rfl))

private theorem of_failure {D : ℕ → Ω → Prop}
    (h : Tendsto (fun n ↦ P {ω | D n ω}) atTop (𝓝 0)) :
    ∀ᶠ i in highProbability P, ¬ D i.1 i.2 := by
  rw [highProbability_iff]
  simp only [not_not]
  exact h

theorem beats [IsProbabilityMeasure P] (hT : 0 < T)
    (s : IIDSample P ν) {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g)
    {J : Mat} (hJ : Dominates J) {Z : ℕ → Ω → V} (hz : BoundedInProbability P Z)
    (lan : ∀ R : ℝ, 0 ≤ R → Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ,
      |m| ≤ R / sqrt n ∧ |σ-1| ≤ R / sqrt n ∧
      1 ≤ |sharpGain g s n ω m σ - quadratic J (Z n ω) (localParam n m σ)|})
      atTop (𝓝 0))
    (L : ℕ → (ℕ → ℝ) → Window → ℝ × ℝ → ℝ)
    (hc : ∀ n (K : Search), Continuous
      (fun z : (ℕ → ℝ) × Window × K.region ↦ L n z.1 z.2.1 z.2.2))
    (he : ∀ n ω (p : ℝ × ℝ), L n (fun i ↦ s.obs i ω) lo p -
      L n (fun i ↦ s.obs i ω) lo (0,1) = sharpGain g s n ω p.1 p.2)
    (hp : ∀ K : ℕ → Search, Local K → Tendsto (fun n ↦ P {ω | ∀ t,
      profile (K n) (L n) (hc n (K n)) (fun i ↦ s.obs i ω) t ≤ 0}) atTop (𝓝 0)) :
    ∀ᶠ i in highProbability P, Beats T (L i.1 (fun k ↦ s.obs k i.2)) := by
  refine highProbability_of_bounded hz ?_
  intro B hb
  let R := 2*B+2
  have hr : 0 < R := by unfold R; positivity
  let K := box R hr
  have ht : Tendsto (fun n : ℕ ↦ R / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hu := of_failure (P := P) (D := fun n ω ↦ ∃ m σ : ℝ,
      |m| ≤ R / sqrt n ∧ |σ-1| ≤ R / sqrt n ∧
      1 ≤ |sharpGain g s n ω m σ - quadratic J (Z n ω) (localParam n m σ)|) (lan R hr.le)
  have hw := of_failure (P := P) (D := fun n ω ↦ ∀ t,
      profile (K n) (L n) (hc n (K n)) (fun j ↦ s.obs j ω) t ≤ 0) (hp K (local_box R hr))
  filter_upwards [hu,hw,highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    highProbability_atTop P (ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/2)))]
    with i hi hw hn hs hB
  let x := fun j ↦ s.obs j i.2
  refine compare hT (K i.1) (L i.1) (hc i.1 (K i.1)) x hw ?_
  intro y hy h
  have hgain : 0 ≤ sharpGain g s i.1 i.2 y.1 y.2 := by
    rw [← he i.1 i.2 y]; exact sub_nonneg.mpr h
  have hy' := outside hg s hJ hb hB hn i.2 hi hy hgain
  change y ∈ Icc (-(min (R / sqrt i.1) (1/2))) (min (R / sqrt i.1) (1/2)) ×ˢ
    Icc (1-min (R / sqrt i.1) (1/2)) (1+min (R / sqrt i.1) (1/2))
  rw [min_eq_left hs.le]
  refine ⟨abs_le.mp hy'.1,?_⟩
  unfold R
  constructor <;> linarith only [(abs_le.mp hy'.2).1,(abs_le.mp hy'.2).2]

end
end Asymptotics.HuberProfile

namespace Asymptotics.HuberCore
open HuberProfile HuberFaceScore Face LeftHuberLaplaceMoments
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {T : ℝ}
attribute [local instance] LeftHuberLaplaceMoments.probability

theorem beat_fitted_face (hT : 0 < T)
    (s : IIDSample P law) :
    Tendsto (fun n ↦ P {ω | ¬ Beats T (jointLog T n (fun i ↦ s.obs i ω))})
      atTop (𝓝 0) := by
  refine (highProbability_iff (P := P) (Q := fun i ↦ Beats T (jointLog T i.1
    (fun k ↦ s.obs k i.2)))).mp ?_
  refine beats hT s NonSmooth.Laplace.convex_loss laplace_dominates
    (boundedInProbability_of_limit (laplaceMoments.clt s))
    (fun _ hr ↦ laplaceLAN s hr one_pos) (jointLog T) (joint_cont hT) ?_ ?_
  · intro n ω p
    rw [jointLog_sharp,jointLog_sharp,← Finset.sum_sub_distrib]
    unfold sharpGain
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp only [NonSmooth.Laplace.loss,log_one,sub_zero,div_one]
    ring
  intro K hk
  obtain ⟨_,_,_,_,h,_⟩ := profiled_limit hT s hk
  exact h

end Asymptotics.HuberCore

namespace Asymptotics.HuberTail
open HuberProfile HuberFaceScore Face LocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {T : ℝ}
variable {b : ℕ → ℝ}

theorem beat_fitted_face (hb : Base b) (hT : 0 < T)
    (s : IIDSample P (gaussianReal 0 1)) :
    Tendsto (fun n ↦ P {ω | ¬ Beats T (jointLog hb hT n (fun i ↦ s.obs i ω))})
      atTop (𝓝 0) := by
  refine (highProbability_iff (P := P) (Q := fun i ↦ Beats T (jointLog hb hT i.1
    (fun k ↦ s.obs k i.2)))).mp ?_
  refine beats hT s Normal.convex_loss normal_dominates
    (boundedInProbability_of_limit (normalMoments.clt s))
    (fun _ hr ↦ normalLAN s hr one_pos) (jointLog hb hT) (joint_cont hb hT) ?_ ?_
  · intro n ω p
    rw [joint_sharp hb hT,joint_sharp hb hT,← Finset.sum_sub_distrib]
    unfold sharpGain
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp only [Normal.loss,log_one,sub_zero,div_one]
    ring
  intro K hk
  obtain ⟨_,_,_,_,h,_⟩ := profiled_limit hb hT s hk
  exact h

end Asymptotics.HuberTail

end
