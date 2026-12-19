module

public import Asymptotics.Families.GB2CubicSectionLimit

set_option linter.style.header false

/-! # Capturing global GB2 winners on compact profile windows

A single bound for all competitive trials captures the fitted sharp
benchmark as well as any global maximizer. It suffices for a window
winner to reproduce the global report, even when there are ties.

## Deviations

The benchmark is defined on a fixed compact neighbourhood to give a
measurable value on every sample. It agrees with the unrestricted
sharp maximum with probability tending to one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {A B M : ℝ}

private theorem domain_ball {q : Triple} (hn : ‖q - center‖ ≤ 1 / 2) : q ∈ fixedRateDomain := by
  have h (i) := (PiLp.norm_apply_le (q - center) i).trans hn
  have h₁ : |q 1-1| ≤ 1 / 2 := by simpa [center] using h 1
  have h₂ : |q 2-1| ≤ 1 / 2 := by simpa [center] using h 2
  exact ⟨by linarith [(abs_le.mp h₁).1],by linarith [(abs_le.mp h₂).1]⟩

def box (hA : 0 < A) (hB : 0 < B) {r : ℝ} (hr : 0 ≤ r) : Search where
  region := regular A B '' Metric.closedBall center (min r (1 / 2))
  compact := (isCompact_closedBall _ _).image (by unfold regular; fun_prop)
  ne := ⟨_,center,Metric.mem_closedBall_self (le_min hr (by norm_num)),rfl⟩
  pos := by
    rintro _ ⟨q,hq,rfl⟩
    rw [Metric.mem_closedBall,dist_eq_norm,le_min_iff] at hq
    exact ⟨mul_pos hA (domain_ball hq.2).1,mul_pos hB (domain_ball hq.2).2⟩

def boxes (hA : 0 < A) (hB : 0 < B) (hM : 0 < M) (n : ℕ) :=
  box hA hB (r := M / sqrt (n : ℝ)) (by positivity)

theorem box_local (hA : 0 < A) (hB : 0 < B) (hM : 0 < M) {T : ℝ} (hT : 0 < T) :
    LocalSearch (boxes hA hB hM) A B T := by
  apply local_of_rootN hT (M := (A+B+1)*M) (by positivity)
  filter_upwards with n
  rintro _ ⟨q,hq,rfl⟩
  rw [Metric.mem_closedBall,dist_eq_norm,le_min_iff] at hq
  exact nearby_regular hA hB hq.1

def baseline (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) :=
  maximum (box hA hB zero_le_one) n (data s ω) 0

theorem baseline_meas (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) (n : ℕ) :
    AEMeasurable (baseline hA hB s n) P :=
  (maximum_cont (box hA hB zero_le_one) n continuous_id continuous_const
    (fun _ ↦ le_refl 0)).measurable.comp_aemeasurable
      (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable)

private theorem sharp_max (hA : 0 < A) (hB : 0 < B) {s : IIDSample P (law A B)}
    {n : ℕ} {ω : Ω} {r : ℝ} (hr : 0 ≤ r)
    (hc : ∀ z ∈ competitors s 0 n ω, ‖z.1 - center‖ ≤ min r (1 / 2)) :
    ∃ q ∈ fixedRateDomain, maximum (box hA hB hr) n (data s ω) 0 =
      jointLog n (data s ω) 0 (regular A B q) ∧ ∀ w ∈ fixedRateDomain,
      jointLog n (data s ω) 0 (regular A B w) ≤ maximum (box hA hB hr) n (data s ω) 0 := by
  obtain ⟨_,⟨q,hq,rfl⟩,he,hm⟩ := attained (box hA hB hr) n (data s ω) le_rfl
  rw [Metric.mem_closedBall,dist_eq_norm,le_min_iff] at hq
  refine ⟨q,domain_ball hq.2,he,?_⟩
  intro w hw
  rw [he]
  rcases le_total (jointLog n (data s ω) 0 (regular A B w))
      (jointLog n (data s ω) 0 (0,A,B)) with h|h
  · rw [← regular_center] at h
    exact h.trans (hm _ ⟨center,Metric.mem_closedBall_self (le_min hr (by norm_num)),rfl⟩)
  exact hm _ ⟨w,Metric.mem_closedBall.mpr (by
    rw [dist_eq_norm]
    exact hc (w,0) ⟨hw,le_rfl,by simpa using h⟩),rfl⟩

theorem baseline_global [IsProbabilityMeasure P] (hA : 0 < A) (hB : 0 < B)
    (s : IIDSample P (law A B)) :
    ∀ᶠ i in highProbability P, ∃ q ∈ fixedRateDomain, baseline hA hB s i.1 i.2 =
      jointLog i.1 (data s i.2) 0 (regular A B q) ∧ ∀ w ∈ fixedRateDomain,
      jointLog i.1 (data s i.2) 0 (regular A B w) ≤ baseline hA hB s i.1 i.2 := by
  filter_upwards [confinement hA hB s 0 (show (0:ℝ) < 1/4 by norm_num)] with i hi
  apply sharp_max hA hB zero_le_one (s := s)
  intro z hz
  have h := hi z hz
  unfold energy at h
  rw [min_eq_right (by norm_num : (1:ℝ)/2 ≤ 1)]
  nlinarith only [h,pow_nonneg hz.2.1 3]

theorem winning_on_box (hA : 0 < A) (hB : 0 < B) (hM : 0 < M)
    {s : IIDSample P (law A B)} {n j : ℕ} {ω : Ω} {z : Triple × ℝ}
    (hn : 0 < n) (hr : M / sqrt (n : ℝ) ≤ 1 / 2) (hj : M ≤ cap j) (hz : Global s n ω z)
    (hc : ∀ y ∈ competitors s 0 n ω,
      ‖y.1 - center‖ ≤ M / sqrt (n : ℝ) ∧ y.2 ≤ step n * M) :
    ∃ p, IsMaxOn (refit s (cap_pos j) (boxes hA hB hM) n ω) univ p ∧
      outcome (cap j) (refit s (cap_pos j) (boxes hA hB hM) n ω) p =
        (z.2/step n,jointLog n (data s ω) z.2 (regular A B z.1) - baseline hA hB s n ω) := by
  let K := boxes hA hB hM n
  have he : maximum K n (data s ω) 0 = baseline hA hB s n ω := by
    obtain ⟨q,hq,eq,bq⟩ := sharp_max hA hB (s := s) (n := n) (ω := ω)
      (r := M / sqrt (n : ℝ)) (by positivity) (fun y hy ↦ le_min (hc y hy).1 ((hc y hy).1.trans hr))
    obtain ⟨w,hw,ew,bw⟩ := sharp_max hA hB (s := s) (n := n) (ω := ω) zero_le_one
      (fun y hy ↦ (hc y hy).1.trans (hr.trans (by norm_num)))
    exact le_antisymm (eq.le.trans (bw q hq)) (ew.le.trans (bq w hw))
  obtain ⟨hu,hv⟩ := hc z (hz.competes hA hB)
  obtain ⟨p,hp⟩ := width_surj (cap_pos j) (u := z.2/step n)
    ⟨div_nonneg hz.2.1 (step_nonneg _),(div_le_iff₀ (step_pos hn)).mpr
      (by rw [mul_comm]; exact hv.trans (mul_le_mul_of_nonneg_left hj (step_nonneg _)))⟩
  have hup (t : ℝ) (ht : 0 ≤ t) :
      maximum K n (data s ω) t ≤ jointLog n (data s ω) z.2 (regular A B z.1) := by
    obtain ⟨_,⟨q,hq,rfl⟩,eq,_⟩ := attained K n (data s ω) ht
    rw [Metric.mem_closedBall,dist_eq_norm,le_min_iff] at hq
    exact eq.le.trans (hz.compare hA hB (domain_ball hq.2) ht)
  have hm : maximum K n (data s ω) (step n * width (cap j) p) =
      jointLog n (data s ω) z.2 (regular A B z.1) := by
    rw [hp,mul_div_cancel₀ _ (step_pos hn).ne']
    refine le_antisymm (hup _ hz.2.1) ?_
    obtain ⟨_,_,eq,b⟩ := attained K n (data s ω) hz.2.1
    rw [eq]
    exact b _ ⟨z.1,Metric.mem_closedBall.mpr (by
      rw [dist_eq_norm]; exact le_min hu (hu.trans hr)),rfl⟩
  refine ⟨p,?_,Prod.ext hp (congrArg₂ (· - ·) hm he)⟩
  intro t _
  exact sub_le_sub (hup _ (scaled_width (cap_pos j) n t) |>.trans hm.ge) le_rfl

end
end Asymptotics.GB2Cubic
end
