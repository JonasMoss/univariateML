module

public import Asymptotics.Families.GB2NormalLAN
public import Asymptotics.Families.NormalFaceFit

set_option linter.style.header false

/-! # The fitted lognormal baseline for the GB2 comparison

On the normal slice the criterion is exactly the ordinary log likelihood
for log observations. Its maximum uses the empirical mean and standard
deviation. Both coordinates lie in every fixed neighborhood of truth
with probability tending to one.

## Deviations

The definitions are total even for degenerate samples. The attainment
statement uses the event of positive empirical variance.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

def data (s : IIDSample P N) (n : ℕ) (w : Ω) (i : Fin n) := s.obs i w

def normalTrial (s : IIDSample P N) (n : ℕ) (w : Ω) : Chart :=
  let m := moments s n w
  (√(n:ℝ)*m 1, √(n:ℝ)*log (√(m 2 - m 1^2)), 0, 0)

def baseline (s : IIDSample P N) (n : ℕ) (w : Ω) :=
  criterion logDensity s n w (normalTrial s n w)

theorem normal_slice (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (w : Ω) (u v : ℝ) :
    let r := √(n:ℝ)
    let y := data s n w
    criterion logDensity s n w (u,v,0,0) =
      2*(n:ℝ)*(NormalFaceFit.normal y (u/r) (exp (v/r)) - NormalFaceFit.normal y 0 1) := by
  intro r y
  let K := -log (2*π)/2
  have H (m S : ℝ) : (∑ i ∈ Finset.range n, logDensity m S 0 0 (s.obs i w)) =
      (n:ℝ)*(K + NormalFaceFit.normal y m S) := by
    rw [← Fin.sum_univ_eq_sum_range (fun i ↦ logDensity m S 0 0 (s.obs i w)),
      ← NormalFaceFit.average hn y m S K,mul_div_cancel₀ _ (by positivity : (n:ℝ) ≠ 0)]
    simp [logDensity,standardLog,K,y,data]
  simp only [criterion,zero_div,Finset.sum_sub_distrib,H]
  unfold r
  ring

theorem baseline_max (s : IIDSample P N) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hv : 0 < moments s n w 2 - (moments s n w 1) ^ 2) (u v : ℝ) :
    criterion logDensity s n w (u,v,0,0) ≤ baseline s n w := by
  let y := data s n w
  let m := moments s n w
  let S := √(m 2 - m 1^2)
  have h1 : m 1 = NormalFaceFit.first y := by
    simpa [m,moments,empiricalMean,Finset.sum_apply,powers,NormalFaceFit.first,y,data,
      div_eq_mul_inv,mul_comm] using congrArg (fun t : ℝ ↦ t / (n:ℝ))
        (Fin.sum_univ_eq_sum_range (fun j ↦ s.obs j w) n).symm
  have h2 : m 2 = NormalFaceFit.second y := by
    simpa [m,moments,empiricalMean,Finset.sum_apply,powers,NormalFaceFit.second,y,data,
      div_eq_mul_inv,mul_comm] using congrArg (fun t : ℝ ↦ t / (n:ℝ))
        (Fin.sum_univ_eq_sum_range (fun j ↦ s.obs j w ^ 2) n).symm
  have hS : 0 < S := sqrt_pos.mpr hv
  have hs : S^2 = NormalFaceFit.second y - m 1^2 := by
    rw [← h2]; exact sq_sqrt hv.le
  have hr : 0 < √(n:ℝ) := by positivity
  have A := NormalFaceFit.loss (m := u/√(n:ℝ)) (Or.inl h1) hS hs (exp_pos (v/√(n:ℝ)))
  have B := sub_nonpos.mp (A.trans (div_nonpos_of_nonpos_of_nonneg
    (neg_nonpos.mpr (by positivity)) (by positivity)))
  change _ ≤ criterion logDensity s n w (√(n:ℝ)*m 1,√(n:ℝ)*log S,0,0)
  rw [normal_slice s hn,normal_slice s hn,mul_div_cancel_left₀ _ hr.ne',
    mul_div_cancel_left₀ _ hr.ne',exp_log hS]
  exact mul_le_mul_of_nonneg_left (sub_le_sub_right B _) (by positivity)

theorem baseline_event [IsProbabilityMeasure P] (s : IIDSample P N) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P,
      ‖normalTrial s i.1 i.2‖ < δ * √(i.1:ℝ) ∧
      ∀ u v : ℝ, criterion logDensity s i.1 i.2 (u,v,0,0) ≤ baseline s i.1 i.2 := by
  have hm := moments_limit s
  have h1 : Tendsto (fun i : ℕ × Ω ↦ moments s i.1 i.2 1) (highProbability P) (𝓝 0) :=
    tendsto_pi_nhds.mp hm 1
  have h2 : Tendsto (fun i : ℕ × Ω ↦ moments s i.1 i.2 2) (highProbability P) (𝓝 1) :=
    tendsto_pi_nhds.mp hm 2
  have hv := h2.sub (h1.pow 2)
  rw [show (1:ℝ)-0^2 = 1 by norm_num] at hv
  have hs := hv.sqrt.log (by simp)
  rw [sqrt_one,log_one] at hs
  filter_upwards [h1.abs.eventually (gt_mem_nhds (by simpa using hd : |(0:ℝ)| < δ)),
    hs.abs.eventually (gt_mem_nhds (by simpa using hd : |(0:ℝ)| < δ)),
    hv.eventually (lt_mem_nhds one_pos),highProbability_atTop P (eventually_gt_atTop (0:ℕ))]
      with i hi hj hk hn
  refine ⟨?_,baseline_max s hn i.2 hk⟩
  have hr : 0 < √(i.1:ℝ) := by positivity
  simp only [normalTrial,Prod.norm_def,Real.norm_eq_abs,abs_mul,abs_of_pos hr,max_lt_iff,
    abs_zero]
  rw [mul_comm δ]
  exact ⟨mul_lt_mul_of_pos_left hi hr,mul_lt_mul_of_pos_left hj hr,by positivity,by positivity⟩

end
end Asymptotics.GB2Normal
end
