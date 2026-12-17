module

public import Asymptotics.Families.Supp3BhattVarianceChart
public import Asymptotics.Families.NormalFaceFit
public import Asymptotics.Families.EMGNormalSampleDefs
import all Asymptotics.Families.Supp3BhattVarianceChart
import all UnivariateML.Family.SkewLSBhatt
import all UnivariateML.Family.LocScaleBhatt

set_option linter.style.header false

/-! # Localization in total mean, total SD and Gaussian-relative width

The global separation theorem acts on physical parameters, including the
normal member. Continuity of the change of coordinates confines every
competitive trial in the variance-matched chart at once. Both the fitted
mean and the zero-mean slice inherit the same event.

## Deviations

Use standard normal observations. The exterior estimate here concerns
positive Gaussian scales. The uniform face is treated by a separate
comparison.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.BhattNormalChart
open Bhatt Supp3BhattVarianceChart
open EMGNormalSample (avg)
open UnivariateML.SkewLSGaussian (phi_formula)

variable {n : ℕ} {x : Fin n → ℝ} {m s : ℝ}

noncomputable def criterion (x : Fin n → ℝ) (p : Param) :=
  avg (fun i ↦ fitLog (x i) p) + log (2*π)/2

theorem width_zero : width 0 = 0 := by simp [width]

theorem chart_mem (m : ℝ) {s t : ℝ} (hs : 0 < s) (ht : 0 < t) (_ht1 : t < 1) :
    (s*width t,m,s*scale t) ∈ fitDomain ∧ 0 < s*width t := by
  have hw := mul_pos hs (mul_pos ht (scale_pos t))
  exact ⟨⟨hw.le,mul_pos hs (scale_pos t)⟩,hw⟩

theorem normal (hn : 0 < n) (hs : 0 < s) :
    criterion x (0,m,s) = NormalFaceFit.normal x m s := by
  have he (y : ℝ) :
      fitLog y (0,m,s) = -log (2*π)/2 - ((y-m)/s)^2/2 - log s := by
    rw [fitLog, BhattNormalContrast.normal_member, phi_formula, log_div (by positivity) hs.ne',
      log_mul (by positivity) (exp_pos _).ne', log_exp, one_div, log_inv, log_sqrt (by positivity)]
    ring
  unfold criterion avg
  simp_rw [he]
  rw [NormalFaceFit.average hn]
  ring

private noncomputable def ratio (p : Param) := p.1 / p.2.2
private noncomputable def total (p : Param) := p.2.2 / scale (ratio p)

private theorem recover {p : Param} (hp : p ∈ fitDomain) :
    0 < total p ∧ 0 ≤ ratio p ∧
    p = (total p * width (ratio p), p.2.1, total p * scale (ratio p)) := by
  have h := (scale_pos (ratio p)).ne'
  refine ⟨div_pos hp.2 (scale_pos _), div_nonneg hp.1 hp.2.le, ?_⟩
  rw [total, width, div_mul_cancel₀ _ h, ← mul_assoc, mul_right_comm, div_mul_cancel₀ _ h,
    ratio, mul_div_cancel₀ _ hp.2.ne']

private theorem near {δ : ℝ} (hδ : 0 < δ) :
    ∃ ε > 0, ∀ p : Param, dist p (0,0,1) < ε →
      |p.2.1| ≤ δ ∧ |total p - 1| ≤ δ ∧ ratio p ≤ δ := by
  let p₀ : Param := (0,0,1)
  have ht : ContinuousAt ratio p₀ :=
    ContinuousAt.div (by fun_prop) (by fun_prop) one_ne_zero
  have hc : Continuous scale := by
    unfold scale
    apply Continuous.inv₀ (by fun_prop)
    intro y
    positivity
  have hs : ContinuousAt total p₀ :=
    ContinuousAt.div (by fun_prop) (hc.continuousAt.comp ht) (scale_pos _).ne'
  have hm : ContinuousAt (fun p : Param ↦ |p.2.1|) p₀ := by fun_prop
  have hd : ContinuousAt (fun p : Param ↦ |total p - 1|) p₀ := by fun_prop
  have he : ∀ᶠ p in 𝓝 p₀, |p.2.1| ≤ δ ∧ |total p - 1| ≤ δ ∧ ratio p ≤ δ := by
    filter_upwards [hm.eventually (gt_mem_nhds (show |p₀.2.1| < δ by simpa [p₀])),
      hd.eventually (gt_mem_nhds (show |total p₀ - 1| < δ by simpa [total,ratio,p₀,scale])),
      ht.eventually (gt_mem_nhds (show ratio p₀ < δ by simpa [ratio,p₀]))] with p a b c
    exact ⟨le_of_lt a,le_of_lt b,le_of_lt c⟩
  obtain ⟨ε,hε,h⟩ := Metric.mem_nhds_iff.mp he
  exact ⟨ε,hε,fun _ hp ↦ h hp⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Simultaneous localization for both mean masks. The recovered mean is
exactly the original physical mean, including when fixed at zero. -/
theorem confine (sample : IIDSample P (gaussianReal 0 1)) {δ : ℝ} (hδ : 0 < δ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → 0 < n → ∀ p ∈ fitDomain,
        let x := fun i : Fin n ↦ sample.obs i w
        NormalFaceFit.normal x 0 1 ≤ criterion x p →
        ∃ m s t : ℝ, |m| ≤ δ ∧ 0 < s ∧ |s-1| ≤ δ ∧ 0 ≤ t ∧ t ≤ δ ∧
          p = (s*width t,m,s*scale t) := by
  revert sample
  rw [← BhattNormalContrast.standard_normal_law]
  intro sample
  obtain ⟨ε,hε,he⟩ := near hδ
  obtain ⟨d,hd,G,hG,h⟩ := full_domain_excludes
    (show (0,0,1) ∈ fitDomain from ⟨le_rfl,one_pos⟩) sample hε
  refine ⟨G,hG,?_⟩
  intro n w hw hn p hp x hx
  have hdist : dist p (0,0,1) < ε := by
    by_contra! hn'
    have hgap := hd.trans (h n w hw p ⟨hp,hn'⟩)
    rw [← normal hn one_pos] at hx
    unfold criterion avg at hx
    rw [meanGap,empiricalMean,empiricalMean,smul_eq_mul,smul_eq_mul,
      ← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range] at hgap
    simp only [x,div_eq_inv_mul] at hx
    linarith
  obtain ⟨hm,hs,ht⟩ := he p hdist
  obtain ⟨hs0,ht0,eq⟩ := recover hp
  exact ⟨p.2.1,total p,ratio p,hm,hs0,hs,ht0,ht,eq⟩

private theorem uniform_limit {a : ℝ} (hn : 0 < n) (ha : 0 < a)
    (hx : ∀ i, |x i - m| ≤ a) :
    Tendsto (fun t : ℝ ↦ criterion x (a+t⁻¹,m,(t⁻¹)^2)) atTop
      (𝓝 (-log (2*a) + log (2*π)/2)) := by
  have h := UnivariateML.LocScaleBhatt.moving_width_uniform_path x ha hx
  have h' := ((h.log (by positivity)).div_const (n : ℝ)).add_const (log (2*π)/2)
  rw [log_pow, one_div, log_inv, mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne')] at h'
  apply h'.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  let p : Param := (a+t⁻¹,m,(t⁻¹)^2)
  have hp : p ∈ fitDomain := ⟨by dsimp [p]; positivity,by dsimp [p]; positivity⟩
  change log (∏ i, fitDensity (x i) p) / (n : ℝ) + _ = criterion x p
  rw [log_prod (fun i _ ↦ (fitDensity_pos hp (x i)).ne')]
  rfl

/-- The entire uniform face loses by a fixed margin for any physical truth.
Approximate every covering interval by increasing its width while sending
noise to zero. The separation bound holds along this path, even at ties. -/
theorem uniform_gap {q : Param} (hq : q ∈ fitDomain) (sample : IIDSample P (law q)) :
    ∃ d > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → 0 < n → ∀ a m : ℝ, 0 < a → (∀ i : Fin n, |sample.obs i w - m| ≤ a) →
        -log (2*a) + log (2*π)/2 ≤ criterion (fun i : Fin n ↦ sample.obs i w) q - d := by
  obtain ⟨d,hd,G,hG,h⟩ := full_domain_excludes hq sample (half_pos hq.2)
  refine ⟨d,hd,G,hG,?_⟩
  intro n w hw hn a m ha hx
  apply le_of_tendsto (uniform_limit (x := fun i : Fin n ↦ sample.obs i w) hn ha hx)
  have hh := (tendsto_inv_atTop_zero (𝕜 := ℝ)).pow 2
  rw [zero_pow (by decide : (2 : ℕ) ≠ 0)] at hh
  filter_upwards [eventually_gt_atTop (0 : ℝ),
    hh.eventually (gt_mem_nhds (half_pos hq.2))] with t ht ht'
  let p : Param := (a+t⁻¹,m,(t⁻¹)^2)
  have hp : p ∈ fitDomain := ⟨by dsimp [p]; positivity,by dsimp [p]; positivity⟩
  have hdist : q.2.2 / 2 ≤ dist p q := by
    change p.2.2 < q.2.2 / 2 at ht'
    rw [Prod.dist_eq,Prod.dist_eq,Real.dist_eq p.2.2]
    exact le_max_of_le_right (le_max_of_le_right
      (le_trans (by linarith : q.2.2 / 2 ≤ -(p.2.2-q.2.2)) (neg_le_abs _)))
  have hgap := h n w hw p ⟨hp,hdist⟩
  rw [meanGap,empiricalMean,empiricalMean,smul_eq_mul,smul_eq_mul,
    ← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range] at hgap
  change criterion _ p ≤ _
  simp only [criterion,avg,div_eq_inv_mul]
  linarith

theorem uniform_excluded (sample : IIDSample P (gaussianReal 0 1)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → 0 < n → ∀ a m : ℝ, 0 < a → (∀ i : Fin n, |sample.obs i w - m| ≤ a) →
        -log (2*a) + log (2*π)/2 < NormalFaceFit.normal (fun i : Fin n ↦ sample.obs i w) 0 1 := by
  revert sample
  rw [← BhattNormalContrast.standard_normal_law]
  intro sample
  obtain ⟨d,hd,G,hG,h⟩ :=
    uniform_gap (show (0,0,1) ∈ fitDomain from ⟨le_rfl,one_pos⟩) sample
  refine ⟨G,hG,?_⟩
  intro n w hw hn a m ha hx
  rw [← normal hn one_pos]
  exact (h n w hw hn a m ha hx).trans_lt (sub_lt_self _ hd)

end Asymptotics.BhattNormalChart
