module

public import Asymptotics.Families.ExpWeibull
public import Asymptotics.Families.InverseBurrPowerSupport
import all UnivariateML.Family.ShapeFacesExpWeibull
import all Asymptotics.Threshold.ParetoPower

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.ExpWeibullLayer

noncomputable def error (u : ℝ) := log (1-exp (-u)) - log u

theorem error_bounds {u : ℝ} (hu : 0 < u) :
    -u ≤ error u ∧ error u < 0 := by
  have hQ : 0 < 1-exp (-u) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hu))
  unfold error
  constructor
  · have h := (UnivariateML.ShapeFacesExpWeibull.logQ_bounds hu).1
    change log u - u ≤ log (1-exp (-u)) at h
    linarith
  · exact sub_neg.mpr (log_lt_log hQ (by linarith [Real.add_one_lt_exp (neg_ne_zero.mpr hu.ne')]))

theorem split {b s c x : ℝ} (hb : 0 < b) (hs : 0 < s) (hc : 0 < c) (hx : 0 < x) :
    ExpWeibull.logDensity x (b,s,c) =
      log (b*c) - log x + (b*c)*log (x/s) -
        exp (log (x/s)*b) + (c-1)*error (exp (log (x/s)*b)) := by
  rw [ExpWeibull.logDensity_eq ⟨hb,hs,hc⟩ hx, log_mul hb.ne' hc.ne']
  unfold error
  rw [log_exp]
  ring

/-- No finite shape pair beats the exponential bulk at its own scale,
even when the observation lies outside that scale. -/
theorem strict_bulk {b s c x : ℝ} (hb : 0 < b) (hs : 0 < s) (hc : 0 < c) (hx : 0 < x) :
    ExpWeibull.logDensity x (b,s,c) <
      log (b*c) - log x + (b*c)*log (x/s) := by
  rw [split hb hs hc hx]
  have h := error_bounds (exp_pos (log (x/s)*b))
  nlinarith [mul_neg_of_pos_of_neg hc h.2]

/-- The contact loss vanishes exponentially away from the endpoint;
this uniform bound is usable for truncating the layer process. -/
theorem contact_bounds {c z : ℝ} (hc : 0<c) :
    0 < exp z-(c-1)*error (exp z) ∧
      exp z-(c-1)*error (exp z) ≤ (1+c)*exp z := by
  have h := error_bounds (exp_pos z)
  constructor
  · nlinarith [mul_neg_of_pos_of_neg hc h.2]
  · nlinarith [mul_le_mul_of_nonneg_left h.1 hc.le]

theorem held_path {s k x : ℝ} (hs : 0 < s) (hk : 0 < k) (hx : 0 < x) (hxs : x < s) :
    Tendsto (fun b : ℝ ↦ ExpWeibull.logDensity x (b,s,k/b)) atTop
      (𝓝 (log k - log x + k*log (x/s))) := by
  have hz : log (x/s) < 0 := log_neg (div_pos hx hs) ((div_lt_one hs).2 hxs)
  have he : Tendsto (fun b : ℝ ↦ exp (log (x/s)*b)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp ((tendsto_const_mul_atBot_of_neg hz).2 tendsto_id)
  have herr : Tendsto (fun b : ℝ ↦ error (exp (log (x/s)*b))) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le (by simpa using he.neg) tendsto_const_nhds
    · exact fun b ↦ (error_bounds (exp_pos _)).1
    · exact fun b ↦ (error_bounds (exp_pos _)).2.le
  have hc : Tendsto (fun b : ℝ ↦ k/b-1) atTop (𝓝 (-1)) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.const_mul k).sub_const 1
  have h := ((he.const_sub (log k - log x + k*log (x/s))).add (hc.mul herr))
  simp only [sub_zero, mul_zero, add_zero] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℝ)] with b hb
  rw [split hb hs (div_pos hk hb) hx, show b*(k/b)=k by field_simp]

/-- Exact held-scale supremum with strictly interior observations. -/
theorem held_supremum {n : ℕ} (hn : 0 < n) {s : ℝ} (hs : 0 < s)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i ∧ x i < s) :
    let D := ∑ i, -log (x i/s)
    let k := (n:ℝ)/D
    let V := ∑ i, (log k-log (x i)+k*log (x i/s))
    IsLUB ((fun p : ℝ×ℝ ↦ UnivariateML.ShapeFacesExpWeibull.logLik x p.1 s p.2) ''
      (Ioi 0 ×ˢ Ioi 0)) V ∧
    (∀ b c : ℝ, 0 < b → 0 < c →
      UnivariateML.ShapeFacesExpWeibull.logLik x b s c < V) := by
  intro D k V
  have hD : 0 < D := Finset.sum_pos (fun i _ ↦ neg_pos.mpr
    (log_neg (div_pos (hx i).1 hs) ((div_lt_one hs).2 (hx i).2)))
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have hk : 0 < k := div_pos hnR hD
  have hbound (b c : ℝ) (hb : 0 < b) (hc : 0 < c) :
      UnivariateML.ShapeFacesExpWeibull.logLik x b s c < V := by
    rw [← ExpWeibull.sum_logDensity_eq x (b,s,c)]
    apply lt_of_lt_of_le (Finset.sum_lt_sum
      (fun i _ ↦ (strict_bulk hb hs hc (hx i).1).le)
      ⟨⟨0,hn⟩,Finset.mem_univ _,strict_bulk hb hs hc (hx ⟨0,hn⟩).1⟩)
    have hD' : ∑ i, log (x i/s) = -D := by simp [D,Finset.sum_neg_distrib]
    have hkD : k*D = n := div_mul_cancel₀ _ hD.ne'
    have hlog := log_le_sub_one_of_pos (div_pos (mul_pos hb hc) hk)
    rw [log_div (mul_pos hb hc).ne' hk.ne'] at hlog
    have h := mul_le_mul_of_nonneg_left hlog hnR.le
    have he : (n:ℝ)*(b*c/k) = b*c*D := by
      rw [← hkD]
      field_simp
    dsimp [V]
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,hD']
    rw [mul_sub (n:ℝ) (b*c/k) 1,he] at h
    linarith
  refine ⟨?_,hbound⟩
  constructor
  · rintro _ ⟨⟨b,c⟩,hp,rfl⟩
    exact (hbound b c hp.1 hp.2).le
  · intro u hu
    have ht := tendsto_finsetSum Finset.univ (fun i _ ↦ held_path hs hk (hx i).1 (hx i).2)
    apply le_of_tendsto ht
    filter_upwards [eventually_gt_atTop (0:ℝ)] with b hb
    rw [ExpWeibull.sum_logDensity_eq x (b,s,k/b)]
    exact hu ⟨(b,k/b),⟨hb,div_pos hk hb⟩,rfl⟩

/-- The explicit gap in the effective exponent controls near-maximizers,
not merely the attaining face fit. -/
theorem held_exponent_gap {n : ℕ} (hn : 0<n) {s b c : ℝ}
    (hs : 0<s) (hb : 0<b) (hc : 0<c)
    (x : Fin n → ℝ) (hx : ∀ i, 0<x i ∧ x i<s) :
    let D := ∑ i, -log (x i/s)
    let k := (n:ℝ)/D
    let V := ∑ i, (log k-log (x i)+k*log (x i/s))
    (n:ℝ)*(b*c/k-1-log (b*c/k)) <
      V-UnivariateML.ShapeFacesExpWeibull.logLik x b s c := by
  intro D k V
  have hD : 0 < D := Finset.sum_pos (fun i _ ↦ neg_pos.mpr
    (log_neg (div_pos (hx i).1 hs) ((div_lt_one hs).2 (hx i).2)))
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have hk : 0 < k := div_pos hnR hD
  have hbound : UnivariateML.ShapeFacesExpWeibull.logLik x b s c <
      ∑ i, (log (b*c)-log (x i)+(b*c)*log (x i/s)) := by
    rw [← ExpWeibull.sum_logDensity_eq x (b,s,c)]
    exact Finset.sum_lt_sum
      (fun i _ ↦ (strict_bulk hb hs hc (hx i).1).le)
      ⟨⟨0,hn⟩,Finset.mem_univ _,strict_bulk hb hs hc (hx ⟨0,hn⟩).1⟩
  have hD' : ∑ i,log (x i/s) = -D := by simp [D,Finset.sum_neg_distrib]
  have hkD : k*D=n := div_mul_cancel₀ _ hD.ne'
  have he : (n:ℝ)*(b*c/k)=b*c*D := by rw [← hkD]; field_simp
  rw [log_div (mul_pos hb hc).ne' hk.ne',mul_sub,mul_sub,he, mul_one]
  dsimp [V]
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,hD'] at hbound ⊢
  linarith

open Threshold
open scoped ENNReal
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Power truth gives the exact held-scale face supremum almost surely,
and the effective shape product is the usual exponential rate estimator. -/
theorem held_power_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0<n →
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let k := (empiricalMean (powerLogs hs sample) id n ω)⁻¹
      let V := ∑ i, (log k-log (x i)+k*log (x i/s))
      IsLUB ((fun p : ℝ×ℝ ↦ UnivariateML.ShapeFacesExpWeibull.logLik x p.1 s p.2) ''
        (Ioi 0 ×ˢ Ioi 0)) V ∧
      (∀ b c : ℝ, 0<b → 0<c →
        UnivariateML.ShapeFacesExpWeibull.logLik x b s c < V) := by
  let := isProbabilityMeasure_expMeasure ha
  have hzero : (expMeasure a) (Iic (0:ℝ))=0 := by
    have h := cdf_expMeasure_eq ha 0
    rw [← ofReal_cdf]
    simp [h]
  have hy : ∀ᵐ y ∂expMeasure a, 0<y := by
    rw [ae_iff]
    simpa only [not_lt, ← Set.Iic_def] using hzero
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0<sample.obs i ω ∧ sample.obs i ω<s := by
    rw [ae_all_iff]
    intro i
    apply ((sample.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<s) (by fun_prop)).mpr
    unfold powerLaw
    rw [ae_map_iff (by fun_prop) (show MeasurableSet (Ioo (0:ℝ) s) from measurableSet_Ioo)]
    filter_upwards [hy] with y hy
    exact ⟨mul_pos hs (exp_pos _),by
      have h := mul_lt_mul_of_pos_left (exp_lt_one_iff.mpr (neg_neg_of_pos hy)) hs
      simpa using h⟩
  filter_upwards [hsupport] with ω hw
  intro n hn x k V
  have h := held_supremum hn hs x (fun i ↦ hw i)
  have he : k = (n:ℝ)/(∑ i : Fin n, -log (x i/s)) := by
    unfold k empiricalMean
    rw [← Fin.sum_univ_eq_sum_range]
    simp only [smul_eq_mul, id_eq]
    change ((n:ℝ)⁻¹ * ∑ i : Fin n, -log (x i/s))⁻¹ = _
    rw [mul_inv,inv_inv,div_eq_mul_inv]
  simpa only [V,he] using h

theorem held_power_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (powerLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) :=
  InverseBurrPowerSupport.power_face_exponent_limit hs ha sample

end Asymptotics.ExpWeibullLayer
