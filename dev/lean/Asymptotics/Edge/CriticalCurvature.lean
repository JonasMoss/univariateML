module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import Asymptotics.Confine.Basic
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-!
# Curvature and linearization at a critical edge

Family-free tools for the critical regime $\alpha=2$. Fixed-cutoff
inverse squares eventually exceed any multiple of $n$. The inverse-distance
secant has an exact form and a two-scale lower bound, and its normalized
coefficient is uniformly close to the inverse-square sum. A feasible zero
of the endpoint score then linearizes with an explicit error, and a
centered $L^2$ remainder sum is negligible at the rate $\sqrt{n\log n}$.
The triangular, GPD, GEV and Tukey critical proofs share them.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators
open Asymptotics.Endpoint

namespace Asymptotics.Edge.Gaussian

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Fixed-cutoff empirical inverse squares can exceed any prescribed
multiple of n. The cutoff is selected using the existing critical
second-moment limit, not a finite inverse-square expectation. -/
theorem fixed_curvature_cutoff {ν : Measure ℝ} [IsProbabilityMeasure ν] {k : ℝ}
    (h : Edge.EdgeLaw ν k 2) {f : ℝ → ℝ} (hf : Edge.EdgeDensity ν k 2 f)
    (s : IIDSample P ν) (B : ℝ) (hB : 0<B) :
    ∃ δ > 0, Tendsto (fun n ↦ P {ω | ∑ i ∈ Finset.range n,
      (tailInverse δ (s.obs i ω))^2 < 4*B*(n:ℝ)}) atTop (𝓝 0) := by
  have hk := h.coefficient_pos
  have hl := Edge.Gaussian.critical_second_limit h hf
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  obtain ⟨m,hm⟩ := ((hl.eventually (Ioi_mem_nhds (show k/2<k by linarith))).and
    (hlog.eventually (eventually_gt_atTop (8*B/k)))).exists
  let δ := criticalCutoff m
  have hδ : 0<δ := criticalCutoff_pos m
  let g := fun x ↦ (tailInverse δ x)^2
  have hg : Measurable g := (measurable_tailInverse δ).pow_const 2
  have hgi : Integrable g ν :=
    (memLp_two_iff_integrable_sq (tailInverse_memLp hδ ν).aestronglyMeasurable).mp
      (tailInverse_memLp hδ ν)
  have hgap : 4*B < ∫ x,g x ∂ν := by
    have hn : 0<Real.log (m:ℝ) := (div_pos (by positivity) hk).trans hm.2
    have h1 := (lt_div_iff₀ hn).mp hm.1
    have h2 := (div_lt_iff₀ hk).mp hm.2
    change 8*B < Real.log (m:ℝ)*k at h2
    change (k/2)*Real.log (m:ℝ) < ∫ x,g x ∂ν at h1
    nlinarith
  refine ⟨δ,hδ,?_⟩
  let G (n : ℕ) := {ω | 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,g (s.obs i ω)}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le aemeasurable_const
        (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable (s.law i).aemeasurable)
    · filter_upwards [s.empiricalMean_tendsto_ae hg hgi] with ω hw
      filter_upwards [hw.eventually (Ioi_mem_nhds hgap),eventually_gt_atTop (0:ℕ)] with n hn hn0
      have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
      change 4*B < (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,g (s.obs i ω) at hn
      change 4*B*(n:ℝ) ≤ _
      exact ((lt_div_iff₀ hn').mp (by simpa [div_eq_mul_inv,mul_comm] using hn :
        4*B < (∑ i ∈ Finset.range n,g (s.obs i ω))/(n:ℝ))).le
  simpa only [G,Set.compl_ofPred,not_le] using hG

/-- Uniform lower curvature of the bounded-away-from-zero part of the
inverse score throughout a fixed sufficiently small box. -/
theorem fixed_curvature_point {d : ℕ → ℝ} {n : ℕ} {δ B u v : ℝ}
    (hδ : 0<δ) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hB : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hu : 0≤u ∧ u≤δ) (hv : 0≤v ∧ v≤δ) :
    B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,((d i+u)*(d i+v))⁻¹ := by
  have hsum : ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2 ≤
      4 * ∑ i ∈ Finset.range n,((d i+u)*(d i+v))⁻¹ := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i hi
    have h1 : 0<d i+u := by linarith [hd i hi,hu.1]
    have h2 : 0<d i+v := by linarith [hd i hi,hv.1]
    by_cases hh : δ<d i
    · rw [tailInverse,indicator_of_mem (show d i∈Ioi δ from hh)]
      have hprod : (d i+u)*(d i+v) ≤ (2*d i)*(2*d i) := by
        exact mul_le_mul (by linarith [hu.2]) (by linarith [hv.2]) h2.le (by linarith [hd i hi])
      have hInv := (inv_le_inv₀ (mul_pos (by linarith [hd i hi] : 0<2*d i) (by linarith [hd i hi] : 0<2*d i)) (mul_pos h1 h2)).mpr hprod
      have he : 4*((2*d i)*(2*d i))⁻¹=(d i)⁻¹^2 := by field_simp; norm_num
      rw [← he]
      exact mul_le_mul_of_nonneg_left hInv (by norm_num)
    · rw [tailInverse,indicator_of_notMem (show d i∉Ioi δ from hh),zero_pow (by norm_num : (2:ℕ)≠0)]
      positivity
  linarith

/-- Exact positive inverse-distance secant. It remains valid for
inward shifts as long as the fitted distances are feasible. -/
theorem inverse_change {d : ℕ → ℝ} {n : ℕ} {z : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z) :
    (∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹) =
      -z*∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹ := by
  rw [← Finset.sum_sub_distrib,Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i hi
  field_simp [(hd i hi).ne',(hz i hi).ne']
  <;> ring

theorem two_scale_inverse_change {d : ℕ → ℝ} {n : ℕ} {z δ B H k : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hδ : 0<δ) (hB : 0≤B) (hH : 0≤H) (hk : 0<k)
    (hnear : |z|≤δ) (hclear : ∀ i ∈ Finset.range n,k≤d i)
    (hfixed : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hcrit : 2*(B*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2) :
    B*(n:ℝ)*|z|+H*min |z| k ≤
      |(∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹)| := by
  let t := |z|
  let u := min t k
  have ht : 0≤t := abs_nonneg _
  have hu : 0≤u := le_min ht hk.le
  have hut : u≤t := min_le_left _ _
  have huk : u≤k := min_le_right _ _
  let F (v : ℝ) := ∑ i ∈ Finset.range n,((d i)⁻¹-(d i+v)⁻¹)
  have hF (v : ℝ) (hv : 0≤v) : F v = v*∑ i ∈ Finset.range n,(d i*(d i+v))⁻¹ := by
    unfold F
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    have h : 0<d i+v := by linarith [hd i hi]
    field_simp [(hd i hi).ne',h.ne']
    <;> ring
  have hFdiff : F t-F u=(t-u)*∑ i ∈ Finset.range n,((d i+u)*(d i+t))⁻¹ := by
    unfold F
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    have h1 : 0<d i+u := by linarith [hd i hi]
    have h2 : 0<d i+t := by linarith [hd i hi]
    field_simp [(hd i hi).ne',h1.ne',h2.ne']
    <;> ring
  have hfixed' := fixed_curvature_point hδ hd hfixed ⟨hu,hut.trans hnear⟩ ⟨ht,hnear⟩
  have hFu : (B*(n:ℝ)+H)*u ≤ F u := by
    have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤
        2*∑ i ∈ Finset.range n,(d i*(d i+u))⁻¹ := by
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i hi
      have hdu : 0<d i+u := by linarith [hd i hi]
      have hprod : d i*(d i+u) ≤ d i*(2*d i) :=
        mul_le_mul_of_nonneg_left (by linarith [huk.trans (hclear i hi)]) (hd i hi).le
      have hinv := (inv_le_inv₀ (mul_pos (hd i hi) (by linarith [hd i hi]))
        (mul_pos (hd i hi) hdu)).mpr hprod
      have he : 2*(d i*(2*d i))⁻¹=(d i)⁻¹^2 := by field_simp
      rw [← he]
      exact mul_le_mul_of_nonneg_left hinv (by norm_num)
    have hsum' : B*(n:ℝ)+H ≤ ∑ i ∈ Finset.range n,(d i*(d i+u))⁻¹ := by linarith
    rw [hF u hu]
    exact mul_le_mul_of_nonneg_right hsum' hu |>.trans_eq (by ring)
  have hFt : B*(n:ℝ)*t+H*u ≤ F t := by
    have h := mul_le_mul_of_nonneg_left hfixed' (sub_nonneg.mpr hut)
    rw [← hFdiff] at h
    nlinarith
  have hupper : F t ≤ |(∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹)| := by
    rw [inverse_change hd hz,abs_mul,abs_neg,abs_of_nonneg (Finset.sum_nonneg fun i hi ↦
      inv_nonneg.mpr (mul_nonneg (hd i hi).le (hz i hi).le)),hF t ht]
    apply mul_le_mul_of_nonneg_left _ ht
    apply Finset.sum_le_sum
    intro i hi
    apply (inv_le_inv₀ (mul_pos (hd i hi) (by linarith [hd i hi])) (mul_pos (hd i hi) (hz i hi))).mpr
    exact mul_le_mul_of_nonneg_left (by linarith [le_abs_self z]) (hd i hi).le
  exact hFt.trans hupper

theorem remainder_sum_negligible {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f) (hLp : MemLp f 2 ν) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,f (s.obs i ω))-(n:ℝ)*(∫ x,f x ∂ν))/criticalRate n)
      atTop (fun _ ↦ 0) := by
  let X (i : ℕ) := f ∘ s.obs i
  have hX (i : ℕ) := (s.law i).memLp_comp hLp
  have hI := hLp.integrable one_le_two
  have hInd := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have hm (i : ℕ) : (∫ ω,X i ω ∂P) = ∫ x,f x ∂ν :=
    (s.law i).integral_comp hI.aestronglyMeasurable
  have hv (i : ℕ) : Var[X i;P]=Var[f;ν] := by
    rw [← (s.law i).map_eq,variance_map hf.aemeasurable (s.law i).aemeasurable]
  have hV (n : ℕ) : Var[(fun ω ↦ ∑ i ∈ Finset.range n,X i ω);P]=(n:ℝ)*Var[f;ν] := by
    rw [show (fun ω ↦ ∑ i ∈ Finset.range n,X i ω)=∑ i ∈ Finset.range n,X i by
      funext ω; simp only [Finset.sum_apply],
      IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hInd.indepFun hij)]
    change (∑ i ∈ Finset.range n,Var[X i;P]) = _
    simp_rw [hv,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hMean (n : ℕ) : (∫ ω,∑ i ∈ Finset.range n,X i ω ∂P)=(n:ℝ)*(∫ x,f x ∂ν) := by
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    change (∑ i ∈ Finset.range n,∫ ω,X i ω ∂P) = _
    simp_rw [hm,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hRow (n : ℕ) : MemLp (fun ω ↦ ∑ i ∈ Finset.range n,X i ω) 2 P := by
    rw [show (fun ω ↦ ∑ i ∈ Finset.range n,X i ω)=∑ i ∈ Finset.range n,X i by
      funext ω; simp only [Finset.sum_apply]]
    exact memLp_finsetSum' _ (fun i _ ↦ hX i)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hlog := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hl : Tendsto (fun (n : ℕ) ↦ ENNReal.ofReal (Var[f;ν]/ε^2*(Real.log n)⁻¹)) atTop (𝓝 0) := by
    have ht := ENNReal.tendsto_ofReal (hlog.const_mul (Var[f;ν]/ε^2))
    simpa [Function.comp_def,mul_zero] using ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn0 : 0<(n:ℝ) := by positivity
  have hn1 : 1<(n:ℝ) := by exact_mod_cast (show 1<n by omega)
  have hln := Real.log_pos hn1
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hln)
  have hbound := meas_ge_le_variance_div_sq (hRow n) (mul_pos hε hr)
  rw [hMean,hV] at hbound
  refine (measure_mono (show {ω | ε ≤ ‖((∑ i ∈ Finset.range n,f (s.obs i ω))-
      (n:ℝ)*(∫ x,f x ∂ν))/criticalRate n-(0:ℝ)‖} ⊆
      {ω | ε*criticalRate n ≤ |(∑ i ∈ Finset.range n,X i ω)-(n:ℝ)*(∫ x,f x ∂ν)|} from ?_)).trans ?_
  · intro ω hw
    change ε ≤ ‖((∑ i ∈ Finset.range n,f (s.obs i ω))-(n:ℝ)*(∫ x,f x ∂ν))/criticalRate n-(0:ℝ)‖ at hw
    rw [sub_zero,Real.norm_eq_abs,abs_div,abs_of_pos hr] at hw
    exact (le_div_iff₀ hr).mp hw
  · refine hbound.trans_eq ?_
    congr 1
    rw [mul_pow,show criticalRate n^2=(n:ℝ)*Real.log n from Real.sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp

/-- The normalized inverse secant coefficient is uniformly close to
the truth square sum whenever the relative shifts are small. -/
theorem secant_square_bound {d : ℕ → ℝ} {n : ℕ} {r z η : ℝ}
    (hr : 0<r) (hη : 0≤η) (hη2 : η≤1/2)
    (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,|z|≤η*d i) :
    |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-
      (∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2| ≤
      2*η*((∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2) := by
  rw [← sub_div,abs_div,abs_of_nonneg (sq_nonneg r),← Finset.sum_sub_distrib]
  have hs := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
      (fun i ↦ (d i*(d i+z))⁻¹-(d i)⁻¹^2)).trans
    (Finset.sum_le_sum (fun i hi ↦ Edge.Gaussian.shift_error (hd i hi) hη hη2 (hz i hi)))
  apply (div_le_div_of_nonneg_right hs (sq_nonneg r)).trans_eq
  rw [← Finset.mul_sum]
  ring

/-- The inverse-information linearization at a feasible zero of the
endpoint score. The bounded branch correction is explicit. -/
theorem inverse_linearization_point {d : ℕ → ℝ} {n : ℕ} {r z k S R0 R1 : ℝ}
    (hr : 0<r) (hk : 0<k) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hfit : R1=∑ i ∈ Finset.range n,(d i+z)⁻¹) :
    |r*z-S/k| ≤ (|r*z| *
      |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-k|+
      |(R0-∑ i ∈ Finset.range n,(d i)⁻¹)/r+S|+|R1-R0|/r)/k := by
  let Q := (∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2
  let T := (R0-∑ i ∈ Finset.range n,(d i)⁻¹)/r+S
  have h := inverse_change hd hz
  rw [← hfit] at h
  have hh : R1-∑ i ∈ Finset.range n,(d i)⁻¹ = -r*(r*z*Q) := by
    rw [h]
    dsimp [Q]
    field_simp
  have he : r*z-S/k= (-(r*z)*(Q-k)-T-(R1-R0)/r)/k := by
    apply (eq_div_iff hk.ne').mpr
    dsimp [T]
    have hh' := congrArg (fun t : ℝ ↦ t/r) hh
    have hEq : -r*(r*z*Q)/r= -(r*z*Q) := by field_simp
    rw [hEq] at hh'
    rw [sub_mul,div_mul_cancel₀ _ hk.ne']
    rw [sub_div] at hh'
    rw [sub_div,sub_div]
    nlinarith only [hh']
  rw [he,abs_div,abs_of_pos hk]
  apply div_le_div_of_nonneg_right _ hk.le
  have ha := abs_sub (-(r*z)*(Q-k)-T) ((R1-R0)/r)
  have hb := abs_sub (-(r*z)*(Q-k)) T
  rw [abs_mul,abs_neg] at hb
  rw [abs_div,abs_of_pos hr] at ha
  dsimp [Q,T] at *
  linarith only [ha,hb]

end Asymptotics.Edge.Gaussian

end
