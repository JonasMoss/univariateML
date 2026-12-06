module

public import Asymptotics.Families.SupportEdgeCommon
public import Asymptotics.Families.ParetoClanMovingLaw
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ParetoClanEdge

open ParetoClanMoving

noncomputable def coefficient (s γ p q : ℝ) :=
  exp (log γ-UnivariateML.Beta.logBeta (p,q)-p*γ*log s)

theorem positive_gap_formula {μ s γ p q x : ℝ} (hs : 0<s) (hx : μ<x) :
    density μ s γ p q x =
      coefficient s γ p q * (x-μ)^(p*γ-1) /
          (1+s^(-γ)*(x-μ)^γ)^(p+q) := by
  have hd := sub_pos.mpr hx
  rw [density,ite_eq_left hx,GB2LogLaw.logDensity_eq]
  have hpow : exp (γ*(log (x-μ)-log s))=s^(-γ)*(x-μ)^γ := by
    rw [← Real.log_div hd.ne' hs.ne',mul_comm γ,← Real.rpow_def_of_pos (div_pos hd hs),
      Real.div_rpow hd.le hs.le,Real.rpow_neg hs.le,div_eq_mul_inv,mul_comm]
  rw [hpow]
  have hden : 0<1+s^(-γ)*(x-μ)^γ := by positivity
  rw [coefficient,Real.rpow_def_of_pos (y:=p+q) hden,
    Real.rpow_def_of_pos (y:=p*γ-1) hd,← exp_add,← exp_sub]
  congr 1
  ring

theorem denominator_limit (s : ℝ) {γ : ℝ} (hγ : 0<γ) (p q : ℝ) :
    Tendsto (fun d : ℝ ↦ (1+s^(-γ)*d^γ)^(p+q)) (𝓝[>] 0) (𝓝 1) := by
  have h := (Real.continuousAt_rpow_const 0 γ (Or.inr hγ.le)).tendsto.mono_left
    (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
  rw [Real.zero_rpow hγ.ne'] at h
  have h' := (h.const_mul (s^(-γ))).const_add 1
  simp only [mul_zero,add_zero] at h'
  simpa [Function.comp_def] using (Real.continuousAt_rpow_const 1 (p+q) (Or.inl one_ne_zero)).tendsto.comp h'

theorem density_ratio {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) :
    Tendsto (fun d : ℝ ↦ density 0 s γ p q d /
      (coefficient s γ p q*d^(p*γ-1))) (𝓝[>] 0) (𝓝 1) := by
  have h := (denominator_limit s hγ p q).inv₀ one_ne_zero
  simp only [inv_one] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [positive_gap_formula hs hd,sub_zero]
  have hn : coefficient s γ p q*d^(p*γ-1) ≠ 0 :=
    mul_ne_zero (exp_ne_zero _) (Real.rpow_pos_of_pos hd _).ne'
  change ((1+s^(-γ)*d^γ)^(p+q))⁻¹ = _
  rw [div_div_cancel_left₀ hn]

/-- Subunit edge: the density at the first observation diverges when the
threshold approaches it from below. Unit edge: the limit is finite. -/
theorem spike {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (h : p*γ<1) :
    Tendsto (density 0 s γ p q) (𝓝[>] 0) atTop := by
  have hpow := (tendsto_rpow_neg_nhdsGT_zero (show p*γ-1<0 by linarith))
  have hc := hpow.const_mul_atTop (show 0<coefficient s γ p q from exp_pos _)
  have hi := (denominator_limit s hγ p q).inv₀ one_ne_zero
  rw [inv_one] at hi
  have hl := hc.atTop_mul_pos zero_lt_one hi
  apply hl.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [positive_gap_formula hs hd,sub_zero,div_eq_mul_inv]

theorem unit_edge {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (h : p*γ=1) :
    Tendsto (density 0 s γ p q) (𝓝[>] 0) (𝓝 (coefficient s γ p q)) := by
  have hl := (tendsto_const_nhds (x:=coefficient s γ p q)).div
    (denominator_limit s hγ p q) one_ne_zero
  rw [div_one] at hl
  apply hl.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [positive_gap_formula hs hd,sub_zero,h,sub_self,Real.rpow_zero,mul_one]
  rfl

theorem tail_ratio {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (hp : 0<p) (hq : 0<q) :
    Tendsto (fun d : ℝ ↦ (law 0 s γ p q).real (Iic d)/d^(p*γ))
      (𝓝[>] 0) (𝓝 (coefficient s γ p q/(p*γ))) :=
  SupportEdge.tail_ratio (mul_pos hp hγ) (exp_pos _)
    (density_integrable 0 (s:=s) hγ hp hq).1
    (fun _ hd ↦ SupportEdge.cdf_integral (density_measurable 0 s γ p q)
      (density_nonneg 0 s γ p q) (fun x hx ↦ by simp [density,not_lt.mpr hx]) hd)
    (density_ratio hs hγ)

theorem edge_law {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (hp : 0<p) (hq : 0<q) :
    Edge.EdgeLaw (law 0 s γ p q) (coefficient s γ p q/(p*γ)) (p*γ) := by
  refine ⟨mul_pos hp hγ,div_pos (exp_pos _) (mul_pos hp hγ),?_,tail_ratio hs hγ hp hq⟩
  rw [law,ae_withDensity_iff (density_measurable 0 s γ p q).ennreal_ofReal]
  exact ae_of_all _ fun x hx ↦ by
    by_contra hn
    exact hx (by simp [density,hn])

theorem edge_density {s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (hp : 0<p) :
    Edge.EdgeDensity (law 0 s γ p q) (coefficient s γ p q/(p*γ)) (p*γ)
      (density 0 s γ p q) := by
  refine ⟨density_measurable 0 s γ p q,density_nonneg 0 s γ p q,⟨1,one_pos,?_⟩,?_⟩
  · exact restrict_withDensity measurableSet_Ioc _
  · rw [div_mul_cancel₀ _ (mul_pos hp hγ).ne']
    exact density_ratio hs hγ

/-- Minimum survival on the canonical edge scale. This is a statement
about the extreme statistic, not the local likelihood maximizer. -/
theorem minimum_survival {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (he : Edge.EdgeLaw ν c α) (sample : IIDSample P ν)
    (t : ℝ) (ht : 0<t) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∀ i < n, t/Edge.scale c α n < sample.obs i w})
      atTop (𝓝 (exp (-t^α))) := by
  classical
  have hb := Edge.box_counts he sample (J:=Unit) (fun _ ↦ 0) (fun _ ↦ t)
    (fun _ ↦ le_rfl) (fun _ ↦ ht.le)
    (fun _ i j hij ↦ (hij (Subsingleton.elim i j)).elim) (fun _ ↦ 0)
  simp only [Finset.univ_unique, Finset.prod_singleton, Real.zero_rpow he.exponent_pos.ne',
    sub_zero,poissonMeasure_real_singleton, Nat.factorial_zero, pow_zero, Nat.cast_one,
    div_one, mul_one, Real.coe_toNNReal _ (Real.rpow_nonneg ht.le _)] at hb
  refine hb.congr' (Eventually.of_forall fun n ↦ ?_)
  apply congrArg ENNReal.toReal
  apply measure_congr
  have ha : ∀ᵐ w ∂P, ∀ i, 0<sample.obs i w := by
    rw [ae_all_iff]
    intro i
    exact ((sample.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr he.distance_pos
  filter_upwards [ha] with w hw
  simp only [forall_const, Finset.card_eq_zero, zero_div, Finset.filter_eq_empty_iff,
    Finset.mem_range, Set.mem_Ioc, not_and, not_le]
  exact ⟨fun h i hi ↦ h hi (hw i),fun h i hi _ ↦ h i hi⟩

theorem threshold_strictMono {s γ p q x : ℝ} (hs : 0<s) (hγ : 0<γ)
    (hp : 0<p) (hq : 0<q) (ha : p*γ≤1) :
    StrictMonoOn (fun μ ↦ density μ s γ p q x) (Iio x) := by
  intro μ hμ τ hτ hlt
  change density μ s γ p q x < density τ s γ p q x
  rw [positive_gap_formula hs hμ,positive_gap_formula hs hτ]
  have hμ' : 0<x-μ := sub_pos.mpr hμ
  have hτ' : 0<x-τ := sub_pos.mpr hτ
  have hn : 0<coefficient s γ p q*(x-μ)^(p*γ-1) :=
    mul_pos (exp_pos _) (Real.rpow_pos_of_pos hμ' _)
  have hm : coefficient s γ p q*(x-μ)^(p*γ-1) ≤
      coefficient s γ p q*(x-τ)^(p*γ-1) :=
    mul_le_mul_of_nonneg_left (Real.rpow_le_rpow_of_nonpos hτ' (by linarith) (by linarith))
      (exp_pos _).le
  have hs' : 0<s^(-γ) := Real.rpow_pos_of_pos hs _
  have hd : (1+s^(-γ)*(x-τ)^γ)^(p+q)<(1+s^(-γ)*(x-μ)^γ)^(p+q) := by
    apply Real.rpow_lt_rpow (by positivity) _ (add_pos hp hq)
    exact add_lt_add_right (mul_lt_mul_of_pos_left
      (Real.rpow_lt_rpow hτ'.le (show x-τ<x-μ by linarith) hγ) hs') _
  exact (div_lt_div_of_pos_left hn (by positivity) hd).trans_le
    (div_le_div_of_nonneg_right hm (by positivity))

theorem likelihood_strictMono {n : ℕ} (hn : 0<n) {s γ p q m : ℝ}
    (hs : 0<s) (hγ : 0<γ) (hp : 0<p) (hq : 0<q) (ha : p*γ≤1)
    (x : Fin n → ℝ) (hm : ∀ i, m≤x i) :
    StrictMonoOn (fun μ ↦ ∏ i, density μ s γ p q (x i)) (Iio m) :=
  SupportEdge.product_strictMono hn
    (fun i ↦ (threshold_strictMono hs hγ hp hq ha (x:=x i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ density_pos (ht.trans_le (hm i)))

theorem likelihood_spike {n : ℕ} {s γ p q m : ℝ}
    (hs : 0<s) (hγ : 0<γ) (hp : 0<p) (hq : 0<q) (ha : p*γ<1)
    (x : Fin n → ℝ) (j : Fin n) (hm : ∀ i, m≤x i) (hj : x j=m) :
    Tendsto (fun d : ℝ ↦ ∏ i, density (m-d) s γ p q (x i)) (𝓝[>] 0) atTop := by
  apply SupportEdge.product_spike j
    (fun i ↦ (threshold_strictMono hs hγ hp hq ha.le (x:=x i)).mono (Iio_subset_Iio (hm i)))
    (fun i _t ht ↦ density_pos (ht.trans_le (hm i)))
  apply (spike (p:=p) (q:=q) hs hγ ha).congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [hj,density,ite_eq_left (show 0<d from hd),density,ite_eq_left (show m-d<m by linarith [show 0<d from hd]),
    sub_sub_cancel,sub_zero]

/-- With the threshold alone varying and a unit edge, the finite
likelihood is bounded, including contact in the closure. -/
theorem unit_likelihood_bound {n : ℕ} {s γ p q : ℝ}
    (hs : 0<s) (_hγ : 0<γ) (hp : 0<p) (hq : 0<q) (ha : p*γ=1)
    (x : Fin n → ℝ) (t : ℝ) :
    (∏ i, density t s γ p q (x i))≤(coefficient s γ p q)^n := by
  have he (i : Fin n) : density t s γ p q (x i)≤coefficient s γ p q := by
    by_cases hx : t<x i
    · rw [positive_gap_formula hs hx,ha,sub_self,Real.rpow_zero,mul_one]
      apply div_le_self (exp_pos _).le
      apply Real.one_le_rpow (by linarith [mul_nonneg (Real.rpow_nonneg hs.le (-γ)) (Real.rpow_nonneg (sub_pos.mpr hx).le γ)]) (add_nonneg hp.le hq.le)
    · simp [density,hx,coefficient,(exp_pos _).le]
  calc
    _ ≤ ∏ _ : Fin n, coefficient s γ p q :=
      Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg _ _ _ _ _ _) (fun i _ ↦ he i)
    _ = _ := by simp

theorem translated_law (μ s γ p q : ℝ) :
    (law μ s γ p q).map (fun x ↦ x-μ)=law 0 s γ p q := by
  rw [law_eq_map,law_eq_map (μ:=0),Measure.map_map (by fun_prop) (by fun_prop)]
  congr 1
  ext y
  simp

theorem physical_minimum_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ s γ p q : ℝ} (hs : 0<s) (hγ : 0<γ) (hp : 0<p) (hq : 0<q)
    (sample : IIDSample P (law μ s γ p q)) :
    let := Threshold.weibullExtremeLaw_probability (α:=p*γ)
      (c:=coefficient s γ p q/(p*γ)) (div_pos (exp_pos _) (mul_pos hp hγ))
    TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^(p*γ)⁻¹*(Threshold.sampleMin sample n w-μ))
      atTop id (fun _ ↦ P) (Threshold.weibullExtremeLaw (coefficient s γ p q/(p*γ)) (p*γ)) := by
  let := law_probability 0 (s:=s) hγ hp hq
  let := Threshold.weibullExtremeLaw_probability (α:=p*γ) (c:=coefficient s γ p q/(p*γ))
    (div_pos (exp_pos _) (mul_pos hp hγ))
  let h := translated_law μ s γ p q
  let t : IIDSample P (law 0 s γ p q) := h ▸
    Threshold.mapSample sample (fun x ↦ x-μ) (by fun_prop)
  have hobs (i : ℕ) (w : Ω) : t.obs i w=sample.obs i w-μ :=
    SupportEdge.transport_obs h _ i w
  have H := SupportEdge.minimum_limit (edge_law hs hγ hp hq) t
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  by_cases hn : 0<n
  · exact ae_of_all _ fun w ↦ by
      change (n:ℝ)^(p*γ)⁻¹*Threshold.sampleMin t n w=(n:ℝ)^(p*γ)⁻¹*(Threshold.sampleMin sample n w-μ)
      apply congrArg (fun z : ℝ ↦ (n:ℝ)^(p*γ)⁻¹*z)
      apply eq_of_forall_lt_iff
      intro v
      rw [Threshold.lt_sampleMin_iff t hn,lt_sub_iff_add_lt,Threshold.lt_sampleMin_iff sample hn]
      constructor <;> intro h i hi
      · have h' := h i hi
        rw [hobs] at h'
        linarith
      · rw [hobs]
        linarith [h i hi]
  · have hz : n=0 := by omega
    subst n
    exact ae_of_all _ fun w ↦ by simp only [Nat.cast_zero,Real.zero_rpow (inv_ne_zero (mul_pos hp hγ).ne'),zero_mul]

/-- With the strict support convention, fixing contact makes the raw
likelihood identically zero, regardless of the nuisance coordinates. -/
theorem likelihood_at_contact_zero {n : ℕ} (s γ p q : ℝ)
    (x : Fin n → ℝ) (j : Fin n) :
    (∏ i, density (x j) s γ p q (x i)) = 0 := by
  apply Finset.prod_eq_zero (Finset.mem_univ j)
  simp [density]


end Asymptotics.ParetoClanEdge
