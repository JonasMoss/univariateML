module

public import Asymptotics.Families.GrowingSizeCone
public import Asymptotics.Families.SkellamCells3
public import Asymptotics.Families.BNBinomPoissonCorner
public import Asymptotics.Families.HyperLargePopulationChart

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped NNReal ENNReal
namespace Asymptotics.PoissonCornerCellConsistency

/-- Uniform finite-cell consistency at any positive Poisson mean for
normalized mass functions that compete against the truth, including
finite-support urns. The parameter domain may be arbitrary. -/
theorem cell_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w, (∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0)) (k : ℕ) :
    Consistent P (fun n w ↦ fit n w k) ((poissonMeasure r).real {k}) := by
  let p (k : ℕ) := (poissonMeasure r).real {k}
  have hp (k : ℕ) : 0<p k := by
    unfold p
    rw [poissonMeasure_real_singleton]
    positivity
  have hs : HasSum p 1 := by
    unfold p
    simp_rw [poissonMeasure_real_singleton]
    exact hasSum_one_poissonMeasure r
  have hi : Integrable (fun k ↦ log (p k)) (poissonMeasure r) := by
    simpa using (SkellamLeakage.poisson_log_integrable r hr).neg
  rw [Consistent,tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨E,hE,hgood⟩ := DiscreteGrowingSizeFace.separated_product_excluded
    ⟨hp,hs⟩ (fun _ ↦ rfl) hi s k hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=(E n)ᶜ ∪
      {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_cases he : w∈E n
  · exact Or.inr (hgood n w he _ (hnorm n w).1 (hnorm n w).2 (by
      simpa [Real.norm_eq_abs,p] using hw))
  · exact Or.inl he

/-- At the beta-negative-binomial Poisson apex, positive inverse labels
cannot cancel their first-order combined overdispersion. This inequality
holds globally in the exact chart, not just infinitesimally. -/
theorem bnbinom_combined_bound {m u v : ℝ} (hm : 0<m) (hu : 0≤u) (hv : 0≤v)
    (hphys : m*(u+v)≤1) :
    u+v ≤ 2*(1+m*u*v)*(BNBinomPoissonCorner.step m u v 1/m-1) := by
  have hden : 0<1+m*u*v := by positivity
  have hmul : m*u*v≤(u+v)/2 := by
    have h1 : m*u≤1 := by nlinarith [mul_nonneg hm.le hv]
    have h2 : m*v≤1 := by nlinarith [mul_nonneg hm.le hu]
    nlinarith [mul_le_mul_of_nonneg_right h1 hv,mul_le_mul_of_nonneg_right h2 hu]
  have he : (1+m*u*v)*(BNBinomPoissonCorner.step m u v 1/m-1) =
      u+v+u*v-m*u*v := by
    unfold BNBinomPoissonCorner.step
    norm_num
    field_simp [hm.ne',hden.ne']
    <;> ring
  rw [show 2*(1+m*u*v)*(BNBinomPoissonCorner.step m u v 1/m-1) =
      2*((1+m*u*v)*(BNBinomPoissonCorner.step m u v 1/m-1)) by ring,he]
  nlinarith [mul_nonneg hu hv]

theorem bnbinom_physical {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) :
    (r*b/(a+r+b))*(r⁻¹+b⁻¹)≤1 := by
  have hd : 0<a+r+b := by positivity
  have he : (r*b/(a+r+b))*(r⁻¹+b⁻¹)=(r+b)/(a+r+b) := by
    field_simp [hr.ne',hb.ne',hd.ne']; ring
  rw [he]
  exact (div_le_one hd).mpr (by linarith)

theorem continuous_consistent {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedAddCommGroup F] {P : Measure Ω} {x : E}
    {m : ℕ→Ω→E} {f : E→F} (hc : ContinuousAt f x) (hm : Consistent P m x) :
    Consistent P (fun n w ↦ f (m n w)) (f x) := by
  rw [Consistent,tendstoInMeasure_iff_norm] at hm ⊢
  intro ε hε
  obtain ⟨δ,hδ,h⟩ := Metric.tendsto_nhds_nhds.mp hc ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hm δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw
  by_contra! hh
  have hg := h (show dist (m n w) x<δ by simpa [dist_eq_norm] using hh)
  exact (not_lt_of_ge hw) (by simpa [dist_eq_norm] using hg)

theorem pair_consistent {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedAddCommGroup F] {P : Measure Ω} {x : E} {y : F}
    {m : ℕ→Ω→E} {f : ℕ→Ω→F} (hm : Consistent P m x) (hf : Consistent P f y) :
    Consistent P (fun n w ↦ (m n w,f n w)) (x,y) := by
  rw [Consistent,tendstoInMeasure_iff_norm] at hm hf ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hm ε hε).add (hf ε hε))
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  apply (measure_mono (t:={w | ε≤‖m n w-x‖} ∪ {w | ε≤‖f n w-y‖}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  change ε≤max ‖m n w-x‖ ‖f n w-y‖ at hw
  exact le_max_iff.mp hw

/-- The first two Poisson adjacent-ratio statistics are consistent
even when the competitor has a finite support. -/
theorem poisson_ratio_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w, (∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ fit n w 1/fit n w 0) (r:ℝ) ∧
    Consistent P (fun n w ↦ 2*fit n w 2/fit n w 1) (r:ℝ) := by
  have h k := cell_consistent r hr s fit hnorm hfit k
  have hrR : 0<(r:ℝ) := by exact_mod_cast hr
  have hp (k : ℕ) : 0<(poissonMeasure r).real {k} := by rw [poissonMeasure_real_singleton]; positivity
  have hA := continuous_consistent (f:=fun z : ℝ×ℝ ↦ z.2/z.1)
    (by fun_prop (disch := exact (hp 0).ne')) (pair_consistent (h 0) (h 1))
  have hB := continuous_consistent (f:=fun z : ℝ×ℝ ↦ 2*z.2/z.1)
    (by fun_prop (disch := exact (hp 1).ne')) (pair_consistent (h 1) (h 2))
  have eA : (poissonMeasure r).real {1}/(poissonMeasure r).real {0}=(r:ℝ) := by
    simp only [poissonMeasure_real_singleton]
    norm_num
  have eB : 2*(poissonMeasure r).real {2}/(poissonMeasure r).real {1}=(r:ℝ) := by
    simp only [poissonMeasure_real_singleton]
    norm_num
    field_simp [exp_ne_zero,hrR.ne']
  dsimp at hA hB
  rw [eA] at hA
  rw [eB] at hB
  exact ⟨hA,hB⟩

theorem combined_uniform {m u v c : ℝ} (hc : 0<c) (hmc : c≤m) (hu : 0≤u) (hv : 0≤v)
    (hphys : m*(u+v)≤1) :
    u+v ≤ (2+1/c)*(BNBinomPoissonCorner.step m u v 1/m-1) := by
  have hm := hc.trans_le hmc
  have hbound := bnbinom_combined_bound hm hu hv hphys
  have hA : m*u≤1 := by nlinarith [mul_nonneg hm.le hv]
  have hB : m*v≤1 := by nlinarith [mul_nonneg hm.le hu]
  have hC : m*u*v≤(u+v)/2 := by
    nlinarith [mul_le_mul_of_nonneg_right hA hv,mul_le_mul_of_nonneg_right hB hu]
  have hD : u+v≤1/c := (le_div_iff₀ hc).mpr (by
    have h := mul_le_mul_of_nonneg_right hmc (add_nonneg hu hv)
    nlinarith)
  have hE : 0≤BNBinomPoissonCorner.step m u v 1/m-1 := by
    by_contra! hn
    have hneg := mul_neg_of_pos_of_neg (show 0<2*(1+m*u*v) by positivity) hn
    linarith [add_nonneg hu hv]
  exact hbound.trans (mul_le_mul_of_nonneg_right (by linarith) hE)

/-- Consistency of the full Poisson apex chart (m,u,v), expressed as
m and the sum of positive inverse labels. The normalized probability
array is allowed to contain any other laws, provided the actual two
ratios have the stated beta-negative-binomial chart representation. -/
theorem bnbinom_chart_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w, (∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0))
    (m u v : ℕ→Ω→ℝ)
    (hchart : ∀ n w, 0<m n w ∧ 0≤u n w ∧ 0≤v n w ∧
      m n w*(u n w+v n w)≤1 ∧
      fit n w 1/fit n w 0=m n w ∧
      2*fit n w 2/fit n w 1=BNBinomPoissonCorner.step (m n w) (u n w) (v n w) 1) :
    Consistent P m (r:ℝ) ∧ Consistent P (fun n w ↦ u n w+v n w) 0 := by
  obtain ⟨hA,hB⟩ := poisson_ratio_consistent r hr s fit hnorm hfit
  simp_rw [(fun n w ↦ (hchart n w).2.2.2.2.1)] at hA
  simp_rw [(fun n w ↦ (hchart n w).2.2.2.2.2)] at hB
  refine ⟨hA,?_⟩
  have hrR : 0<(r:ℝ) := by exact_mod_cast hr
  have hQ := continuous_consistent
    (f:=fun z : ℝ×ℝ ↦ z.2/z.1-1)
    (by fun_prop (disch := exact hrR.ne')) (pair_consistent hA hB)
  change Consistent P (fun n w ↦ BNBinomPoissonCorner.step (m n w) (u n w) (v n w) 1/m n w-1)
    ((r:ℝ)/r-1) at hQ
  rw [div_self hrR.ne',sub_self] at hQ
  rw [Consistent,tendstoInMeasure_iff_norm] at hA hQ ⊢
  intro ε hε
  let c : ℝ := (r:ℝ)/2
  have hc : 0<c := half_pos hrR
  let B : ℝ := 2+1/c
  have hB0 : 0<B := by dsimp [B]; positivity
  have h1 := hA c hc
  have h2 := hQ (ε/B) (div_pos hε hB0)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using h1.add h2) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | c≤‖m n w-(r:ℝ)‖} ∪
    {w | ε/B≤‖BNBinomPoissonCorner.step (m n w) (u n w) (v n w) 1/m n w-1-0‖}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra hh
  have h1' : ‖m n w-(r:ℝ)‖<c := lt_of_not_ge fun h ↦ hh (Or.inl h)
  have h2' : ‖BNBinomPoissonCorner.step (m n w) (u n w) (v n w) 1/m n w-1-0‖<ε/B :=
    lt_of_not_ge fun h ↦ hh (Or.inr h)
  rw [Real.norm_eq_abs] at h1'
  have hmc : c≤m n w := by dsimp [c] at *; linarith [(abs_lt.mp h1').1]
  obtain ⟨_,hu,hv,hp,_,_⟩ := hchart n w
  have hb := combined_uniform hc hmc hu hv hp
  change ε≤‖u n w+v n w-0‖ at hw
  rw [sub_zero,Real.norm_of_nonneg (add_nonneg hu hv)] at hw
  rw [sub_zero,Real.norm_eq_abs] at h2'
  have hh' := (lt_div_iff₀ hB0).mp ((le_abs_self _).trans_lt h2')
  dsimp [B] at *
  nlinarith

/-- Specialization to the original normalized beta-negative-binomial masses.
The competition hypothesis is comparison with the Poisson closure face,
rather than a hypothetical finite-parameter Poisson representation. -/
theorem bnbinom_finite_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→BNBinomOrdered.Parameter)
    (hdom : ∀ n w, fit n w∈BNBinomOrdered.domain)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,BNBinomOrdered.mass (fit n w) (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ (fit n w).1*(fit n w).2.2/
      ((fit n w).2.1+(fit n w).1+(fit n w).2.2)) (r:ℝ) ∧
    Consistent P (fun n w ↦ (fit n w).1⁻¹+(fit n w).2.2⁻¹) 0 := by
  apply bnbinom_chart_consistent r hr s (fun n w k ↦ BNBinomOrdered.mass (fit n w) k)
    (fun n w ↦ ⟨fun k ↦ (BNBinomOrdered.mass_pos (hdom n w) k).le,
      BNBinomOrdered.mass_normalized (hdom n w)⟩) hfit
  intro n w
  let p := fit n w
  have hp := hdom n w
  have hrp : 0<p.1 := hp.1
  have hap : 0<p.2.1 := hp.2.1
  have hbp : 0<p.2.2 := hrp.trans_le hp.2.2
  refine ⟨by positivity,by positivity,by positivity,bnbinom_physical hrp hap hbp,?_,?_⟩
  · have h := BNBinomOrdered.step_eq hp 0
    simpa [BNBinomOrdered.step] using h
  · have h := BNBinomOrdered.step_eq hp 1
    rw [BNBinomPoissonCorner.step_actual hrp hap hbp] at h
    norm_num at h
    exact h

theorem hyper_combined_uniform {m u v c : ℝ} (hm : 0<m) (hmc : m≤c)
    (hu : u∈Icc 0 1) (hv : v∈Icc 0 1) :
    u+v ≤ 2*(1+c)*(1-HyperLargePopulationChart.poissonStep m u v 1/m) := by
  have hden : 0<1+m*u*v := by positivity [hu.1,hv.1]
  have hUV : u*v≤(u+v)/2 := by
    nlinarith [mul_le_mul_of_nonneg_right hu.2 hv.1,mul_le_mul_of_nonneg_right hv.2 hu.1]
  have he : (1+m*u*v)*(1-HyperLargePopulationChart.poissonStep m u v 1/m) =
      u+v-u*v+m*u*v := by
    unfold HyperLargePopulationChart.poissonStep
    norm_num
    field_simp [hm.ne',hden.ne']
    <;> ring
  have hD : 0≤1-HyperLargePopulationChart.poissonStep m u v 1/m := by
    have h : 0≤(1+m*u*v)*(1-HyperLargePopulationChart.poissonStep m u v 1/m) := by
      rw [he]
      nlinarith [mul_nonneg (mul_nonneg hm.le hu.1) hv.1,add_nonneg hu.1 hv.1]
    exact nonneg_of_mul_nonneg_right (by simpa [mul_comm] using h) hden
  have hR : 1+m*u*v≤1+c := by
    have hUV1 : u*v≤1 := by nlinarith [mul_le_mul_of_nonneg_right hu.2 hv.1,hv.2]
    nlinarith [mul_le_mul_of_nonneg_left hUV1 hm.le]
  calc
    _ ≤ 2*((1+m*u*v)*(1-HyperLargePopulationChart.poissonStep m u v 1/m)) := by
      rw [he]; nlinarith [mul_nonneg (mul_nonneg hm.le hu.1) hv.1]
    _ ≤ _ := by
      have ht := mul_le_mul_of_nonneg_right hR hD
      nlinarith

theorem hyper_chart_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w, (∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0))
    (m u v : ℕ→Ω→ℝ)
    (hchart : ∀ n w, 0<m n w ∧ u n w∈Icc 0 1 ∧ v n w∈Icc 0 1 ∧
      fit n w 1/fit n w 0=m n w ∧
      2*fit n w 2/fit n w 1=HyperLargePopulationChart.poissonStep (m n w) (u n w) (v n w) 1) :
    Consistent P m (r:ℝ) ∧ Consistent P (fun n w ↦ u n w+v n w) 0 := by
  obtain ⟨hA,hB⟩ := poisson_ratio_consistent r hr s fit hnorm hfit
  simp_rw [(fun n w ↦ (hchart n w).2.2.2.1)] at hA
  simp_rw [(fun n w ↦ (hchart n w).2.2.2.2)] at hB
  refine ⟨hA,?_⟩
  have hrR : 0<(r:ℝ) := by exact_mod_cast hr
  have hQ := continuous_consistent (f:=fun z : ℝ×ℝ ↦ 1-z.2/z.1)
    (by fun_prop (disch := exact hrR.ne')) (pair_consistent hA hB)
  change Consistent P (fun n w ↦ 1-HyperLargePopulationChart.poissonStep (m n w) (u n w) (v n w) 1/m n w)
    (1-(r:ℝ)/r) at hQ
  rw [div_self hrR.ne',sub_self] at hQ
  rw [Consistent,tendstoInMeasure_iff_norm] at hA hQ ⊢
  intro ε hε
  let B : ℝ := 2*(1+2*(r:ℝ))
  have hB0 : 0<B := by dsimp [B]; positivity
  have h1 := hA (r:ℝ) hrR
  have h2 := hQ (ε/B) (div_pos hε hB0)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using h1.add h2) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | (r:ℝ)≤‖m n w-(r:ℝ)‖} ∪
    {w | ε/B≤‖1-HyperLargePopulationChart.poissonStep (m n w) (u n w) (v n w) 1/m n w-0‖}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra hh
  have h1' : ‖m n w-(r:ℝ)‖<(r:ℝ) := lt_of_not_ge fun h ↦ hh (Or.inl h)
  have h2' : ‖1-HyperLargePopulationChart.poissonStep (m n w) (u n w) (v n w) 1/m n w-0‖<ε/B :=
    lt_of_not_ge fun h ↦ hh (Or.inr h)
  rw [Real.norm_eq_abs] at h1'
  have hmc : m n w≤2*(r:ℝ) := by linarith [(abs_lt.mp h1').2]
  obtain ⟨hm,hu,hv,_,_⟩ := hchart n w
  have hb := hyper_combined_uniform hm hmc hu hv
  change ε≤‖u n w+v n w-0‖ at hw
  rw [sub_zero,Real.norm_of_nonneg (add_nonneg hu.1 hv.1)] at hw
  rw [sub_zero,Real.norm_eq_abs] at h2'
  have hh' := (lt_div_iff₀ hB0).mp ((le_abs_self _).trans_lt h2')
  dsimp [B] at *
  nlinarith

end Asymptotics.PoissonCornerCellConsistency
end
