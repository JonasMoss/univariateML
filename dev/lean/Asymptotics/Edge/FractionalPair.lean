module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# Joint crossing probabilities at two fractional power edges

Two sums supported on disjoint rare windows have threshold-event covariance
at most n times the product of the window probabilities. Conditioning on
the last observation proves the estimate uniformly in both thresholds.

## Deviations

The endpoint results concern fixed tests of the two scores, including
infeasibility. They do not address joint convergence with a regular score
or uniform approximation of the likelihood.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.Endpoint hiding sampleWindowSum sampleDistance sampleCutCrossing sampleCutScore

namespace Asymptotics.Edge
namespace Pair

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure ν] in
private theorem split_last (s : IIDSample P ν) (n : ℕ) (E : Set (X × (Finset.range n → X)))
    (hE : MeasurableSet E) :
    P.real {ω | (s.obs n ω, fun i : Finset.range n ↦ s.obs i ω) ∈ E} =
      ∫ x, P.real {ω | (x, fun i : Finset.range n ↦ s.obs i ω) ∈ E} ∂ν ∧
    Measurable (fun x ↦ P.real {ω | (x, fun i : Finset.range n ↦ s.obs i ω) ∈ E}) := by
  let Y := fun ω (i : Finset.range n) ↦ s.obs i ω
  have hY : AEMeasurable Y P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  have hi := iIndepFun.indepFun_finset₀ {n} (Finset.range n) (by simp) s.independent
    (fun i ↦ (s.law i).aemeasurable)
  let j : ({n} : Finset ℕ) := ⟨n, by simp⟩
  have hI : IndepFun (s.obs n) Y P := hi.comp (measurable_pi_apply j) measurable_id
  have hm : Measurable (fun x ↦ (P.map Y) (Prod.mk x ⁻¹' E)) := measurable_measure_prodMk_left hE
  have he (x : X) : P.real {ω | (x, Y ω) ∈ E} = ((P.map Y) (Prod.mk x ⁻¹' E)).toReal := by
    rw [Measure.map_apply_of_aemeasurable hY (hE.preimage (by fun_prop))]
    rfl
  constructor
  · change P.real ((fun ω ↦ (s.obs n ω,Y ω)) ⁻¹' E) = ∫ x, P.real {ω | (x,Y ω) ∈ E} ∂ν
    simp_rw [he]
    rw [integral_toReal hm.aemeasurable (ae_of_all _ fun x ↦ measure_lt_top _ _),
      ← Measure.prod_apply hE, measureReal_def,
      ← Measure.map_apply_of_aemeasurable ((s.law n).aemeasurable.prodMk hY) hE,
      hI.map_prod_eq_prod_map_map (s.law n).aemeasurable hY, (s.law n).map_eq]
  · change Measurable (fun x ↦ P.real {ω | (x,Y ω) ∈ E})
    simp_rw [he]
    exact hm.ennreal_toReal

@[expose] def test (s : IIDSample P ν) (f : X → ℝ) (n : ℕ) (u : ℝ) : Set Ω :=
  {ω | u < ∑ i ∈ Finset.range n, f (s.obs i ω)}

omit [IsProbabilityMeasure ν] in
private theorem pair_step (s : IIDSample P ν) {f g : X → ℝ} (hf : Measurable f)
    (hg : Measurable g) (n : ℕ) (u v : ℝ) :
    P.real (test s f (n+1) u ∩ test s g (n+1) v) =
      ∫ x, P.real (test s f n (u-f x) ∩ test s g n (v-g x)) ∂ν ∧
    Measurable (fun x ↦ P.real (test s f n (u-f x) ∩ test s g n (v-g x))) := by
  let E : Set (X × (Finset.range n → X)) :=
    {z | u-f z.1 < ∑ i, f (z.2 i)} ∩ {z | v-g z.1 < ∑ i, g (z.2 i)}
  have hm : MeasurableSet E := (measurableSet_lt (by fun_prop) (by fun_prop)).inter
    (measurableSet_lt (by fun_prop) (by fun_prop))
  have h := split_last s n E hm
  have he (k : X → ℝ) (ω : Ω) : ∑ i : Finset.range n, k (s.obs i ω) =
      ∑ i ∈ Finset.range n, k (s.obs i ω) := Finset.sum_coe_sort _ (fun i ↦ k (s.obs i ω))
  simp only [E, mem_inter_iff, mem_ofPred_eq, he, sub_lt_iff_lt_add] at h
  simpa only [test, Finset.sum_range_succ, ofPred_and, sub_lt_iff_lt_add] using h

omit [IsProbabilityMeasure ν] in
private theorem step (s : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (n : ℕ) (u : ℝ) :
    P.real (test s f (n+1) u) = ∫ x, P.real (test s f n (u-f x)) ∂ν ∧
    Measurable (fun x ↦ P.real (test s f n (u-f x))) := by
  simpa [test] using pair_step s hf (measurable_const (a := (0:ℝ))) n u (-1)

private theorem mean_shift {F : X → ℝ} (hF : Measurable F)
    (hF' : ∀ x, F x ∈ Icc (0 : ℝ) 1) {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1)
    {A : Set X} (hA : MeasurableSet A) (h : ∀ x ∉ A, F x = a) :
    |(∫ x, F x ∂ν) - a| ≤ ν.real A := by
  have hI : Integrable F ν := ⟨hF.aestronglyMeasurable, HasFiniteIntegral.of_bounded
    (C:=1) (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs, abs_of_nonneg (hF' x).1]; exact (hF' x).2)⟩
  have he : (∫ x, F x ∂ν)-a = ∫ x in A, F x-a ∂ν := by
    rw [← integral_indicator hA]
    have ha' : A.indicator (fun x ↦ F x-a) = fun x ↦ F x-a := by
      funext x
      by_cases hx : x ∈ A
      · rw [indicator_of_mem hx]
      · rw [indicator_of_notMem hx, h x hx, sub_self]
    rw [ha', integral_sub hI (integrable_const _)]
    simp
  rw [he, ← Real.norm_eq_abs]
  have hh := norm_integral_le_of_norm_le_const (μ:=ν.restrict A) (C:=1)
    (f:=fun x ↦ F x-a) (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_le]
      constructor <;> linarith [(hF' x).1,(hF' x).2,ha.1,ha.2])
  simpa [measureReal_def] using hh

/-- Uniform finite-sample decorrelation for arbitrary signed contributions
supported on disjoint sets. Thresholds can depend on the sample size. -/
theorem disjoint_sum_bound (s : IIDSample P ν) {f g : X → ℝ}
    (hf : Measurable f) (hg : Measurable g) {A B : Set X}
    (hA : MeasurableSet A) (hB : MeasurableSet B) (hd : Disjoint A B)
    (ha : ∀ x ∉ A, f x = 0) (hb : ∀ x ∉ B, g x = 0)
    (n : ℕ) (u v : ℝ) :
    |P.real (test s f n u ∩ test s g n v) - P.real (test s f n u)*P.real (test s g n v)| ≤
      (n:ℝ)*(ν.real A*ν.real B) := by
  induction n generalizing u v with
  | zero =>
    by_cases hu : u < 0 <;> simp [test,hu]
  | succ n ih =>
    let a := P.real (test s f n u)
    let b := P.real (test s g n v)
    let F (x : X) := P.real (test s f n (u-f x))
    let G (x : X) := P.real (test s g n (v-g x))
    let J (x : X) := P.real (test s f n (u-f x) ∩ test s g n (v-g x))
    obtain ⟨hf₁,hF⟩ := step s hf n u
    obtain ⟨hg₁,hG⟩ := step s hg n v
    obtain ⟨hj₁,hJ⟩ := pair_step s hf hg n u v
    have h₁ : ∀ x ∉ A, F x = a := fun x hx ↦ by simp [F,ha x hx,a]
    have h₂ : ∀ x ∉ B, G x = b := fun x hx ↦ by simp [G,hb x hx,b]
    have hi (E : X → Set Ω) (hm : Measurable (fun x ↦ P.real (E x))) :
        Integrable (fun x ↦ P.real (E x)) ν :=
      ⟨hm.aestronglyMeasurable, HasFiniteIntegral.of_bounded (C:=1)
        (ae_of_all _ fun x ↦ by
          rw [Real.norm_eq_abs, abs_of_nonneg measureReal_nonneg]
          exact measureReal_le_one)⟩
    have hFi : Integrable F ν := hi _ hF
    have hGi : Integrable G ν := hi _ hG
    have hJi : Integrable J ν := hi _ hJ
    have hh : |(∫ x, J x - b*F x - a*G x + a*b ∂ν)| ≤ (n:ℝ)*(ν.real A*ν.real B) := by
      rw [← Real.norm_eq_abs]
      have hpt (x : X) : ‖J x - b*F x - a*G x + a*b‖ ≤ (n:ℝ)*(ν.real A*ν.real B) := by
        have he : J x - b*F x - a*G x + a*b = J x-F x*G x := by
          by_cases hx : x ∈ A
          · rw [h₂ x (fun h ↦ disjoint_left.mp hd hx h)]
            ring
          · rw [h₁ x hx]
            ring
        rw [he,Real.norm_eq_abs]
        exact ih _ _
      simpa using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ hpt)
    have hsub : Integrable (fun x ↦ J x - b*F x) ν := hJi.sub (hFi.const_mul b)
    have hadd : Integrable (fun x ↦ J x - b*F x - a*G x) ν := hsub.sub (hGi.const_mul a)
    rw [integral_add hadd (integrable_const _),
      integral_sub hsub (hGi.const_mul a),
      integral_sub hJi (hFi.const_mul b), integral_const_mul, integral_const_mul,
      integral_const, probReal_univ, one_smul] at hh
    have hm := mul_le_mul (mean_shift (ν:=ν) hF (fun _ ↦ ⟨measureReal_nonneg, measureReal_le_one⟩)
      ⟨measureReal_nonneg, measureReal_le_one⟩ hA h₁)
      (mean_shift (ν:=ν) hG (fun _ ↦ ⟨measureReal_nonneg, measureReal_le_one⟩)
      ⟨measureReal_nonneg, measureReal_le_one⟩ hB h₂) (abs_nonneg _) measureReal_nonneg
    rw [hj₁,hf₁,hg₁,Nat.cast_succ,add_mul,one_mul]
    change |(∫ x, J x ∂ν) - (∫ x, F x ∂ν)*(∫ x, G x ∂ν)| ≤ _
    rw [show (∫ x, J x ∂ν) - (∫ x, F x ∂ν)*(∫ x, G x ∂ν) =
      ((∫ x, J x ∂ν) - b*(∫ x, F x ∂ν) - a*(∫ x, G x ∂ν) + a*b) -
      ((∫ x, F x ∂ν)-a)*((∫ x, G x ∂ν)-b) by ring]
    exact (abs_sub _ _).trans (add_le_add hh (by rw [abs_mul]; exact hm))

variable {μ : Measure ℝ} [IsProbabilityMeasure μ] {c α : ℝ}
open Window

/-- Full one-sided threshold test, counting infeasibility as a crossing. -/
@[expose] def crossing (c α : ℝ) (s : IIDSample P μ) (v t : ℝ) (n : ℕ) : Set Ω :=
  {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
    t < score μ α (scale c α n) n (fun i ↦ s.obs i ω) v}

omit [IsProbabilityMeasure μ] [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem cut_test (s : IIDSample P ν) (S : IIDSample P μ) {d : X → ℝ}
    (hd : Measurable d) (hS : ∀ i ω, S.obs i ω = d (s.obs i ω))
    (hα : 1 < α) (n M : ℕ) (hr : 0 < scale c α n) (v t : ℝ)
    (ht : 0 < α * (M : ℝ) ^ (α - 1) + t) :
    ∃ (f : X → ℝ) (u : ℝ), Measurable f ∧
      (∀ x ∉ d ⁻¹' Iic ((M:ℝ)/scale c α n), f x = 0) ∧
      sampleCutCrossing (c:=c) (α:=α) S n M v t = test s f n u := by
  classical
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  have hs (n : ℕ) : sampleCutCrossing (c:=c) (α:=α) S n M v t =
      {ω | H < sampleWindowSum (c:=c) (α:=α) S n M (cappedInverse C v) ω} := by
    ext ω
    let A := (Finset.range n).filter (fun i ↦ sampleDistance c α S n i ω ∈ Ioc (0:ℝ) (M:ℝ))
    let y := fun i ↦ sampleDistance c α S n i ω
    have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = sampleWindowSum (c:=c) (α:=α) S n M f ω := by
      unfold A
      rw [Finset.sum_filter]
      unfold sampleWindowSum
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
      · rw [ite_eq_left hi, indicator_of_mem hi]
      · rw [ite_eq_right hi, indicator_of_notMem hi]
    have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ↔
        (∃ i ∈ A, y i+v ≤ 0) := by
      simp [A, y, and_assoc]
    change ((∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ∨
      t < (α-1)*sampleWindowSum (c:=c) (α:=α) S n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
      H < sampleWindowSum (c:=c) (α:=α) S n M (cappedInverse C v) ω
    rw [hbad, ← he, ← he]
    have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
        H < ∑ i ∈ A, (y i+v)⁻¹ := by
      unfold H
      rw [div_lt_iff₀ (sub_pos.mpr hα)]
      constructor <;> intro h <;> linarith
    rw [hh]
    exact cappedInverse_crossing A y hH hC
  let w (x : X) := (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v) (scale c α n * d x)
  refine ⟨w,H,((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp
    (hd.const_mul _),?_,?_⟩
  · intro x hx
    apply indicator_of_notMem
    exact fun h ↦ hx ((le_div_iff₀ hr).mpr (by rw [mul_comm]; exact h.2))
  · rw [hs]
    simp only [test, sampleWindowSum, sampleDistance, hS, w]

/-- A lower and upper test in a single fixed window, valid also after
intersection with any other event. -/
private theorem sandwich (h : EdgeLaw μ c α) {p : ℝ → ℝ}
    (hp : EdgeDensity μ c α p) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P μ) (v t : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    let L := (poissonLaw α).real (poissonThresholdCrossing α v t)
    ∃ (M : ℕ) (a b : ℝ), 0 < M ∧ 0 < α*(M:ℝ)^(α-1)+a ∧ 0 < α*(M:ℝ)^(α-1)+b ∧
      ∀ᶠ n in atTop, ∃ E : Set Ω, P.real E ≤ δ ∧
        sampleCutCrossing (c:=c) (α:=α) s n M v a ≤ᵐ[P] crossing c α s v t n ∪ E ∧
        crossing c α s v t n ≤ᵐ[P] sampleCutCrossing (c:=c) (α:=α) s n M v b ∪ E ∧
        L - 3*δ < P.real (sampleCutCrossing (c:=c) (α:=α) s n M v a) ∧
        P.real (sampleCutCrossing (c:=c) (α:=α) s n M v b) < L + 3*δ := by
  dsimp only
  obtain ⟨C,hC,hbound⟩ := inverse_tail_bound h hp h1 h2
  have hbound' (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      Window.tailSecond μ (scale c α n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0:ℕ)] with n hb hn
    rwa [Window.tailSecond_eq (scale_pos h hn)]
  let Q := poissonLaw α
  let L := Q.real (poissonThresholdCrossing α v t)
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa only [e,one_div] using hh'
  have heplus : Tendsto (fun k ↦ t+e k) atTop (𝓝 t) := by
    simpa using he.const_add t
  have heminus : Tendsto (fun k ↦ t-e k) atTop (𝓝 t) := by
    simpa using tendsto_const_nhds.sub he
  have hplus := Window.poissonThresholdCrossing_continuous h1 h2 v t heplus
  have hminus := Window.poissonThresholdCrossing_continuous h1 h2 v t heminus
  obtain ⟨k,hk₁,hk₂⟩ := ((hplus.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hminus.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hL : L-δ < Q.real (poissonThresholdCrossing α v (t+ε)) := hk₁
  have hU : Q.real (poissonThresholdCrossing α v (t-ε)) < L+δ := hk₂
  have hcut₁ := poissonCutCrossing_limit h1 h2 v (t+ε)
  have hcut₂ := poissonCutCrossing_limit h1 h2 v (t-ε)
  have herror := Window.errorBound_dyadic h2 C v ε
  have hpow : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  have hd : Tendsto (fun q : ℕ ↦ α*((2^q:ℕ):ℝ)^(α-1)) atTop atTop :=
    ((tendsto_rpow_atTop (sub_pos.mpr h1)).comp hpow).const_mul_atTop (by linarith)
  obtain ⟨q,hq₁,hq₂,hq₃,hq₄,hq₅⟩ :=
    ((hcut₁.eventually (Ioi_mem_nhds (show L-2*δ<
          Q.real (poissonThresholdCrossing α v (t+ε)) by linarith))).and
      ((hcut₂.eventually (Iio_mem_nhds (show
          Q.real (poissonThresholdCrossing α v (t-ε))<L+2*δ by linarith))).and
        ((herror.eventually (Iio_mem_nhds hδ)).and
          ((hpow.eventually (eventually_gt_atTop (2*|v|+1))).and
            (hd.eventually (eventually_gt_atTop (|t|+ε))))))).exists
  let M : ℕ := 2^q
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by
    change 2*|v|+1 < (M:ℝ) at hq₄
    linarith
  have hMsmall : |v| ≤ (M:ℝ) := by linarith [abs_nonneg v]
  have hMp : 0 < α*(M:ℝ)^(α-1)+(t+ε) := by
    change |t|+ε < α*(M:ℝ)^(α-1) at hq₅
    linarith [neg_abs_le t]
  have hMm : 0 < α*(M:ℝ)^(α-1)+(t-ε) := by
    change |t|+ε < α*(M:ℝ)^(α-1) at hq₅
    linarith [neg_abs_le t]
  have hc₁ : L-2*δ < Q.real (poissonCutCrossing α M v (t+ε)) := hq₁
  have hc₂ : Q.real (poissonCutCrossing α M v (t-ε)) < L+2*δ := hq₂
  have herr : Window.errorBound C α M v ε < δ := hq₃
  have hs₁ := Window.fixed_window_crossing_limit h hp h1 s M v (t+ε) hMp
  have hs₂ := Window.fixed_window_crossing_limit h hp h1 s M v (t-ε) hMm
  refine ⟨M,t+ε,t-ε,hM,hMp,hMm,?_⟩
  filter_upwards [
    hs₁.eventually (Ioi_mem_nhds (show L-3*δ<Q.real (poissonCutCrossing α M v (t+ε)) by linarith)),
    hs₂.eventually (Iio_mem_nhds (show Q.real (poissonCutCrossing α M v (t-ε))<L+3*δ by linarith)),
    Window.cutError_bound h hp h1 s hC hbound' M hM hMv hε,
    eventually_gt_atTop (0:ℕ)] with n hn₁ hn₂ hn₃ hn
  let E : Set Ω := {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
    t < score μ α (scale c α n) n (fun i ↦ s.obs i ω) v}
  let H := cutError (c:=c) (α:=α) s n M v ε
  have hb (ω : Ω) (hw : ∀ i, 0 < sampleDistance c α s n i ω) :
      (∃ i < n, sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
        sampleDistance c α s n i ω+v ≤ 0) ↔
      ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v := by
    unfold feasible
    push Not
    constructor
    · rintro ⟨i,hi,_,hh⟩
      exact ⟨i,hi,hh⟩
    · rintro ⟨i,hi,hh⟩
      have hh' : sampleDistance c α s n i ω+v ≤ 0 := hh
      have hmem : sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) :=
        ⟨hw i,by linarith [neg_abs_le v]⟩
      exact ⟨i,hi,hmem,hh⟩
  have hsub₁ : sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε) ≤ᵐ[P] E∪H := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_cases hh : ω ∈ H
    · exact Or.inr hh
    · left
      change (_ ∨ t+ε < sampleCutScore (c:=c) (α:=α) s n M v ω) at he
      rw [hb ω hw] at he
      rcases he with hbad | hs
      · exact Or.inl hbad
      · right
        have hlt : |score μ α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).1]
  have hsub₂ : E ≤ᵐ[P] sampleCutCrossing (c:=c) (α:=α) s n M v (t-ε) ∪ H := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_cases hh : ω ∈ H
    · exact Or.inr hh
    · left
      change (_ ∨ t-ε < sampleCutScore (c:=c) (α:=α) s n M v ω)
      rw [hb ω hw]
      rcases he with hbad | hs
      · exact Or.inl hbad
      · right
        have hlt : |score μ α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).2]
  exact ⟨H,hn₃.trans herr.le,hsub₁,hsub₂,hn₁,hn₂⟩

private theorem bounded_product {a b x y δ : ℝ}
    (hb : b ∈ Icc (0 : ℝ) 1) (hx : x ∈ Icc (0 : ℝ) 1)
    (hδ : 0 < δ) (h₁ : a ≤ x + 3 * δ) (h₂ : b ≤ y + 3 * δ) :
    a * b ≤ x * y + 6 * δ := by
  have h := mul_le_mul_of_nonneg_right h₁ hb.1
  have k := mul_le_mul_of_nonneg_left h₂ hx.1
  nlinarith [hb.2,hx.2]

private theorem inter_error {A B C D E F : Set Ω}
    (ha : A ≤ᵐ[P] C ∪ E) (hb : B ≤ᵐ[P] D ∪ F) :
    P.real (A ∩ B) ≤ P.real (C ∩ D) + (P.real E + P.real F) := by
  have hs : A ∩ B ≤ᵐ[P] (C ∩ D) ∪ (E ∪ F) := by
    filter_upwards [ha,hb] with ω ha' hb'
    rintro ⟨h₁,h₂⟩
    rcases ha' h₁ with h|h
    · rcases hb' h₂ with k|k
      · exact Or.inl ⟨h,k⟩
      · exact Or.inr (Or.inr k)
    · exact Or.inr (Or.inl h)
  exact (measureReal_mono_ae' hs).trans
    ((measureReal_union_le _ _).trans (add_le_add le_rfl (measureReal_union_le _ _)))

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] [IsProbabilityMeasure μ] in
private theorem window_mass (s : IIDSample P ν) (S : IIDSample P μ) {d : X → ℝ}
    (hd : Measurable d) (hS : ∀ i ω, S.obs i ω = d (s.obs i ω))
    (h : EdgeLaw μ c α) {M : ℕ} (hM : 0 < M) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (d ⁻¹' Iic ((M:ℝ)/scale c α n))) atTop
      (𝓝 ((M:ℝ)^α)) := by
  have he : μ = ν.map d := by
    have hi := (show HasLaw d (ν.map d) ν from ⟨hd.aemeasurable,rfl⟩).comp (s.law 0)
    rw [← (S.law 0).map_eq, show S.obs 0 = d ∘ s.obs 0 from funext (hS 0)]
    exact hi.map_eq
  apply (scaled_tail h (M:ℝ) (Nat.cast_pos.mpr hM)).congr
  intro n
  rw [he, measureReal_def,Measure.map_apply hd measurableSet_Iic]
  rfl

variable {ρ : Measure ℝ} [IsProbabilityMeasure ρ] {k β : ℝ}

/-- Two distinct fractional edges of one iid sample have asymptotically
independent compensated score crossings. The powers, coefficients, shifts
and thresholds may differ. No independence of the two distances is assumed. -/
theorem fractional_crossing_pair (s : IIDSample P ν)
    (S : IIDSample P μ) (T : IIDSample P ρ) {d e : X → ℝ}
    (hd : Measurable d) (he : Measurable e)
    (hS : ∀ i ω, S.obs i ω = d (s.obs i ω)) (hT : ∀ i ω, T.obs i ω = e (s.obs i ω))
    {w : ℝ} (hw : 0 < w) (hsep : ∀ x, w ≤ d x + e x)
    (hl : EdgeLaw μ c α) {p : ℝ → ℝ} (hp : EdgeDensity μ c α p) (hα : 1 < α) (hα' : α < 2)
    (hr : EdgeLaw ρ k β) {q : ℝ → ℝ} (hq : EdgeDensity ρ k β q) (hβ : 1 < β) (hβ' : β < 2)
    (u v a b : ℝ) :
    Tendsto (fun n ↦ P.real (crossing c α S u a n ∩ crossing k β T v b n)) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α u a) *
        (poissonLaw β).real (poissonThresholdCrossing β v b))) := by
  let L := (poissonLaw α).real (poissonThresholdCrossing α u a)
  let R := (poissonLaw β).real (poissonThresholdCrossing β v b)
  have hL : L ∈ Icc (0:ℝ) 1 := by
    let := canonical_probability α
    exact ⟨measureReal_nonneg, measureReal_le_one⟩
  have hR : R ∈ Icc (0:ℝ) 1 := by
    let := canonical_probability β
    exact ⟨measureReal_nonneg, measureReal_le_one⟩
  change Tendsto _ atTop (𝓝 (L*R))
  rw [Metric.tendsto_nhds]
  intro ε hε
  let δ := ε/10
  have hδ : 0 < δ := by unfold δ; positivity
  obtain ⟨M,a₁,a₂,hM,ha₁,ha₂,hs⟩ := sandwich hl hp hα hα' S u a hδ
  obtain ⟨N,b₁,b₂,hN,hb₁,hb₂,ht⟩ := sandwich hr hq hβ hβ' T v b hδ
  let A (n : ℕ) := d ⁻¹' Iic ((M:ℝ)/scale c α n)
  let B (n : ℕ) := e ⁻¹' Iic ((N:ℝ)/scale k β n)
  have hmass : Tendsto (fun n : ℕ ↦ (n:ℝ)*(ν.real (A n)*ν.real (B n))) atTop (𝓝 0) := by
    have h := ((window_mass s S hd hS hl hM).mul
      (window_mass s T he hT hr hN)).div_atTop tendsto_natCast_atTop_atTop
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change ((n:ℝ)*ν.real (A n)*((n:ℝ)*ν.real (B n)))/(n:ℝ) = _
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  have hsmall : Tendsto (fun n ↦ (M:ℝ)/scale c α n + (N:ℝ)/scale k β n) atTop (𝓝 0) := by
    simpa using ((tendsto_const_nhds (x:=(M:ℝ))).div_atTop (scale_tendsto hl)).add
      ((tendsto_const_nhds (x:=(N:ℝ))).div_atTop (scale_tendsto hr))
  filter_upwards [hs,ht,hmass.eventually (gt_mem_nhds hδ),hsmall.eventually (gt_mem_nhds hw),
    eventually_gt_atTop (0:ℕ)] with n hsn htn hm hsm hn
  obtain ⟨E,hE,hE₁,hE₂,hL₁,hL₂⟩ := hsn
  obtain ⟨F,hF,hF₁,hF₂,hR₁,hR₂⟩ := htn
  have hdis : Disjoint (A n) (B n) := disjoint_left.mpr fun x hx hy ↦
    hsm.not_ge ((hsep x).trans (add_le_add hx hy))
  have hbound (i j : ℝ) (hi : 0 < α*(M:ℝ)^(α-1)+i) (hj : 0 < β*(N:ℝ)^(β-1)+j) :
      let I := sampleCutCrossing (c:=c) (α:=α) S n M u i
      let J := sampleCutCrossing (c:=k) (α:=β) T n N v j
      |P.real (I ∩ J) - P.real I * P.real J| ≤ δ := by
    obtain ⟨f,x,hf,hf',hx⟩ := cut_test s S hd hS hα n M (scale_pos hl hn) u i hi
    obtain ⟨g,y,hg,hg',hy⟩ := cut_test s T he hT hβ n N (scale_pos hr hn) v j hj
    dsimp only
    rw [hx,hy]
    exact (disjoint_sum_bound s hf hg (measurableSet_Iic.preimage hd)
      (measurableSet_Iic.preimage he) hdis hf' hg' n x y).trans hm.le
  have h₁ := (abs_le.mp (hbound a₁ b₁ ha₁ hb₁)).1
  have h₂ := (abs_le.mp (hbound a₂ b₂ ha₂ hb₂)).2
  have hprob (U : Set Ω) : P.real U ∈ Icc (0:ℝ) 1 := ⟨measureReal_nonneg,measureReal_le_one⟩
  have h₃ := bounded_product (a:=L) hR
    (hprob (sampleCutCrossing (c:=c) (α:=α) S n M u a₁))
    (y:=P.real (sampleCutCrossing (c:=k) (α:=β) T n N v b₁))
    hδ (sub_le_iff_le_add.mp hL₁.le) (sub_le_iff_le_add.mp hR₁.le)
  have h₄ := bounded_product (a:=P.real (sampleCutCrossing (c:=c) (α:=α) S n M u a₂))
    (hprob (sampleCutCrossing (c:=k) (α:=β) T n N v b₂)) hL (y:=R) hδ hL₂.le hR₂.le
  have h₅ := inter_error hE₁ hF₁
  have h₆ := inter_error hE₂ hF₂
  have hε' : ε = 10*δ := by unfold δ; ring
  rw [Real.dist_eq,abs_lt]
  constructor <;> linarith only [h₁,h₂,h₃,h₄,h₅,h₆,hE,hF,hε',hδ]

end Pair
end Asymptotics.Edge

end
