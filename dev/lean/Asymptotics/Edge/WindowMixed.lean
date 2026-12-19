module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false

/-! # Fractional endpoint crossings jointly with ordinary scores

For a power edge `EdgeLaw ν c α` with `1 < α < 2`, the compensated
inverse-distance score crossing and any square-integrable ordinary score
with a CLT have the product limit (`fractional_mixed_crossing`). A fixed
window crossing is a threshold of a bounded mark sum
(`cut_crossing_as_mark_sum`), so `Endpoint.rare_window_mixed_limit` factors it
from the score (`fixed_window_mixed_limit`); the window cut error and the
Poisson threshold continuity remove the window. `crossing_disagreement` and
`mixed_tail_transfer` move the limit to an estimator whose score differs
from the raw score by a vanishing error. -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.Edge.Window
open Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- Difference of two restricted bounded integrals: one-sided inclusion
up to a rare error and the difference of event probabilities suffice. -/
theorem mixed_integral_diff_bound {E F H : Set Ω} (hE : NullMeasurableSet E P)
    (hF : NullMeasurableSet F P) {g : Ω → ℂ} (hg : AEMeasurable g P)
    (hg1 : ∀ ω, ‖g ω‖ ≤ 1) (hsub : E ≤ᵐ[P] F ∪ H) :
    ‖(∫ ω in F,g ω ∂P)-(∫ ω in E,g ω ∂P)‖ ≤ P.real F-P.real E+2*P.real H := by
  have hgi : Integrable g P :=
    ⟨hg.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hg1)⟩
  have he : E \ F ≤ᵐ[P] H := by
    filter_upwards [hsub] with ω hω hw
    rcases hω hw.1 with h | h
    · exact (hw.2 h).elim
    · exact h
  have hErr : P.real (E \ F) ≤ P.real H := ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae he)
  have hEF := measureReal_inter_add_sdiff₀ (μ:=P) (s:=E) hF
  have hFE := measureReal_inter_add_sdiff₀ (μ:=P) (s:=F) hE
  rw [inter_comm F E] at hFE
  have hpoint (ω : Ω) : ‖F.indicator g ω-E.indicator g ω‖ ≤
      (F \ E).indicator (fun _ ↦ (1:ℝ)) ω+(E \ F).indicator (fun _ ↦ (1:ℝ)) ω := by
    by_cases h₁ : ω ∈ F <;> by_cases h₂ : ω ∈ E <;>
      simp [h₁,h₂,hg1 ω]
  have hi : Integrable (fun ω ↦ ‖F.indicator g ω-E.indicator g ω‖) P :=
    ((hgi.indicator₀ hF).sub (hgi.indicator₀ hE)).norm
  have hI : Integrable (fun ω ↦ (F \ E).indicator (fun _ ↦ (1:ℝ)) ω+
      (E \ F).indicator (fun _ ↦ (1:ℝ)) ω) P :=
    ((integrable_const _).indicator₀ (hF.diff hE)).add
      ((integrable_const _).indicator₀ (hE.diff hF))
  rw [← integral_indicator₀ hF,← integral_indicator₀ hE,
    ← integral_sub (hgi.indicator₀ hF) (hgi.indicator₀ hE)]
  calc
    _ ≤ ∫ ω, ‖F.indicator g ω-E.indicator g ω‖ ∂P := norm_integral_le_integral_norm _
    _ ≤ ∫ ω, ((F \ E).indicator (fun _ ↦ (1:ℝ)) ω+(E \ F).indicator (fun _ ↦ (1:ℝ)) ω) ∂P :=
      integral_mono hi hI hpoint
    _ = P.real (F \ E)+P.real (E \ F) := by
      rw [integral_add ((integrable_const _).indicator₀ (hF.diff hE))
        ((integrable_const _).indicator₀ (hE.diff hF)),
        integral_indicator₀ (hF.diff hE),integral_indicator₀ (hE.diff hF)]
      simp [measureReal_def]
    _ ≤ _ := by linarith

theorem cut_crossing_as_mark_sum {ν : Measure ℝ} {c α : ℝ} (hα : 1 < α) (s : IIDSample P ν)
    (n M : ℕ) (v t : ℝ) {C : ℝ}
    (hH : 0 < (α*(M:ℝ)^(α-1)+t)/(α-1))
    (hC : (α*(M:ℝ)^(α-1)+t)/(α-1) < C) :
    Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t =
      {ω | (α*(M:ℝ)^(α-1)+t)/(α-1) <
        ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator (Endpoint.cappedInverse C v)
          (Edge.scale c α n * s.obs i ω)} := by
  classical
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  ext ω
  let A := (Finset.range n).filter (fun i ↦ Edge.Window.sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ))
  let y := fun i ↦ Edge.Window.sampleDistance c α s n i ω
  have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M f ω := by
    unfold A
    rw [Finset.sum_filter]
    unfold Edge.Window.sampleWindowSum
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
    · rw [ite_eq_left hi,indicator_of_mem hi]
    · rw [ite_eq_right hi,indicator_of_notMem hi]
  have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ↔
      (∃ i ∈ A, y i+v ≤ 0) := by simp [A,y,and_assoc]
  change ((∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ∨
    t < (α-1)*Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
    H < Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M (Endpoint.cappedInverse C v) ω
  rw [hbad,← he,← he]
  have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
      H < ∑ i ∈ A, (y i+v)⁻¹ := by
    unfold H
    rw [div_lt_iff₀ (sub_pos.mpr hα)]
    constructor <;> intro h <;> linarith
  rw [hh]
  exact Endpoint.cappedInverse_crossing A y hH hC


/-- The characteristic factor of a single observation can be replaced
by its mean on every fixed rescaled endpoint window. This formulation
also admits scores with infinite second moment at the opposite edge. -/
@[expose] def RareRows (ν : Measure ℝ) (c α : ℝ) (G : ℕ → ℝ → E) : Prop :=
  ∀ M : ℝ, 0 < M → ∀ u : E,
    let g (n : ℕ) := Threshold.scoreChar u (G n) n
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (M / Edge.scale c α n),
      ‖g n x - ∫ y, g n y ∂ν‖ ∂ν) atTop (𝓝 0)

theorem rareRows_constant {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}
    (h : Edge.EdgeLaw ν c α) {G : ℝ → E} (hG : Measurable G) (hG2 : MemLp G 2 ν) :
    RareRows ν c α (fun _ ↦ G) :=
  fun M hM u ↦ scoreChar_oscillation hG hG2 (Edge.scaled_tail h M hM) u

theorem fixed_window_rows_limit {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : Edge.EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : 1<α) (s : IIDSample P ν)
    (G : ℕ → ℝ → E) (hG : ∀ n, Measurable (G n)) (hG2 : RareRows ν c α G)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n) atTop id (fun _ ↦ P) Q)
    (M : ℕ) (hM : 0<M) (v t : ℝ) (u : E)
    (ht : 0<α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ ∫ ω in Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) := by
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_gt H
  let w (n : ℕ) (d : ℝ) := (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
    (Edge.scale c α n*d)
  have hw (n : ℕ) : Measurable (w n) :=
    ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp (by fun_prop)
  have hzero : ∀ᶠ n in atTop, ∀ d ∉ Iic ((M:ℝ)/Edge.scale c α n), w n d = 0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn d hd
    have hr : 0 < Edge.scale c α n := Edge.scale_pos h hn
    refine indicator_of_notMem (fun h' ↦ hd ((le_div_iff₀ hr).mpr ?_)) _
    have hh : Edge.scale c α n*d ≤ M := h'.2
    linarith
  have hE (n : ℕ) := cut_crossing_as_mark_sum (c:=c) hα s n M v t hH hC
  have hq := Edge.Window.fixed_window_crossing_limit h hp hα s M v t ht
  simp_rw [hE] at hq ⊢
  have hc := hclt.tendsto_charFun u
  rw [Measure.map_id] at hc
  have hpow : Tendsto (fun n ↦ (∫ x, Threshold.scoreChar u (G n) n x ∂ν)^n) atTop (𝓝 (charFun Q u)) := by
    refine hc.congr fun n ↦ ?_
    rw [charFun_apply, integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    exact (Threshold.scoreChar_unrestricted s u (hG n) n).symm
  have h := rare_window_mixed_limit s hw
    (fun n ↦ Threshold.scoreChar_measurable u (hG n) n)
    (fun n x ↦ (Threshold.scoreChar_norm u (G n) n x).le)
    (fun _ ↦ measurableSet_Iic) hzero (hG2 M (Nat.cast_pos.mpr hM) u) hpow (fun _ ↦ H) hq
  refine h.congr fun n ↦ setIntegral_congr_fun₀ ?_ fun ω _ ↦ ?_
  · exact nullMeasurableSet_lt aemeasurable_const
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hw n).comp_aemeasurable (s.law i).aemeasurable)
  · rw [← Fin.prod_univ_eq_prod_range (fun i ↦ Threshold.scoreChar u (G n) n (s.obs i ω)), Threshold.scoreChar_prod]

theorem fixed_window_mixed_limit {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : Edge.EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : 1<α) (s : IIDSample P ν)
    (G : ℝ → E) (hG : Measurable G) (hG2 : MemLp G 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q)
    (M : ℕ) (hM : 0<M) (v t : ℝ) (u : E)
    (ht : 0<α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ ∫ ω in Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s G n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) :=
  fixed_window_rows_limit h hp hα s (fun _ ↦ G) (fun _ ↦ hG)
    (rareRows_constant h hG hG2) hclt M hM v t u ht

theorem cut_crossing_subset {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ} (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (M : ℕ) (v t ε : ℝ) (hM : |v| ≤ (M:ℝ)) :
    ∀ᶠ n : ℕ in atTop,
      sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε) ≤ᵐ[P]
        {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
          t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v} ∪
        cutError (c:=c) (α:=α) s n M v ε := by
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let E : Set Ω := {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
    t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v}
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
        have hlt : |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).1]
  exact hsub₁

theorem cut_crossing_nullMeasurable {ν : Measure ℝ} {c α : ℝ} (hα : 1 < α) (s : IIDSample P ν)
    (n M : ℕ) (v t : ℝ) (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    NullMeasurableSet (sampleCutCrossing (c:=c) (α:=α) s n M v t) P := by
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_gt H
  rw [cut_crossing_as_mark_sum (c:=c) hα s n M v t hH hC]
  apply nullMeasurableSet_lt aemeasurable_const
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp_aemeasurable
    ((s.law i).aemeasurable.const_mul _)

theorem fractional_rows_crossing {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p)
    (hα : 1<α) (hα2 : α<2) (s : IIDSample P ν)
    (G : ℕ → ℝ → E) (hG : ∀ n, Measurable (G n)) (hG2 : RareRows ν c α G)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n) atTop id (fun _ ↦ P) Q)
    (v : ℝ) (u : E) :
    Tendsto (fun n ↦ ∫ ω in {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v},
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonThresholdCrossing α v 0):ℂ)*charFun Q u)) := by
  obtain ⟨C,hC,hbound⟩ := Edge.inverse_tail_bound h hpD hα hα2
  have hbound' (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      Window.tailSecond ν (scale c α n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0:ℕ)] with n hb hn
    rwa [Window.tailSecond_eq (scale_pos h hn)]
  let L := (poissonLaw α).real (poissonThresholdCrossing α v 0)
  let F (n : ℕ) : Set Ω := {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v}
  let g (n : ℕ) (ω : Ω) :=
    Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I)
  let z := (L:ℂ)*charFun Q u
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 L) :=
    Edge.fractional_crossing h hpD hα hα2 s v 0
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : E ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  change Tendsto (fun n ↦ ∫ ω in F n,g n ω ∂P) atTop (𝓝 z)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/10
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa [e,one_div] using hh'
  have hthr := poissonThresholdCrossing_zero_continuous hα hα2 v he
  obtain ⟨k,hk⟩ := ((Metric.tendsto_nhds.mp hthr) δ hδ).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hθ : |(poissonLaw α).real (poissonThresholdCrossing α v ε)-L| < δ := by
    simpa only [Real.dist_eq,L,ε] using hk
  have hcut := poissonCutCrossing_limit hα hα2 v ε
  have herror := Window.errorBound_dyadic hα2 C v ε
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  obtain ⟨q,hq₁,hq₂,hq₃⟩ := (((Metric.tendsto_nhds.mp hcut) δ hδ).and
    ((herror.eventually (Iio_mem_nhds hδ)).and
      (hp.eventually (eventually_gt_atTop (2*|v|+1))))).exists
  let M : ℕ := 2^q
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by
    change 2*|v|+1 < (M:ℝ) at hq₃
    linarith
  have hMsmall : |v| ≤ (M:ℝ) := by linarith [abs_nonneg v]
  have hMp : 0 < α*(M:ℝ)^(α-1)+ε := by positivity
  let Lc := (poissonLaw α).real (poissonCutCrossing α M v ε)
  have hLc : |Lc-L| < 2*δ := by
    have hh : |Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε)| < δ := by
      simpa only [Real.dist_eq,Lc,M] using hq₁
    rw [show Lc-L = (Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε))+
      ((poissonLaw α).real (poissonThresholdCrossing α v ε)-L) by ring]
    exact (abs_add_le _ _).trans_lt (by linarith)
  have hErr : Window.errorBound C α M v ε < δ := hq₂
  let E (n : ℕ) := sampleCutCrossing (c:=c) (α:=α) s n M v ε
  let H (n : ℕ) := Window.cutError (c:=c) (α:=α) s n M v ε
  let zc := (Lc:ℂ)*charFun Q u
  have hE := Window.fixed_window_crossing_limit h hpD hα s M v ε hMp
  have hEmix := fixed_window_rows_limit h hpD hα s G hG hG2 hclt M hM v ε u hMp
  have hzc : ‖zc-z‖ < 2*δ := by
    change ‖(Lc:ℂ)*charFun Q u-(L:ℂ)*charFun Q u‖ < _
    rw [← sub_mul,← Complex.ofReal_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs]
    exact (mul_le_mul_of_nonneg_left (norm_charFun_le_one u) (abs_nonneg (Lc-L))).trans_lt
      (by simpa using hLc)
  filter_upwards [(Metric.tendsto_nhds.mp hF) δ hδ,
    (Metric.tendsto_nhds.mp hE) δ hδ,(Metric.tendsto_nhds.mp hEmix) δ hδ,
    Window.cutError_bound h hpD hα s hC hbound' M hM hMv hε,
    cut_crossing_subset h s M v 0 ε hMsmall] with n hnF hnE hnMix hnErr hnsub
  have hfsub : E n ≤ᵐ[P] (F n) ∪ H n := by
    simpa [E,F,H,zero_add] using hnsub
  have hFmeas : NullMeasurableSet (F n) P := by
    unfold F Edge.feasible Edge.score
    push Not
    suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | scale c α n*s.obs i ω+v≤0}) ∪
        {ω | 0 < (α-1)*∑ x ∈ Finset.range n,(scale c α n*s.obs x ω+v)⁻¹ -
          (α-1)*(n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν)}) P by
      convert hh using 1
      ext ω
      simp
    · apply NullMeasurableSet.union
      · exact NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
          nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const
      · apply nullMeasurableSet_lt aemeasurable_const
        exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _

  have hdiff := mixed_integral_diff_bound
    (cut_crossing_nullMeasurable (c:=c) hα s n M v ε hMp) hFmeas (hg n) (hg1 n) hfsub
  have hnF' : |P.real (F n)-L| < δ := by simpa only [Real.dist_eq] using hnF
  have hnE' : |P.real (E n)-Lc| < δ := by simpa only [Real.dist_eq,E,Lc] using hnE
  have hnMix' : ‖(∫ ω in E n,g n ω ∂P)-zc‖ < δ := by
    simpa only [dist_eq_norm,E,g,zc,Lc] using hnMix
  have herr : P.real (H n) < δ := hnErr.trans_lt hErr
  have hdiff' : ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖ < 6*δ := by
    linarith [(abs_lt.mp hnF').2,(abs_lt.mp hnE').1,(abs_lt.mp hLc).1]
  rw [dist_eq_norm]
  calc
    _ ≤ ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖+
        ‖(∫ ω in E n,g n ω ∂P)-zc‖+‖zc-z‖ := by
      rw [show (∫ ω in F n,g n ω ∂P)-z =
        ((∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P))+((∫ ω in E n,g n ω ∂P)-zc)+(zc-z) by ring]
      exact (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ < η := by dsimp [δ] at *; linarith


theorem fractional_mixed_crossing {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p)
    (hα : 1<α) (hα2 : α<2) (s : IIDSample P ν)
    (G : ℝ → E) (hG : Measurable G) (hG2 : MemLp G 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q)
    (v : ℝ) (u : E) :
    Tendsto (fun n ↦ ∫ ω in {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v},
      Complex.exp ((↑⟪normalizedScore s G n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonThresholdCrossing α v 0):ℂ)*charFun Q u)) :=
  fractional_rows_crossing h hpD hα hα2 s (fun _ ↦ G) (fun _ ↦ hG)
    (rareRows_constant h hG hG2) hclt v u

/-- A rare disagreement does not change a bounded mixed integral. -/
theorem mixed_tail_transfer {A B : ℕ → Set Ω}
    (hA : ∀ n, NullMeasurableSet (A n) P) (hB : ∀ n, NullMeasurableSet (B n) P)
    (g : ℕ → Ω → ℂ) (hg : ∀ n, AEMeasurable (g n) P)
    (hg1 : ∀ n w, ‖g n w‖≤1)
    (hdis : Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0))
    {z : ℂ} (hlim : Tendsto (fun n ↦ ∫ w in B n,g n w ∂P) atTop (𝓝 z)) :
    Tendsto (fun n ↦ ∫ w in A n,g n w ∂P) atTop (𝓝 z) := by
  let D n := (A n \ B n) ∪ (B n \ A n)
  have hD (n : ℕ) : NullMeasurableSet (D n) P :=
    ((hA n).diff (hB n)).union ((hB n).diff (hA n))
  have hb (n : ℕ) : ‖(∫ w in A n,g n w ∂P)-(∫ w in B n,g n w ∂P)‖≤P.real (D n) := by
    have hi : Integrable (g n) P :=
      ⟨(hg n).aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ (hg1 n))⟩
    rw [← integral_indicator₀ (hA n),← integral_indicator₀ (hB n),
      ← integral_sub (hi.indicator₀ (hA n)) (hi.indicator₀ (hB n))]
    apply (norm_integral_le_integral_norm _).trans
    have he : (∫ w, (D n).indicator (fun _ ↦ (1:ℝ)) w ∂P)=P.real (D n) := by
      rw [integral_indicator₀ (hD n)]
      simp [measureReal_def]
    rw [← he]
    apply integral_mono ((hi.indicator₀ (hA n)).sub (hi.indicator₀ (hB n))).norm
      ((integrable_const _).indicator₀ (hD n))
    intro w
    by_cases ha : w∈A n <;> by_cases hb : w∈B n <;>
      simp [D,ha,hb,hg1 n w]
  have hzero : Tendsto (fun n ↦ (∫ w in A n,g n w ∂P)-(∫ w in B n,g n w ∂P)) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [sub_zero]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hdis
      (fun _ ↦ norm_nonneg _) hb
  have hh := hzero.add hlim
  simpa only [zero_add,sub_add_cancel] using hh

/-- Transfer from an inverse-gap score crossing to an actual estimator's
tail. The hypotheses are measurable tail events and a feasible-score error
vanishing at every fixed tolerance. No independence assumption is needed. -/
theorem crossing_disagreement {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) (s : IIDSample P ν) (v : ℝ)
    (S : ℕ → Ω → ℝ)
    (herr : ∀ ε>0, Tendsto (fun n ↦ P.real {w |
      Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∧
      ε≤|S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|}) atTop (𝓝 0)) :
    let A n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨ 0<S n w}
    let B n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
      0<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v}
    Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0) := by
  let A n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨ 0<S n w}
  let B (n : ℕ) (t : ℝ) := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
    t<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v}
  let L := fun t ↦ (poissonLaw α).real (poissonThresholdCrossing α v t)
  change Tendsto (fun n ↦ P.real ((A n \ B n 0) ∪ (B n 0 \ A n))) atTop (𝓝 0)
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le measureReal_nonneg,?_⟩
  intro η hη
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa only [e,one_div] using hh'
  have hpos := poissonThresholdCrossing_zero_continuous ha ha2 v he
  have hneg := poissonThresholdCrossing_zero_continuous ha ha2 v (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using he.neg)
  obtain ⟨k,hk⟩ := ((hneg.sub hpos).eventually (Iio_mem_nhds (show L 0-L 0<η/2 by linarith))).exists
  let ε := e k
  have hε : 0<ε := by dsimp [ε,e]; positivity
  have hlimneg := fractional_crossing h hp ha ha2 s v (-ε)
  have hlimpos := fractional_crossing h hp ha ha2 s v ε
  have hdiff : Tendsto (fun n ↦ P.real (B n (-ε))-P.real (B n ε)) atTop (𝓝 (L (-ε)-L ε)) :=
    hlimneg.sub hlimpos
  have hk' : L (-ε)-L ε<η/2 := hk
  filter_upwards [hdiff.eventually (Iio_mem_nhds hk'),(herr ε hε).eventually
    (Iio_mem_nhds (show (0:ℝ)<η/2 by positivity))] with n hn hh
  let D := {w | Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∧
      ε≤|S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|}
  have hsub : (A n \ B n 0) ∪ (B n 0 \ A n) ⊆ (B n (-ε) \ B n ε) ∪ D := by
    intro w hw
    by_cases hd : w∈D
    · exact Or.inr hd
    · left
      have hf : Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v := by
        by_contra hnf
        rcases hw with hw|hw
        · exact hw.2 (Or.inl hnf)
        · exact hw.2 (Or.inl hnf)
      have herr' : |S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|<ε :=
        lt_of_not_ge fun hge ↦ hd ⟨hf,hge⟩
      have hs := abs_lt.mp herr'
      rcases hw with hw|hw
      · have hS : 0<S n w := hw.1.resolve_left (not_not_intro hf)
        have hB : Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v≤0 :=
          le_of_not_gt fun hb ↦ hw.2 (Or.inr hb)
        refine ⟨Or.inr (by linarith [hs.2]), ?_⟩
        intro hb
        change (¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
          ε<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v) at hb
        rcases hb with hb|hb
        · exact hb hf
        · linarith
      · have hB : 0<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v :=
          hw.1.resolve_left (not_not_intro hf)
        have hS : S n w≤0 := le_of_not_gt fun hs ↦ hw.2 (Or.inr hs)
        refine ⟨Or.inr (by linarith), ?_⟩
        intro hb
        change (¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
          ε<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v) at hb
        rcases hb with hb|hb
        · exact hb hf
        · linarith [hs.1]
  have hmono : B n ε⊆B n (-ε) := by
    intro w hw
    rcases hw with h|h
    · exact Or.inl h
    · exact Or.inr (by linarith)
  have hmeas : NullMeasurableSet (B n ε) P := by
    unfold B Edge.feasible Edge.score
    push Not
    suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | scale c α n*s.obs i ω+v≤0}) ∪
        {ω | ε < (α-1)*∑ x ∈ Finset.range n,(scale c α n*s.obs x ω+v)⁻¹ -
          (α-1)*(n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν)}) P by
      convert hh using 1
      ext ω
      simp
    apply NullMeasurableSet.union
    · exact NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
        nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const
    · apply nullMeasurableSet_lt aemeasurable_const
      exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
        (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _
  have hbound := (measureReal_mono (μ:=P) hsub).trans (measureReal_union_le (B n (-ε) \ B n ε) D)
  have he := measureReal_inter_add_sdiff₀ (μ:=P) (s:=B n (-ε)) hmeas
  rw [inter_eq_right.mpr hmono] at he
  change P.real D<η/2 at hh
  linarith

theorem crossing_nullMeasurable {ν : Measure ℝ}
    (s : IIDSample P ν) (r : ℝ) (n : ℕ) (v : ℝ)
    {S : Ω → ℝ} (hS : AEMeasurable S P) (t : ℝ) :
    NullMeasurableSet {w | ¬ Edge.feasible r n (fun i ↦ s.obs i w) v ∨ t<S w} P := by
  unfold Edge.feasible
  push Not
  suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | r*s.obs i ω+v≤0}) ∪ {ω | t<S ω}) P by
    convert hh using 1
    ext ω
    simp
  exact (NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
    nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const).union
    (nullMeasurableSet_lt aemeasurable_const hS)

theorem raw_score_aemeasurable {ν : Measure ℝ}
    (s : IIDSample P ν) (α r : ℝ) (n : ℕ) (v : ℝ) :
    AEMeasurable (fun w ↦ Edge.score ν α r n (fun i ↦ s.obs i w) v) P := by
  unfold Edge.score
  exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
    (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _

end Asymptotics.Edge.Window

end
