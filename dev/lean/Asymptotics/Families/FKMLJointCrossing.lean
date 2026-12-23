module

public import Asymptotics.Families.FKMLJointWindows
public import Asymptotics.Edge.FractionalPair
public import Asymptotics.Edge.WindowMixed
import all Asymptotics.Edge.FractionalPair
import all Asymptotics.Edge.General
import all Asymptotics.Edge.PoissonWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two fractional score crossings jointly with a Gaussian score

The lower truncations of the two crossing events are simultaneous rare
tests. Their probability loss controls the difference of the restricted
characteristic functions. The limiting two-edge probability separates
from every projected score transform.

## Deviations

The central score is fixed, square integrable and has a marginal CLT.
The two fractional distances need a positive lower bound on their sum.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Endpoint

namespace Asymptotics.Edge.Pair
open Window

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν μ ρ : Measure ℝ} [IsProbabilityMeasure ν] [IsProbabilityMeasure μ] [IsProbabilityMeasure ρ]
  {c α k β : ℝ}
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] [IsProbabilityMeasure μ] in
private theorem cut_rows (s : IIDSample P ν) (S : IIDSample P μ) {d : ℝ → ℝ}
    (hd : Measurable d) (hS : ∀ i ω, S.obs i ω = d (s.obs i ω))
    (hl : EdgeLaw μ c α) (hα : 1 < α) (M : ℕ) (v t : ℝ)
    (ht : 0 < α * (M : ℝ) ^ (α - 1) + t) :
    ∃ (f : ℕ → ℝ → ℝ) (u : ℕ → ℝ), (∀ n, Measurable (f n)) ∧
      (∀ n, ∀ x ∉ d ⁻¹' Iic ((M:ℝ)/scale c α n), f n x = 0) ∧
      ∀ n, 0 < n → sampleCutCrossing (c:=c) (α:=α) S n M v t = test s (f n) n (u n) := by
  have h (n : ℕ) : ∃ (f : ℝ → ℝ) (u : ℝ), Measurable f ∧
      (∀ x ∉ d ⁻¹' Iic ((M:ℝ)/scale c α n), f x = 0) ∧
      (0 < n → sampleCutCrossing (c:=c) (α:=α) S n M v t = test s f n u) := by
    by_cases hn : 0 < n
    · obtain ⟨f,u,hf,hz,he⟩ := cut_test s S hd hS hα n M (scale_pos hl hn) v t ht
      exact ⟨f,u,hf,hz,fun _ ↦ he⟩
    exact ⟨fun _ ↦ 0,0,measurable_const,fun _ _ ↦ rfl, fun h ↦ (hn h).elim⟩
  choose f u hf hz he using h
  exact ⟨f,u,hf,hz,he⟩

private theorem mixed_estimate {F A H : Set Ω} {g : Ω → ℂ} {δ L : ℝ} {z : ℂ}
    (hF : NullMeasurableSet F P) (hA : NullMeasurableSet A P)
    (hg : AEMeasurable g P) (hg1 : ∀ ω, ‖g ω‖ ≤ 1) (hz : ‖z‖ ≤ 1)
    (hsub : A ≤ᵐ[P] F ∪ H) (hH : P.real H ≤ 2 * δ)
    (hl : L ≤ P.real A + 7 * δ) (hf : |P.real F - L| < δ)
    (hm : ‖(∫ ω in A, g ω ∂P) - (P.real A : ℂ) * z‖ < δ) :
    dist (∫ ω in F, g ω ∂P) ((L:ℂ) * z) < 25 * δ := by
  have h := mixed_integral_diff_bound hA hF hg hg1 hsub
  have h₁ := (abs_lt.mp hf).2
  have h₂ : ‖(∫ ω in F, g ω ∂P)-(∫ ω in A, g ω ∂P)‖ < 12 * δ := by linarith
  have h₃ : |P.real A-L| ≤ 7 * δ := by
    rw [abs_le]
    constructor <;> linarith [norm_nonneg ((∫ ω in F, g ω ∂P)-(∫ ω in A, g ω ∂P))]
  have h₄ : ‖(P.real A:ℂ) * z - (L:ℂ) * z‖ ≤ 7 * δ := by
    rw [← sub_mul,← Complex.ofReal_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs]
    exact (mul_le_of_le_one_right (abs_nonneg _) hz).trans h₃
  rw [dist_eq_norm]
  refine (norm_sub_le_norm_sub_add_norm_sub _ (∫ ω in A, g ω ∂P) _).trans_lt ?_
  have he := norm_sub_le_norm_sub_add_norm_sub (∫ ω in A, g ω ∂P) ((P.real A:ℂ) * z) ((L:ℂ) * z)
  linarith [abs_nonneg (P.real F-L)]

theorem fractional_mixed_pair (s : IIDSample P ν)
    (S : IIDSample P μ) (T : IIDSample P ρ) {d e : ℝ → ℝ}
    (hd : Measurable d) (he : Measurable e)
    (hS : ∀ i ω, S.obs i ω = d (s.obs i ω)) (hT : ∀ i ω, T.obs i ω = e (s.obs i ω))
    {w : ℝ} (hw : 0 < w) (hsep : ∀ x, w ≤ d x + e x)
    (hl : EdgeLaw μ c α) {p : ℝ → ℝ} (hp : EdgeDensity μ c α p) (hα : 1 < α) (hα' : α < 2)
    (hr : EdgeLaw ρ k β) {q : ℝ → ℝ} (hq : EdgeDensity ρ k β q) (hβ : 1 < β) (hβ' : β < 2)
    {G : ℝ → E} (hG : Measurable G) (h2 : MemLp G 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q)
    (z : E) (u v a b : ℝ) :
    Tendsto (fun n ↦ ∫ ω in crossing c α S u a n ∩ crossing k β T v b n,
      Complex.exp ((↑⟪normalizedScore s G n ω,z⟫ : ℂ) * Complex.I) ∂P)
      atTop (𝓝 ((↑((poissonLaw α).real (poissonThresholdCrossing α u a) *
        (poissonLaw β).real (poissonThresholdCrossing β v b)) : ℂ) * charFun Q z)) := by
  let L := (poissonLaw α).real (poissonThresholdCrossing α u a)
  let R := (poissonLaw β).real (poissonThresholdCrossing β v b)
  have hR : R ∈ Icc (0:ℝ) 1 := by
    let := canonical_probability β
    exact ⟨measureReal_nonneg, measureReal_le_one⟩
  let Y (n : ℕ) := crossing c α S u a n ∩ crossing k β T v b n
  let g (n : ℕ) (ω : Ω) := Complex.exp ((↑⟪normalizedScore s G n ω,z⟫ : ℂ) * Complex.I)
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : E ↦ Complex.exp ((↑⟪x,z⟫:ℂ) * Complex.I)) by
      fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  have hY : Tendsto (fun n ↦ P.real (Y n)) atTop (𝓝 (L * R)) :=
    fractional_crossing_pair s S T hd he hS hT hw hsep hl hp hα hα' hr hq hβ hβ' u v a b
  change Tendsto (fun n ↦ ∫ ω in Y n,g n ω ∂P) atTop (𝓝 ((↑(L * R) : ℂ) * charFun Q z))
  rw [Metric.tendsto_nhds]
  intro ε hε
  let δ := ε/25
  have hδ : 0 < δ := by unfold δ; positivity
  obtain ⟨M,a₁,_,hM,ha₁,_,hs⟩ := sandwich hl hp hα hα' S u a hδ
  obtain ⟨N,b₁,_,hN,hb₁,_,ht⟩ := sandwich hr hq hβ hβ' T v b hδ
  let A (n : ℕ) := d ⁻¹' Iic ((M:ℝ)/scale c α n)
  let B (n : ℕ) := e ⁻¹' Iic ((N:ℝ)/scale k β n)
  have hmass : Tendsto (fun n : ℕ ↦ (n:ℝ) * (ν.real (A n) * ν.real (B n))) atTop (𝓝 0) := by
    have h := ((window_mass s S hd hS hl hM).mul
      (window_mass s T he hT hr hN)).div_atTop tendsto_natCast_atTop_atTop
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change ((n:ℝ) * ν.real (A n) * ((n:ℝ) * ν.real (B n)))/(n:ℝ) = _
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  have hsmall : Tendsto (fun n ↦ (M:ℝ)/scale c α n + (N:ℝ)/scale k β n) atTop (𝓝 0) := by
    simpa using ((tendsto_const_nhds (x:=(M:ℝ))).div_atTop (scale_tendsto hl)).add
      ((tendsto_const_nhds (x:=(N:ℝ))).div_atTop (scale_tendsto hr))
  have hdis : ∀ᶠ n in atTop, Disjoint (A n) (B n) := by
    filter_upwards [hsmall.eventually (gt_mem_nhds hw)] with n hn
    exact disjoint_left.mpr fun x hx hy ↦ hn.not_ge ((hsep x).trans (add_le_add hx hy))
  have hAB (n : ℕ) : MeasurableSet (A n ∪ B n) :=
    (measurableSet_Iic.preimage hd).union (measurableSet_Iic.preimage he)
  have htot : Tendsto (fun n : ℕ ↦ (n:ℝ) * ν.real (A n ∪ B n)) atTop
      (𝓝 ((M:ℝ)^α + (N:ℝ)^β)) := by
    refine ((window_mass s S hd hS hl hM).add (window_mass s T he hT hr hN)).congr' ?_
    filter_upwards [hdis] with n hn
    rw [measureReal_union hn (measurableSet_Iic.preimage he),mul_add]
  obtain ⟨f,x,hf,hf',hx⟩ := cut_rows s S hd hS hl hα M u a₁ ha₁
  obtain ⟨j,y,hj,hj',hy⟩ := cut_rows s T he hT hr hβ N v b₁ hb₁
  have hmix := score_window_pair s hG h2 hclt hAB htot hf hj
    (Eventually.of_forall fun n p hn ↦ hf' n p fun h ↦ hn (Or.inl h))
    (Eventually.of_forall fun n p hn ↦ hj' n p fun h ↦ hn (Or.inr h)) x y z
  filter_upwards [hs,ht,hmass.eventually (gt_mem_nhds hδ),hdis,
    eventually_gt_atTop (0:ℕ),(Metric.tendsto_nhds.mp hmix) δ hδ,
    (Metric.tendsto_nhds.mp hY) δ hδ] with n hsn htn hm hsep' hn hmixed hfull
  obtain ⟨E,hE,hE₁,_,hL₁,_⟩ := hsn
  obtain ⟨F,hF,hF₁,_,hR₁,_⟩ := htn
  let I := sampleCutCrossing (c:=c) (α:=α) S n M u a₁
  let J := sampleCutCrossing (c:=k) (α:=β) T n N v b₁
  have hbound : |P.real (I ∩ J) - P.real I * P.real J| ≤ δ := by
    unfold I J
    rw [hx n hn,hy n hn]
    exact (disjoint_sum_bound s (hf n) (hj n) (measurableSet_Iic.preimage hd)
      (measurableSet_Iic.preimage he) hsep' (hf' n) (hj' n) n (x n) (y n)).trans hm.le
  have h₃ := bounded_product (a:=L) hR (x:=P.real I)
    ⟨measureReal_nonneg,measureReal_le_one⟩ (y:=P.real J)
    hδ (sub_le_iff_le_add.mp hL₁.le) (sub_le_iff_le_add.mp hR₁.le)
  have hsub : I ∩ J ≤ᵐ[P] Y n ∪ (E ∪ F) := by
    filter_upwards [hE₁,hF₁] with ω he' hf₀
    rintro ⟨h₁,h₂⟩
    rcases he' h₁ with h|h
    · rcases hf₀ h₂ with l|l
      · exact Or.inl ⟨h,l⟩
      · exact Or.inr (Or.inr l)
    exact Or.inr (Or.inl h)
  have hmeas : NullMeasurableSet (Y n) P :=
    (crossing_nullMeasurable S _ n u (raw_score_aemeasurable S α _ n u) a).inter
      (crossing_nullMeasurable T _ n v (raw_score_aemeasurable T β _ n v) b)
  have hcut : NullMeasurableSet (I ∩ J) P :=
    (cut_crossing_nullMeasurable hα S n M u a₁ ha₁).inter
      (cut_crossing_nullMeasurable hβ T n N v b₁ hb₁)
  rw [show ε = 25 * δ by unfold δ; ring]
  refine mixed_estimate hmeas hcut (hg n) (hg1 n) (norm_charFun_le_one z)
    hsub ((measureReal_union_le _ _).trans (by linarith only [hE,hF])) ?_ ?_ ?_
  · linarith only [h₃,(abs_le.mp hbound).1]
  · simpa only [Real.dist_eq] using hfull
  · unfold I J
    rw [hx n hn,hy n hn]
    rw [dist_zero_right] at hmixed
    exact hmixed

end Asymptotics.Edge.Pair
