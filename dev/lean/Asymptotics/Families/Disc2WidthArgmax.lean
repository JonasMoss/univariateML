module

public import Asymptotics.Families.Disc2WidthPaths
import all Asymptotics.Families.Disc2WidthPaths
public import Asymptotics.Families.RateupApproxArgmax
import Mathlib.Tactic
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2WidthArgmax

noncomputable def contrast {n : ℕ} (d : Fin n → ℝ) (a w : ℝ) :=
  a*w*eulerMascheroniConstant - ∑ i, Disc2WidthPaths.mark ((n:ℝ)*d i) w

/-- Uniform replacement of the fitted bulk rate by the true rate in the
compact-window width criterion. No restriction on the observations is needed. -/
theorem uniform_replace {a R : ℝ} (ha : 0<a) (hR : 0<R) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ᶠ n : ℕ in atTop, ∀ (d : Fin n → ℝ) (A : ℝ),
      |A-a|≤δ → ∀ w∈Icc 0 R,
      |Disc2WidthPaths.widthCriterion d A w - contrast d a w|≤ε := by
  let δ := min (a/2) (ε/(2*(R*|eulerMascheroniConstant|+1)))
  have hδ : 0<δ := lt_min (by positivity) (by positivity)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [Disc2WidthPaths.uniform_drift (B:=2*a) (by positivity) hR
    (ε/2) (by positivity)] with n hn
  intro d A hA w hw
  have hAb : A∈Icc 0 (2*a) := by
    have H := abs_le.mp (hA.trans (min_le_left _ _))
    constructor <;> linarith
  have h := hn A hAb w hw
  have hE : |(A-a)*w*eulerMascheroniConstant|≤ε/2 := by
    rw [abs_mul,abs_mul,abs_of_nonneg hw.1]
    have H := hA.trans (min_le_right _ _)
    calc
      _ ≤ (ε/(2*(R*|eulerMascheroniConstant|+1)))*R*|eulerMascheroniConstant| :=
        mul_le_mul_of_nonneg_right (mul_le_mul H hw.2 hw.1 (by positivity)) (abs_nonneg _)
      _ ≤ ε/2 := by
        rw [div_mul_eq_mul_div,div_mul_eq_mul_div]
        apply (div_le_iff₀ (by positivity)).mpr
        nlinarith [mul_nonneg hε.le (mul_nonneg hR.le (abs_nonneg eulerMascheroniConstant))]
  have he : Disc2WidthPaths.widthCriterion d A w - contrast d a w =
      ((n:ℝ)*GammaPowerLayer.normalizer (A*w/n)-A*w*eulerMascheroniConstant)
        + (A-a)*w*eulerMascheroniConstant := by
    unfold Disc2WidthPaths.widthCriterion contrast
    ring
  rw [he]
  exact (abs_add_le _ _).trans (by linarith)

/-- An actual global fit lying in a bounded width window is an approximate
maximizer of the frozen-rate contrast, uniformly over that window. -/
theorem approximate_max {a R ε : ℝ} (ha : 0<a) (hR : 0<R) (hε : 0<ε) :
    ∃ δ>0, ∀ᶠ n : ℕ in atTop, ∀ (d : Fin n → ℝ), (∀ i,0<d i) →
      ∀ A k : ℝ, 0<A → 0<k → |A-a|≤δ →
      (n:ℝ)*k/A∈Icc 0 R →
      IsMaxOn (fun p ↦ ∑ i,TrGammaHeldLayerTight.criterion (d i) p)
        TrGammaHeldLayerTight.domain (A,k) →
      ∀ w∈Icc 0 R, contrast d a w≤contrast d a ((n:ℝ)*k/A)+ε := by
  obtain ⟨δ,hδ,H⟩ := uniform_replace ha hR (half_pos hε)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [H,eventually_gt_atTop (0:ℕ)] with n h hn
  intro d hd A k hA hk hδ' hv hm w hw
  have M := Disc2WidthPaths.width_maximizes hn d hd hA hk hm
  have h₁ := abs_le.mp (h d A hδ' w hw)
  have h₂ := abs_le.mp (h d A hδ' _ hv)
  have h₃ := M (show w∈Ici 0 from hw.1)
  change Disc2WidthPaths.widthCriterion d A w ≤ Disc2WidthPaths.widthCriterion d A ((n:ℝ)*k/A) at h₃
  linarith


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "K" => Metric.closedBall (0:ℝ) 1

noncomputable def width (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (ω : Ω) :=
  (n:ℝ)*((m.estimate n ω).2/(m.estimate n ω).1)

noncomputable def frozenWindow {a : ℝ} (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω) :
    C(K,ℝ) :=
  ⟨fun t ↦ a*(R*(t:ℝ))*eulerMascheroniConstant -
    ∑ i : Fin n,Disc2WidthPaths.mark ((n:ℝ)*s.obs i ω) (max (R*(t:ℝ)) 0),
    ((continuous_const.mul (continuous_const.mul continuous_subtype_val)).mul continuous_const).sub
      (continuous_finsetSum _ (fun i _ ↦
        (Disc2WidthPaths.mark_continuousOn _).comp_continuous
          ((continuous_const.mul continuous_subtype_val).max continuous_const)
          (fun _ ↦ le_max_right _ _)))⟩

theorem window_eval {a R : ℝ} (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω)
    (t : K) (ht : 0≤R*(t:ℝ)) :
    frozenWindow R s n ω t=contrast (fun i : Fin n ↦ s.obs i ω) a (R*(t:ℝ)) := by
  change a*(R*(t:ℝ))*eulerMascheroniConstant - (∑ i : Fin n,Disc2WidthPaths.mark ((n:ℝ)*s.obs i ω) (max (R*(t:ℝ)) 0)) = _
  unfold contrast
  simp [max_eq_left ht]

theorem window_negative {a R : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (n : ℕ) (ω : Ω) (t : K) (ht : R*(t:ℝ)<0) :
    frozenWindow R s n ω t<0 := by
  change a*(R*(t:ℝ))*eulerMascheroniConstant - ∑ i : Fin n,
    Disc2WidthPaths.mark ((n:ℝ)*s.obs i ω) (max (R*(t:ℝ)) 0)<0
  rw [max_eq_right ht.le]
  simp only [Disc2WidthPaths.mark_zero,Finset.sum_const_zero,sub_zero]
  exact mul_neg_of_neg_of_pos (mul_neg_of_pos_of_neg ha ht)
    (by linarith [Real.one_half_lt_eulerMascheroniConstant])

/-- For actual global held-scale estimators, the approximate window
maximization event required by TASK-680's argmax theorem is proved, not
assumed. Only convergence and uniqueness of the window laws remain in
the distributional assembly below. -/
theorem actual_window_error {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s TrGammaHeldLayerTight.criterion TrGammaHeldLayerTight.domain m)
    {R ε : ℝ} (hR : 0<R) (hε : 0<ε) :
    Tendsto (fun n ↦ P {ω | ∃ t u : K,R*(t:ℝ)=width m n ω ∧
      frozenWindow R s n ω t+ε<frozenWindow R s n ω u}) atTop (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure ha
  let A : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (m.estimate n w).1,
    fun n ↦ measurable_fst.comp (m.measurable_estimate n)⟩
  have hA : Consistent P A.estimate a := consistent_of_rootN_limit
    (m:=A) (TrGammaHeldLayerTight.bulk_limit ha s m hm)
  obtain ⟨δ,hδ,hδn⟩ := approximate_max ha hR hε
  have hbadA : Tendsto (fun n ↦ P {ω | δ≤|A.estimate n ω-a|}) atTop (𝓝 0) := by
    rw [Consistent,tendstoInMeasure_iff_norm] at hA
    simpa [Real.norm_eq_abs] using hA δ hδ
  let E : Set Ω := {ω | ∀ i : ℕ,0<s.obs i ω}
  have hE : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    exact ae_all_iff.mpr (fun i ↦ TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (s.law i))
  let Bad (n : ℕ) := {ω | ¬(m.estimate n ω∈TrGammaHeldLayerTight.domain ∧
    IsMaxOn (sampleLogLikelihood s TrGammaHeldLayerTight.criterion n ω)
      TrGammaHeldLayerTight.domain (m.estimate n ω))}
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) := hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hBad.add hbadA) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hδn,eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hsub : {ω | ∃ t u : K,R*(t:ℝ)=width m n ω ∧
      frozenWindow R s n ω t+ε<frozenWindow R s n ω u} ⊆
      Bad n∪{ω | δ≤|A.estimate n ω-a|}∪Eᶜ := by
    intro ω hω
    by_contra hgood
    have hgood' : ω∉Bad n ∧ ¬δ≤|A.estimate n ω-a| ∧ ω∈E := by simpa only [mem_union,not_or,mem_setOf_eq,mem_compl_iff,not_not, and_assoc] using hgood
    have hfit : m.estimate n ω∈TrGammaHeldLayerTight.domain ∧
      IsMaxOn (sampleLogLikelihood s TrGammaHeldLayerTight.criterion n ω)
        TrGammaHeldLayerTight.domain (m.estimate n ω) := by simpa [Bad] using hgood'.1
    obtain ⟨t,u,ht,hu⟩ := hω
    let d : Fin n→ℝ := fun i ↦ s.obs i ω
    have hd : ∀ i,0<d i := fun i ↦ hgood'.2.2 i
    have hA0 : 0<(m.estimate n ω).1 := hfit.1.1
    have hk0 : 0<(m.estimate n ω).2 := hfit.1.2
    have hv : 0<width m n ω := by unfold width; positivity
    have ht0 : 0≤R*(t:ℝ) := ht ▸ hv.le
    have hwin (v : K) (hp : 0≤R*(v:ℝ)) : R*(v:ℝ)∈Icc 0 R := by
      have H := v.property
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero] at H
      exact ⟨hp,by simpa using mul_le_mul_of_nonneg_left (abs_le.mp H).2 hR.le⟩
    have hvEq : (n:ℝ)*(m.estimate n ω).2/(m.estimate n ω).1=R*(t:ℝ) := by
      rw [ht,width,mul_div_assoc]
    have H := hn d hd (m.estimate n ω).1 (m.estimate n ω).2 hA0 hk0
      (le_of_lt (not_le.mp hgood'.2.1)) (hvEq.symm ▸ hwin t ht0) (by
        intro p hp
        have H := hfit.2 hp
        change sampleLogLikelihood s TrGammaHeldLayerTight.criterion n ω p≤
          sampleLogLikelihood s TrGammaHeldLayerTight.criterion n ω (m.estimate n ω) at H
        simp only [sampleLogLikelihood_eq_fin,finLogLikelihood] at H
        exact H)
    rw [hvEq] at H
    by_cases hu0 : 0≤R*(u:ℝ)
    · have H' := H _ (hwin u hu0)
      rw [window_eval s n ω t ht0,window_eval s n ω u hu0] at hu
      exact (not_lt_of_ge H') hu
    · have H' := H 0 ⟨le_rfl,hR.le⟩
      have hzero : contrast d a 0=0 := by simp [contrast,Disc2WidthPaths.mark_zero]
      rw [hzero] at H'
      have hneg := window_negative ha s n ω u (lt_of_not_ge hu0)
      rw [window_eval s n ω t ht0] at hu
      linarith
  calc
    _ ≤ P (Bad n∪{ω | δ≤|A.estimate n ω-a|}∪Eᶜ) := measure_mono hsub
    _ ≤ P (Bad n∪{ω | δ≤|A.estimate n ω-a|})+P Eᶜ := measure_union_le _ _
    _ ≤ P (Bad n)+P {ω | δ≤|A.estimate n ω-a|} := by rw [hE,add_zero]; exact measure_union_le _ _

/-- Actual width law conditional only on convergence and uniqueness of
the compact frozen-rate path laws. This invokes the existing window
argmax theorem rather than introducing another optimizer theorem. -/
theorem width_limit_of_paths {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s TrGammaHeldLayerTight.criterion TrGammaHeldLayerTight.domain m)
    (Q : ℝ→ProbabilityMeasure C(K,ℝ))
    (hG : ∀ R>0,TendstoInDistribution (frozenWindow R s) atTop id (fun _ ↦ P) (Q R : Measure C(K,ℝ)))
    (hu : ∀ R>0,∀ᵐ (f : C(K,ℝ)) ∂(Q R : Measure C(K,ℝ)),
      ∀ x y : K,IsMaxOn (f : K→ℝ) univ x → IsMaxOn (f : K→ℝ) univ y → x=y) :
    ∃ (b : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ), Measurable b ∧
      (∀ f : C(K,ℝ),IsMaxOn (f : K→ℝ) univ (b f)) ∧
      TendstoInDistribution (width m) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (Q R).map (fun f ↦ R*(b f:ℝ))) atTop (𝓝 L) := by
  apply RateupApproxArgmax.window_approx_argmax_limit (width m) _
    (TrGammaHeldLayerTight.width_rate ha s m hm) (fun R ↦ frozenWindow R s) Q hG hu
  · intro R hR ε hε
    exact actual_window_error ha s m hm hR hε
  · intro n
    unfold width
    exact (measurable_const.mul ((measurable_snd.comp (m.measurable_estimate n)).div
      (measurable_fst.comp (m.measurable_estimate n)))).aemeasurable

#print axioms actual_window_error
#print axioms width_limit_of_paths
#print axioms uniform_replace
#print axioms approximate_max
end Asymptotics.Disc2WidthArgmax
end
