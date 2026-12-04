module
public import Asymptotics.Endpoint.GPDCritical
import all Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Confine.GPD
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- For fixed shape the physical likelihood equals the power-beta likelihood
up to a positive constant, on the positive endpoint domain. -/
theorem heldShape_likelihood {n : ℕ} {α b : ℝ} (hα : 1 < α)
    (hb : 0 < b) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) :
    fitLikelihood x (unchart b α) = Real.exp ((n:ℝ)*Real.log α) * likelihood α x b := by
  by_cases hf : ∀ i, x i < b
  · rw [fitLikelihood_chart x hb hα hx hf, likelihood, ite_eq_left hf, jointLog, Real.exp_add]
  · push Not at hf
    obtain ⟨i,hi⟩ := hf
    rw [likelihood, ite_eq_right (fun h ↦ (not_lt_of_ge hi) (h i)), mul_zero]
    exact Finset.prod_eq_zero (Finset.mem_univ i) (density_zero_of_contact hb hα (hx i) hi)

theorem heldShape_max_transfer {n : ℕ} {α b : ℝ} (hn : 0 < n) (hα : 1 < α)
    (hb : 0 < b) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    (hm : ∀ t > 0, fitLikelihood x (unchart t α) ≤ fitLikelihood x (unchart b α)) :
    IsMaxOn (likelihood α x) univ b := by
  intro t _
  by_cases ht : 0 < t
  · have h := hm t ht
    rw [heldShape_likelihood hα ht x (fun i ↦ (hx i).le),
      heldShape_likelihood hα hb x (fun i ↦ (hx i).le)] at h
    exact le_of_mul_le_mul_left h (Real.exp_pos _)
  · have hi : ¬ ∀ i, x i < t := fun h ↦ (not_lt_of_ge (le_trans (le_of_not_gt ht) (hx ⟨0,hn⟩).le)) (h ⟨0,hn⟩)
    change likelihood α x t ≤ likelihood α x b
    rw [likelihood, ite_eq_right hi]
    unfold likelihood
    split <;> positivity

/-- Normalized endpoint estimator of a fixed-shape GPD. -/
def HeldShapeFits {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, 0 < B.estimate n ω ∧
    ∀ t > 0, fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart t α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart (B.estimate n ω) α)

omit [IsProbabilityMeasure P] in
theorem heldShape_powerBeta {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ) (hm : HeldShapeFits s B) :
    ∀ n > 0, ∀ᵐ ω ∂P, IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω) := by
  have hs : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  intro n hn
  filter_upwards [hs, hm n hn] with ω hw hfit
  exact heldShape_max_transfer hn hα hfit.1 _ (fun i ↦ (hw i).1) hfit.2

theorem heldShape_poisson_limit {α : ℝ} (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ) (hm : HeldShapeFits s B) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) :=
  powerBeta_mle_limit hα h2 s B (heldShape_powerBeta hα s B hm)

theorem heldShape_critical_limit
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ) (hm : HeldShapeFits s B) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) :=
  powerBeta_critical_mle_limit s B (heldShape_powerBeta (by norm_num) s B hm)

/-- Fixed shape in the original physical excess units. -/
def ScaledHeldShapeFits {c α : ℝ} (s : IIDSample P (scaledTruthLaw c α))
    (B : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, 0 < B.estimate n ω ∧
    ∀ t > 0, fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart t α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart (B.estimate n ω) α)

noncomputable def normalizedEndpoint (c : ℝ) (B : EstimatorSequence Ω ℝ) :
    EstimatorSequence Ω ℝ :=
  ⟨fun n ω ↦ B.estimate n ω/c, fun n ↦ (B.measurable_estimate n).div_const c⟩

omit [IsProbabilityMeasure P] in
theorem normalized_heldShape {c α : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c α)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    HeldShapeFits (normalizeSample hc s) (normalizedEndpoint c B) := by
  intro n hn
  filter_upwards [hm n hn] with ω hω
  refine ⟨div_pos hω.1 hc, fun t ht ↦ ?_⟩
  let x : Fin n → ℝ := fun i ↦ s.obs i ω/c
  have hx : (fun i ↦ c*x i) = fun i : Fin n ↦ s.obs i ω := by
    funext i
    dsimp [x]
    field_simp
  have he (b : ℝ) :
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart (c*b) α) =
        fitLikelihood x (unchart b α)/c^n := by
    have hh := likelihood_scale_equiv x hc (unchart b α)
    rw [hx] at hh
    convert hh using 2
    unfold unchart
    congr 1
    ring
  have hh := hω.2 (c*t) (mul_pos hc ht)
  have hb : c*(B.estimate n ω/c) = B.estimate n ω := by field_simp
  rw [← hb, he, he] at hh
  exact (div_le_div_iff_of_pos_right (pow_pos hc n)).mp hh

theorem heldShape_poisson_scaled {c α : ℝ} (hc : 0 < c) (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω-c))
      atTop (fun z ↦ c*poissonRoot α z) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  have h := heldShape_poisson_limit hα h2 (normalizeSample hc s) (normalizedEndpoint c B)
    (normalized_heldShape hc s B hm)
  refine (h.continuous_comp (g:=fun z : ℝ ↦ c*z) (continuous_const.mul continuous_id)).congr
    (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  dsimp [normalizedEndpoint]
  field_simp

theorem heldShape_critical_scaled {c : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c 2)) (B : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s B) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω-c))
      atTop (fun z : ℝ ↦ c*z) (fun _ ↦ P) (gaussianReal 0 1) := by
  have h := heldShape_critical_limit (normalizeSample hc s) (normalizedEndpoint c B)
    (normalized_heldShape hc s B hm)
  refine (h.continuous_comp (g:=fun z : ℝ ↦ c*z) (continuous_const.mul continuous_id)).congr
    (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  dsimp [normalizedEndpoint]
  field_simp

theorem held_sqrt_ratio_sum {n : ℕ} (x : Fin n → ℝ) {α : ℝ} (hα : 1 < α)
    (hx : ∀ i, 0 < x i ∧ x i < 1) {p : ℝ × ℝ}
    (hmax : fitLikelihood x (unchart 1 α) ≤ fitLikelihood x p) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i)) := by
  have htruth : ∀ i, 0 < truthDensity α (x i) :=
    fun i ↦ truthDensity_pos hα ⟨(hx i).1.le,(hx i).2⟩
  have hc : (∏ i, truthDensity α (x i)) ≤ ∏ i, density (x i) p.1 p.2 :=
    hmax
  have hp : ∀ i, 0 < density (x i) p.1 p.2 := by
    intro i
    have hpos := lt_of_lt_of_le (Finset.prod_pos (fun i _ ↦ htruth i)) hc
    by_contra! hnot
    have hz := le_antisymm hnot (density_nonneg _ _ _)
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz] at hpos
    exact (lt_irrefl _ hpos)
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ htruth i) hc
  rw [Real.log_prod (fun i _ ↦ (htruth i).ne'),Real.log_prod (fun i _ ↦ (hp i).ne')] at hlog
  let q (i : Fin n) := Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i))
  have hq (i : Fin n) : 0 < q i := Real.sqrt_pos.mpr (div_pos (hp i) (htruth i))
  have hl (i : Fin n) : Real.log (q i) =
      (Real.log (density (x i) p.1 p.2) - Real.log (truthDensity α (x i)))/2 := by
    unfold q
    rw [Real.log_sqrt (div_nonneg (hp i).le (htruth i).le),
      Real.log_div (hp i).ne' (htruth i).ne']
  have hsum : 0 ≤ ∑ i, Real.log (q i) := by
    simp_rw [hl, div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_sub_distrib]
    positivity
  have hh := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ Real.log_le_sub_one_of_pos (hq i))
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hh
  change (n:ℝ) ≤ ∑ i, q i
  linarith

omit [IsProbabilityMeasure P] in
theorem held_compact_containment (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ Icc lo hi ×ˢ Icc (-1) K := by
  let ν := powerBetaLaw α
  let := powerBetaLaw_probability (show 0 < α by linarith)
  let band : ℝ → ℝ := (Ioi (1/2:ℝ)).indicator (fun _ ↦ 1)
  have hb : Measurable band := measurable_const.indicator measurableSet_Ioi
  have hbi : Integrable band ν := (integrable_const _).indicator measurableSet_Ioi
  have hmass : (∫ x, band x ∂ν) = (1/2:ℝ)^α := by
    rw [integral_indicator measurableSet_Ioi, integral_const]
    simp only [smul_eq_mul, mul_one]
    rw [measureReal_def, Measure.restrict_apply MeasurableSet.univ, univ_inter, ← measureReal_def]
    exact truth_band_mass (by linarith)
  have hmasspos : 0 < ∫ x, band x ∂ν := by rw [hmass]; positivity
  let L := ((∫ x, -Real.log x ∂ν) - (∫ x, truthLog α x ∂ν)+1)/(∫ x, band x ∂ν)
  let g : ℝ → ℝ := fun x ↦ -Real.log x - L*band x
  have hg : Measurable g := Real.measurable_log.neg.sub (hb.const_mul _)
  have hgi : Integrable g ν := (log_excess_integrable hα).neg.sub (hbi.const_mul _)
  have hgap : (∫ x, g x ∂ν) < ∫ x, truthLog α x ∂ν := by
    dsimp [g]
    have hlog : Integrable (fun x : ℝ ↦ -Real.log x) ν := (log_excess_integrable hα).neg
    rw [integral_sub hlog (hbi.const_mul L), integral_const_mul]
    have he : L*(∫ x, band x ∂ν) =
        (∫ x, -Real.log x ∂ν) - (∫ x, truthLog α x ∂ν)+1 := by
      dsimp [L]
      field_simp [hmasspos.ne']
    linarith
  obtain ⟨lo,hi,K,hlo,hhi,hK,hescape⟩ := escape_envelope (by norm_num : 0 < (1/2:ℝ)) L
  refine ⟨lo,hi,K,hlo,hhi,hK,?_⟩
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p := fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  filter_upwards [hsupport,hmax,s.empiricalMean_tendsto_ae hg hgi,
    s.empiricalMean_tendsto_ae (show Measurable (truthLog α) by unfold truthLog; fun_prop)
      (truthLog_integrable hα)] with ω hw hmax hgω htω
  filter_upwards [eventually_gt_atTop (0:ℕ),hgω.eventually_lt htω hgap] with n hn hlt
  let p := m.estimate n ω
  have hp := (hmax n hn).1
  have hmax' := (hmax n hn).2
  by_contra hbad
  have hesc : p.1 < lo ∨ hi < p.1 ∨ K < p.2 := by
    by_cases h1 : lo ≤ p.1
    · by_cases h2 : p.1 ≤ hi
      · right; right
        by_contra! h3
        exact hbad ⟨⟨h1,h2⟩,⟨hp.2,h3⟩⟩
      · exact Or.inr (Or.inl (lt_of_not_ge h2))
    · exact Or.inl (lt_of_not_ge h1)
  have hprod : fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) p :=
    hmax'
  have hpositive : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) p := by
    apply lt_of_lt_of_le _ hprod
    rw [fitLikelihood_chart _ (by norm_num : 0 < (1:ℝ)) hα
      (fun i ↦ (hw i).1.le) (fun i ↦ (hw i).2)]
    exact Real.exp_pos _
  have hpos (i : Fin n) : 0 < density (s.obs i ω) p.1 p.2 := by
    have hh := density_nonneg (s.obs i ω) p.1 p.2
    by_contra! h
    have hz : density (s.obs i ω) p.1 p.2 = 0 := le_antisymm h hh
    have hz' : fitLikelihood (fun i : Fin n ↦ s.obs i ω) p = 0 :=
      Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have htpos (i : Fin n) : 0 < density (s.obs i ω) (unchart 1 α).1 (unchart 1 α).2 := by
    unfold unchart
    rw [density_chart (by norm_num : 0 < (1:ℝ)) hα (hw i).1.le (hw i).2]
    exact mul_pos (div_pos (by linarith) (by norm_num))
      (Real.rpow_pos_of_pos (div_pos (sub_pos.mpr (hw i).2) (by norm_num)) _)
  have hcompare := Real.log_le_log (Finset.prod_pos fun i _ ↦ htpos i) hprod
  unfold fitLikelihood at hcompare
  rw [Real.log_prod (fun i _ ↦ (htpos i).ne'), Real.log_prod (fun i _ ↦ (hpos i).ne')] at hcompare
  simp_rw [truthLog_eq hα (hw _)] at hcompare
  have hpoint (i : Fin n) : Real.log (density (s.obs i ω) p.1 p.2) ≤ g (s.obs i ω) := by
    by_cases hb' : 1/2 < s.obs i ω
    · have hbound := hescape (s.obs i ω) p.1 p.2 hb'.le (hw i).2.le hp.1 hesc
      have hh := Real.log_le_log (hpos i) hbound
      rw [Real.log_div (Real.exp_pos _).ne' (hw i).1.ne',Real.log_exp] at hh
      dsimp [g,band]
      rw [indicator_of_mem (show s.obs i ω ∈ Ioi (1/2:ℝ) from hb')]
      linarith
    · have hh := Real.log_le_log (hpos i) (density_le_inv_excess (hw i).1 hp.1)
      rw [Real.log_inv] at hh
      dsimp [g,band]
      rw [indicator_of_notMem (show s.obs i ω ∉ Ioi (1/2:ℝ) from hb')]
      simpa using hh
  have hsum := hcompare.trans (Finset.sum_le_sum (fun i _ ↦ hpoint i))
  have hmean : empiricalMean s (truthLog α) n ω ≤ empiricalMean s g n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul]
    rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
    exact mul_le_mul_of_nonneg_left hsum (by positivity)
  exact (not_lt_of_ge hmean) hlt

theorem held_consistency {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)) : Consistent P m.estimate (unchart 1 α) := by
  classical
  let t := unchart 1 α
  let L (x : ℝ) (p : ℝ × ℝ) := if p = t then 1 else
    Real.sqrt (density x p.1 p.2 / truthDensity α x)
  let := powerBetaLaw_probability (show 0 < α by linarith)
  obtain ⟨lo,hi,K,hlo,hhi,hK,hcont⟩ := held_compact_containment hα s m hm
  let S : Set (ℝ × ℝ) := Icc lo hi ×ˢ Icc (-1) K
  have hSc : IsCompact S := isCompact_Icc.prod isCompact_Icc
  have hS (p : ℝ × ℝ) (hp : p ∈ S) : lo ≤ p.1 ∧ p ∈ fitDomain :=
    ⟨hp.1.1,⟨hlo.trans_le hp.1.1,hp.2.1⟩⟩
  have ht : (fun x ↦ L x t) = fun _ ↦ 1 := by funext x; simp [L]
  refine consistent_confined s (L := L) (truth := t) (domain := S) (K := S) hSc
    (by rw [ht]; exact measurable_const) (by rw [ht]; exact integrable_const _)
    ?_ ?_ m (slack := fun _ _ ↦ 0) ?_ ?_
  · refine ⟨1,one_pos,fun _ ↦ Set.univ,?_,?_⟩ <;> simp
  · intro z hz hne
    obtain ⟨U,g,hU,hzU,hmg,hig,hb,hgap⟩ := compact_sqrt_separation hα hlo S hS hz hne
    refine ⟨U \ {t},g,hU.inter isClosed_singleton.isOpen_compl,⟨hzU,hne⟩,hmg,hig,?_,?_⟩
    · filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx p hp
      have hpt : p ≠ t := hp.2.2
      simpa [L,hpt] using hb p ⟨hp.1,hp.2.1⟩ x hx.1 hx.2
    · rw [ht,integral_const]
      simpa using hgap
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
      apply ae_all_iff.mpr
      intro i
      apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
      exact powerBetaLaw_support (by linarith)
    have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
        fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
      apply ae_all_iff.mpr
      intro n
      by_cases hn : 0 < n
      · exact (hm n hn).mono fun ω hw _ ↦ hw
      · exact ae_of_all _ fun ω h ↦ (hn h).elim
    let G (n : ℕ) := {ω | m.estimate n ω ∈ S ∧ 0 < n}
    have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
      apply nullEvent_failure
      · intro n
        by_cases hn : 0 < n
        · have heq : G n = m.estimate n ⁻¹' S := by ext ω; simp [G,hn]
          rw [heq]
          exact ((m.measurable_estimate n) hSc.isClosed.measurableSet).nullMeasurableSet
        · simp [G,hn]
      · filter_upwards [hcont] with ω hw
        filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn'
        exact ⟨hn,hn'⟩
    let E : Set Ω := {ω | (∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1) ∧
      ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)}
    have he : P Eᶜ = 0 := mem_ae_iff.mp (hsupp.and hmax)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
    refine (measure_mono (t := (G n)ᶜ ∪ Eᶜ) ?_).trans
      ((measure_union_le _ _).trans_eq (by rw [he,add_zero]))
    intro ω hw
    by_contra hn
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hn
    have hgn : m.estimate n ω ∈ S ∧ 0 < n := hn.1
    have hen := hn.2
    apply hw
    refine ⟨hgn.1,?_⟩
    let p := m.estimate n ω
    by_cases hp : p = t
    · change empiricalMean s (fun x ↦ L x t) n ω ≤
        empiricalMean s (fun x ↦ L x p) n ω + 0
      rw [hp,add_zero]
    · have hsum := held_sqrt_ratio_sum (fun i : Fin n ↦ s.obs i ω) hα
        (fun i ↦ hen.1 i) (hen.2 n hgn.2).2
      change empiricalMean s (fun x ↦ L x t) n ω ≤
        empiricalMean s (fun x ↦ L x p) n ω + 0
      rw [ht,add_zero]
      simp only [L,hp,ite_false,empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range]
      simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
      exact mul_le_mul_of_nonneg_left hsum (by positivity)

end Asymptotics.Endpoint.GPDJoint
end
