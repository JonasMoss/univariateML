module

public import Asymptotics.Families.BetaPrimeChart
public import Asymptotics.Families.BetaPrimeCommon
public import Asymptotics.ExpFamily.DataTransform

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.BetaPrime.Face

noncomputable section

open Asymptotics.BetaPrime

local notation "L" => completedLogDensity
local notation "D" => UnivariateML.BPJoint.completedDomain

def law (c : Chart) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (L y c)))

theorem law_isProbabilityMeasure {c : Chart} (hc : c ∈ D) :
    IsProbabilityMeasure (law c) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  exact completed_normalized hc

theorem law_volume_ac {c : Chart} (hc : c ∈ D) : (volume : Measure ℝ) ≪ law c := by
  apply withDensity_absolutelyContinuous'
    ((completed_continuous_observation hc).measurable.exp.ennreal_ofReal.aemeasurable)
  exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'

theorem left_mem {k m : ℝ} (hk : 0 < k) : (0,k,m) ∈ D :=
  ⟨⟨le_rfl,zero_le_one⟩,hk,mem_univ _⟩

theorem right_mem {k m : ℝ} (hk : 0 < k) : (1,k,m) ∈ D :=
  ⟨⟨zero_le_one,le_rfl⟩,hk,mem_univ _⟩

theorem law_left {k m : ℝ} (hk : 0 < k) :
    law (0,k,m) = TrGamma.law (faceParam k m) := by
  rw [TrGamma.law_eq_withDensity (faceParam_mem hk),law]
  simp_rw [completed_left hk]

theorem law_right {k m : ℝ} (hk : 0 < k) :
    law (1,k,m) = (law (0,k,-m)).map (fun y : ℝ ↦ -y) := by
  ext S hS
  rw [law,Measure.map_apply (by fun_prop) hS,law,withDensity_apply _ hS,
    withDensity_apply _ (measurable_neg hS)]
  have h := (Measure.measurePreserving_neg (volume : Measure ℝ))
  rw [← h.map_eq, setLIntegral_map hS
    ((completed_continuous_observation (right_mem hk)).measurable.exp.ennreal_ofReal)
    measurable_neg]
  rw [h.map_eq]
  apply lintegral_congr
  intro y
  rw [completed_right hk,completed_left hk,neg_neg]

theorem integrable_obs_left {k m : ℝ} (hk : 0 < k) :
    Integrable (fun y : ℝ ↦ y) (law (0,k,m)) := by
  rw [law_left hk]
  apply integrable_of_mem_interior_integrableExpSet
  apply TrGamma.expSet_interior (faceParam_mem hk)
  simpa [faceParam] using hk

theorem integrable_log_left {k m : ℝ} (hk : 0 < k) :
    Integrable (fun y ↦ L y (0,k,m)) (law (0,k,m)) := by
  rw [law_left hk]
  simp_rw [completed_left hk]
  exact TrGamma.integrable_logDensity_truth (faceParam_mem hk)

theorem integrable_inverse_root_left {k m : ℝ} (hk : 0 < k) :
    Integrable (fun y ↦ exp (-L y (0,k,m)/2)) (law (0,k,m)) := by
  let c : Chart := (0,k,m)
  let c' : Chart := (0,k/2,m)
  have hc : c ∈ D := left_mem hk
  have hc' : c' ∈ D := left_mem (half_pos hk)
  let C := L m c/2-L m c'
  have he (y : ℝ) : L y c / 2 = C+L y c' := by
    dsimp [c,c',C]
    simp_rw [completed_left hk,completed_left (half_pos hk)]
    unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss faceParam
    simp only [Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,
      Matrix.cons_val_two,log_one,zero_sub,one_mul]
    simp only [Matrix.vecHead,Matrix.vecTail,Function.comp_apply,Matrix.cons_val_succ,Matrix.cons_val_zero]
    rw [show exp m/(k/2) = 2*(exp m/k) by ring]
    rw [log_mul two_ne_zero (div_ne_zero (exp_ne_zero _) hk.ne')]
    simp_rw [exp_sub,exp_add,exp_log (by norm_num : (0:ℝ)<2)]
    ring
  apply (lintegral_ofReal_ne_top_iff_integrable
    (by exact ((completed_continuous_observation hc).measurable.neg.div_const 2).exp.aestronglyMeasurable)
    (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp
  change (∫⁻ y, ENNReal.ofReal (exp (-L y c/2))
    ∂volume.withDensity (fun y ↦ ENNReal.ofReal (exp (L y c)))) ≠ ⊤
  have hm : Measurable (fun y ↦ ENNReal.ofReal (exp (-L y c/2))) :=
    ((completed_continuous_observation hc).measurable.neg.div_const 2).exp.ennreal_ofReal
  rw [lintegral_withDensity_eq_lintegral_mul _
    ((completed_continuous_observation hc).measurable.exp.ennreal_ofReal) hm]
  have hEq : (fun y ↦ ENNReal.ofReal (exp (L y c))*ENNReal.ofReal (exp (-L y c/2))) =
      fun y ↦ ENNReal.ofReal (exp C)*ENNReal.ofReal (exp (L y c')) := by
    funext y
    rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add,
      show L y c + -L y c/2 = L y c/2 by ring,he,
      exp_add,ENNReal.ofReal_mul (exp_pos _).le]
  change (∫⁻ y, ENNReal.ofReal (exp (L y c))*ENNReal.ofReal (exp (-L y c/2))) ≠ ⊤
  rw [hEq,lintegral_const_mul' _ _ ENNReal.ofReal_ne_top,completed_normalized hc',mul_one]
  exact ENNReal.ofReal_ne_top

theorem ratio_normalized {p q : Chart} (hp : p ∈ D) (hq : q ∈ D) :
    Integrable (fun y ↦ exp (L y q-L y p)) (law p) ∧
      (∫ y, exp (L y q-L y p) ∂law p) = 1 := by
  have hm : Measurable (fun y ↦ exp (L y q-L y p)) :=
    ((completed_continuous_observation hq).measurable.sub
      (completed_continuous_observation hp).measurable).exp
  have hn : (∫⁻ y, ENNReal.ofReal (exp (L y q-L y p)) ∂law p) = 1 := by
    unfold law
    rw [lintegral_withDensity_eq_lintegral_mul _
      ((completed_continuous_observation hp).measurable.exp.ennreal_ofReal) hm.ennreal_ofReal]
    rw [← completed_normalized hq]
    apply lintegral_congr
    intro y
    change ENNReal.ofReal (exp (L y p))*ENNReal.ofReal (exp (L y q-L y p)) = _
    rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add,add_sub_cancel]
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [hn]; exact ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
    hm.aestronglyMeasurable,hn]
  simp

theorem left_identifiable {k m : ℝ} (hk : 0 < k) {c : Chart} (hc : c ∈ D)
    (he : (fun y ↦ L y c) = fun y ↦ L y (0,k,m)) : c = (0,k,m) := by
  rcases c with ⟨r,k',m'⟩
  have hk' : 0 < k' := hc.2.1
  by_cases h0 : r = 0
  · subst r
    simp_rw [completed_left hk,completed_left hk'] at he
    have h (y : ℝ) : k'-exp (y-log (exp m'/k')) = k-exp (y-log (exp m/k)) := by
      rw [← (face_obs_deriv k' m' y).deriv, ← (face_obs_deriv k m y).deriv,he]
    have h₀ := h 0
    have h₁ := h 1
    simp only [exp_sub,exp_zero] at h₀ h₁
    simp only [one_div] at h₀
    rw [show exp 1 / exp (log (exp m'/k')) = exp 1 * (exp (log (exp m'/k')))⁻¹ from rfl,
      show exp 1 / exp (log (exp m/k)) = exp 1 * (exp (log (exp m/k)))⁻¹ from rfl] at h₁
    have hEq : (exp (log (exp m'/k')))⁻¹ = (exp (log (exp m/k)))⁻¹ := by
      have hgt : 0 < exp (1:ℝ)-1 := by linarith [add_one_le_exp (1:ℝ)]
      have hprod : (exp (1:ℝ)-1)*
        ((exp (log (exp m'/k')))⁻¹-(exp (log (exp m/k)))⁻¹) = 0 := by
        nlinarith only [h₀,h₁]
      exact sub_eq_zero.mp ((mul_eq_zero.mp hprod).resolve_left hgt.ne')
    have hshape : k' = k := by
      rw [hEq] at h₀
      linarith
    have hm : m'=m := by
      have heq := inv_injective hEq
      rw [exp_log (div_pos (exp_pos _) hk'),exp_log (div_pos (exp_pos _) hk),hshape] at heq
      apply exp_injective
      exact (div_left_inj' hk.ne').mp heq
    simp [hshape,hm]
  by_cases h1 : r = 1
  · subst r
    simp_rw [completed_right hk',completed_left hk] at he
    let y := -(log (exp (-m')/k')+log (k+k'+1))
    have hd := (face_obs_deriv k' (-m') (-y)).comp y (hasDerivAt_id y).neg
    have hd' : HasDerivAt (fun y ↦ TrGamma.logDensity (-y) (faceParam k' (-m')))
        (exp (-y-log (exp (-m')/k'))-k') y := by
      convert hd using 1
      · rfl
      · ring
    have h : exp (-y-log (exp (-m')/k'))-k' =
        k-exp (y-log (exp m/k)) := by
      rw [← hd'.deriv,← (face_obs_deriv k m y).deriv,he]
    have hy : exp (-y-log (exp (-m')/k')) = k+k'+1 := by
      dsimp [y]
      rw [neg_neg,add_sub_cancel_left,exp_log (by linarith)]
    rw [hy] at h
    linarith [exp_pos (y-log (exp m/k))]
  have hi : (r,k',m') ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  have h := completed_identifiable (unchart_mem hi) (left_mem hk)
    (by rw [← he]; exact funext (completed_interior hi))
  rw [chart_unchart hi] at h
  have h' := congrArg Prod.fst h
  exact (h0 h'.symm).elim

theorem left_ne_ae {k m : ℝ} (hk : 0 < k) {c : Chart} (hc : c ∈ D)
    (hne : c ≠ (0,k,m)) :
    ¬ (fun y ↦ L y c) =ᵐ[law (0,k,m)] fun y ↦ L y (0,k,m) := by
  intro h
  have he := Measure.eq_of_ae_eq ((law_volume_ac (left_mem hk)).ae_eq h)
    (completed_continuous_observation hc) (completed_continuous_observation (left_mem hk))
  exact hne (left_identifiable hk hc he)

theorem compact_excludes_left {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k) (sample : IIDSample P (law (0,k,m)))
    {K A : Set Chart} (hK : IsCompact K) (hKD : K ⊆ D) (ht : (0,k,m) ∈ K)
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : (0,k,m) ∉ A) :
    ∃ δ > 0, Excludes P (meanGap sample L (0,k,m)) A δ := by
  let := law_isProbabilityMeasure (left_mem (m := m) hk)
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuous_fst.comp continuous_snd).continuousOn
  exact BetaPrimeCommon.compact_excludes_of_rootRatio sample hA hAK ht htA
    (fun c hc ↦ (completed_continuous_observation (hKD hc)).measurable)
    (integrable_log_left hk) (fun y ↦ (completedLogDensity_continuousOn y).mono hKD)
    (M := log M) (fun y c hc ↦ (completed_upper (hKD hc) y).trans
      (log_le_log (hKD hc).2.1 (hM (mem_image_of_mem _ hc))))
    (integrable_inverse_root_left hk)
    (fun c hc ↦ ratio_normalized (left_mem hk) (hKD hc))
    (fun c hc hne ↦ left_ne_ae hk (hKD hc) hne)


theorem completed_upper_all {c : Chart} (hc : c ∈ D) (y : ℝ) :
    L y c ≤ log c.2.1-c.2.1*spreadLoss c.2.2 y := by
  rcases c with ⟨r,k,m⟩
  have hk : 0 < k := hc.2.1
  have hcont : ContinuousOn (fun r : ℝ ↦ L y (r,k,m)) (Icc 0 1) :=
    (completedLogDensity_continuousOn y).comp
      (continuous_id.prodMk continuous_const).continuousOn
      (fun r hr ↦ ⟨hr,hk,mem_univ _⟩)
  have h := le_on_closure (s := Ioo (0:ℝ) 1) (f := fun r ↦ L y (r,k,m))
    (g := fun _ ↦ log k-k*spreadLoss m y)
    (fun r hr ↦ completed_upper_interior (c := (r,k,m)) ⟨hr,hk,mem_univ _⟩ y)
    (by rw [closure_Ioo zero_ne_one]; exact hcont) continuousOn_const
    (x := r) (by rw [closure_Ioo zero_ne_one]; exact hc.1)
  exact h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem mean_completed_upper_all {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {c : Chart} (hc : c ∈ D) :
    empiricalMean sample (fun y ↦ completedLogDensity y c) n ω ≤
      log c.2.1-c.2.1*empiricalMean sample (spreadLoss c.2.2) n ω := by
  have h := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ completed_upper_all hc (sample.obs i ω))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, completedLogDensity (sample.obs i ω) c) ≤
    (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, (log c.2.1-c.2.1*spreadLoss c.2.2 (sample.obs i ω))) at h
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at h
  unfold empiricalMean
  simp only [smul_eq_mul]
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he : (n:ℝ)⁻¹*((n:ℝ)*log c.2.1-c.2.1*∑ i ∈ Finset.range n, spreadLoss c.2.2 (sample.obs i ω)) =
      log c.2.1-c.2.1*((n:ℝ)⁻¹*∑ i ∈ Finset.range n, spreadLoss c.2.2 (sample.obs i ω)) := by
    field_simp
  exact h.trans_eq he

set_option maxHeartbeats 600000 in
theorem tail_event_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) :
    ∃ r > 0, ∃ M > 0, ∃ H : ℕ → Set Ω, Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ H n → 0 < n ∧
        r ≤ empiricalMean sample ((Ici (2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω ∧
        r ≤ empiricalMean sample ((Iic (-2:ℝ)).indicator (fun _ ↦ (1:ℝ))) n ω ∧
        empiricalMean sample abs n ω ≤ M := by
  let := law_isProbabilityMeasure (left_mem (m := m) hk)
  let f : ℝ → ℝ := (Ici (2:ℝ)).indicator (fun _ ↦ 1)
  let g : ℝ → ℝ := (Iic (-2:ℝ)).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ici
  have hg : Measurable g := measurable_const.indicator measurableSet_Iic
  have hfi : Integrable f (law (0,k,m)) := (integrable_const 1).indicator measurableSet_Ici
  have hgi : Integrable g (law (0,k,m)) := (integrable_const 1).indicator measurableSet_Iic
  have hai : Integrable (fun y : ℝ ↦ |y|) (law (0,k,m)) := (integrable_obs_left hk).abs
  have hac : (volume : Measure ℝ) ≪ law (0,k,m) := law_volume_ac (left_mem hk)
  have hpos (S : Set ℝ) (hS : MeasurableSet S) (hv : volume S ≠ 0) :
      0 < ∫ y, S.indicator (fun _ ↦ (1:ℝ)) y ∂law (0,k,m) := by
    have hm : law (0,k,m) S ≠ 0 := fun h ↦ hv (hac h)
    rw [integral_indicator hS]
    simp only [integral_const,smul_eq_mul,mul_one]
    change 0 < (((law (0,k,m)).restrict S) univ).toReal
    rw [Measure.restrict_apply MeasurableSet.univ,univ_inter]
    exact ENNReal.toReal_pos hm (measure_ne_top _ _)
  have hfpos : 0 < ∫ y, f y ∂law (0,k,m) := hpos _ measurableSet_Ici (by simp)
  have hgpos : 0 < ∫ y, g y ∂law (0,k,m) := hpos _ measurableSet_Iic (by simp)
  let r := min (∫ y, f y ∂law (0,k,m)) (∫ y, g y ∂law (0,k,m))/2
  have hr : 0 < r := half_pos (lt_min hfpos hgpos)
  let M := (∫ y, |y| ∂law (0,k,m))+1
  have hM : 0 < M := by dsimp [M]; linarith [integral_nonneg (fun y : ℝ ↦ abs_nonneg y) (μ := law (0,k,m))]
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ r < empiricalMean sample f n ω ∧
    r < empiricalMean sample g n ω ∧ empiricalMean sample abs n ω < M}
  have mm {h : ℝ → ℝ} (hh : Measurable h) (n : ℕ) : AEMeasurable (empiricalMean sample h n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hh.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  refine ⟨r,hr,M,hM,H,?_,fun n ω hw ↦ ⟨hw.1,hw.2.1.le,hw.2.2.1.le,hw.2.2.2.le⟩⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0 < n
    · have he : H n = {ω | r < empiricalMean sample f n ω} ∩
          ({ω | r < empiricalMean sample g n ω} ∩ {ω | empiricalMean sample abs n ω < M}) := by
        ext ω
        simp [H,hn]
      rw [he]
      exact (nullMeasurableSet_lt aemeasurable_const (mm hf n)).inter
        ((nullMeasurableSet_lt aemeasurable_const (mm hg n)).inter
          (nullMeasurableSet_lt (mm (by fun_prop : Measurable (abs : ℝ → ℝ)) n) aemeasurable_const))
    · simp [H,hn]
  · filter_upwards [sample.empiricalMean_tendsto_ae hf hfi,sample.empiricalMean_tendsto_ae hg hgi,
      sample.empiricalMean_tendsto_ae (by fun_prop : Measurable (abs : ℝ → ℝ)) hai] with ω h1 h2 h3
    have hfr : r < ∫ y, f y ∂law (0,k,m) := by dsimp [r]; linarith [min_le_left (∫ y, f y ∂law (0,k,m)) (∫ y, g y ∂law (0,k,m))]
    have hgr : r < ∫ y, g y ∂law (0,k,m) := by dsimp [r]; linarith [min_le_right (∫ y, f y ∂law (0,k,m)) (∫ y, g y ∂law (0,k,m))]
    have hMr : (∫ y, |y| ∂law (0,k,m)) < M := by dsimp [M]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ),h1.eventually (Ioi_mem_nhds hfr),
      h2.eventually (Ioi_mem_nhds hgr),h3.eventually (Iio_mem_nhds hMr)] with n hn ha hb hc
    exact ⟨hn,ha,hb,hc⟩

theorem chart_confine_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) :
    ∃ lo hi R : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < R ∧ (0,k,m) ∈ completedBox lo hi R ∧
      ∃ δ > 0, Excludes P (meanGap sample completedLogDensity ((0,k,m)))
        (D \ completedBox lo hi R) δ := by
  let := law_isProbabilityMeasure (left_mem (m := m) hk)
  obtain ⟨r,hr,M,hM,H,hH,hgood⟩ := tail_event_left hk sample
  let l := ∫ y, L y (0,k,m) ∂law (0,k,m)
  let lo := min (exp (l-1)) (((0,k,m)).2.1/2)
  let hi := max (((0,k,m)).2.1+1) (max 1 ((-log (r/2)-l)/(r/2)))
  let R := max (|((0,k,m)).2.2|+1) (M+1+max 1 ((log hi-l+1)/lo))
  have htruth := left_mem (m := m) hk
  have hkt : 0 < ((0,k,m)).2.1 := htruth.2.1
  have hlo : 0 < lo := lt_min (exp_pos _) (half_pos hkt)
  have hhi : 0 < hi := lt_of_lt_of_le (by linarith only [hkt]) (le_max_left _ _)
  have hR : 0 < R := lt_of_lt_of_le (by positivity) (le_max_left _ _)
  refine ⟨lo,hi,R,hlo,hhi,hR,?_,?_⟩
  · have hR' : |((0,k,m)).2.2| ≤ R :=
      (le_add_of_nonneg_right zero_le_one).trans (le_max_left _ _)
    exact ⟨htruth.1,
      ⟨(min_le_right _ _).trans (by linarith only [hkt]),
        (le_add_of_nonneg_right zero_le_one).trans (le_max_left _ _)⟩,
      abs_le.mp hR'⟩
  refine excludes_of_mean_bound sample (C := meanGap sample L (0,k,m))
    (t := fun y ↦ L y (0,k,m)) (g := fun _ ↦ l-1)
    (completed_continuous_observation (left_mem hk)).measurable
    (integrable_log_left hk) measurable_const
    (integrable_const _) (by simp [l]) H hH ?_
  intro n ω hw c hc
  obtain ⟨hn,hr1,hr2,habs⟩ := hgood n ω hw
  have hk : 0 < c.2.1 := hc.1.2.1
  have hbound := mean_completed_upper_all sample hn ω hc.1
  have hspread := mean_spread_lower sample ω c.2.2 hr1 hr2
  have hmean : empiricalMean sample (fun y ↦ completedLogDensity y c) n ω ≤ l-1 := by
    by_cases hs : c.2.1 ≤ lo
    · have he := log_le_log hk (hs.trans (min_le_left _ _))
      rw [log_exp] at he
      linarith [mul_nonneg hk.le (hr.le.trans hspread)]
    by_cases hlarge : hi ≤ c.2.1
    · have he := log_le_sub_one_of_pos (mul_pos hk (half_pos hr))
      rw [log_mul hk.ne' (half_pos hr).ne'] at he
      have hcut : (-log (r/2)-l)/(r/2) ≤ c.2.1 :=
        (le_max_right _ _).trans ((le_max_right _ _).trans hlarge)
      have hcut' := (div_le_iff₀ (half_pos hr)).mp hcut
      have hg := mul_le_mul_of_nonneg_left hspread hk.le
      linarith
    have hmode : R ≤ |c.2.2| := by
      by_contra! h
      apply hc.2
      exact ⟨hc.1.1,
        ⟨(lt_of_not_ge hs).le,(lt_of_not_ge hlarge).le⟩,abs_le.mp h.le⟩
    have hD := mean_spread_mode sample hn ω c.2.2 habs
    have hcut : M+1+max 1 ((log hi-l+1)/lo) ≤ |c.2.2| :=
      (le_max_right _ _).trans hmode
    have hD1 : 1 ≤ empiricalMean sample (spreadLoss c.2.2) n ω :=
      (le_max_left _ _).trans (by linarith)
    have hD2 : (log hi-l+1)/lo ≤ empiricalMean sample (spreadLoss c.2.2) n ω :=
      (le_max_right _ _).trans (by linarith)
    have hD3 := (div_le_iff₀ hlo).mp hD2
    have hmul := mul_le_mul_of_nonneg_right (lt_of_not_ge hs).le (by linarith : 0 ≤ empiricalMean sample (spreadLoss c.2.2) n ω)
    have hlog := log_le_log hk (lt_of_not_ge hlarge).le
    linarith
  rw [empiricalMean_const_eq sample hn ω]
  unfold meanGap
  linarith

theorem confine_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ D ∧ (0,k,m) ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap sample L (0,k,m)) (D \ K) δ := by
  obtain ⟨lo,hi,R,hlo,hhi,hR,ht,δ,hδ,hE⟩ := chart_confine_left hk sample
  exact ⟨completedBox lo hi R,completedBox_compact _ _ _,completedBox_subset hlo,
    ht,δ,hδ,hE⟩

/-- Consistency at gamma truth in the completed chart, on the entire fit
domain including the other gamma endpoint. The fit may be a mean-near
maximizer, and does not need to belong to the face. -/
theorem consistent_near_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) (est : EstimatorSequence Ω Chart)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (est.estimate n ω ∈ D ∧
      meanGap sample L (0,k,m) n ω (est.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P est.estimate (0,k,m) := by
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine_left hk sample
  apply consistent_of_positive_excludes est hE _ hs hfit
  intro ε hε
  apply compact_excludes_left hk sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist ((0,k,m):Chart) (0,k,m) at hh
  rw [dist_self] at hh
  exact hε.not_ge hh


def reflect (c : Chart) : Chart := (1-c.1,c.2.1,-c.2.2)

theorem reflect_mem {c : Chart} : reflect c ∈ D ↔ c ∈ D := by
  rcases c with ⟨r,k,m⟩
  change (0 ≤ 1-r ∧ 1-r ≤ 1) ∧ 0 < k ∧ True ↔
    (0 ≤ r ∧ r ≤ 1) ∧ 0 < k ∧ True
  constructor <;> intro h <;> exact ⟨⟨by linarith [h.1.2],by linarith [h.1.1]⟩,h.2⟩

theorem reflect_involutive (c : Chart) : reflect (reflect c) = c := by
  rcases c with ⟨r,k,m⟩
  simp [reflect]

theorem continuous_reflect : Continuous reflect := by unfold reflect; fun_prop

theorem reflect_logDensity {c : Chart} (hc : c ∈ D) (y : ℝ) :
    L (-y) (reflect c) = L y c := by
  rcases c with ⟨r,k,m⟩
  have hk : 0 < k := hc.2.1
  by_cases h0 : r = 0
  · subst r
    change L (-y) (1-0,k,-m) = L y (0,k,m)
    rw [sub_zero,completed_right hk,completed_left hk,neg_neg,neg_neg]
  by_cases h1 : r = 1
  · subst r
    change L (-y) (1-1,k,-m) = L y (1,k,m)
    rw [sub_self,completed_right hk,completed_left hk]
  have hi : (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨lt_of_le_of_ne hc.1.1 (Ne.symm h0),lt_of_le_of_ne hc.1.2 h1⟩,hc.2⟩
  have hi' : reflect (r,k,m) ∈ UnivariateML.BPJoint.domain :=
    ⟨⟨sub_pos.mpr hi.1.2,sub_lt_self _ hi.1.1⟩,hi.2⟩
  rw [completed_interior hi',completed_interior hi]
  unfold BetaPrime.logDensity GB2LogLaw.logDensity UnivariateML.GBTGB2.logDensity
  have hs : (unchart (reflect (r,k,m))) 2 = ((unchart (r,k,m)) 2)⁻¹ := by
    change exp (-m)*(1-(1-r))/(1-r) = (exp m*(1-r)/r)⁻¹
    rw [sub_sub_cancel,exp_neg]
    field_simp [hi.1.1.ne', (sub_pos.mpr hi.1.2).ne',exp_ne_zero]
  have hA : (unchart (reflect (r,k,m))) 0 = (unchart (r,k,m)) 1 := by
    change k/(1-(1-r))=k/r
    rw [sub_sub_cancel]
  have hB : (unchart (reflect (r,k,m))) 1 = (unchart (r,k,m)) 0 := rfl
  rw [hs,hA,hB,log_inv,show -y- -log ((unchart (r,k,m)) 2) =
    -(y-log ((unchart (r,k,m)) 2)) by ring,one_mul,one_mul]
  dsimp only
  rw [sigmoid_neg,sub_sub_cancel]
  have hlog : UnivariateML.Beta.logBeta ((unchart (r,k,m)) 1,(unchart (r,k,m)) 0) =
      UnivariateML.Beta.logBeta ((unchart (r,k,m)) 0,(unchart (r,k,m)) 1) := by
    simp [UnivariateML.Beta.logBeta,UnivariateML.Beta.normalizer,mul_comm,add_comm]
  rw [hlog]
  ring


def reflectedSample {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (1,k,m))) : IIDSample P (law (0,k,-m)) where
  obs i := fun ω ↦ -sample.obs i ω
  independent := sample.independent.comp (fun _ y ↦ -y) (fun _ ↦ by fun_prop)
  law i := by
    have h := (sample.mapObservations (e := fun y : ℝ ↦ -y) measurable_neg).law i
    change HasLaw ((fun y : ℝ ↦ -y) ∘ sample.obs i)
      ((law (1,k,m)).map (fun y : ℝ ↦ -y)) P at h
    have hm : (law (1,k,m)).map (fun y : ℝ ↦ -y) = law (0,k,-m) := by
      rw [law_right hk,Measure.map_map measurable_neg measurable_neg]
      have he : (fun y : ℝ ↦ -y) ∘ (fun y : ℝ ↦ -y) = id := by funext y; simp
      rw [he,Measure.map_id]
    rw [hm] at h
    exact h

theorem reflected_gap {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (1,k,m))) {c : Chart} (hc : c ∈ D)
    (n : ℕ) (ω : Ω) :
    meanGap (reflectedSample hk sample) L (0,k,-m) n ω (reflect c) =
      meanGap sample L (1,k,m) n ω c := by
  unfold meanGap empiricalMean
  have ht : reflect (1,k,m) = (0,k,-m) := by simp [reflect]
  simp_rw [← ht]
  have he (i : ℕ) : (reflectedSample hk sample).obs i ω = -sample.obs i ω := rfl
  simp_rw [he,reflect_logDensity (right_mem hk),reflect_logDensity hc]

theorem confine_right [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (1,k,m))) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ D ∧ (1,k,m) ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap sample L (1,k,m)) (D \ K) δ := by
  obtain ⟨K,hK,hKD,ht,δ,hδ,H,hH,hE⟩ := confine_left hk (reflectedSample hk sample)
  refine ⟨reflect '' K,hK.image continuous_reflect,?_,?_,δ,hδ,H,hH,?_⟩
  · rintro c ⟨q,hq,rfl⟩
    exact reflect_mem.mpr (hKD hq)
  · refine ⟨(0,k,-m),ht,?_⟩
    simp [reflect]
  · intro n ω hw c hc
    rw [← reflected_gap hk sample hc.1]
    apply hE n ω hw (reflect c)
    refine ⟨reflect_mem.mpr hc.1,?_⟩
    intro he
    exact hc.2 ⟨reflect c,he,reflect_involutive c⟩

theorem compact_excludes_right [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (1,k,m))) {K A : Set Chart}
    (hK : IsCompact K) (hKD : K ⊆ D) (ht : (1,k,m) ∈ K)
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : (1,k,m) ∉ A) :
    ∃ δ > 0, Excludes P (meanGap sample L (1,k,m)) A δ := by
  have hKD' : reflect '' K ⊆ D := by
    rintro c ⟨q,hq,rfl⟩
    exact reflect_mem.mpr (hKD hq)
  have ht' : (0,k,-m) ∈ reflect '' K := ⟨(1,k,m),ht,by simp [reflect]⟩
  have htA' : (0,k,-m) ∉ reflect '' A := by
    rintro ⟨q,hq,he⟩
    have h := congrArg reflect he
    rw [reflect_involutive] at h
    have h' : reflect (0,k,-m) = (1,k,m) := by simp [reflect]
    rw [h'] at h
    exact htA (h ▸ hq)
  obtain ⟨δ,hδ,H,hH,hE⟩ := compact_excludes_left hk (reflectedSample hk sample)
    (hK.image continuous_reflect) hKD' ht' (hA.image continuous_reflect)
    (image_mono hAK) htA'
  refine ⟨δ,hδ,H,hH,?_⟩
  intro n ω hw c hc
  rw [← reflected_gap hk sample (hKD (hAK hc))]
  exact hE n ω hw _ (mem_image_of_mem _ hc)

theorem consistent_near_right [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (1,k,m))) (est : EstimatorSequence Ω Chart)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (est.estimate n ω ∈ D ∧
      meanGap sample L (1,k,m) n ω (est.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P est.estimate (1,k,m) := by
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine_right hk sample
  apply consistent_of_positive_excludes est hE _ hs hfit
  intro ε hε
  apply compact_excludes_right hk sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist ((1,k,m):Chart) (1,k,m) at hh
  rw [dist_self] at hh
  exact hε.not_ge hh


end
end Asymptotics.BetaPrime.Face
