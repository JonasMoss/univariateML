module

public import Asymptotics.Families.TrGammaHeldLayerTight
public import Asymptotics.Families.RateupFunctionalLimit
public import Asymptotics.Families.PowerLayerExperiment
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.Disc2WidthPaths

noncomputable def mark (z w : ℝ) : ℝ :=
    if 0<z ∧ 0<w then exp (-z/w) else 0

theorem mark_zero (z : ℝ) : mark z 0=0 := by simp [mark]

theorem mark_deriv {z w : ℝ} (hz : 0<z) (hw : 0<w) :
    HasDerivAt (mark z) (z/w^2*exp (-z/w)) w := by
  have H := ((hasDerivAt_const w (-z)).div (hasDerivAt_id w) hw.ne').exp
  have He : mark z =ᶠ[𝓝 w] (fun x : ℝ ↦ exp (-z/x)) := by
    filter_upwards [Ioi_mem_nhds hw] with v hv
    have hv' : 0<v := hv
    simp [mark,hz,hv']
  apply (H.congr_of_eventuallyEq He).congr_deriv
  simp
  ring

theorem mark_deriv_zero {z : ℝ} (hz : 0<z) :
    HasDerivWithinAt (mark z) 0 (Ici 0) 0 := by
  rw [hasDerivWithinAt_iff_tendsto_slope]
  have he : Ici (0:ℝ)\{0}=Ioi 0 := by ext w; simp
  rw [he]
  have h := GammaPowerLayer.contact_ratio hz one_pos
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with w (hw:0<w)
  simp [slope,mark,hz,hw,div_eq_mul_inv,mul_comm]

theorem mark_continuousOn (z : ℝ) : ContinuousOn (mark z) (Ici 0) := by
  intro w hw
  by_cases hz : 0<z
  · rcases lt_or_eq_of_le hw with h|h
    · exact (mark_deriv hz h).continuousAt.continuousWithinAt
    · subst w
      exact (mark_deriv_zero hz).continuousWithinAt
  · have h : mark z=(fun _ ↦ (0:ℝ)) := by funext w; simp [mark,hz]
    rw [h]
    exact continuousWithinAt_const

theorem mark_derivative_bound {z w R δ : ℝ} (hδ : 0<δ) (hz : δ≤z)
    (hw : 0<w) (hwR : w≤R) :
    ‖z/w^2*exp (-z/w)‖≤16/δ*exp (-z/(2*R)) := by
  have hz0 := hδ.trans_le hz
  have hR := hw.trans_le hwR
  let x := z/(4*w)
  have hx : 0<x := by unfold x; positivity
  have h := mul_exp_neg_le_exp_neg_one x
  have h1 : x*exp (-x)≤1 := h.trans (exp_le_one_iff.mpr (by norm_num))
  have h2 : (x*exp (-x))^2≤1 := by nlinarith [mul_nonneg hx.le (exp_pos (-x)).le]
  have he : z/w^2*exp (-z/w)=16/z*(x*exp (-x))^2*exp (-z/(2*w)) := by
    rw [mul_pow,← exp_nat_mul]
    have he' : (2:ℕ)*(-x)+(-z/(2*w))=-z/w := by unfold x; push_cast; ring
    rw [mul_assoc (16/z),mul_assoc (x^2),← exp_add,he']
    unfold x
    field_simp <;> ring
  rw [Real.norm_of_nonneg (by positivity),he]
  have hc : 16/z≤16/δ := div_le_div_of_nonneg_left (by norm_num) hδ hz
  have hE : exp (-z/(2*w))≤exp (-z/(2*R)) := by
    apply exp_le_exp.mpr
    rw [neg_div,neg_div]
    exact neg_le_neg (div_le_div_of_nonneg_left hz0.le (by positivity) (by linarith))
  calc
    _≤16/z*1*exp (-z/(2*w)) := mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left h2 (by positivity)) (exp_pos _).le
    _≤_ := by rw [mul_one]; exact mul_le_mul hc hE (exp_pos _).le (by positivity)

theorem mark_lipschitz {z R δ : ℝ} (hδ : 0<δ) (hz : δ≤z) (_hR : 0<R)
    {u v : ℝ} (hu : u∈Icc 0 R) (hv : v∈Icc 0 R) :
    ‖mark z u-mark z v‖≤(16/δ*exp (-z/(2*R)))*‖u-v‖ := by
  let D (w : ℝ) := if 0<w then z/w^2*exp (-z/w) else 0
  have H (w : ℝ) (hw : w∈Icc 0 R) : HasDerivWithinAt (mark z) (D w) (Icc 0 R) w := by
    rcases lt_or_eq_of_le hw.1 with h|h
    · simpa [D,h] using (mark_deriv (hδ.trans_le hz) h).hasDerivWithinAt
    · subst w
      simp only [D,lt_self_iff_false,ite_false]
      exact (mark_deriv_zero (hδ.trans_le hz)).mono (fun _ hw ↦ hw.1)
  have hB (w : ℝ) (hw : w∈Icc 0 R) : ‖D w‖≤16/δ*exp (-z/(2*R)) := by
    by_cases h : 0<w
    · simpa [D,h] using mark_derivative_bound hδ hz h hw.2
    · simp [D,h]
      positivity
  exact (convex_Icc 0 R).norm_image_sub_le_of_norm_hasDerivWithin_le H hB hv hu

/-- Continuous finite-sample shot-noise path, including the sharp width
zero. Nonpositive marks are assigned zero outside the full-law event. -/
@[expose] noncomputable def path (R : ℝ) {n : ℕ} (z : Fin n→ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  ⟨fun w ↦ ∑ i,mark (z i) w,
    continuous_finsetSum _ (fun i _ ↦ (continuousOn_iff_continuous_domRestrict.mp
      (show ContinuousOn (mark (z i)) (Icc 0 R) from (mark_continuousOn (z i)).mono (fun _ hw ↦ hw.1))))⟩

theorem path_apply (R : ℝ) {n : ℕ} (z : Fin n→ℝ) (w : Icc 0 R) :
    path R z w=∑ i,mark (z i) w := rfl

theorem path_lipschitz {n : ℕ} (z : Fin n→ℝ) {δ R : ℝ} (hδ : 0<δ) (hR : 0<R)
    (hz : ∀ i,δ≤z i) (u v : Icc 0 R) :
    dist (path R z u) (path R z v)≤
      (16/δ*(∑ i,exp (-z i/(2*R))))*dist u v := by
  rw [Real.dist_eq,← Real.norm_eq_abs]
  change ‖(∑ i,mark (z i) u)-(∑ i,mark (z i) v)‖≤_
  rw [← Finset.sum_sub_distrib]
  refine (norm_sum_le _ _).trans ?_
  have h := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    mark_lipschitz hδ (hz i) hR u.property v.property)
  refine h.trans_eq ?_
  simp only [← Finset.sum_mul,← Finset.mul_sum]
  change _ = (16/δ*(∑ i,exp (-z i/(2*R))))*dist (u:ℝ) (v:ℝ)
  rw [dist_eq_norm]

theorem path_measurable (R : ℝ) {n : ℕ} :
    Measurable (fun z : Fin n→ℝ ↦ path R z) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro w
  simp only [path_apply]
  unfold mark
  apply Finset.measurable_sum
  intro i _
  by_cases hw : 0<(w:ℝ)
  · simp only [hw,and_true]
    exact Measurable.ite (measurableSet_lt measurable_const (measurable_pi_apply i))
      (by fun_prop) measurable_const
  · simp [hw]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def samplePath {a : ℝ} (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω) :=
  path R (fun i : Fin n ↦ (n:ℝ)*s.obs i ω)

omit [IsProbabilityMeasure P] in
theorem samplePath_aemeasurable {a : ℝ} (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) :
    AEMeasurable (samplePath R s n) P :=
  (path_measurable R).comp_aemeasurable (aemeasurable_pi_iff.mpr
    (fun i : Fin n ↦ (s.law i).aemeasurable.const_mul _))

theorem min_failure {a δ : ℝ} (ha : 0<a) (hδ : 0<δ)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ i : Fin n,(n:ℝ)*s.obs i ω<δ}≤ENNReal.ofReal (a*δ) := by
  let := isProbabilityMeasure_expMeasure ha
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let E (i : Fin n) : Set Ω := {ω | s.obs i ω≤δ/(n:ℝ)}
  have hE (i : Fin n) : P (E i)≤ENNReal.ofReal (a*δ/n) := by
    have hmap := (s.law i.val).map_eq
    have he : P (E i)=(expMeasure a) (Iic (δ/(n:ℝ))) := by
      rw [← hmap,Measure.map_apply_of_aemeasurable (s.law i.val).aemeasurable measurableSet_Iic]
      rfl
    rw [he,← ofReal_cdf,cdf_expMeasure_eq ha,ite_eq_left (by positivity : 0≤δ/(n:ℝ))]
    apply ENNReal.ofReal_le_ofReal
    have h := add_one_le_exp (-(a*(δ/(n:ℝ))))
    rw [← mul_div_assoc] at h
    rw [← mul_div_assoc]
    linarith
  have hsub : {ω | ∃ i : Fin n,(n:ℝ)*s.obs i ω<δ}⊆⋃ i,E i := by
    rintro ω ⟨i,hi⟩
    exact mem_iUnion.mpr ⟨i,(le_div_iff₀ hnR).mpr (by nlinarith)⟩
  refine (measure_mono hsub).trans ((measure_iUnion_le E).trans ?_)
  have h := tsum_le_tsum hE
  refine h.trans ?_
  simp only [tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin]
  rw [nsmul_eq_mul,← ENNReal.ofReal_natCast,← ENNReal.ofReal_mul (by positivity)]
  congr 1
  field_simp <;> rfl

theorem contact_sum_tail {a R L : ℝ} (ha : 0<a) (hR : 0<R) (hL : 2*a*R<L)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | L<∑ i : Fin n,exp (-((n:ℝ)*s.obs i ω)/(2*R))}≤
      ENNReal.ofReal (2*a*R/(L-2*a*R)^2) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let w := 2*R/(n:ℝ)
  have hw : 0<w := by unfold w; positivity
  obtain ⟨hLp,hmean,hvar⟩ := PowerLayerWidthBounds.sum_moments ha hw s n
  have hmean' : (∫ ω,PowerLayerWidthBounds.layerSum s n w ω ∂P)≤2*a*R := by
    rw [hmean]
    have H : a*w/(1+a*w)≤a*w := (div_le_self (by positivity) (by linarith [mul_pos ha hw]))
    have H' := mul_le_mul_of_nonneg_left H hnR.le
    have he : (n:ℝ)*(a*w)=2*a*R := by unfold w; field_simp
    linarith
  have hvar' : Var[PowerLayerWidthBounds.layerSum s n w;P]≤2*a*R := by
    have he : (n:ℝ)*a*w=2*a*R := by unfold w; field_simp
    linarith
  have hEq (ω : Ω) : (∑ i : Fin n,exp (-((n:ℝ)*s.obs i ω)/(2*R)))=
      PowerLayerWidthBounds.layerSum s n w ω := by
    unfold PowerLayerWidthBounds.layerSum PowerLayerWidthBounds.mark
    rw [← Fin.sum_univ_eq_sum_range]
    apply Finset.sum_congr rfl
    intro i _
    congr 1
    unfold w
    field_simp <;> ring
  simp_rw [hEq]
  refine (measure_mono (t:={ω | L-2*a*R≤|PowerLayerWidthBounds.layerSum s n w ω-
    ∫ x,PowerLayerWidthBounds.layerSum s n w x ∂P|}) ?_).trans
    ((meas_ge_le_variance_div_sq hLp (sub_pos.mpr hL)).trans ?_)
  · intro ω hω
    have h := le_abs_self (PowerLayerWidthBounds.layerSum s n w ω-
      ∫ x,PowerLayerWidthBounds.layerSum s n w x ∂P)
    change L<PowerLayerWidthBounds.layerSum s n w ω at hω
    change L-2*a*R≤|PowerLayerWidthBounds.layerSum s n w ω-
      ∫ x,PowerLayerWidthBounds.layerSum s n w x ∂P|
    linarith
  · exact ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right hvar' (sq_nonneg _))

/-- Tight laws in the uniform topology on every compact width window.
This closes the process tightness step without relying only on
pointwise Laplace convergence. -/
theorem sample_paths_tight {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) :
    IsTightMeasureSet (Set.range (fun n : ℕ ↦ P.map (samplePath R s n))) := by
  let : CompactSpace (Icc (0:ℝ) R) := isCompact_iff_compactSpace.mp isCompact_Icc
  let o : Icc (0:ℝ) R := ⟨0,le_rfl,hR.le⟩
  rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
  intro ε hε
  let e := min (1:ℝ≥0∞) ε
  have he : 0<e := lt_min one_pos hε
  have heTop : e≠∞ := (lt_of_le_of_lt (min_le_left _ _) (by norm_num)).ne
  let η := e.toReal
  have hη : 0<η := ENNReal.toReal_pos he.ne' heTop
  let δ := η/(2*a)
  let L := 2*a*R+sqrt (4*a*R/η)
  have hδ : 0<δ := by unfold δ; positivity
  have hL : 2*a*R<L := by unfold L; have := sqrt_pos.mpr (show 0<4*a*R/η by positivity); linarith
  have hL0 : 0<L := by linarith [mul_pos (mul_pos (by norm_num : (0:ℝ)<2) ha) hR]
  let K : Set C(Icc (0:ℝ) R,ℝ) :=
    {f | f o=0 ∧ ∀ u v : Icc (0:ℝ) R, dist (f u) (f v)≤(16/δ*L)*(dist u v)^(1:ℝ)}
  have hK := RateupFunctionalLimit.holder_ball_compact o (by norm_num : (0:ℝ)<1) (16/δ*L)
  refine ⟨K,hK,?_⟩
  rintro μ ⟨n,rfl⟩
  rw [Measure.map_apply_of_aemeasurable (samplePath_aemeasurable R s n) hK.isClosed.measurableSet.compl]
  have hzero (ω : Ω) : samplePath R s n ω o=0 := by
    unfold samplePath
    rw [path_apply]
    simp [o,mark_zero]
  by_cases hn : n=0
  · subst n
    have he : (samplePath R s 0) ⁻¹' Kᶜ=∅ := by
      ext ω
      have h : samplePath R s 0 ω∈K := by
        refine ⟨hzero ω,fun u v ↦ ?_⟩
        unfold samplePath
        rw [path_apply,path_apply]
        simp
        positivity
      simp [h]
    rw [he,measure_empty]
    exact bot_le
  have hn' : 0<n := Nat.pos_of_ne_zero hn
  let B := {ω : Ω | ∃ i : Fin n,(n:ℝ)*s.obs i ω<δ}
  let D := {ω : Ω | L<∑ i : Fin n,exp (-((n:ℝ)*s.obs i ω)/(2*R))}
  have hsub : (samplePath R s n) ⁻¹' Kᶜ⊆B∪D := by
    intro ω hw
    by_contra h
    have hB : ∀ i : Fin n,δ≤(n:ℝ)*s.obs i ω := by
      intro i
      by_contra! hh
      exact h (Or.inl ⟨i,hh⟩)
    have hD : (∑ i : Fin n,exp (-((n:ℝ)*s.obs i ω)/(2*R)))≤L := by
      by_contra! hh
      exact h (Or.inr hh)
    apply hw
    refine ⟨hzero ω,fun u v ↦ ?_⟩
    rw [rpow_one]
    refine (path_lipschitz (fun i : Fin n ↦ (n:ℝ)*s.obs i ω) hδ hR hB u v).trans ?_
    gcongr
  have hB := min_failure ha hδ s hn'
  have hD := contact_sum_tail ha hR hL s hn'
  have hδEq : a*δ=η/2 := by unfold δ; field_simp
  have hLEq : 2*a*R/(L-2*a*R)^2=η/2 := by
    unfold L
    rw [add_sub_cancel_left,sq_sqrt (by positivity : 0≤4*a*R/η)]
    field_simp <;> ring
  calc
    _ ≤ P (B∪D) := measure_mono hsub
    _ ≤ P B+P D := measure_union_le _ _
    _ ≤ ENNReal.ofReal (a*δ)+ENNReal.ofReal (2*a*R/(L-2*a*R)^2) := add_le_add hB hD
    _=e := by rw [hδEq,hLEq,← ENNReal.ofReal_add (by positivity) (by positivity),
      show η/2+η/2=η by ring,ENNReal.ofReal_toReal heTop]
    _≤ε := min_le_right _ _

/-- The normalizer drift is uniform in every bounded rate/width
rectangle, including the sharp width zero. -/
theorem uniform_drift {B R : ℝ} (hB : 0<B) (hR : 0<R) :
    ∀ ε>0, ∀ᶠ n : ℕ in atTop, ∀ A∈Icc 0 B, ∀ w∈Icc 0 R,
      |(n:ℝ)*GammaPowerLayer.normalizer (A*w/n)-A*w*eulerMascheroniConstant|≤ε := by
  intro ε hε
  have hη : 0<ε/(B*R+1) := by positivity
  have he := GammaPowerLayer.normalizer_ratio.eventually
    (Metric.ball_mem_nhds eulerMascheroniConstant hη)
  obtain ⟨δ,hδ,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp he
  have ht : Tendsto (fun n : ℕ ↦ B*R/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Iio_mem_nhds hδ)] with n hn hN
  intro A hA w hw
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  by_cases h : A*w=0
  · simp [h,GammaPowerLayer.normalizer,Gamma_one,hε.le]
  have hAw : 0<A*w := lt_of_le_of_ne (mul_nonneg hA.1 hw.1) (Ne.symm h)
  have hbound : A*w≤B*R := mul_le_mul hA.2 hw.2 hw.1 hB.le
  have hwithin : A*w/(n:ℝ)∈Ioc 0 δ :=
    ⟨div_pos hAw hn',(div_le_div_of_nonneg_right hbound hn'.le).trans hN.le⟩
  have hh := hsub hwithin
  have hratio : |GammaPowerLayer.normalizer (A*w/n)/(A*w/n)-eulerMascheroniConstant|<ε/(B*R+1) := by
    simpa [Metric.mem_ball,Real.dist_eq] using hh
  have heq : (n:ℝ)*GammaPowerLayer.normalizer (A*w/n)-A*w*eulerMascheroniConstant =
      A*w*(GammaPowerLayer.normalizer (A*w/n)/(A*w/n)-eulerMascheroniConstant) := by
    field_simp [(mul_ne_zero_iff.mp h).1,(mul_ne_zero_iff.mp h).2,hn'.ne'] <;> ring
  rw [heq,abs_mul,abs_of_pos hAw]
  have hprod := mul_le_mul_of_nonneg_left hratio.le hAw.le
  refine hprod.trans ?_
  have H := mul_le_mul_of_nonneg_right hbound hη.le
  apply H.trans
  -- reorder the constant product
  rw [← mul_div_assoc]
  exact (div_le_iff₀ (by positivity : 0<B*R+1)).mpr (by nlinarith)

noncomputable def widthCriterion {n : ℕ} (d : Fin n→ℝ) (A w : ℝ) :=
  (n:ℝ)*GammaPowerLayer.normalizer (A*w/n) -
    ∑ i,mark ((n:ℝ)*d i) w

/-- At a finite global held-scale fit, the rescaled width maximizes
the one-dimensional shot-noise contrast at the fitted bulk rate.
The sharp width zero is included by its proved likelihood limit. -/
theorem width_maximizes {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hd : ∀ i,0<d i)
    {A k : ℝ} (hA : 0<A) (hk : 0<k)
    (hm : IsMaxOn (fun p ↦ ∑ i,TrGammaHeldLayerTight.criterion (d i) p)
      TrGammaHeldLayerTight.domain (A,k)) :
    IsMaxOn (widthCriterion d A) (Ici 0) ((n:ℝ)*k/A) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let v := (n:ℝ)*k/A
  have hv : 0<v := by unfold v; positivity
  have he (w : ℝ) (hw : 0<w) :
      (∑ i,TrGammaHeldLayerTight.criterion (d i) (A,A*w/n)) =
        (∑ i, (log A-A*d i)) + widthCriterion d A w := by
    have h (i : Fin n) : -A*d i/(A*w/n)=-((n:ℝ)*d i)/w := by field_simp
    simp only [TrGammaHeldLayerTight.criterion,TrGammaHeldLayerRate.logDensity,h,widthCriterion,mark,
      mul_pos hnR (hd _),hw,and_self,ite_true]
    rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    ring
  have hkv : A*v/n=k := by unfold v; field_simp
  have hvEq : (∑ i,TrGammaHeldLayerTight.criterion (d i) (A,k)) =
      (∑ i, (log A-A*d i))+widthCriterion d A v := by simpa only [hkv] using he v hv
  intro w hw
  rcases lt_or_eq_of_le hw with hw|hw
  · have h := hm (show (A,A*w/n)∈TrGammaHeldLayerTight.domain from ⟨hA,div_pos (mul_pos hA hw) hnR⟩)
    change (∑ i,TrGammaHeldLayerTight.criterion (d i) (A,A*w/n))≤
      (∑ i,TrGammaHeldLayerTight.criterion (d i) (A,k)) at h
    rw [he w hw,hvEq] at h
    exact le_of_add_le_add_left h
  · subst w
    have h := TrGammaHeldLayerTight.dominates_sharp d hd hm hA
    rw [hvEq] at h
    have he0 : widthCriterion d A 0=0 := by simp [widthCriterion,mark_zero,GammaPowerLayer.normalizer,Gamma_one]
    change widthCriterion d A 0≤widthCriterion d A v
    rw [he0]
    linarith

#print axioms width_maximizes
#print axioms uniform_drift
#print axioms sample_paths_tight
#print axioms path_lipschitz
#print axioms min_failure
#print axioms contact_sum_tail
#print axioms mark_lipschitz
end Asymptotics.Disc2WidthPaths
end
