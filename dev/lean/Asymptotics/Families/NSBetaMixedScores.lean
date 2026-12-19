module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.SupportMixed
public import Asymptotics.Families.ParetoClanMixed
import all Asymptotics.Families.Beta
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Edge.General
set_option pp.proofs false

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaMixedScores

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def freeInfo (p : V) (e : Fin k ↪ Fin 2) := (Beta.information p).submatrix e e
noncomputable def freeScore (p : V) (e : Fin k ↪ Fin 2) (d : ℝ) : F :=
  (Held.includeCoordinates e).adjoint (Beta.score p d)
noncomputable def influence (p : V) (e : Fin k ↪ Fin 2) (d : ℝ) : F :=
  op (freeInfo p e)⁻¹ (freeScore p e d)

theorem freeMoments {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    ScoreMoments (betaMeasure (p 0) (p 1)) (freeScore p e) (freeInfo p e) := by
  have H := Held.scoreMoments_restrict (Beta.regular ha hb s).toScoreMoments
    (Held.includeCoordinates e) (Held.includeCoordinates_isometry e).injective
  rwa [Held.includeCoordinates_information] at H

theorem influence_measurable {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    Measurable (influence p e) :=
  (op (freeInfo p e)⁻¹).continuous.measurable.comp (freeMoments ha hb s e).measurable_score

theorem influence_memLp {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    MemLp (influence p e) 2 (betaMeasure (p 0) (p 1)) := by
  apply (op (freeInfo p e)⁻¹).comp_memLp'
  apply MemLp.of_eval_piLp
  intro i
  convert (freeMoments ha hb s e).square_integrable (EuclideanSpace.basisFun (Fin k) ℝ i) using 1
  funext x
  change freeScore p e x i = ⟪freeScore p e x, EuclideanSpace.basisFun (Fin k) ℝ i⟫
  rw [real_inner_comm,EuclideanSpace.basisFun_inner]

theorem influence_clt {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    TendstoInDistribution (normalizedScore s (influence p e)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (freeInfo p e)⁻¹) := by
  have H := (freeMoments ha hb s e).inverse_information_clt s
  convert H using 2
  funext w
  simp [influence,normalizedScore,map_sum,map_smul]

theorem inverse_pdf {a b : ℝ} (ha : 1<a) (hb : 0<b) (x : ℝ) :
    betaPDFReal a b x*x⁻¹=((a+b-1)/(a-1))*betaPDFReal (a-1) b x := by
  have h1 : 0<a-1 := by linarith
  have h2 : 0<a+b-1 := by linarith
  by_cases hx : 0<x ∧ x<1
  · rw [betaPDFReal,ite_eq_left hx,betaPDFReal,ite_eq_left hx]
    rw [show a-1-1=(a-1)+(-1) by ring,Real.rpow_add hx.1,Real.rpow_neg_one]
    rw [NSBetaEdge.beta_recurrence ha hb]
    field_simp [h1.ne',h2.ne',(beta_pos h1 hb).ne']
  · simp [betaPDFReal,hx]

/-- Multiplying by the inverse moving gap shifts the beta edge exponent
down by one, so every logarithmic sufficient statistic remains integrable
as long as the original exponent exceeds one. -/
theorem inverse_weighted_integrable {a b : ℝ} (ha : 1<a) (hb : 0<b) {g : ℝ→ℝ}
    (hg : Measurable g) (hi : Integrable g (betaMeasure (a-1) b)) :
    Integrable (fun x ↦ x⁻¹*g x) (betaMeasure a b) := by
  unfold betaMeasure betaPDF at hi ⊢
  rw [integrable_withDensity_iff_integrable_smul' (by fun_prop)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi ⊢
  have hpdf (q : ℝ) (hq : 0<q) : ∀ x,0≤betaPDFReal q b x := by
    intro x
    by_cases hx : 0<x ∧ x<1
    · exact (betaPDFReal_pos hx.1 hx.2 hq hb).le
    · simp [betaPDFReal,hx]
  simp_rw [ENNReal.toReal_ofReal (hpdf (a-1) (by linarith) _),smul_eq_mul] at hi
  simp_rw [ENNReal.toReal_ofReal (hpdf a (by linarith) _),smul_eq_mul,← mul_assoc,inverse_pdf ha hb]
  simpa [mul_assoc] using hi.const_mul ((a+b-1)/(a-1))

theorem cross_integrable {p : V} (ha : 1<p 0) (hb : 0<p 1) (v : V) :
    Integrable (fun d ↦ |d⁻¹-(p 0+p 1-1)/(p 0-1)| * |⟪Beta.score p d,v⟫|) (betaMeasure (p 0) (p 1)) := by
  let ν := betaMeasure (p 0) (p 1)
  let ν' := betaMeasure (p 0-1) (p 1)
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  have ha1 : 0<p 0-1 := sub_pos.mpr ha
  let := isProbabilityMeasureBeta ha0 hb
  let := isProbabilityMeasureBeta ha1 hb
  let f d := ⟪Beta.score p d,v⟫_ℝ
  have hf : Measurable f := continuous_inner.measurable.comp ((Beta.measurable_score p).prodMk measurable_const)
  have he := Beta.inner_score (p:=p) (h:=v) (show Beta.coords p∈UnivariateML.Beta.domain from ⟨ha0,hb⟩)
  have hi : Integrable f ν := by
    simp_rw [f,he]
    exact ((Beta.directional_partition_moments (p:=(p 0,p 1)) ⟨ha0,hb⟩ (v 0,v 1)).1.integrable (by norm_num)).sub (integrable_const _)
  have hi' : Integrable f ν' := by
    simp_rw [f,he]
    exact ((Beta.directional_partition_moments (p:=(p 0-1,p 1)) ⟨ha1,hb⟩ (v 0,v 1)).1.integrable (by norm_num)).sub (integrable_const _)
  have hW := (inverse_weighted_integrable ha hb hf hi').abs
  have hI := hW.add (hi.abs.const_mul |(p 0+p 1-1)/(p 0-1)|)
  have hG : Measurable (fun d : ℝ ↦ |d⁻¹-(p 0+p 1-1)/(p 0-1)|) := continuous_abs.measurable.comp (measurable_id.inv.sub_const _)
  apply hI.mono' ((hG.mul (continuous_abs.measurable.comp hf)).aestronglyMeasurable)
  exact ae_of_all _ fun d ↦ by
    change ‖|d⁻¹-(p 0+p 1-1)/(p 0-1)| * |f d|‖≤|d⁻¹*f d|+|(p 0+p 1-1)/(p 0-1)| * |f d|
    rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
    change |d⁻¹-(p 0+p 1-1)/(p 0-1)| * |f d|≤|d⁻¹*f d|+|(p 0+p 1-1)/(p 0-1)| * |f d|
    rw [abs_mul]
    calc
      _ ≤ (|d⁻¹|+|(p 0+p 1-1)/(p 0-1)|)*|f d| :=
        mul_le_mul_of_nonneg_right (abs_sub _ _) (abs_nonneg _)
      _ = _ := by ring

theorem critical_score_joint {p : V} (ha : p 0=2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    TendstoInDistribution (fun n w ↦
      ((∑ i ∈ Finset.range n,((s.obs i w)⁻¹-(p 0+p 1-1)/(p 0-1)))/Endpoint.criticalRate n,
        normalizedScore s (influence p e) n w)) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (NSBetaEdge.coefficient (p 0) (p 1)/2).toNNReal).prod
        (multivariateGaussian 0 (freeInfo p e)⁻¹)) := by
  let ν := betaMeasure (p 0) (p 1)
  have ha' : 0<p 0 := by linarith
  let := isProbabilityMeasureBeta ha' hb
  let f (d : ℝ) := d⁻¹-(p 0+p 1-1)/(p 0-1)
  have hf : Measurable f := by unfold f; fun_prop
  have hE := NSBetaEdge.edge ha' hb
  have he : Edge.EdgeLaw ν (NSBetaEdge.coefficient (p 0) (p 1)/2) 2 := by
    simpa only [ν,ha] using hE.1
  have hD : Edge.EdgeDensity ν (NSBetaEdge.coefficient (p 0) (p 1)/2) 2 (betaPDFReal (p 0) (p 1)) := by
    simpa only [ν,ha] using hE.2
  have hi := Edge.inverse_moment_integrable he hD 1 (by norm_num)
  simp only [pow_one] at hi
  have hfi : Integrable f ν := hi.sub (integrable_const _)
  have hcross (v : F) : Integrable (fun d ↦ |f d| * |⟪influence p e d,v⟫|) ν := by
    let A := Held.includeCoordinates e
    let B := op (freeInfo p e)⁻¹
    have he (d : ℝ) : ⟪influence p e d,v⟫ = ⟪Beta.score p d,A (B.adjoint v)⟫ := by
      unfold influence freeScore
      rw [← ContinuousLinearMap.adjoint_inner_right,ContinuousLinearMap.adjoint_inner_left]
    simpa only [he] using cross_integrable (p:=p) (by linarith) hb (A (B.adjoint v))
  have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|(Endpoint.criticalRate n)⁻¹| * |(sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    apply Endpoint.GPDJoint.critical_sqrt_ratio.congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by linarith)
    have hR : 0<Endpoint.criticalRate n := sqrt_pos.mpr (mul_pos (by linarith) (log_pos hn'))
    rw [abs_of_pos (inv_pos.mpr hs),abs_of_pos (inv_pos.mpr hR)]
    field_simp [hs.ne',hR.ne']
    nlinarith [sq_sqrt (show 0≤(n:ℝ) by positivity)]
  have hF := Edge.Gaussian.critical_truth_clt he hD s
  have hF' : TendstoInDistribution (Endpoint.Triang.rowSum s f (fun n ↦ (Endpoint.criticalRate n)⁻¹))
      atTop id (fun _ ↦ P) (gaussianReal 0 (NSBetaEdge.coefficient (p 0) (p 1)/2).toNNReal) := by
    have hmean := NSBetaEdge.inverse_mean (a:=p 0) (b:=p 1) (by linarith) hb
    have hmean' : (∫ x,x⁻¹ ∂ν)=(p 0+p 1-1)/(p 0-1) := (eq_div_iff (by linarith : p 0-1≠0)).mpr (by linarith)
    apply hF.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      change Edge.score ν 2 (Endpoint.criticalRate n) n (fun i ↦ s.obs i w) 0=Endpoint.Triang.rowSum s f (fun n ↦ (Endpoint.criticalRate n)⁻¹) n w
      unfold Edge.score Endpoint.Triang.rowSum f
      rw [hmean']
      simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_sub_distrib,
        Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
      ring
  have H := SupportMixed.critical_mixed_rows s hf (influence_measurable ha' hb s e) hfi
    ((influence_memLp ha' hb s e).integrable (by norm_num)) hcross _ hr hF' (influence_clt ha' hb s e)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    apply Prod.ext
    · unfold Endpoint.Triang.rowSum f
      ring
    · rfl


/-- Held endpoint crossing and any finite-dimensional regular score block
have a product limit. The beta width normalizer changes the crossing only
by a deterministic vanishing drift. -/
theorem fractional_fit_rows_joint {a b : ℝ} (ha : 1<a) (ha2 : a<2) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b))
    {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
    (G : ℕ → ℝ → E) (hG : ∀ n, Measurable (G n))
    (hG2 : SupportMixed.RareRows (betaMeasure a b) (NSBetaEdge.coefficient a b / a) a G)
    {R : Measure E} [IsProbabilityMeasure R]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n) atTop id (fun _ ↦ P) R) :
    let := Endpoint.poissonLaw_probability a
    let L := (Endpoint.poissonLaw a).map (Endpoint.poissonRoot a)
    TendstoInDistribution (fun n w ↦ (NSBetaEdge.widthStatistic s
      (Edge.scale (NSBetaEdge.coefficient a b/a) a) n w,normalizedScore s (G n) n w))
        atTop id (fun _ ↦ P) (L.prod R) := by
  let := isProbabilityMeasureBeta (show 0<a by linarith) hb
  let := Endpoint.poissonLaw_probability a
  let Q := Endpoint.poissonLaw a
  let L := Q.map (Endpoint.poissonRoot a)
  let hm := Endpoint.measurable_poissonRoot a
  let := (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr (inferInstance : IsProbabilityMeasure Q)
  let r := Edge.scale (NSBetaEdge.coefficient a b/a) a
  have he := NSBetaEdge.edge (show 0<a by linarith) hb
  have hr := Edge.scale_tendsto he.1
  apply SupportMixed.joint_of_mixed_char_any_tail
    (NSBetaEdge.widthStatistic_measurable s r) hclt.forall_aemeasurable
  intro v u
  let D (n : ℕ) := (a+b-1)*(n:ℝ)/(r n+v)-(a+b-1)*(n:ℝ)/r n
  have hD : Tendsto D atTop (𝓝 0) := by
    simpa [D,neg_sub] using (NSBetaEdge.drift_negligible hr (NSBetaEdge.rate_negligible he.1 ha2) (a+b-1) v).neg
  let S n w := Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v-D n
  let A n := {w | v<NSBetaEdge.widthStatistic s r n w}
  let B n := {w | ¬ Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∨ 0<S n w}
  let C n := {w | ¬ Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∨
    0<Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v}
  let g n w := Complex.exp ((↑⟪normalizedScore s (G n) n w,u⟫:ℂ)*Complex.I)
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : E ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (w : Ω) : ‖g n w‖≤1 := by simp [g,Complex.norm_exp]
  have hA (n : ℕ) : NullMeasurableSet (A n) P :=
    nullMeasurableSet_lt aemeasurable_const (NSBetaEdge.widthStatistic_measurable s r n)
  have hB (n : ℕ) : NullMeasurableSet (B n) P :=
    SupportMixed.crossing_nullMeasurable s _ n v ((SupportMixed.raw_score_aemeasurable s _ _ n v).sub_const _) 0
  have hC (n : ℕ) : NullMeasurableSet (C n) P :=
    SupportMixed.crossing_nullMeasurable s _ n v (SupportMixed.raw_score_aemeasurable s _ _ n v) 0
  have hQ : L.real (Ioi v)=Q.real (Endpoint.poissonThresholdCrossing a v 0) := by
    rw [Measure.real,Measure.map_apply hm measurableSet_Ioi,← Measure.real]
    apply measureReal_congr
    filter_upwards [Endpoint.poisson_path_limit ha ha2] with w hw
    exact Endpoint.poisson_root_tail hw.2.2.1 hw.1 hw.2.1
  rw [hQ]
  have hAB : Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [hr.eventually (eventually_gt_atTop (|v|+1)),eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hr' : 0<r n := by linarith [abs_nonneg v]
    have hv : 0<r n+v := by linarith [neg_abs_le v]
    have hEq : A n=ᵐ[P] B n := by
      filter_upwards [NSBetaEdge.sample_lt_one s] with w hw
      change (v<NSBetaEdge.widthStatistic s r n w)↔(¬Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∨ 0<S n w)
      unfold NSBetaEdge.widthStatistic
      rw [NSBetaEdge.widthFit_crossing hn0 ha hb hr' _ (fun i ↦ hw i) v hv]
      unfold S Edge.feasible Edge.score D
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (r n*s.obs i w+v)⁻¹)]
      have hmean : (a-1)*(n:ℝ)/r n*(∫ x,x⁻¹ ∂betaMeasure a b)=(a+b-1)*(n:ℝ)/r n := by
        rw [show (a-1)*(n:ℝ)/r n*(∫ x,x⁻¹ ∂betaMeasure a b) =
          ((a-1)*(∫ x,x⁻¹ ∂betaMeasure a b))*(n:ℝ)/r n by ring,NSBetaEdge.inverse_mean ha hb]
      rw [hmean]
      have he : (∀ i : Fin n,0<r n*s.obs i w+v)↔∀ i<n,0<r n*s.obs i w+v :=
        ⟨fun h i hi ↦ h ⟨i,hi⟩,fun h i ↦ h i i.isLt⟩
      rw [he]
      exact or_congr Iff.rfl ⟨fun h ↦ by linarith,fun h ↦ by linarith⟩
    have hzero : P ((A n \ B n) ∪ (B n \ A n))=0 := by
      have hh : ((A n \ B n) ∪ (B n \ A n))=ᵐ[P] (∅ : Set Ω) := by
        filter_upwards [hEq] with w hw
        simp only [Set.mem_union,Set.mem_sdiff,mem_empty_iff_false]
        tauto
      rw [measure_congr hh,measure_empty]
    simp [Measure.real,hzero]
  apply SupportMixed.mixed_tail_transfer hA hB g hg hg1 hAB
  have herr : ∀ ε>0, Tendsto (fun n ↦ P.real {w | Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∧ ε≤|S n w-Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v|}) atTop (𝓝 0) := by
    intro ε hε
    apply tendsto_const_nhds.congr'
    filter_upwards [(hD.abs).eventually (Iio_mem_nhds (show |(0:ℝ)|<ε by simpa using hε))] with n hn
    have hzero : {w | Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∧
      ε≤|S n w-Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v|}=∅ := by
      ext w
      simp only [mem_setOf_eq,mem_empty_iff_false,iff_false]
      intro hw
      have H : |S n w-Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v|=|D n| := by
        unfold S; rw [show Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v-D n-
          Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v= -D n by ring,abs_neg]
      rw [H] at hw
      exact hn.not_ge hw.2
    simp [hzero]
  apply SupportMixed.mixed_tail_transfer hB hC g hg hg1
    (SupportMixed.crossing_disagreement he.1 he.2 ha ha2 s v S herr)
  exact SupportMixed.fractional_rows_crossing he.1 he.2 ha ha2 s G hG hG2 hclt v u

theorem fractional_fit_score_joint {a b : ℝ} (ha : 1<a) (ha2 : a<2) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b))
    {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
    (G : ℝ→E) (hG : Measurable G) (hG2 : MemLp G 2 (betaMeasure a b))
    {R : Measure E} [IsProbabilityMeasure R]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) R) :
    let := Endpoint.poissonLaw_probability a
    let L := (Endpoint.poissonLaw a).map (Endpoint.poissonRoot a)
    TendstoInDistribution (fun n w ↦ (NSBetaEdge.widthStatistic s
      (Edge.scale (NSBetaEdge.coefficient a b/a) a) n w,normalizedScore s G n w))
        atTop id (fun _ ↦ P) (L.prod R) := by
  let := isProbabilityMeasureBeta (zero_lt_one.trans ha) hb
  exact fractional_fit_rows_joint ha ha2 hb s (fun _ ↦ G) (fun _ ↦ hG)
    (SupportMixed.rareRows_constant (NSBetaEdge.edge (zero_lt_one.trans ha) hb).1 hG hG2) hclt

theorem fractional_fit_influence_joint {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    TendstoInDistribution (fun n w ↦ (NSBetaEdge.widthStatistic s
      (Edge.scale (NSBetaEdge.coefficient (p 0) (p 1)/p 0) (p 0)) n w,
        normalizedScore s (influence p e) n w))
      atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) :=
  fractional_fit_score_joint ha ha2 hb s (influence p e)
    (influence_measurable (zero_lt_one.trans ha) hb s e)
    (influence_memLp (zero_lt_one.trans ha) hb s e)
    (influence_clt (zero_lt_one.trans ha) hb s e)

end Asymptotics.NSBetaMixedScores
