module

public import Asymptotics.Families.GenBetaConditionalHeldLowerBounds
public import Asymptotics.Families.SupportDeletedDomination
public import Asymptotics.Families.BurrSeamConfine
public import Asymptotics.Families.ParetoClanConditionalConfine

set_option linter.style.header false

/-!
# Confinement with the first generalized beta shape held

The power and second shape stay in a compact subset of their positive
domain for competitive fits. The sample bounds require positivity only,
including when the second shape equals one at truth.

## Deviations

The first shape stays fixed at its true value. Confinement holds with
probability tending to one. The full-model identification and Hessian
lemmas here still require a nonunit second shape, and the deleted-sample
comparison assumes a subunit second shape.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalHeldLower
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance
open GenBetaConditionalHeldLowerBounds
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem distinct_positive_ae {p q : V} (hp : p ∈ domain) (hq : q ∈ positiveDomain) (hne : q≠p) :
    ¬ (fun y ↦ logDensity y q) =ᵐ[law p] fun y ↦ logDensity y p := by
  intro h
  have hac : (volume : Measure ℝ) ≪ law p := by
    apply withDensity_absolutelyContinuous'
      ((continuous_logDensity _).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq h) (continuous_logDensity _) (continuous_logDensity _)
  have hq1 : q 2≠1 := fun H ↦ hp.2 ((tail_identification hq hp.1 he).1.symm.trans H)
  exact hne (identifiable ⟨hq,hq1⟩ hp he)

theorem expected_gap_positive {p q : V} (hp : p ∈ domain) (hq : q ∈ positiveDomain) (hne : q≠p) :
    (∫ y,logDensity y q ∂law p) < ∫ y,logDensity y p ∂law p := by
  let := law_isProbabilityMeasure hp.1
  let R := BetaPrimeCommon.rootRatio logDensity p q
  have hsq (x : ℝ) : (R x)^2 = LocalDensity.ratio logDensity p q x := by
    unfold R BetaPrimeCommon.rootRatio LocalDensity.ratio
    rw [← Real.exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun x ↦ R x^2) (law p) := by
    simp_rw [hsq]
    have hmass : (∫⁻ x,ENNReal.ofReal (LocalDensity.ratio logDensity p q x) ∂law p)=1 := by
      have H := (law_isProbabilityMeasure hq).measure_univ
      change LocalDensity.law logDensity q univ=1 at H
      rw [LocalDensity.law_ratio regularDensity p q,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at H
      exact H
    exact (lintegral_ofReal_ne_top_iff_integrable (LocalDensity.ratio_continuous regularDensity p q).aestronglyMeasurable
      (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [hmass]; exact ENNReal.one_ne_top)
  have hn : (∫ x,R x^2 ∂law p)=1 := by
    simp_rw [hsq]
    letI := law_isProbabilityMeasure hq
    simpa [smul_eq_mul] using (LocalDensity.integral_ratio regularDensity p q (fun _ ↦ (1:ℝ))).symm
  have hRi : Integrable R (law p) := by
    apply (hi2.add (integrable_const 1)).mono'
      ((show Measurable R from by
        unfold R BetaPrimeCommon.rootRatio
        exact ((((continuous_logDensity _).measurable).sub
          ((continuous_logDensity _).measurable)).div_const _).exp).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0<R x from exp_pos _)]
      change R x ≤ R x^2+1
      nlinarith [sq_nonneg (R x-1)]
  have hlt := BetaPrimeCommon.rootRatio_integral_lt_one hRi hi2 hn (distinct_positive_ae hp hq hne)
  have hbound := integral_mono (integrable_logDensity_positive hp.1 hq)
    ((integrable_logDensity_positive hp.1 hp.1).add ((hRi.sub (integrable_const 1)).const_mul 2))
    (fun x ↦ BetaPrimeCommon.log_le_surrogate logDensity p q x)
  change (∫ x,logDensity x q ∂law p) ≤
    ∫ x,logDensity x p+2*(R x-1) ∂law p at hbound
  have he := integral_add (integrable_logDensity_positive hp.1 hp.1) ((hRi.sub (integrable_const 1)).const_mul 2)
  change (∫ x,logDensity x p+2*(R x-1) ∂law p) = _ at he
  rw [he] at hbound
  change (∫ x,logDensity x q ∂law p) ≤
    (∫ x,logDensity x p ∂law p)+(∫ x,2*(R x-1) ∂law p) at hbound
  rw [integral_const_mul] at hbound
  have hi := integral_sub hRi (integrable_const 1)
  change (∫ x,R x-1 ∂law p) = _ at hi
  rw [hi] at hbound
  simp only [integral_const,probReal_univ,one_smul] at hbound
  exact hbound.trans_lt (by
    change (∫ x, logDensity x p ∂law p)+2*((∫ x,R x ∂law p)-1) < _
    linarith)

theorem compact_excludes_positive {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hKD : K ⊆ positiveDomain) (_ht : p∈K)
    (hA : IsCompact A) (hAK : A⊆K) (htA : p∉A) :
    ∃ δ>0, Excludes P (meanGap s logDensity p) A δ := by
  let := law_isProbabilityMeasure hp.1
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuousOn_leftUpper.mono hKD)
  obtain ⟨N,hN⟩ := hK.bddAbove_image (continuousOn_rightUpper.mono hKD)
  let g := fun z ↦ max M N+|z|
  have gi : Integrable g (law p) := (integrable_const _).add (integrable_obs hp.1).abs
  have hcont (z : ℝ) : ContinuousOn (logDensity z) K := fun q hq ↦
    (hasFDerivAt_logDensity (hKD hq) z).continuousAt.continuousWithinAt
  exact compact_excludes_of_continuous s hA hAK htA
    (continuous_logDensity p).measurable (integrable_logDensity_positive hp.1 hp.1)
    (fun q _ ↦ (continuous_logDensity q).measurable)
    (fun q hq ↦ integrable_logDensity_positive hp.1 (hKD hq)) hcont
    (fun q hq ↦ ⟨univ,g,isOpen_univ,mem_univ _,gi,ae_of_all _ fun z u hu ↦ by
      by_cases hz : z≤0
      · have h := (left_density_bounds (hKD hu.1) hz).2
        dsimp [g]
        linarith [hM (mem_image_of_mem _ hu.1),le_max_left M N,abs_nonneg z,
          mul_nonpos_of_nonneg_of_nonpos (hKD hu.1).2.2.le hz]
      · have h := (right_density_bounds (hKD hu.1) (le_of_not_ge hz)).2
        dsimp [g]
        have hr : 0<tailRate u*exp z := mul_pos (mul_pos (hKD hu.1).1 (hKD hu.1).2.1) (exp_pos z)
        linarith [hN (mem_image_of_mem _ hu.1),le_max_right M N,le_abs_self z,hr]⟩)
    (fun q hq hne ↦ expected_gap_positive hp (hKD hq) hne)



theorem interval_positive (p : V) {a b : ℝ} (hab : a<b) : 0<law p (Ioo a b) := by
  by_contra! h
  have hz : law p (Ioo a b)=0 := le_antisymm h bot_le
  have hac : (volume : Measure ℝ) ≪ law p := by
    apply withDensity_absolutelyContinuous'
      ((continuous_logDensity _).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have hv := hac hz
  rw [Real.volume_Ioo] at hv
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hv

theorem objective_eq {n : ℕ} (hn : 0<n) (z : Fin n→ℝ) (q : V) :
    (n:ℝ)⁻¹*∑ i,logDensity (z i) q =
      objective (fun i ↦ exp (z i)) (q 1) (q 2,q 0)+avg z := by
  unfold objective avg penalty logDensity Kumar.base
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  ring

theorem avg_eq' {p : V} {n : ℕ} (s : IIDSample P (law p))
    (w : Ω) (f : ℝ→ℝ) : avg (fun i : Fin n ↦ f (s.obs i w))=empiricalMean s f n w := by
  unfold avg empiricalMean
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ f (s.obs i w))]
  ring

theorem penalty_window {n : ℕ} (hn : 0<n) (z : Fin n→ℝ) {b η a : ℝ}
    (hb : 0<b) (ha : 0<a) (hη : η≤avg (fun i ↦ BurrSeamConfine.window (log (b/2)) (log b) (z i))) :
    η*exp (-a*b)≤penalty (fun i ↦ exp (z i)) a := by
  have H (i : Fin n) : BurrSeamConfine.window (log (b/2)) (log b) (z i)*exp (-a*b)≤
      -log (1-exp (-(a*exp (z i)))) := by
    unfold BurrSeamConfine.window
    by_cases hi : z i∈Ioo (log (b/2)) (log b)
    · rw [indicator_of_mem hi,one_mul]
      have hz : exp (z i)≤b := by
        have hh := exp_le_exp.mpr hi.2.le
        rwa [exp_log hb] at hh
      exact (exp_le_exp.mpr (by nlinarith [mul_le_mul_of_nonneg_left hz ha.le])).trans
        (point_penalty (mul_pos ha (exp_pos _))).1
    · rw [indicator_of_notMem hi,zero_mul]
      exact (exp_pos _).le.trans (point_penalty (mul_pos ha (exp_pos _))).1
  have hs := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ H i)
  rw [← Finset.sum_mul,Finset.sum_neg_distrib] at hs
  unfold avg at hη
  unfold penalty
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  apply (le_div_iff₀ hn').mpr
  have H' := mul_le_mul_of_nonneg_right ((le_div_iff₀ hn').mp hη) (exp_pos (-a*b)).le
  nlinarith

/-- Uniform confinement for the first-shape-held conditional model.
Both truth and candidate may have second shape one. -/
theorem confines_held_lower_positive {p : V} (hp : p ∈ positiveDomain)
    (s : IIDSample P (law p)) :
    ∃ K : Set V,IsCompact K ∧ K⊆positiveDomain ∧ p∈K ∧
      Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ q 1=p 1 ∧ q∉K} 1 := by
  let := law_isProbabilityMeasure hp
  let m := ∫ z,exp z ∂law p
  let g := ∫ z,z ∂law p
  let l := ∫ z,logDensity z p ∂law p
  have hi : Integrable exp (law p) := by
    simpa using integrable_exp hp (t := 1) (by linarith [hp.2.2])
  have hm : 0<m := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (exp_pos x).le) hi).mpr
    rw [show Function.support exp=univ by ext x; simp [Function.mem_support,exp_ne_zero]]
    simp
  let b := m/4
  have hb : 0<b := by dsimp [b]; positivity
  let W := BurrSeamConfine.window (log (b/2)) (log b)
  have hw : 0<∫ z,W z ∂law p := BurrSeamConfine.window_positive
    (fun a b hab ↦ interval_positive p hab) (log_lt_log (by positivity) (by linarith))
  let η := (∫ z,W z ∂law p)/2
  have hη : 0<η := half_pos hw
  let L := l-g-4
  obtain ⟨A,B,U,V,hA,hU,hbox⟩ := uniform_box hp.2.1 (m₀:=m/2) (m₁:=2*m) (G:=|g|+1)
    (b:=b) (η:=η) (by positivity) (by linarith) (by positivity) hb (by dsimp [b]; linarith) hη L
  let K₀ := {q : GenBetaPowerLocal.V | q 0∈Icc A B ∧ q 1=p 1 ∧ q 2∈Icc U V}
  have hK0 : IsCompact K₀ := by
    let f (z : ℝ×ℝ) : GenBetaPowerLocal.V := WithLp.toLp 2 ![z.1,p 1,z.2]
    have hf : Continuous f := by
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      apply continuous_pi
      intro i
      fin_cases i <;> fun_prop
    have he : f '' (Icc A B ×ˢ Icc U V)=K₀ := by
      ext q
      constructor
      · rintro ⟨z,hz,rfl⟩
        exact ⟨hz.1,rfl,hz.2⟩
      · rintro ⟨h0,h1,h2⟩
        refine ⟨(q 0,q 2),⟨h0,h2⟩,?_⟩
        ext i
        fin_cases i <;> first | rfl | exact h1.symm
    rw [← he]
    exact (isCompact_Icc.prod isCompact_Icc).image hf
  let K := K₀∪{p}
  have hKD : K⊆positiveDomain := by
    rintro q (⟨h0,h1,h2⟩|h)
    · exact ⟨hA.trans_le h0.1,h1.symm ▸ hp.2.1,hU.trans_le h2.1⟩
    · have h' : q=p := h
      exact h' ▸ hp
  refine ⟨K,hK0.union isCompact_singleton,hKD,Or.inr rfl,?_⟩
  let D := {q | q∈positiveDomain ∧ q 1=p 1 ∧ q∉K}
  let E (n : ℕ) := {w | ∀ q∈D,(3/2:ℝ)≤meanGap s logDensity p n w q}
  refine ⟨E,?_,fun n w hw q hq ↦ (by norm_num : (1:ℝ)<3/2).trans_le (hw q hq)⟩
  apply nullEvent_failure
  · intro n
    let Z (w : Ω) (i : Fin n) := s.obs i w
    have hme : AEMeasurable Z P := SupportDeletedDomination.data_aemeasurable s n
    let C := ⋂ q : D,{z : Fin n→ℝ | (3/2:ℝ)≤avg (fun i ↦ logDensity (z i) p)-avg (fun i ↦ logDensity (z i) q.val)}
    have hcont (q : GenBetaPowerLocal.V) : Continuous (fun z : Fin n→ℝ ↦ avg (fun i ↦ logDensity (z i) q)) := by
      unfold avg
      exact (continuous_finsetSum _ fun i _ ↦ (continuous_logDensity q).comp (continuous_apply i)).div_const _
    have hC : MeasurableSet C := (isClosed_iInter fun q : D ↦
      isClosed_le continuous_const ((hcont p).sub (hcont q.val))).measurableSet
    have he : E n=Z⁻¹' C := by
      ext w
      simp only [E,C,mem_setOf_eq,mem_preimage,mem_iInter,Subtype.forall]
      unfold meanGap Z
      have h (q : GenBetaPowerLocal.V) : avg (fun i : Fin n ↦ logDensity (s.obs i w) q)=empiricalMean s (fun z ↦ logDensity z q) n w := avg_eq' (n:=n) s w (fun z ↦ logDensity z q)
      simp_rw [h]
    rw [he]
    exact hme.nullMeasurableSet_preimage hC
  · filter_upwards [s.empiricalMean_tendsto_ae measurable_exp hi,
      s.empiricalMean_tendsto_ae measurable_id (integrable_obs hp),
      s.empiricalMean_tendsto_ae (continuous_logDensity p).measurable
        (integrable_logDensity_positive hp hp),
      s.empiricalMean_tendsto_ae (BurrSeamConfine.window_measurable _ _)
        ((integrable_const _).indicator measurableSet_Ioo)] with w hm' hg' hl' hw'
    filter_upwards [hm'.eventually_const_lt (show m/2<m by linarith),
      hm'.eventually_lt_const (show m<2*m by linarith),
      hg'.eventually (Metric.ball_mem_nhds g (show (0:ℝ)<1 by norm_num)),
      hl'.eventually_const_lt (show l-1<l by linarith),
      hw'.eventually_const_lt (show η<∫ z,W z ∂law p by dsimp [η]; linarith),
      eventually_gt_atTop (0:ℕ)] with n hm0 hm1 hg hl hw hn
    intro q hq
    let z : Fin n→ℝ := fun i ↦ s.obs i w
    have hmean0 : m/2≤avg (fun i ↦ exp (z i)) := by rw [avg_eq' s]; exact hm0.le
    have hmean1 : avg (fun i ↦ exp (z i))≤2*m := by rw [avg_eq' s]; exact hm1.le
    have hlogmean : |avg (fun i ↦ log (exp (z i)))|≤|g|+1 := by
      simp only [log_exp]
      change |avg (fun i : Fin n ↦ id (s.obs i w))|≤|g|+1
      rw [avg_eq' s]
      have H := Metric.mem_ball.mp hg
      rw [Real.dist_eq] at H
      have HH := abs_add_le (empiricalMean s id n w-g) g
      rw [sub_add_cancel] at HH
      exact HH.trans (by linarith)
    have hwindow (a : ℝ) (ha : 0<a) : η*exp (-a*b)≤penalty (fun i ↦ exp (z i)) a :=
      penalty_window hn z hb ha (by rw [avg_eq' s]; exact hw.le)
    have hqbound : objective (fun i ↦ exp (z i)) (p 1) (q 2,q 0)<L := by
      by_contra! H
      have hh := hbox n hn _ (fun _ ↦ exp_pos _) hmean0 hmean1 hlogmean hwindow (q 2) (q 0)
        hq.1.2.2 hq.1.1 H
      exact hq.2.2 (Or.inl ⟨hh.1,hq.2.1,hh.2⟩)
    have hobj := objective_eq hn z q
    rw [hq.2.1] at hobj
    have hqmean : empiricalMean s (fun z ↦ logDensity z q) n w =
        objective (fun i ↦ exp (z i)) (p 1) (q 2,q 0)+avg z := by
      rw [← avg_eq' s]
      unfold avg
      rw [div_eq_inv_mul]
      exact hobj
    have hlog' : avg z<g+1 := by
      change avg (fun i : Fin n ↦ id (s.obs i w))<g+1
      rw [avg_eq' s]
      have H := Metric.mem_ball.mp hg
      rw [Real.dist_eq] at H
      linarith [le_abs_self (empiricalMean s id n w-g)]
    unfold meanGap
    linarith [hqmean,hqbound,hlog',hl]

/-- Restriction to truths with nonunit second shape. -/
theorem confines_held_lower {p : V} (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ positiveDomain ∧ p ∈ K ∧
      Excludes P (meanGap s logDensity p) {q | q ∈ positiveDomain ∧ q 1 = p 1 ∧ q ∉ K} 1 :=
  confines_held_lower_positive hp.1 s

noncomputable def meanLL {n : ℕ} (d : Fin n→ℝ) (q : V) :=
  (n:ℝ)⁻¹*∑ i,logDensity (d i) q

noncomputable def meanH {n : ℕ} (d : Fin n→ℝ) (q : V) :=
  (n:ℝ)⁻¹•∑ i,hessian (d i) q

theorem meanLL_continuous {n : ℕ} (q : V) : Continuous (fun d : Fin n→ℝ ↦ meanLL d q) := by
  exact continuous_const.mul (continuous_finsetSum _ fun i _ ↦
    (continuous_logDensity q).comp (continuous_apply i))

theorem meanH_continuous {n : ℕ} (q : V) : Continuous (fun d : Fin n→ℝ ↦ meanH d q) := by
  exact (continuous_const (y:=(n:ℝ)⁻¹)).smul (continuous_finsetSum _ fun i _ ↦
    (continuous_hessian q).comp (continuous_apply i))

/-- Strict violations of the two deterministic regular fit conditions
are measurable even when the parameter set is uncountable. -/
def bad (p : V) (r δ c : ℝ) (n : ℕ) : Set (Fin n→ℝ) :=
  {d | (∃ q∈positiveDomain, q 1=p 1 ∧ r≤dist q p ∧ meanLL d p-meanLL d q<δ) ∨
    (∃ q∈Metric.closedBall p r, c<‖meanH d q+op (information p)‖)}

theorem bad_open (p : V) (r δ c : ℝ) (n : ℕ) : IsOpen (bad p r δ c n) := by
  have heq : bad p r δ c n =
    (⋃ q ∈ {q : V | q∈positiveDomain ∧ q 1=p 1 ∧ r≤dist q p}, {d : Fin n→ℝ | meanLL d p-meanLL d q<δ}) ∪
      (⋃ q ∈ Metric.closedBall p r, {d : Fin n→ℝ | c<‖meanH d q+op (information p)‖}) := by
    ext d
    simp only [bad,mem_setOf_eq,mem_union,mem_iUnion,exists_prop]
    constructor
    · rintro (⟨q,hq,h1,hr,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,⟨hq,h1,hr⟩,h⟩
      · exact Or.inr ⟨q,hq,h⟩
    · rintro (⟨q,⟨hq,h1,hr⟩,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,hq,h1,hr,h⟩
      · exact Or.inr ⟨q,hq,h⟩
  rw [heq]
  apply IsOpen.union
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt ((meanLL_continuous p).sub (meanLL_continuous q)) continuous_const
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt continuous_const ((meanH_continuous q).add continuous_const).norm

theorem meanLL_eq {p : V} (s : IIDSample P (law p)) (n : ℕ) (w : Ω) (q : V) :
    meanLL (fun i : Fin n ↦ s.obs i w) q=empiricalMean s (fun y ↦ logDensity y q) n w := by
  unfold meanLL empiricalMean
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ logDensity (s.obs i w) q)]
  rfl

theorem meanH_eq {p : V} (s : IIDSample P (law p)) (n : ℕ) (w : Ω) (q : V) :
    meanH (fun i : Fin n ↦ s.obs i w) q=empiricalMean s (fun y ↦ hessian y q) n w := by
  unfold meanH empiricalMean
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ hessian (s.obs i w) q)]

/-- Ordinary GenBetaPowerLocal confinement and uniform Hessian control jointly,
on a fixed ball within the positive parameter domain. -/
theorem iid_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (s : IIDSample P (law p))
    {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
      Tendsto (fun n ↦ P {w | (fun i : Fin n ↦ s.obs i w)∈bad p r δ c n}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hrh,hH⟩ := (GenBetaPowerLocal.localLikelihood hp).uniform_hessian_near_truth s
    (op (information p)) (GenBetaPowerLocal.mean_hessian hp) hc
  obtain ⟨K,hK,hKD,hpK,hE⟩ := confines_held_lower hp s
  let A := K∩{q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh := h.2
    change r≤dist p p at hh
    rw [dist_self] at hh
    exact hr.not_ge hh
  obtain ⟨d',hd',hE'⟩ := compact_excludes_positive hp s hK hKD hpK hA inter_subset_left hpA
  obtain ⟨G,hG,hGap⟩ := hE.union hE'
  let δ := min 1 d'
  refine ⟨r,hr,(fun q hq ↦ ((GenBetaPowerLocal.localLikelihood hp).ball_subset (Metric.closedBall_subset_closedBall hrh hq)).1),
    δ,lt_min one_pos hd',?_⟩
  have HT := hG.add hH
  rw [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds HT (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  rcases hw with ⟨q,hq,hq1,hrq,hlt⟩|⟨q,hq,hlt⟩
  · left
    intro hgood
    have hmem : q∈{q | q∈positiveDomain ∧ q 1=p 1 ∧ q∉K}∪A := by
      by_cases hqK : q∈K
      · exact Or.inr ⟨hqK,hrq⟩
      · exact Or.inl ⟨hq,hq1,hqK⟩
    have H := hGap n w hgood q hmem
    rw [meanLL_eq,meanLL_eq] at hlt
    exact hlt.not_ge H.le
  · right
    refine ⟨q,hq,?_⟩
    rw [meanH_eq] at hlt
    exact hlt.le


theorem density_antitone {p : V} (hp : p∈positiveDomain) (ha : p 2<1) :
    AntitoneOn (density 0 p) (Ioi 0) := by
  intro x hx y hy hxy
  have hx0 : 0<x := hx
  have hy0 : 0<y := hy
  rw [density,ite_eq_left hy0,density,ite_eq_left hx0]
  simp only [sub_zero,logDensity,exp_log hx0,exp_log hy0,add_sub_cancel_right]
  apply exp_le_exp.mpr
  have hB : Kumar.base (p 0) (log x)≤Kumar.base (p 0) (log y) := by
    unfold Kumar.base
    rw [exp_log hx0,exp_log hy0]
    exact sub_le_sub_left (exp_le_exp.mpr (by nlinarith [mul_le_mul_of_nonneg_left hxy hp.1.le])) _
  have hL := log_le_log (Kumar.base_pos hp.1 (log x)) hB
  have h1 := mul_le_mul_of_nonpos_left hL (show p 2-1≤0 by linarith)
  have h2 := mul_le_mul_of_nonneg_left hxy (mul_nonneg hp.1.le hp.2.1.le)
  linarith

theorem shift_dominated {p : V} (hp : p∈positiveDomain) (ha : p 2<1) :
    ∀ m≥0,(((physicalLaw 0 p).restrict (Ioi m)).map (fun x ↦ x-m))≤physicalLaw 0 p := by
  intro m hm
  exact SupportDeletedDomination.shift_le (density_measurable hp 0) (density_antitone hp ha) rfl hm
/-- Whole-domain confinement and curvature hold after deleting the
minimum and shifting. The ordinary iid proof is transferred through
the subunit density domination, not by pretending the residuals iid. -/
theorem residual_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (s : IIDSample P (physicalLaw 0 p)) {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      (fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w))∈bad p r δ c n}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (physicalLaw 0 p) := physicalLaw_probability hp.1 0
  let ss := logSample p s
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := iid_good hp ss hc
  refine ⟨r,hr,hrD,δ,hδ,?_⟩
  let A (n : ℕ) := (fun d : Fin n→ℝ ↦ fun i ↦ log (d i)) ⁻¹' bad p r δ c n
  have hA (n : ℕ) : MeasurableSet (A n) :=
    (bad_open p r δ c n).measurableSet.preimage (Measurable.of_eval fun i ↦ measurable_log.comp (measurable_pi_apply i))
  have hT : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ physicalLaw 0 p)) (A n)) atTop (𝓝 0) := by
    apply hgood.congr'
    filter_upwards with n
    rw [← SupportDeletedDomination.data_law s n,Measure.map_apply_of_aemeasurable (SupportDeletedDomination.data_aemeasurable s n) (hA n)]
    congr 1
    ext w
    change (fun i : Fin n ↦ ss.obs i w)∈bad p r δ c n ↔ (fun i : Fin n ↦ s.obs i w)∈A n
    simp only [A,mem_preimage]
    simp_rw [show ∀ i : ℕ,ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
  exact SupportDeletedDomination.transfer_events ((GenBetaEdge.edge hp.1).1) (shift_dominated hp.1 ha) s A hT


end Asymptotics.GenBetaConditionalHeldLower
