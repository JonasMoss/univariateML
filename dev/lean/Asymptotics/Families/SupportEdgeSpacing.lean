module

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import Asymptotics.Families.SupportEdgeCommon
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportEdgeSpacing

variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- On `[l,L]` with `0<l`, the power `x^(α-1)` is bounded by its value at
one of the two ends: the left end when `α≤1`, the right end when `1≤α`. -/
theorem rpow_le_max_ends {l x L : ℝ} (hl : 0<l) (hlx : l≤x) (hxL : x≤L) :
    x^(α-1)≤max (l^(α-1)) (L^(α-1)) := by
  rcases le_total α 1 with hα | hα
  · exact (Real.rpow_le_rpow_of_nonpos hl hlx (by linarith)).trans (le_max_left _ _)
  · exact (Real.rpow_le_rpow (hl.le.trans hlx) hxL (by linarith)).trans (le_max_right _ _)

/-- A local density envelope bounds the mass of every interval inside
`[l,L]`, above a positive cutoff and below the edge envelope radius. -/
theorem interval_mass_bound (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) :
    ∃ D>0, ∀ l a b L : ℝ, 0<l → l≤a → a≤b → b≤L → L≤D →
      ν (Ioc a b) ≤ ENNReal.ofReal (2*c*α*max (l^(α-1)) (L^(α-1))*(b-a)) := by
  obtain ⟨D,hD,hm,hbound⟩ := Edge.density_envelope he hp
  refine ⟨D,hD,?_⟩
  intro l a b L hl hla hab hb hLD
  have hsub : Ioc a b ⊆ Ioc (0:ℝ) D := fun x hx ↦
    ⟨lt_of_lt_of_le hl (hla.trans hx.1.le),hx.2.trans (hb.trans hLD)⟩
  have hmeas := hp.measurable
  have hmeas' : Measurable (fun x ↦ ENNReal.ofReal (p x)) := by fun_prop
  calc
    ν (Ioc a b) = (ν.restrict (Ioc 0 D)) (Ioc a b) := by
      rw [Measure.restrict_apply measurableSet_Ioc,inter_eq_left.mpr hsub]
    _ = ∫⁻ x in Ioc a b, ENNReal.ofReal (p x) := by
      rw [hm,withDensity_apply _ measurableSet_Ioc,
        Measure.restrict_restrict measurableSet_Ioc,inter_eq_left.mpr hsub]
    _ ≤ ∫⁻ _ : ℝ in Ioc a b, ENNReal.ofReal (2*c*α*max (l^(α-1)) (L^(α-1))) := by
      apply lintegral_mono_ae
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      apply ENNReal.ofReal_le_ofReal
      apply (hbound x (hsub hx)).trans
      apply mul_le_mul_of_nonneg_left (rpow_le_max_ends hl (hla.trans hx.1.le) (hx.2.trans hb))
        (by positivity [he.coefficient_pos,he.exponent_pos,hl])
    _ = _ := by
      rw [lintegral_const,Measure.restrict_apply_univ,Real.volume_Ioc,
        ← ENNReal.ofReal_mul (by positivity [he.coefficient_pos,he.exponent_pos,hl])]


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Union bound over ordered pairs. Only strict gaps are covered; ties
must separately be excluded by the continuous observation law. -/
theorem pair_spacing_bound (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (s : IIDSample P ν) :
    ∃ D>0, ∀ n : ℕ, ∀ l L ε : ℝ, 0<l → l≤L → L≤D → 0≤ε →
      P {w | ∃ i j : Fin n, l≤s.obs i w ∧ s.obs i w<s.obs j w ∧
        s.obs j w≤L ∧ s.obs j w-s.obs i w≤ε} ≤
      (n:ℝ≥0∞)^2*ν (Iic L)*ENNReal.ofReal (2*c*α*max (l^(α-1)) (L^(α-1))*ε) := by
  obtain ⟨D,hD,hI⟩ := interval_mass_bound he hp
  refine ⟨D,hD,?_⟩
  intro n l L ε hl hlL hLD hε
  let B : Set (ℝ×ℝ) := {z | l≤z.1 ∧ z.1<z.2 ∧ z.2≤L ∧ z.2-z.1≤ε}
  have hB : MeasurableSet B := by
    unfold B
    exact (measurableSet_le measurable_const measurable_fst).inter
      ((measurableSet_lt measurable_fst measurable_snd).inter
      ((measurableSet_le measurable_snd measurable_const).inter
        (measurableSet_le (measurable_snd.sub measurable_fst) measurable_const)))
  let K := ENNReal.ofReal (2*c*α*max (l^(α-1)) (L^(α-1))*ε)
  have hmass : (ν.prod ν) B≤ν (Iic L)*K := by
    rw [Measure.prod_apply hB]
    calc
      _ ≤ ∫⁻ x, (Iic L).indicator (fun _ ↦ K) x ∂ν := by
        apply lintegral_mono
        intro x
        by_cases hx : x∈Iic L
        · rw [indicator_of_mem hx]
          by_cases hxl : l≤x
          · have hsub : Prod.mk x ⁻¹' B ⊆ Ioc x (min L (x+ε)) := by
              intro y hy
              change l≤x ∧ x<y ∧ y≤L ∧ y-x≤ε at hy
              exact ⟨hy.2.1,le_min hy.2.2.1 (by linarith [hy.2.2.2])⟩
            apply (measure_mono hsub).trans
            apply (hI l x (min L (x+ε)) L hl hxl
              (le_min hx (by linarith)) (min_le_left _ _) hLD).trans
            apply ENNReal.ofReal_le_ofReal
            apply mul_le_mul_of_nonneg_left _ (by positivity [he.coefficient_pos,he.exponent_pos,hl])
            linarith [min_le_right L (x+ε)]
          · have hz : Prod.mk x ⁻¹' B=∅ := by
              ext y
              simp [B,hxl]
            change ν (Prod.mk x ⁻¹' B)≤K
            rw [hz,measure_empty]
            exact bot_le
        · rw [indicator_of_notMem hx]
          have hz : Prod.mk x ⁻¹' B=∅ := by
            ext y
            simp only [mem_preimage, B, mem_ofPred_eq, mem_empty_iff_false,iff_false]
            change ¬(l≤x ∧ x<y ∧ y≤L ∧ y-x≤ε)
            intro hh
            exact hx (hh.2.1.le.trans hh.2.2.1)
          change ν (Prod.mk x ⁻¹' B)≤0
          rw [hz,measure_empty]
      _ = _ := by rw [lintegral_indicator measurableSet_Iic,lintegral_const,
          Measure.restrict_apply_univ,mul_comm]
  let A (ij : Fin n×Fin n) := (fun w ↦ (s.obs ij.1 w,s.obs ij.2 w)) ⁻¹' B
  have hA (ij : Fin n×Fin n) : P (A ij)≤ν (Iic L)*K := by
    by_cases h : ij.1=ij.2
    · have hz : A ij=∅ := by ext w; simp [A,B,h]
      rw [hz,measure_empty]
      exact bot_le
    · have hneq : (ij.1:ℕ)≠(ij.2:ℕ) := fun h' ↦ h (Fin.ext h')
      have hi := (s.independent.indepFun hneq).map_prod_eq_prod_map_map
        (s.law ij.1).aemeasurable (s.law ij.2).aemeasurable
      rw [(s.law ij.1).map_eq,(s.law ij.2).map_eq] at hi
      change P ((fun w ↦ (s.obs ij.1 w,s.obs ij.2 w)) ⁻¹' B)≤_
      rw [← Measure.map_apply_of_aemeasurable ((s.law ij.1).aemeasurable.prodMk
        (s.law ij.2).aemeasurable) hB,hi]
      exact hmass
  have hsub : {w | ∃ i j : Fin n, l≤s.obs i w ∧ s.obs i w<s.obs j w ∧
      s.obs j w≤L ∧ s.obs j w-s.obs i w≤ε} ⊆ ⋃ ij,A ij := by
    rintro w ⟨i,j,hh⟩
    exact mem_iUnion.mpr ⟨(i,j),hh⟩
  apply (measure_mono hsub).trans
  apply (measure_iUnion_le A).trans
  rw [tsum_fintype]
  calc
    _ ≤ ∑ _ij : Fin n×Fin n,ν (Iic L)*K := Finset.sum_le_sum fun ij _ ↦ hA ij
    _ = _ := by simp [Finset.sum_const,Fintype.card_prod,pow_two,mul_assoc,K]


/-- Scaled pair collision probability is bounded by a constant times the
scaled gap. The constant is finite once the window is bounded away from
zero. -/
theorem scaled_pair_spacing (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (s : IIDSample P ν)
    {l L ε : ℝ} (hl : 0<l) (hlL : l≤L) (hε : 0≤ε) :
    ∀ᶠ n : ℕ in atTop,
      P.real {w | ∃ i j : Fin n, l≤Edge.scale c α n*s.obs i w ∧
        s.obs i w<s.obs j w ∧ Edge.scale c α n*s.obs j w≤L ∧
        Edge.scale c α n*(s.obs j w-s.obs i w)≤ε} ≤
      2*α*max (l^(α-1)) (L^(α-1))*ε*((n:ℝ)*ν.real (Iic (L/Edge.scale c α n))) := by
  obtain ⟨D,hD,hB⟩ := pair_spacing_bound he hp s
  let r := Edge.scale c α
  filter_upwards [eventually_gt_atTop (0:ℕ),(Edge.scale_tendsto he).eventually
    (eventually_ge_atTop (L/D))] with n hn hrD
  have hr := Edge.scale_pos he hn
  have hLD : L/r n≤D := (div_le_iff₀ hr).mpr (by
    have hh := (div_le_iff₀ hD).mp hrD
    linarith)
  have h := hB n (l/r n) (L/r n) (ε/r n) (div_pos hl hr)
      (div_le_div_of_nonneg_right hlL hr.le) hLD (div_nonneg hε hr.le)
  have hsub : {w | ∃ i j : Fin n, l≤r n*s.obs i w ∧
        s.obs i w<s.obs j w ∧ r n*s.obs j w≤L ∧
        r n*(s.obs j w-s.obs i w)≤ε} ⊆
      {w | ∃ i j : Fin n, l/r n≤s.obs i w ∧ s.obs i w<s.obs j w ∧
        s.obs j w≤L/r n ∧ s.obs j w-s.obs i w≤ε/r n} := by
    rintro w ⟨i,j,h1,h2,h3,h4⟩
    exact ⟨i,j,(div_le_iff₀ hr).mpr (by linarith),h2,
      (le_div_iff₀ hr).mpr (by linarith),(le_div_iff₀ hr).mpr (by linarith)⟩
  have hfin : (n:ℝ≥0∞)^2*ν (Iic (L/r n))*ENNReal.ofReal
      (2*c*α*max ((l/r n)^(α-1)) ((L/r n)^(α-1))*(ε/r n))≠⊤ := by
    exact ENNReal.mul_ne_top (ENNReal.mul_ne_top (by simp) (measure_ne_top _ _))
      ENNReal.ofReal_ne_top
  apply (ENNReal.toReal_mono hfin ((measure_mono hsub).trans h)).trans_eq
  rw [ENNReal.toReal_mul,ENNReal.toReal_mul,ENNReal.toReal_pow,ENNReal.toReal_natCast,
    ENNReal.toReal_ofReal (by positivity [he.coefficient_pos,he.exponent_pos,hl,hr]),
    ← measureReal_def,Real.div_rpow hl.le hr.le,Real.div_rpow (hl.le.trans hlL) hr.le,
    max_div_div_right (Real.rpow_nonneg hr.le _)]
  have hR : (r n)^α=c*(n:ℝ) := by
    unfold r Edge.scale
    exact Real.rpow_inv_rpow (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg n)) he.exponent_pos.ne'
  have hR' : (r n)^(α-1)*r n=(r n)^α := by
    rw [← Real.rpow_add_one hr.ne',sub_add_cancel]
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  calc
    _ = (n:ℝ)^2*(ν.real (Iic (L/r n)))*
        (2*c*α*max (l^(α-1)) (L^(α-1))*ε/((r n)^(α-1)*r n)) := by ring
    _ = _ := by rw [hR',hR]; field_simp [he.coefficient_pos.ne',hn'.ne']; unfold r; ring


/-- Small-minimum probability, with the same normalization as the point
process. No atomlessness is needed for this union bound. -/
theorem small_minimum_bound (he : Edge.EdgeLaw ν c α) (s : IIDSample P ν)
    {l : ℝ} (hl : 0<l) :
    ∀ᶠ n : ℕ in atTop,
      P.real {w | Edge.scale c α n*Threshold.sampleMin s n w≤l} ≤
      (n:ℝ)*ν.real (Iic (l/Edge.scale c α n)) := by
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr := Edge.scale_pos he hn
  let A := Iic (l/Edge.scale c α n)
  have hsub : {w | Edge.scale c α n*Threshold.sampleMin s n w≤l} ⊆
      ⋃ i : Fin n,s.obs i ⁻¹' A := by
    intro w hw
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).2
    rw [← Threshold.sampleMin_eq_fin s hn] at hi
    refine mem_iUnion.mpr ⟨i,?_⟩
    change s.obs i w≤l/Edge.scale c α n
    rw [hi]
    apply (le_div_iff₀ hr).mpr
    change Edge.scale c α n*Threshold.sampleMin s n w≤l at hw
    linarith
  apply (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono hsub)).trans
  have h := measure_iUnion_le (μ:=P) (fun i : Fin n ↦ s.obs i ⁻¹' A)
  have heq (i : Fin n) : P (s.obs i ⁻¹' A)=ν A := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable measurableSet_Iic,
      (s.law i).map_eq]
  simp_rw [heq,tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  exact (ENNReal.toReal_mono (by simp [ENNReal.mul_ne_top,measure_ne_top]) h).trans_eq
    (by rw [ENNReal.toReal_mul,ENNReal.toReal_natCast,Measure.real])

/-- With arbitrarily high probability all nonminimal observations retain
a fixed fraction of their original gap after plugging in the sample
minimum. This is stronger than a polynomial absolute spacing bound. -/
theorem relative_clearance (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (s : IIDSample P ν)
    (hties : ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w))
    (η : ℝ) (hη : 0<η) :
    ∃ W≥2, ∀ᶠ n : ℕ in atTop,
      P.real {w | ¬∃ j : Fin n, s.obs j w=Threshold.sampleMin s n w ∧
        ∀ i : Fin n,i≠j → s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w} < η := by
  let r := Edge.scale c α
  let := Threshold.weibullExtremeLaw_probability (α:=α) he.coefficient_pos
  have H := (SupportEdge.minimum_limit he s).continuous_comp
    (continuous_const.mul continuous_id : Continuous (fun x : ℝ ↦ c^α⁻¹*x))
  obtain ⟨M,hM,hTail⟩ := boundedInProbability_of_limit H
    (ENNReal.ofReal (η/3)) (ENNReal.ofReal_pos.mpr (by positivity))
  have hTail' : ∀ᶠ n : ℕ in atTop,
      P.real {w | M+1<r n*Threshold.sampleMin s n w}<η/3 := by
    filter_upwards [hTail] with n hn
    have hsub : {w | M+1<r n*Threshold.sampleMin s n w} ⊆
        {w | M<‖c^α⁻¹*((n:ℝ)^α⁻¹*Threshold.sampleMin s n w)‖} := by
      intro w hw
      change M+1<r n*Threshold.sampleMin s n w at hw
      dsimp only [r] at hw
      rw [Edge.scale,Real.mul_rpow he.coefficient_pos.le (Nat.cast_nonneg n),mul_assoc] at hw
      change M<‖c^α⁻¹*((n:ℝ)^α⁻¹*Threshold.sampleMin s n w)‖
      rw [Real.norm_eq_abs]
      exact (show M<c^α⁻¹*((n:ℝ)^α⁻¹*Threshold.sampleMin s n w) by linarith).trans_le (le_abs_self _)
    have hh := (measure_mono hsub).trans_lt hn
    have hh' := ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top |>.mpr hh
    simpa [Measure.real,ENNReal.toReal_ofReal (show 0≤η/3 by positivity)] using hh'
  let L := 2*(M+1)
  have hL : 0<L := by dsimp [L]; linarith
  obtain ⟨l,hl,hlL,hlη⟩ : ∃ l : ℝ,0<l ∧ l≤L ∧ l^α<η/3 := by
    let l := min L ((η/6)^α⁻¹)
    have hl0 : 0<l := lt_min hL (Real.rpow_pos_of_pos (by positivity) _)
    refine ⟨l,hl0,min_le_left _ _,?_⟩
    have hh := Real.rpow_le_rpow hl0.le (min_le_right L ((η/6)^α⁻¹)) he.exponent_pos.le
    rw [Real.rpow_inv_rpow (by positivity : 0≤η/6) he.exponent_pos.ne'] at hh
    linarith
  let ε := (η/6)/(2*α*max (l^(α-1)) (L^(α-1))*(L^α+1))
  have hε : 0<ε := by dsimp [ε]; positivity [he.exponent_pos,hl,hL]
  have hC : 0<2*α*max (l^(α-1)) (L^(α-1)) := by positivity [he.exponent_pos,hl]
  have hεC : 2*α*max (l^(α-1)) (L^(α-1))*ε*(L^α+1)=η/6 := by
    unfold ε
    field_simp [hC.ne',he.exponent_pos.ne',show L^α+1≠0 by positivity [hL]]
  refine ⟨max 2 (L/ε),le_max_left _ _,?_⟩
  have hsmall := (Edge.scaled_tail he l hl).eventually (Iio_mem_nhds hlη)
  have hlarge := (Edge.scaled_tail he L hL).eventually
    (Iio_mem_nhds (show L^α<L^α+1 by linarith))
  filter_upwards [small_minimum_bound he s hl,hsmall,hlarge,hTail',
    scaled_pair_spacing he hp s hl hlL hε.le,eventually_gt_atTop (0:ℕ)] with n hmin hsm hlg hmax hpair hn
  have hr := Edge.scale_pos he hn
  let A := {w | r n*Threshold.sampleMin s n w≤l}
  let B := {w | M+1<r n*Threshold.sampleMin s n w}
  let C := {w | ∃ i j : Fin n,l≤r n*s.obs i w ∧ s.obs i w<s.obs j w ∧
    r n*s.obs j w≤L ∧ r n*(s.obs j w-s.obs i w)≤ε}
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  have hsub : {w | ¬∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
        ∀ i : Fin n,i≠j → s.obs i w/max 2 (L/ε)≤s.obs i w-Threshold.sampleMin s n w} ≤ᵐ[P] A∪B∪C := by
    filter_upwards [hties,hpos] with w ht hpw
    intro hw
    by_contra hbad
    have hA : w∉A := fun ha ↦ hbad (Or.inl (Or.inl ha))
    have hB : w∉B := fun hb ↦ hbad (Or.inl (Or.inr hb))
    have hC' : w∉C := fun hc ↦ hbad (Or.inr hc)
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).2
    have hmin' := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).1
    rw [← Threshold.sampleMin_eq_fin s hn] at hj hmin'
    apply hw
    refine ⟨j,hj,fun i hi ↦ ?_⟩
    have hij : s.obs j w<s.obs i w := lt_of_le_of_ne (hj ▸ hmin' i)
      (fun h ↦ hi (Fin.ext (ht h.symm)))
    have hW : 0<max 2 (L/ε) := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
    by_cases hfar : 2*Threshold.sampleMin s n w≤s.obs i w
    · apply (div_le_iff₀ hW).mpr
      have H := mul_le_mul_of_nonneg_left (le_max_left (2:ℝ) (L/ε))
        (show 0≤s.obs i w-Threshold.sampleMin s n w by linarith)
      nlinarith
    · have hL' : r n*s.obs i w≤L := by
        have hh := mul_le_mul_of_nonneg_left (le_of_lt (lt_of_not_ge hfar)) hr.le
        have hm : r n*Threshold.sampleMin s n w≤M+1 := le_of_not_gt hB
        dsimp [L]
        nlinarith
      have hgap : ε<r n*(s.obs i w-Threshold.sampleMin s n w) := by
        by_contra! hh
        apply hC'
        exact ⟨j,i,by rw [hj]; exact (lt_of_not_ge hA).le,hij,hL',by rwa [hj]⟩
      apply (div_le_iff₀ hW).mpr
      have hW' := le_max_right (2:ℝ) (L/ε)
      have hW'' : L≤max 2 (L/ε)*ε := (div_le_iff₀ hε).mp hW'
      have ht' := mul_le_mul_of_nonneg_left hgap.le hW.le
      have hsum : r n*s.obs i w≤r n*((s.obs i w-Threshold.sampleMin s n w)*max 2 (L/ε)) := by
        nlinarith
      exact (le_of_mul_le_mul_left hsum hr)
  have ha : P.real A<η/3 := hmin.trans_lt hsm
  have hb : P.real B<η/3 := hmax
  have hc : P.real C<η/3 := by
    apply hpair.trans_lt
    have hh := mul_lt_mul_of_pos_left hlg (mul_pos hC hε)
    rw [hεC] at hh
    linarith
  have hu := (measure_mono_ae hsub).trans ((measure_union_le _ _).trans
    (add_le_add_left (measure_union_le _ _) _))
  have hfin : P A+P B+P C≠⊤ := ENNReal.add_ne_top.mpr
    ⟨ENNReal.add_ne_top.mpr ⟨measure_ne_top _ _,measure_ne_top _ _⟩,measure_ne_top _ _⟩
  apply (ENNReal.toReal_mono hfin hu).trans_lt
  rw [ENNReal.toReal_add (ENNReal.add_ne_top.mpr ⟨measure_ne_top _ _,measure_ne_top _ _⟩)
    (measure_ne_top _ _),ENNReal.toReal_add (measure_ne_top _ _) (measure_ne_top _ _)]
  change P.real A+P.real B+P.real C<η
  linarith

end Asymptotics.SupportEdgeSpacing
