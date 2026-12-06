module

public import Asymptotics.Families.GammaPowerLayer
public import Asymptotics.Families.GenGammaHeldLayerSeparation
public import Asymptotics.Families.InverseBurrPowerSupport

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenGammaHeldLayerLimit

noncomputable def par (k A : ℝ) : GenGamma.Parameter :=
  WithLp.toLp 2 ![0,sqrt k/A,1/sqrt k]

theorem par_domain {k A : ℝ} (hk : 0<k) (hA : 0<A) : par k A∈GenGamma.domain :=
  div_pos (sqrt_pos.mpr hk) hA

theorem par_location (k A : ℝ) : par k A 0=0 := rfl

theorem positive_wall_collar :
    ∃ R>0, ∀ p : GenGamma.Parameter, p∈GenGamma.domain → p 0=0 → R<p 2 →
      ∃ A>0, ∀ d : ℝ, GenGamma.logDensity (-d) p<log A-A*d := by
  obtain ⟨δ,hδ,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp GammaPowerLayer.held_gengamma_bulk
  change 0<δ at hδ
  let R := max 1 (1/δ+1)
  have hR : 0<R := lt_of_lt_of_le zero_lt_one (le_max_left _ _)
  refine ⟨R,hR,?_⟩
  intro p hp hp0 hq
  have hσ : 0<p 1 := hp
  have hQ : 0<p 2 := hR.trans hq
  have hQ1 : 1<p 2 := (le_max_left _ _).trans_lt hq
  let k := 1/(p 2)^2
  let A := 1/(p 1*p 2)
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hkδ : k≤δ := by
    dsimp [k]
    apply (div_le_iff₀ (sq_pos_of_pos hQ)).mpr
    have hqδ : 1/δ+1<p 2 := (le_max_right _ _).trans_lt hq
    have hqδ' : 1/δ<(p 2)^2 := by nlinarith
    exact le_of_lt (by simpa [mul_comm] using (div_lt_iff₀ hδ).mp hqδ')
  have hs : sqrt k=(p 2)⁻¹ := by
    unfold k
    rw [one_div,sqrt_inv,sqrt_sq_eq_abs,abs_of_pos hQ]
  have hsA : sqrt k/A=p 1 := by rw [hs]; dsimp [A]; field_simp
  have hQ' : 1/sqrt k=p 2 := by rw [hs,one_div,inv_inv]
  refine ⟨A,hA,fun d ↦ ?_⟩
  have h := hsub (show k∈Ioc 0 δ from ⟨hk,hkδ⟩) A 1 0 (-d) hA (by norm_num)
  rw [hsA,hQ'] at h
  change UnivariateML.GenGammaTwoPoint.logDensity (p 0) (p 1) (p 2) (-d)<_
  rw [hp0]
  simp only [mul_one,sub_zero,mul_neg] at h
  linarith

/-- Every fixed-rate sharp model has its held-location generalized-gamma
trace along a genuine positive-shape path. -/
theorem sharp_path {A d : ℝ} (hA : 0<A) (hd : 0≤d) :
    Tendsto (fun k : ℝ ↦ GenGamma.logDensity (-d) (par k A)) (𝓝[>] 0)
      (𝓝 (log A-A*d)) := by
  have h0 : Tendsto (fun k : ℝ ↦ k) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hlog : Tendsto (fun k : ℝ ↦ k*log k) (𝓝[>] 0) (𝓝 0) := by
    simpa [mul_comm] using (tendsto_log_mul_rpow_nhdsGT_zero (r:=1) one_pos)
  have hn : Tendsto GammaPowerLayer.normalizer (𝓝[>] 0) (𝓝 0) := by
    have h := GammaPowerLayer.normalizer_deriv.continuousAt.tendsto.mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
    simpa [GammaPowerLayer.normalizer,Gamma_one] using h
  have hp : Tendsto (fun k : ℝ ↦ k*exp (-A*d/k)) (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h0
    · filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
      positivity
    · filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
      simpa using mul_le_mul_of_nonneg_left
        (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (by nlinarith) hk.le)) hk.le
  have h := ((hlog.add hn).sub hp).const_add (log A-A*d)
  simp only [add_zero,sub_zero] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
  change _ = UnivariateML.GenGammaTwoPoint.logDensity 0 (sqrt k/A) (1/sqrt k) (-d)
  rw [GammaPowerLayer.gengamma_split hk hA (by norm_num : |(1:ℝ)|=1)]
  simp only [mul_one,sub_zero,mul_neg]
  ring

theorem bulk_max {n : ℕ} (hn : 0<n) (d : Fin n → ℝ) (hd : ∀ i,0<d i) {A : ℝ} (hA : 0<A) :
    let D := ∑ i,d i
    let k := (n:ℝ)/D
    (∑ i, (log A-A*d i))≤∑ i, (log k-k*d i) := by
  intro D k
  have hD : 0<D := Finset.sum_pos (fun i _ ↦ hd i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hk : 0<k := div_pos hnR hD
  have hkd : k*D=n := div_mul_cancel₀ _ hD.ne'
  have hlog := log_le_sub_one_of_pos (div_pos hA hk)
  rw [log_div hA.ne' hk.ne'] at hlog
  have h := mul_le_mul_of_nonneg_left hlog hnR.le
  have he : (n:ℝ)*(A/k)=A*D := by rw [← hkd]; field_simp
  rw [mul_sub (n:ℝ) (A/k) 1,he] at h
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  change (n:ℝ)*log A-A*D≤(n:ℝ)*log k-k*D
  linarith

def box (δ D B : ℝ) : Set GenGamma.Parameter :=
    {p | p 0=0 ∧ p 1∈Icc δ D ∧ p 2∈Icc (-B) B}

theorem box_compact (δ D B : ℝ) : IsCompact (box δ D B) := by
  let S : Set (Fin 3 → ℝ) := univ.pi
    (fun i ↦ if i=0 then Icc 0 0 else if i=1 then Icc δ D else Icc (-B) B)
  have hS : IsCompact S := isCompact_univ_pi fun i ↦ by split_ifs <;> exact isCompact_Icc
  have he : box δ D B=WithLp.toLp 2 '' S := by
    ext p
    constructor
    · intro hp
      refine ⟨WithLp.ofLp p,?_,rfl⟩
      intro i _
      fin_cases i
      · simpa [S,box,hp.1]
      · simpa [S] using hp.2.1
      · simpa [S] using hp.2.2
    · rintro ⟨q,hq,rfl⟩
      have h0 : q 0∈Icc (0:ℝ) 0 := by simpa using hq 0 (mem_univ _)
      have h1 : q 1∈Icc δ D := by simpa using hq 1 (mem_univ _)
      have h2 : q 2∈Icc (-B) B := by simpa using hq 2 (mem_univ _)
      exact ⟨le_antisymm h0.2 h0.1,h1,h2⟩
  rw [he]
  exact hS.image (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform global comparison at the actual power truth, with the
Prentice location held. The finite family does not attain its supremum
with probability tending to one. -/
theorem held_power_exact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n →
        let d : Fin n → ℝ := fun i ↦ s.obs i ω
        let A := (empiricalMean s id n ω)⁻¹
        let V := ∑ i, (log A-A*d i)
        IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (-d i) p) ''
          {p∈GenGamma.domain | p 0=0}) V ∧
        ∀ p∈GenGamma.domain, p 0=0 → (∑ i,GenGamma.logDensity (-d i) p)<V := by
  let := isProbabilityMeasure_expMeasure ha
  let m := a⁻¹/2
  let L := log a-2
  have hm : 0<m := half_pos (inv_pos.mpr ha)
  obtain ⟨δ,D,hδ,hD,hscale⟩ := GenGammaHeldLayerSeparation.scale_bounds m L hm
  obtain ⟨M,hM,hwall⟩ := GenGammaHeldLayerSeparation.wrong_wall_bound m L δ D hm hδ hD
  obtain ⟨R,hR,hcollar⟩ := positive_wall_collar
  let B := max M R
  have hB : 0<B := hM.trans_le (le_max_left _ _)
  let δ' := δ/(1+B)
  have hδ' : 0<δ' := div_pos hδ (by positivity)
  let K := box δ' D B
  have hKD : K⊆GenGamma.domain := fun p hp ↦ lt_of_lt_of_le hδ' hp.2.1.1
  obtain ⟨Gc,hGc,hcompact⟩ := GenGammaHeldLayerSeparation.compact_log_exclusion ha s
    (box_compact δ' D B) hKD hδ' (fun p hp ↦ hp.2.1.1)
  have hobs : ∀ᵐ ω ∂P, ∀ i : ℕ, 0<s.obs i ω := by
    have hzero : (expMeasure a) (Iic (0:ℝ))=0 := by
      rw [← ofReal_cdf,cdf_expMeasure_eq ha]; simp
    have hpos : ∀ᵐ d ∂expMeasure a, 0<d := by
      rw [ae_iff]
      simpa only [not_lt,← Set.Iic_def] using hzero
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d)) |>.mpr hpos
  have hmean := s.empiricalMean_tendsto_ae measurable_id
    ((Threshold.exponential_moments ha).1.integrable (by norm_num))
  simp only [id_eq] at hmean
  rw [(Threshold.exponential_moments ha).2.1] at hmean
  let H (n : ℕ) : Set Ω :=
    {ω | (∀ i : ℕ, 0<s.obs i ω) ∧ m<empiricalMean s id n ω ∧
      empiricalMean s id n ω<2*a⁻¹}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have hm' : AEMeasurable (empiricalMean s id n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      have hJ : NullMeasurableSet {ω | ∀ i : ℕ,0<s.obs i ω} P := by
        rw [show {ω | ∀ i : ℕ,0<s.obs i ω} = ⋂ i : ℕ,{ω | 0<s.obs i ω} by ext ω; simp]
        exact NullMeasurableSet.iInter (fun i ↦ nullMeasurableSet_lt aemeasurable_const (s.law i).aemeasurable)
      exact hJ.inter
        ((nullMeasurableSet_lt aemeasurable_const hm').inter
          (nullMeasurableSet_lt hm' aemeasurable_const))
    · filter_upwards [hobs,hmean] with ω hw hlim
      filter_upwards [hlim.eventually (Ioo_mem_nhds
        (show m<a⁻¹ by dsimp [m]; linarith [inv_pos.mpr ha])
        (show a⁻¹<2*a⁻¹ by linarith [inv_pos.mpr ha]))] with n hn
      exact ⟨hw,hn.1,hn.2⟩
  refine ⟨fun n ↦ Gc n∩H n,?_ ,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hGc.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro n ω hn hω d A V
  have hd (i : Fin n) : 0<d i := hω.2.1 i
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsum : 0<∑ i,d i := Finset.sum_pos (fun i _ ↦ hd i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have he : empiricalMean s id n ω = (∑ i,d i)/(n:ℝ) := by
    unfold empiricalMean
    rw [← Fin.sum_univ_eq_sum_range]
    simp [d,div_eq_mul_inv,smul_eq_mul,mul_comm]
  have hA : A=(n:ℝ)/(∑ i,d i) := by
    unfold A
    rw [he,inv_div]
  have hAp : 0<A := by rw [hA]; exact div_pos hnR hsum
  have hmeanLo : (n:ℝ)*m≤∑ i,d i := by
    have h := hω.2.2.1
    rw [he] at h
    linarith [(lt_div_iff₀ hnR).mp h]
  have hmeanHi : (∑ i,d i) < (n:ℝ)*(2*a⁻¹) := by
    have h := hω.2.2.2
    rw [he] at h
    simpa [mul_comm] using (div_lt_iff₀ hnR).mp h
  have hsharp : (n:ℝ)*L ≤ ∑ i,(log a-a*d i) := by
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,← Finset.mul_sum]
    have h := mul_lt_mul_of_pos_left hmeanHi ha
    have ha' : a*((n:ℝ)*(2*a⁻¹))=(n:ℝ)*2 := by field_simp
    rw [ha'] at h
    dsimp [L]
    linarith
  have hbulk (c : ℝ) (hc : 0<c) : (∑ i,(log c-c*d i))≤V := by
    unfold V
    rw [hA]
    exact bulk_max hn d hd hc
  have hbelow (p : GenGamma.Parameter) (hp : p∈GenGamma.domain) (hp0 : p 0=0) :
      (∑ i,GenGamma.logDensity (-d i) p)<V := by
    by_cases hq : R<p 2
    · obtain ⟨c,hc,hc'⟩ := hcollar p hp hp0 hq
      exact (Finset.sum_lt_sum (fun i _ ↦ (hc' (d i)).le)
        ⟨⟨0,hn⟩,Finset.mem_univ _,hc' (d ⟨0,hn⟩)⟩).trans_le (hbulk c hc)
    · by_cases hbad : (∑ i,GenGamma.logDensity (-d i) p)<∑ i,(log a-a*d i)
      · exact hbad.trans_le (hbulk a ha)
      have hfit := hsharp.trans (le_of_not_gt hbad)
      obtain ⟨hlo,hhi⟩ := hscale hn d (fun i ↦ (hd i).le) hmeanLo p hp hp0 hfit
      have hqlo : -M≤p 2 := by
        by_contra! h
        exact (not_lt_of_ge hfit) (hwall hn d (fun i ↦ (hd i).le) hmeanLo p hp hp0 hlo hhi h)
      have hqB : p 2∈Icc (-B) B :=
        ⟨by dsimp [B]; linarith [le_max_left M R],(le_of_not_gt hq).trans (le_max_right _ _)⟩
      have habs : |p 2|≤B := abs_le.mpr hqB
      have hσ : 0<p 1 := hp
      have hpK : p∈K := by
        refine ⟨hp0,⟨?_,?_⟩,hqB⟩
        · apply (div_le_iff₀ (show 0<1+B by positivity)).mpr
          exact hlo.trans (mul_le_mul_of_nonneg_left (by linarith) hσ.le)
        · exact (by nlinarith [mul_nonneg hσ.le (abs_nonneg (p 2))] : p 1≤p 1*(1+|p 2|)).trans hhi
      exact (hcompact n ω hn hω.1 p hpK).trans_le (hbulk a ha)
  refine ⟨?_,hbelow⟩
  constructor
  · rintro _ ⟨p,hp,rfl⟩
    exact (hbelow p hp.1 hp.2).le
  · intro u hu
    have hlim := tendsto_finsetSum Finset.univ (fun i _ ↦ sharp_path hAp (hd i).le)
    apply le_of_tendsto hlim
    filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
    exact hu ⟨par k A,⟨par_domain hk hAp,par_location k A⟩,rfl⟩

theorem held_exponent_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (fun n ω ↦ (empiricalMean s id n ω)⁻¹) a) atTop id
      (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) :=
  Threshold.fixed_exponential_rate_limit ha s

/-- Signed reflection and held-location translation of the finite log
likelihood. This transfer handles both power and Pareto truths. -/
noncomputable def signedPar (μ ε : ℝ) (p : GenGamma.Parameter) : GenGamma.Parameter :=
    WithLp.toLp 2 ![μ,p 1,ε*p 2]

theorem signedPar_logDensity {ε : ℝ} (hε : ε=1 ∨ ε= -1)
    (μ d : ℝ) {p : GenGamma.Parameter} (hp : p 0=0) :
    GenGamma.logDensity (μ-ε*d) (signedPar μ ε p) =
      GenGamma.logDensity (-d) p := by
  have h0 : signedPar μ ε p 0=μ := rfl
  have h1 : signedPar μ ε p 1=p 1 := rfl
  have h2 : signedPar μ ε p 2=ε*p 2 := rfl
  unfold GenGamma.logDensity
  rw [h0,h1,h2,hp]
  rcases hε with rfl | rfl
  · rw [one_mul,one_mul]
    unfold UnivariateML.GenGammaTwoPoint.logDensity
    rw [show μ-d-μ= -d by ring,sub_zero]
  · unfold UnivariateML.GenGammaTwoPoint.logDensity
    rw [show μ-(-1)*d-μ=d by ring,sub_zero]
    simp only [neg_one_mul,neg_eq_zero,abs_neg,neg_sq]
    by_cases hq : p 2=0
    · simp [hq,neg_div,neg_sq]
    · simp [hq,neg_div,neg_mul,mul_neg]

theorem held_signed_exact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n →
        let d : Fin n → ℝ := fun i ↦ s.obs i ω
        let A := (empiricalMean s id n ω)⁻¹
        let V := ∑ i, (log A-A*d i)
        IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (μ-ε*d i) p) ''
          {p∈GenGamma.domain | p 0=μ}) V ∧
        ∀ p∈GenGamma.domain, p 0=μ → (∑ i,GenGamma.logDensity (μ-ε*d i) p)<V := by
  obtain ⟨G,hG,h⟩ := held_power_exact ha s
  have hε2 : ε*ε=1 := by rcases hε with rfl | rfl <;> norm_num
  refine ⟨G,hG,?_⟩
  intro n ω hn hw d A V
  have H := h n ω hn hw
  have he (p : GenGamma.Parameter) (hp : p 0=0) :
      (∑ i,GenGamma.logDensity (μ-ε*d i) (signedPar μ ε p)) =
      ∑ i,GenGamma.logDensity (-d i) p := by
    apply Finset.sum_congr rfl
    intro i _
    exact signedPar_logDensity hε μ (d i) hp
  have hb (p : GenGamma.Parameter) (hp : p 0=μ) :
      signedPar μ ε (signedPar 0 ε p)=p := by
    apply WithLp.ofLp_injective
    funext j
    fin_cases j
    · exact hp.symm
    · rfl
    · change ε*(ε*p 2)=p 2
      rw [← mul_assoc,hε2,one_mul]
  have hdom (p : GenGamma.Parameter) (ν : ℝ) :
      signedPar ν ε p∈GenGamma.domain ↔ p∈GenGamma.domain := Iff.rfl
  have heq :
      ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (μ-ε*d i) p) ''
        {p∈GenGamma.domain | p 0=μ}) =
      ((fun p : GenGamma.Parameter ↦ ∑ i,GenGamma.logDensity (-d i) p) ''
        {p∈GenGamma.domain | p 0=0}) := by
    ext u
    constructor
    · rintro ⟨p,hp,rfl⟩
      refine ⟨signedPar 0 ε p,⟨(hdom p 0).2 hp.1,rfl⟩,?_⟩
      change (∑ i,GenGamma.logDensity (-d i) (signedPar 0 ε p)) = _
      rw [← he (signedPar 0 ε p) rfl,hb p hp.2]
    · rintro ⟨p,hp,rfl⟩
      exact ⟨signedPar μ ε p,⟨(hdom p μ).2 hp.1,rfl⟩,he p hp.2⟩
  refine ⟨heq ▸ H.1,?_⟩
  intro p hp hp0
  rw [← hb p hp0,he (signedPar 0 ε p) rfl]
  exact H.2 _ ((hdom p 0).2 hp) rfl

end Asymptotics.GenGammaHeldLayerLimit
