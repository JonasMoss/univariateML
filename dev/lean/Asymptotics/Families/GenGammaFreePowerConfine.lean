module

public import Asymptotics.Families.GenGammaHeldLayerSeparation
public import Asymptotics.Families.TrGammaHeldLayerRate
public import Asymptotics.Families.GenGammaHeldLayerLimit

set_option linter.style.header false
set_option maxHeartbeats 500000
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenGammaFreePowerConfine

/-- Effective scale and location are both confined using the uniform
coercive Prentice bound, with no finite-truth assumption. -/
theorem scale_location_bounds (m B L : ℝ) (hm : 0<m) (hB : 0<B) :
    ∃ δ D M : ℝ, 0<δ ∧ 0<D ∧ 0<M ∧
      ∀ {n : ℕ} (hn : 0<n) (y : Fin n → ℝ), (∑ i,|y i|)≤(n:ℝ)*B →
        (∀ μ : ℝ, (n:ℝ)*m≤∑ i,|y i-μ|) →
        ∀ p : GenGamma.Parameter, p∈GenGamma.domain →
          (n:ℝ)*L≤∑ i,GenGamma.logDensity (y i) p →
          δ≤p 1*(1+|p 2|) ∧ p 1*(1+|p 2|)≤D ∧ |p 0|≤M := by
  obtain ⟨C,hC⟩ := GenGamma.scaled_peak_bounded
  let c := exp (-1)/2
  let r := c*m/2
  have hc : 0<c := by dsimp [c]; positivity
  have hr : 0<r := by dsimp [r]; positivity
  let δ := r/(|C+c-1-log r-L|+1)
  let D := exp (C-L+1)
  let M := B+D*(|C-log δ+c-L|+1)/c
  have hδ : 0<δ := div_pos hr (by positivity)
  have hD : 0<D := exp_pos _
  have hM : 0<M := by dsimp [M]; positivity
  refine ⟨δ,D,M,hδ,hD,hM,?_⟩
  intro n hn y hy hsep p hp hfit
  let d := p 1*(1+|p 2|)
  have hp1 : 0<p 1 := hp
  have hd : 0<d := mul_pos hp1 (by positivity)
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hU (i : Fin n) : GenGamma.logDensity (y i) p≤C-log d := GenGamma.log_upper hC hp _
  have hV (i : Fin n) : GenGamma.logDensity (y i) p≤C-log d+c-c/d*|y i-p 0| := by
    have h := GenGamma.scaled_density_upper hC hp (y i)
    change _≤C-log d-c*(|y i-p 0|/d-1) at h
    calc
      _≤_ := h
      _=C-log d+c-c/d*|y i-p 0| := by ring
  have hsU := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hU i)
  have hsV := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hV i)
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hsU
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum] at hsV
  have hhigh : L≤C-log d := le_of_mul_le_mul_left (hfit.trans hsU) hnR
  have hlow : L≤C-log d+c-c/d*m := by
    have h := mul_le_mul_of_nonneg_left (hsep (p 0)) (div_pos hc hd).le
    apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
    nlinarith
  have hlo : δ≤d := by
    by_contra! hsmall
    have hlog := log_le_sub_one_of_pos (div_pos hr hd)
    rw [log_div hr.ne' hd.ne'] at hlog
    have hR : |C+c-1-log r-L|+1<r/d := by
      apply (lt_div_iff₀ hd).mpr
      dsimp [δ] at hsmall
      have h := (lt_div_iff₀ (show 0 < |C+c-1-log r-L|+1 by positivity)).mp hsmall
      linarith
    have he : c/d*m=2*(r/d) := by dsimp [r]; ring
    rw [he] at hlow
    linarith [le_abs_self (C+c-1-log r-L)]
  have hhi : d≤D := by
    by_contra! hbig
    have hlog := log_lt_log hD hbig
    unfold D at hlog
    rw [log_exp] at hlog
    linarith
  refine ⟨hlo,hhi,?_⟩
  have hμsum : (n:ℝ)*|p 0|≤(∑ i,|y i-p 0|)+(∑ i,|y i|) := by
    have h (i : Fin n) : |p 0|≤|y i-p 0|+|y i| := by
      have H := abs_sub (y i) (y i-p 0)
      rw [show y i-(y i-p 0)=p 0 by ring] at H
      linarith
    simpa [Finset.sum_add_distrib,nsmul_eq_mul] using Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ h i)
  have hsumBound : (∑ i,|y i-p 0|)≤(n:ℝ)*(D*(|C-log δ+c-L|+1)/c) := by
    have hlog := log_le_log hδ hlo
    have h1 : c/d*(∑ i,|y i-p 0|)≤(n:ℝ)*(|C-log δ+c-L|+1) := by
      nlinarith [mul_le_mul_of_nonneg_left hlog hnR.le,
        mul_le_mul_of_nonneg_left (le_abs_self (C-log δ+c-L)) hnR.le]
    have h2 := (le_div_iff₀ (div_pos hc hd)).2 (by
      rw [div_eq_mul_inv] at h1
      simpa [mul_comm,mul_left_comm,mul_assoc,div_eq_mul_inv] using h1 :
      (∑ i,|y i-p 0|)*(c/d)≤(n:ℝ)*(|C-log δ+c-L|+1))
    have h3 : (n:ℝ)*(|C-log δ+c-L|+1)/(c/d) =
        (n:ℝ)*(d*(|C-log δ+c-L|+1)/c) := by simp [div_eq_mul_inv,mul_inv]; ring
    rw [h3] at h2
    apply h2.trans
    exact mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right
      (mul_le_mul_of_nonneg_right hhi (by positivity)) hc.le) hnR.le
  apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
  dsimp [M]
  linarith [hμsum,hsumBound,hy]

noncomputable def countMark (S : Set ℝ) : ℝ → ℝ :=
    S.indicator (fun _ ↦ 1)

theorem left_mass {a t : ℝ} (ha : 0<a) (ht : 0<t) :
    0<(expMeasure a).real (Iic t) := by
  let := isProbabilityMeasure_expMeasure ha
  rw [← cdf_eq_real,cdf_expMeasure_eq ha,ite_eq_left ht.le]
  exact sub_pos.mpr (exp_lt_one_iff.mpr (by nlinarith [mul_pos ha ht]))

theorem right_mass {a t : ℝ} (ha : 0<a) (ht : 0<t) :
    0<(expMeasure a).real (Ioi t) := by
  let := isProbabilityMeasure_expMeasure ha
  rw [← compl_Iic,measureReal_compl measurableSet_Iic,probReal_univ,
    ← cdf_eq_real,cdf_expMeasure_eq ha,ite_eq_left ht.le]
  linarith [exp_pos (-(a*t))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem window_counts {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (S : Set ℝ) (hS : MeasurableSet S) (hpos : 0<(expMeasure a).real S) :
    ∃ c>0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n →
        (n:ℝ)*c≤∑ i : Fin n,countMark S (s.obs i ω) := by
  let := isProbabilityMeasure_expMeasure ha
  let f := countMark S
  have hfm : Measurable f := measurable_const.indicator hS
  have hfi : Integrable f (expMeasure a) := (integrable_const _).indicator hS
  have hμ : (∫ d,f d ∂expMeasure a)=(expMeasure a).real S := by
    unfold f countMark
    rw [integral_indicator hS,setIntegral_const,smul_eq_mul,mul_one]
  let c := (expMeasure a).real S/2
  have hc : 0<c := half_pos hpos
  let G (n : ℕ) : Set Ω := {ω | c<empiricalMean s f n ω}
  refine ⟨c,hc,G,?_ ,?_⟩
  · apply nullEvent_failure
    · intro n
      have h : AEMeasurable (empiricalMean s f n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable
          (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      exact nullMeasurableSet_lt aemeasurable_const h
    · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with ω hw
      rw [hμ] at hw
      exact hw.eventually (Ioi_mem_nhds (show c<(expMeasure a).real S by dsimp [c]; linarith))
  · intro n ω hn hw
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have H : c<empiricalMean s f n ω := hw
    unfold empiricalMean at H
    rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul] at H
    linarith [(lt_div_iff₀ hnR).mp H]

/-- Two separated sample blocks give a positive lower bound on the mean
absolute distance from every possible location. -/
theorem two_window_distance {n : ℕ} (d : Fin n → ℝ) {c₁ c₂ : ℝ} (hc₁ : 0<c₁) (hc₂ : 0<c₂)
    (h₁ : (n:ℝ)*c₁≤∑ i,countMark (Iic 1) (d i))
    (h₂ : (n:ℝ)*c₂≤∑ i,countMark (Ioi 2) (d i)) :
    ∀ μ : ℝ, (n:ℝ)*(min c₁ c₂/2)≤∑ i,|-d i-μ| := by
  intro μ
  by_cases hμ : μ≤ -(3/2)
  · have h (i : Fin n) : (1/2)*countMark (Iic 1) (d i)≤|-d i-μ| := by
      by_cases hi : d i≤1
      · rw [countMark,indicator_of_mem hi]
        linarith [le_abs_self (-d i-μ)]
      · rw [countMark,indicator_of_notMem (show d i∉Iic 1 from hi),mul_zero]
        exact abs_nonneg _
    have hs := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ h i)
    rw [← Finset.mul_sum] at hs
    have hb := mul_le_mul_of_nonneg_left h₁ (by norm_num : 0≤(1/2:ℝ))
    have hc := mul_le_mul_of_nonneg_left (min_le_left c₁ c₂) (Nat.cast_nonneg n)
    linarith
  · have h (i : Fin n) : (1/2)*countMark (Ioi 2) (d i)≤|-d i-μ| := by
      by_cases hi : 2<d i
      · rw [countMark,indicator_of_mem hi]
        linarith [neg_le_abs (-d i-μ)]
      · rw [countMark,indicator_of_notMem (show d i∉Ioi 2 from hi),mul_zero]
        exact abs_nonneg _
    have hs := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ h i)
    rw [← Finset.mul_sum] at hs
    have hb := mul_le_mul_of_nonneg_left h₂ (by norm_num : 0≤(1/2:ℝ))
    have hc := mul_le_mul_of_nonneg_left (min_le_right c₁ c₂) (Nat.cast_nonneg n)
    linarith

/-- Uniform wall rejection from one fixed positive-mass marked block.
It applies at an infinite wrong-sign wall or an inward-shifted correct wall. -/
theorem wall_reject (δ D τ c L : ℝ) (hδ : 0<δ) (hD : 0<D) (hτ : 0<τ) (hc : 0<c) :
    ∃ R>0, ∀ {n : ℕ} (hn : 0<n) (y mark : Fin n → ℝ),
      (∀ i, mark i=0 ∨ mark i=1) → (n:ℝ)*c≤∑ i,mark i →
      ∀ p : GenGamma.Parameter, p∈GenGamma.domain →
        δ≤p 1*(1+|p 2|) → p 1*(1+|p 2|)≤D → R < |p 2| →
        (∀ i, mark i=1 → τ≤|y i-p 0| ∧ 0≤p 2*((y i-p 0)/p 1)) →
        (∑ i,GenGamma.logDensity (y i) p)<(n:ℝ)*L := by
  obtain ⟨C,hC⟩ := GenGamma.scaled_peak_bounded
  let W := (|C-log δ-L|+1)/c+1
  let R := D*W/τ
  have hW : 0<W := by dsimp [W]; positivity
  have hR : 0<R := by dsimp [R]; positivity
  refine ⟨R,hR,?_⟩
  intro n hn y mark hmark hcount p hp hlo hhi hq hselect
  have hσ : 0<p 1 := hp
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hlog := log_le_log hδ hlo
  have hσR : p 1*R<D := by
    have h := mul_lt_mul_of_pos_left (show R<1+|p 2| by linarith) hσ
    exact h.trans_le hhi
  have hRW : R*τ/D=W := by dsimp [R]; field_simp
  have hpoint (i : Fin n) : GenGamma.logDensity (y i) p≤C-log δ-(W-1/2)*mark i := by
    rcases hmark i with hzero | hone
    · rw [hzero,mul_zero,sub_zero]
      exact (GenGamma.log_upper hC hp _).trans (by linarith)
    · obtain ⟨hfar,hsign⟩ := hselect i hone
      have h := GenGamma.wall_log_upper hC hp (y i) hsign
      have hz : W≤|(y i-p 0)/p 1| := by
        rw [← hRW,abs_div,abs_of_pos hσ]
        apply (le_div_iff₀ hσ).mpr
        have h1 : R*p 1/D<1 := (div_lt_iff₀ hD).mpr (by linarith)
        have h2 := mul_le_mul_of_nonneg_right h1.le hτ.le
        calc
          R*τ/D*p 1 = (R*p 1/D)*τ := by ring
          _≤τ := by simpa using h2
          _≤_ := hfar
      have hs : W-1/2≤((y i-p 0)/p 1)^2/2 := by
        rw [← sq_abs]
        nlinarith [sq_nonneg (|(y i-p 0)/p 1|-1)]
      rw [hone,mul_one]
      linarith
  have hsum := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hpoint i)
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum] at hsum
  have hW' : 0≤W-1/2 := by dsimp [W]; linarith [div_pos (show 0 < |C-log δ-L|+1 by positivity) hc]
  have hcW : C-log δ-(W-1/2)*c<L := by
    have he : W*c=|C-log δ-L|+1+c := by dsimp [W]; field_simp
    linarith [le_abs_self (C-log δ-L)]
  nlinarith only [hsum,mul_le_mul_of_nonneg_left hcount hW',
    mul_lt_mul_of_pos_left hcW hnR]

/-- Correct-wall density comparison with the *actual* surviving rate. -/
theorem correct_wall_bulk :
    ∃ R>1, ∀ (p : GenGamma.Parameter), p∈GenGamma.domain → R<p 2 →
      ∀ y : ℝ, GenGamma.logDensity y p<
        log (1/(p 1*p 2))+(1/(p 1*p 2))*(y-p 0) := by
  obtain ⟨δ,hδ,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp GammaPowerLayer.held_gengamma_bulk
  change 0<δ at hδ
  let R := max 2 (1/δ+1)
  have hR : 1<R := (by norm_num : (1:ℝ)<2).trans_le (le_max_left _ _)
  refine ⟨R,hR,?_⟩
  intro p hp hQ y
  have hσ : 0<p 1 := hp
  have hq1 : 1<p 2 := hR.trans hQ
  have hq : 0<p 2 := zero_lt_one.trans hq1
  let k := 1/(p 2)^2
  let A := 1/(p 1*p 2)
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hq)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hq)
  have hkδ : k≤δ := by
    dsimp [k]
    apply (div_le_iff₀ (sq_pos_of_pos hq)).mpr
    have hqδ : 1/δ+1<p 2 := (le_max_right _ _).trans_lt hQ
    have hqδ' : 1/δ<(p 2)^2 := by nlinarith
    exact le_of_lt (by simpa [mul_comm] using (div_lt_iff₀ hδ).mp hqδ')
  have hs : sqrt k=(p 2)⁻¹ := by
    unfold k
    rw [one_div,sqrt_inv,sqrt_sq_eq_abs,abs_of_pos hq]
  have hsA : sqrt k/A=p 1 := by rw [hs]; dsimp [A]; field_simp
  have hQ' : 1/sqrt k=p 2 := by rw [hs,one_div,inv_inv]
  have h := hsub (show k∈Ioc 0 δ from ⟨hk,hkδ⟩) A 1 (p 0) y hA (by norm_num)
  rw [hsA,hQ'] at h
  change UnivariateML.GenGammaTwoPoint.logDensity (p 0) (p 1) (p 2) y < log A + A*(y-p 0)
  simpa only [mul_one] using h

def box (M δ D R : ℝ) : Set GenGamma.Parameter :=
    {p | p 0∈Icc (-M) M ∧ p 1∈Icc δ D ∧ p 2∈Icc (-R) R}

theorem box_compact (M δ D R : ℝ) : IsCompact (box M δ D R) := by
  let S : Set (Fin 3 → ℝ) := univ.pi
    (fun i ↦ if i=0 then Icc (-M) M else if i=1 then Icc δ D else Icc (-R) R)
  have hS : IsCompact S := isCompact_univ_pi fun i ↦ by split_ifs <;> exact isCompact_Icc
  have he : box M δ D R=WithLp.toLp 2 '' S := by
    ext p
    constructor
    · intro hp
      refine ⟨WithLp.ofLp p,?_,rfl⟩
      intro i _
      fin_cases i
      · simpa [S] using hp.1
      · simpa [S] using hp.2.1
      · simpa [S] using hp.2.2
    · rintro ⟨q,hq,rfl⟩
      have h0 : q 0∈Icc (-M) M := by simpa using hq 0 (mem_univ _)
      have h1 : q 1∈Icc δ D := by simpa using hq 1 (mem_univ _)
      have h2 : q 2∈Icc (-R) R := by simpa using hq 2 (mem_univ _)
      exact ⟨h0,h1,h2⟩
  rw [he]
  exact hS.image (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ))

theorem mean_event {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {e : ℝ} (he : 0<e) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω∈G n → (∀ i : ℕ,0<s.obs i ω) ∧ |empiricalMean s id n ω-a⁻¹|<e := by
  let := isProbabilityMeasure_expMeasure ha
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
  let G (n : ℕ) : Set Ω :=
    {ω | (∀ i : ℕ,0<s.obs i ω) ∧ |empiricalMean s id n ω-a⁻¹|<e}
  refine ⟨G,?_ ,fun n ω h ↦ h⟩
  apply nullEvent_failure
  · intro n
    have h : AEMeasurable (empiricalMean s id n) P := by
      unfold empiricalMean
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
    have hJ : NullMeasurableSet {ω | ∀ i : ℕ,0<s.obs i ω} P := by
      rw [show {ω | ∀ i : ℕ,0<s.obs i ω} = ⋂ i : ℕ,{ω | 0<s.obs i ω} by ext ω; simp]
      exact NullMeasurableSet.iInter (fun i ↦ nullMeasurableSet_lt aemeasurable_const (s.law i).aemeasurable)
    exact hJ.inter (nullMeasurableSet_lt
      (continuous_abs.measurable.comp_aemeasurable (h.sub_const a⁻¹)) aemeasurable_const)
  · filter_upwards [hobs,hmean] with ω hw hlim
    have H := (hlim.sub_const a⁻¹).abs
    simp only [sub_self,abs_zero] at H
    filter_upwards [H.eventually (Iio_mem_nhds he)] with n hn
    exact ⟨hw,hn⟩

theorem failure_inter {G H : ℕ → Set Ω}
    (hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hh : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n∩H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hg.add hh) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Actual all-free Prentice competitors at a one-sided exponential
truth are confined to the correct infinite-shape wall. This is a
face-truth theorem, not application of an interior-truth Wald theorem. -/
theorem free_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε R₀ : ℝ) (hε : 0<ε) (hR₀ : 0<R₀) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ p∈GenGamma.domain,
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,GenGamma.logDensity (-s.obs i ω) p →
        R₀<p 2 ∧ |p 0|<ε ∧ |1/(p 1*p 2)-a|<ε := by
  obtain ⟨c₁,hc₁,G₁,hG₁,hcount₁⟩ := window_counts ha s (Iic 1) measurableSet_Iic
    (left_mass ha (by norm_num))
  obtain ⟨c₂,hc₂,G₂,hG₂,hcount₂⟩ := window_counts ha s (Ioi 2) measurableSet_Ioi
    (right_mass ha (by norm_num))
  let m := min c₁ c₂/2
  let B := 2*a⁻¹
  let L := log a-2
  have hm : 0<m := half_pos (lt_min hc₁ hc₂)
  have hB : 0<B := mul_pos (by norm_num) (inv_pos.mpr ha)
  obtain ⟨δ,D,M,hδ,hD,hM,hconf⟩ := scale_location_bounds m B L hm hB
  let a₀ := D⁻¹
  let a₁ := 2/δ
  have ha₀ : 0<a₀ := inv_pos.mpr hD
  have ha₁ : 0<a₁ := by dsimp [a₁]; positivity
  obtain ⟨c,hc,hgap⟩ := TrGammaHeldLayerRate.bulk_gap ha ha₀ hε (a₁:=a₁)
  let t := min ε (c/(4*a₁))
  have ht : 0<t := lt_min hε (by positivity)
  obtain ⟨c₃,hc₃,G₃,hG₃,hcount₃⟩ := window_counts ha s (Ioi (M+1)) measurableSet_Ioi
    (right_mass ha (by positivity))
  obtain ⟨c₄,hc₄,G₄,hG₄,hcount₄⟩ := window_counts ha s (Iic (t/2)) measurableSet_Iic
    (left_mass ha (half_pos ht))
  obtain ⟨R₃,hR₃,hwall₃⟩ := wall_reject δ D 1 c₃ L hδ hD one_pos hc₃
  obtain ⟨R₄,hR₄,hwall₄⟩ := wall_reject δ D (t/2) c₄ L hδ hD (half_pos ht) hc₄
  obtain ⟨Rb,hRb,hbulk⟩ := correct_wall_bulk
  let R := max R₀ (max R₃ (max R₄ Rb))
  have hR : 0<R := hR₀.trans_le (le_max_left _ _)
  have hRR : 1<R := hRb.trans_le ((le_max_right R₄ Rb).trans
    ((le_max_right R₃ _).trans (le_max_right R₀ _)))
  have hR₃' : R₃≤R := (le_max_left R₃ _).trans (le_max_right R₀ _)
  have hR₄' : R₄≤R := (le_max_left R₄ Rb).trans ((le_max_right R₃ _).trans (le_max_right R₀ _))
  have hRb' : Rb≤R := (le_max_right R₄ Rb).trans ((le_max_right R₃ _).trans (le_max_right R₀ _))
  let δ' := δ/(1+R)
  have hδ' : 0<δ' := div_pos hδ (by positivity)
  let K := box M δ' D R
  have hKD : K⊆GenGamma.domain := fun p hp ↦ hδ'.trans_le hp.2.1.1
  obtain ⟨Gc,hGc,hcompact⟩ := GenGammaHeldLayerSeparation.compact_log_exclusion ha s
    (box_compact M δ' D R) hKD hδ' (fun p hp ↦ hp.2.1.1)
  let e := min (a⁻¹/2) (min (c/(4*(a+a₁+1))) (a₀*ε/(2*(a+a₁+1))))
  have he : 0<e := lt_min (by positivity) (lt_min (by positivity) (by positivity))
  obtain ⟨Gm,hGm,hmean⟩ := mean_event ha s he
  refine ⟨fun n ↦ G₁ n∩G₂ n∩G₃ n∩G₄ n∩Gc n∩Gm n,
    failure_inter (failure_inter (failure_inter (failure_inter (failure_inter hG₁ hG₂) hG₃) hG₄) hGc) hGm,?_⟩
  intro n ω hn hω p hp hfit
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hω₁ := hω.1.1.1.1.1
  have hω₂ := hω.1.1.1.1.2
  have hω₃ := hω.1.1.1.2
  have hω₄ := hω.1.1.2
  have hωc := hω.1.2
  obtain ⟨hobs,hdev⟩ := hmean n ω hω.2
  let d : Fin n → ℝ := fun i ↦ s.obs i ω
  let y : Fin n → ℝ := fun i ↦ -d i
  let b := (∑ i,d i)/(n:ℝ)
  have hb : empiricalMean s id n ω=b := by
    unfold empiricalMean
    rw [← Fin.sum_univ_eq_sum_range]
    simp [b,d,div_eq_mul_inv,smul_eq_mul,mul_comm]
  rw [hb] at hdev
  have hdevm := hdev.trans_le (min_le_left _ _)
  have hbu : b≤B := by dsimp [B]; linarith [(abs_lt.mp hdevm).2,inv_pos.mpr ha]
  have hbEq : b*(n:ℝ)=∑ i,d i := div_mul_cancel₀ _ hnR.ne'
  have hy : (∑ i,|y i|)≤(n:ℝ)*B := by
    have he (i : Fin n) : |y i|=d i := by dsimp [y]; rw [abs_neg,abs_of_pos (hobs i)]
    simp_rw [he]
    rw [← hbEq]
    nlinarith [mul_le_mul_of_nonneg_right hbu hnR.le]
  have hsep : ∀ μ : ℝ, (n:ℝ)*m≤∑ i,|y i-μ| :=
    two_window_distance d hc₁ hc₂ (hcount₁ n ω hn hω₁) (hcount₂ n ω hn hω₂)
  have hsharp : (n:ℝ)*L≤∑ i,(log a-a*d i) := by
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,← Finset.mul_sum]
    rw [← hbEq]
    have h := mul_le_mul_of_nonneg_left hbu ha.le
    have he : a*B=2 := by dsimp [B]; field_simp
    rw [he] at h
    dsimp [L]
    nlinarith [mul_le_mul_of_nonneg_right h hnR.le]
  have hfit' : (∑ i,(log a-a*d i))≤∑ i,GenGamma.logDensity (y i) p := hfit
  obtain ⟨hlo,hhi,hμ⟩ := hconf hn y hy hsep p hp (hsharp.trans hfit')
  have hσ : 0<p 1 := hp
  have hqabs : R < |p 2| := by
    by_contra! hq
    have hpK : p∈K := by
      refine ⟨abs_le.mp hμ,⟨?_,?_⟩,abs_le.mp hq⟩
      · apply (div_le_iff₀ (show 0<1+R by positivity)).mpr
        exact hlo.trans (mul_le_mul_of_nonneg_left (by linarith) hσ.le)
      · exact (by nlinarith [mul_nonneg hσ.le (abs_nonneg (p 2))] : p 1≤p 1*(1+|p 2|)).trans hhi
    exact (not_lt_of_ge hfit') (hcompact n ω hn hωc p hpK)
  have hq : R<p 2 := by
    by_contra! hbad
    have hneg : p 2< -R := by
      by_contra! h
      exact (not_le_of_gt hqabs) (abs_le.mpr ⟨h,hbad⟩)
    have hQneg : p 2<0 := by linarith
    let mark := fun i : Fin n ↦ countMark (Ioi (M+1)) (d i)
    have hmark (i : Fin n) : mark i=0 ∨ mark i=1 := by
      by_cases h : d i∈Ioi (M+1)
      · right; unfold mark countMark; rw [indicator_of_mem h]
      · left; unfold mark countMark; rw [indicator_of_notMem h]
    have hsel (i : Fin n) (hi : mark i=1) :
        1≤|y i-p 0| ∧ 0≤p 2*((y i-p 0)/p 1) := by
      have hd : M+1<d i := by
        by_contra! h
        unfold mark countMark at hi
        rw [indicator_of_notMem (show d i∉Ioi (M+1) from not_lt_of_ge h)] at hi
        norm_num at hi
      have hyμ : y i-p 0≤ -1 := by dsimp [y]; linarith [(abs_le.mp hμ).1]
      exact ⟨by linarith [neg_le_abs (y i-p 0)],
        mul_nonneg_of_nonpos_of_nonpos hQneg.le (div_nonpos_of_nonpos_of_nonneg (by linarith) hσ.le)⟩
    have hh := hwall₃ hn y mark hmark (hcount₃ n ω hn hω₃) p hp hlo hhi
      (hR₃'.trans_lt hqabs) hsel
    exact (not_lt_of_ge (hsharp.trans hfit')) hh
  have hQ : 0<p 2 := hR.trans hq
  have hQ1 : 1<p 2 := hRR.trans hq
  have hμlo : -t<p 0 := by
    by_contra! hbad
    let mark := fun i : Fin n ↦ countMark (Iic (t/2)) (d i)
    have hmark (i : Fin n) : mark i=0 ∨ mark i=1 := by
      by_cases h : d i∈Iic (t/2)
      · right; unfold mark countMark; rw [indicator_of_mem h]
      · left; unfold mark countMark; rw [indicator_of_notMem h]
    have hsel (i : Fin n) (hi : mark i=1) :
        t/2≤|y i-p 0| ∧ 0≤p 2*((y i-p 0)/p 1) := by
      have hd : d i≤t/2 := by
        by_contra! h
        unfold mark countMark at hi
        rw [indicator_of_notMem (show d i∉Iic (t/2) from not_le_of_gt h)] at hi
        norm_num at hi
      have hyμ : t/2≤y i-p 0 := by dsimp [y]; linarith
      exact ⟨hyμ.trans (le_abs_self _),mul_nonneg hQ.le
        (div_nonneg (by linarith) hσ.le)⟩
    have hh := hwall₄ hn y mark hmark (hcount₄ n ω hn hω₄) p hp hlo hhi
      (hR₄'.trans_lt hqabs) hsel
    exact (not_lt_of_ge (hsharp.trans hfit')) hh
  let A := 1/(p 1*p 2)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hAlo : a₀≤A := by
    dsimp [a₀,A]
    rw [one_div]
    apply inv_le_inv₀ hD (mul_pos hσ hQ) |>.mpr
    rw [abs_of_pos hQ] at hhi
    nlinarith only [hhi,hσ]
  have hAhi : A≤a₁ := by
    dsimp [a₁,A]
    apply (div_le_div_iff₀ (mul_pos hσ hQ) hδ).mpr
    rw [abs_of_pos hQ] at hlo
    nlinarith only [hlo,mul_nonneg hσ.le (sub_nonneg.mpr hQ1.le)]
  have hbulkpoint (i : Fin n) : GenGamma.logDensity (y i) p≤log A+A*(y i-p 0) :=
    (hbulk p hp (hRb'.trans_lt hq) _).le
  have hsum := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hbulkpoint i)
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hsum hfit'
  have hyEq : (∑ i,y i)= -∑ i,d i := by simp [y,Finset.sum_neg_distrib]
  rw [hyEq,← hbEq] at hsum
  rw [← hbEq] at hfit'
  have hMean : log a-a*b≤log A-A*b-A*p 0 := by
    apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
    nlinarith only [hsum,hfit']
  have hJ := log_le_sub_one_of_pos (div_pos hA ha)
  rw [log_div hA.ne' ha.ne',div_eq_mul_inv] at hJ
  have hdiff : |a-A|≤a+a₁+1 := by
    rw [abs_le]; constructor <;> linarith
  have hdev₁ := hdev.le.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hdev₂ := hdev.le.trans ((min_le_right _ _).trans (min_le_right _ _))
  have hterm₁ : (a-A)*(b-a⁻¹)≤c/4 := by
    have H := (le_abs_self ((a-A)*(b-a⁻¹)))
    rw [abs_mul] at H
    apply H.trans
    exact (mul_le_mul hdiff hdev₁ (abs_nonneg _) (by positivity)).trans_eq (by field_simp)
  have hterm₂ : (a-A)*(b-a⁻¹)≤a₀*ε/2 := by
    have H := le_abs_self ((a-A)*(b-a⁻¹))
    rw [abs_mul] at H
    apply H.trans
    exact (mul_le_mul hdiff hdev₂ (abs_nonneg _) (by positivity)).trans_eq (by field_simp)
  have heq : a*a⁻¹=1 := mul_inv_cancel₀ ha.ne'
  have hμhi : p 0<ε := by
    by_contra! h
    have H := mul_le_mul hAlo h hε.le hA.le
    nlinarith only [hMean,hJ,hterm₂,heq,H,mul_pos ha₀ hε]
  have hAnear : |A-a|<ε := by
    by_contra! h
    have H := hgap A ⟨hAlo,hAhi⟩ h
    rw [log_div hA.ne' ha.ne',div_eq_mul_inv] at H
    have hμt : -A*p 0≤c/4 := by
      have h1 := mul_le_mul_of_nonneg_left hμlo.le hA.le
      have h2 := mul_le_mul hAhi (min_le_right ε (c/(4*a₁))) ht.le ha₁.le
      have he : a₁*(c/(4*a₁))=c/4 := by field_simp
      rw [he] at h2
      linarith
    nlinarith only [hMean,H,hterm₁,heq,hμt,hc]
  exact ⟨(le_max_left _ _).trans_lt hq,abs_lt.mpr ⟨by linarith [min_le_left ε (c/(4*a₁))],hμhi⟩,hAnear⟩

end Asymptotics.GenGammaFreePowerConfine
