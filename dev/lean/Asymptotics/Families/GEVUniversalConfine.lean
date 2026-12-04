module

public import Asymptotics.Endpoint.GEVCritical
public import Asymptotics.Families.FrechetGeometry

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {t : ℝ → ℝ}
variable (htm : Measurable t) (hti : Integrable t ν)
include htm hti

theorem universal_large_scale_excludes
    (s : IIDSample P ν) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t logDensity) {p | p ∈ fitDomain ∧ B ≤ p.2.1} δ := by
  let T := ∫ d,t d ∂ν
  let B := 2*Real.exp (1-T)
  have hB : 0 < B := by dsimp [B]; positivity
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope s (g := fun _ ↦ T-1)
    htm hti measurable_const (integrable_const _) ?_ ?_
  · apply ae_of_all
    intro d p hp
    have hs : 0 < p.2.1 := hp.1.1
    unfold logDensity
    split
    · rename_i hpos
      apply EReal.coe_le_coe_iff.mpr
      have hh := (density_bound (d := d) hp.1).trans (div_le_div_of_nonneg_left (by norm_num) hB hp.2)
      have he : 2/B = Real.exp (T-1) := by
        unfold B
        rw [Real.exp_sub,Real.exp_sub]
        field_simp [Real.exp_ne_zero]
      rw [he] at hh
      exact (Real.log_le_iff_le_exp hpos).mpr hh
    · exact bot_le
  · simp [T]

/-- On any fixed observation region of mass greater than one half, if
the candidate location stays a positive distance away, the small-scale
escape is excluded. -/
theorem universal_small_scale_excludes_far
    (s : IIDSample P ν) (A : Set ℝ) (hA : MeasurableSet A)
    (hmass : 1/2 < ν.real A) {ε : ℝ} (hε : 0 < ε) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t logDensity)
      {p | p ∈ fitDomain ∧ p.2.1 ≤ B ∧ ∀ d ∈ A, ε ≤ |-d-p.1|} δ := by
  let T := ∫ d,t d ∂ν
  obtain ⟨κ,hκ,hκm⟩ := exists_between hmass
  let C := max 2 (3/ε^2)
  have hC : 0 < C := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  let B := min 1 (Real.exp ((T-1-Real.log C)/(2*κ-1)))
  have hB : 0 < B := lt_min one_pos (Real.exp_pos _)
  refine ⟨B,hB,?_⟩
  let f : ℝ → ℝ := A.indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator hA
  have hfi : Integrable f ν := (integrable_const _).indicator hA
  let H (n : ℕ) := {ω | κ < empiricalMean s f n ω ∧ 0 < n}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have hme : AEMeasurable (empiricalMean s f n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      rw [show H n = {ω | κ < empiricalMean s f n ω} ∩ {ω : Ω | 0 < n} by rfl]
      apply (nullMeasurableSet_lt aemeasurable_const hme).inter
      by_cases hn : 0 < n <;> simp [hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with ω hw
      have he : (∫ d,f d ∂ν) = ν.real A := by
        rw [show f = A.indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator hA,setIntegral_const,
          smul_eq_mul,mul_one]
      rw [he] at hw
      filter_upwards [hw.eventually (Ioi_mem_nhds hκm),eventually_gt_atTop (0:ℕ)] with n hn hn'
      exact ⟨hn,hn'⟩
  let R (d : ℝ) (p : Param) := Real.log C+(2*f d-1)*Real.log p.2.1
  let S : Set Param := {p | p ∈ fitDomain ∧ p.2.1 ≤ B ∧ ∀ d ∈ A, ε ≤ |-d-p.1|}
  have hE : ∃ δ > 0, Excludes P (fun n ω p ↦
      empiricalMean s (fun d ↦ t d) n ω-
      empiricalMean s (fun d ↦ R d p) n ω) S δ := by
    apply excludes_of_mean_bound s (g := fun _ ↦ T-1)
      htm hti measurable_const (integrable_const _)
      (by simp [T]) H hH
    intro n ω hw p hp
    have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr hw.2
    have hs : 0 < p.2.1 := hp.1.1
    have hσ : Real.log p.2.1 ≤ 0 := Real.log_nonpos hs.le (hp.2.1.trans (min_le_left _ _))
    have hl : Real.log p.2.1 ≤ (T-1-Real.log C)/(2*κ-1) :=
      (Real.log_le_iff_le_exp hs).mpr (hp.2.1.trans (min_le_right _ _))
    have hκ' : 0 < 2*κ-1 := by linarith
    have hmean : empiricalMean s (fun d ↦ R d p) n ω =
        Real.log C+(2*empiricalMean s f n ω-1)*Real.log p.2.1 := by
      unfold empiricalMean R
      simp only [smul_eq_mul,add_mul,sub_mul,one_mul,Finset.sum_add_distrib,Finset.sum_sub_distrib,
        ← Finset.sum_mul,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      field_simp [hn.ne'] <;> ring
    have hconst : empiricalMean s (fun _ ↦ T-1) n ω = T-1 := by
      unfold empiricalMean
      simp only [smul_eq_mul,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      field_simp [hn.ne']
    rw [hmean,hconst]
    have hκw : κ < empiricalMean s f n ω := hw.1
    have hfirst := mul_le_mul_of_nonpos_right (show 2*κ-1 ≤ 2*empiricalMean s f n ω-1 by linarith) hσ
    have hsecond := (le_div_iff₀ hκ').mp hl
    linarith
  obtain ⟨δ,hδ,hE⟩ := hE
  refine ⟨min δ (1/2),lt_min hδ (by norm_num),hE.extended_of_dom s ?_⟩
  apply ae_of_all
  intro d p hp
  have hs : 0 < p.2.1 := hp.1.1
  unfold logDensity
  split
  · rename_i hpos
    apply EReal.coe_le_coe_iff.mpr
    by_cases hd : d ∈ A
    · have hd' : ε ≤ |-d-p.1| := hp.2.2 d hd
      have hz : -d ≠ p.1 := by
        intro h
        rw [h,sub_self,abs_zero] at hd'
        linarith
      have hsq : ε^2 ≤ (-d-p.1)^2 := by nlinarith [sq_abs (-d-p.1)]
      have hbound := (density_tail_envelope hp.1 hz).trans
        (div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hε) hsq)
      have hbound' : density d p ≤ C*p.2.1 := by
        apply hbound.trans
        have hh := mul_le_mul_of_nonneg_right (le_max_right 2 (3/ε^2)) hs.le
        convert hh using 1 <;> ring
      have hlog := Real.log_le_log hpos hbound'
      rw [Real.log_mul hC.ne' hs.ne'] at hlog
      simp [R,f,hd]
      linarith
    · have hbound := (density_bound (d := d) hp.1).trans
        (div_le_div_of_nonneg_right (le_max_left 2 (3/ε^2)) hs.le)
      have hlog := Real.log_le_log hpos hbound
      rw [Real.log_div hC.ne' hs.ne'] at hlog
      simp [R,f,hd]
      linarith
  · exact bot_le

theorem universal_small_scale_excludes
    (hquant : ∀ u : ℝ, 0<u → u<1 → ∃ x, ν.real (Iic x)=u)
    (s : IIDSample P ν) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t logDensity) {p | p ∈ fitDomain ∧ p.2.1 ≤ B} δ := by
  obtain ⟨l,hl⟩ := hquant (3/10) (by norm_num) (by norm_num)
  obtain ⟨m,hm⟩ := hquant (7/20) (by norm_num) (by norm_num)
  obtain ⟨u,hu⟩ := hquant (13/20) (by norm_num) (by norm_num)
  obtain ⟨v,hv⟩ := hquant (7/10) (by norm_num) (by norm_num)
  have hmono (a b : ℝ) (h : ν.real (Iic a)<ν.real (Iic b)) : a<b := by
    by_contra! hh
    exact h.not_ge (measureReal_mono (Iic_subset_Iic.mpr hh))
  have hlm : l<m := hmono l m (by rw [hl,hm]; norm_num)
  have hmu : m<u := hmono m u (by rw [hm,hu]; norm_num)
  have huv : u<v := hmono u v (by rw [hu,hv]; norm_num)
  let A := Iic l
  let D := Ioc m u
  let E := Ioi v
  have hA : ν.real A = 3/10 := hl
  have hD : ν.real D = 3/10 := by
    unfold D
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hmu.le) measurableSet_Iic,
      show ν.real (Iic u)=13/20 from hu,
      show ν.real (Iic m)=7/20 from hm]
    norm_num
  have hE : ν.real E = 3/10 := by
    unfold E
    rw [← compl_Iic,measureReal_compl measurableSet_Iic,probReal_univ,
      show ν.real (Iic v)=7/10 from hv]
    norm_num
  have hAD : Disjoint A D := by
    rw [Set.disjoint_left]
    intro x hx hy
    change x ≤ l at hx
    change m < x ∧ x ≤ u at hy
    linarith
  have hAE : Disjoint A E := by
    rw [Set.disjoint_left]
    intro x hx hy
    change x ≤ l at hx
    change v < x at hy
    linarith
  have hDE : Disjoint D E := by
    rw [Set.disjoint_left]
    intro x hx hy
    change m < x ∧ x ≤ u at hx
    change v < x at hy
    linarith
  let ε := min (m-l) (v-u)/2
  have hε : 0 < ε := div_pos (lt_min (sub_pos.mpr hlm) (sub_pos.mpr huv)) (by norm_num)
  have hεl : 2*ε ≤ m-l := by dsimp [ε]; linarith [min_le_left (m-l) (v-u)]
  have hεu : 2*ε ≤ v-u := by dsimp [ε]; linarith [min_le_right (m-l) (v-u)]
  obtain ⟨B₁,hB₁,δ₁,hδ₁,h₁⟩ := universal_small_scale_excludes_far htm hti s (A ∪ D)
    (measurableSet_Iic.union measurableSet_Ioc) (by
      rw [measureReal_union hAD measurableSet_Ioc,hA,hD]; norm_num) hε
  obtain ⟨B₂,hB₂,δ₂,hδ₂,h₂⟩ := universal_small_scale_excludes_far htm hti s (A ∪ E)
    (measurableSet_Iic.union measurableSet_Ioi) (by
      rw [measureReal_union hAE measurableSet_Ioi,hA,hE]; norm_num) hε
  obtain ⟨B₃,hB₃,δ₃,hδ₃,h₃⟩ := universal_small_scale_excludes_far htm hti s (D ∪ E)
    (measurableSet_Ioc.union measurableSet_Ioi) (by
      rw [measureReal_union hDE measurableSet_Ioi,hD,hE]; norm_num) hε
  let B := min B₁ (min B₂ B₃)
  refine ⟨B,lt_min hB₁ (lt_min hB₂ hB₃),min (min δ₁ δ₂) δ₃,
    lt_min (lt_min hδ₁ hδ₂) hδ₃,?_⟩
  apply ((h₁.union h₂).union h₃).mono _ le_rfl
  intro p hp
  have hp₁ : p.2.1 ≤ B₁ := hp.2.trans (min_le_left _ _)
  have hp₂ : p.2.1 ≤ B₂ := hp.2.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hp₃ : p.2.1 ≤ B₃ := hp.2.trans ((min_le_right _ _).trans (min_le_right _ _))
  by_cases hleft : -p.1 ≤ (l+m)/2
  · right
    refine ⟨hp.1,hp₃,?_⟩
    intro d hd
    rw [abs_of_nonpos (by
      rcases hd with hd|hd
      · have hh : m < d := hd.1; linarith
      · have hh : v < d := hd; linarith)]
    rcases hd with hd|hd
    · have hh : m < d := hd.1; linarith
    · have hh : v < d := hd; linarith
  · by_cases hright : (u+v)/2 ≤ -p.1
    · left; left
      refine ⟨hp.1,hp₁,?_⟩
      intro d hd
      rw [abs_of_nonneg (by
        rcases hd with hd|hd
        · have hh : d ≤ l := hd; linarith
        · have hh : d ≤ u := hd.2; linarith)]
      rcases hd with hd|hd
      · have hh : d ≤ l := hd; linarith
      · have hh : d ≤ u := hd.2; linarith
    · left; right
      refine ⟨hp.1,hp₂,?_⟩
      intro d hd
      rcases hd with hd|hd
      · have hh : d ≤ l := hd
        rw [abs_of_nonneg (by linarith)]
        linarith
      · have hh : v < d := hd
        rw [abs_of_nonpos (by linarith)]
        linarith

theorem universal_location_excludes {L U : ℝ}
    (hquant : ∀ u : ℝ, 0<u → u<1 → ∃ x, ν.real (Iic x)=u)
    (hL : 0 < L) (hU : 0 < U) (s : IIDSample P ν) :
    ∃ B > 0, ∃ δ > 0, Excludes P (extendedMeanGap s t logDensity)
      {p | p ∈ fitDomain ∧ L ≤ p.2.1 ∧ p.2.1 ≤ U ∧ B ≤ |p.1|} δ := by
  let T := ∫ d,t d ∂ν
  obtain ⟨l,hl⟩ := hquant (1/4) (by norm_num) (by norm_num)
  obtain ⟨u,hu⟩ := hquant (3/4) (by norm_num) (by norm_num)
  have hlu : l≤u := by
    by_contra! h
    have hh := measureReal_mono (μ:=ν) (Iic_subset_Iic.mpr h.le : Iic u⊆Iic l)
    rw [hl,hu] at hh
    norm_num at hh
  let q := max |l| |u|
  have hq : 0≤q := (abs_nonneg _).trans (le_max_left _ _)
  let A := Ioc l u
  have hA : ν.real A = 1/2 := by
    unfold A
    rw [← Iic_sdiff_Iic,measureReal_sdiff (Iic_subset_Iic.mpr hlu) measurableSet_Iic,hu,hl]
    norm_num
  let K := Real.log (2/L)
  let G := 2*(T-1)-K
  let B := q+1+Real.sqrt (3*U/Real.exp G)
  have hB : 0 < B := by dsimp [B]; linarith [Real.sqrt_nonneg (3*U/Real.exp G)]
  let g (d : ℝ) := if d ∈ A then G else K
  have hgm : Measurable g := measurable_const.ite measurableSet_Ioc measurable_const
  have hgi : Integrable g ν := by
    have he : g = fun d ↦ A.indicator (fun _ ↦ G-K) d+K := by
      funext d
      by_cases h : d ∈ A <;> simp [g,h]
    rw [he]
    exact ((integrable_const _).indicator measurableSet_Ioc).add (integrable_const _)
  refine ⟨B,hB,?_⟩
  apply excludes_of_extended_envelope s htm hti hgm hgi ?_ ?_
  · apply ae_of_all
    intro d p hp
    have hs : 0 < p.2.1 := hp.1.1
    unfold logDensity
    split
    · rename_i hpos
      apply EReal.coe_le_coe_iff.mpr
      by_cases hd : d ∈ A
      · have hdl : |d|≤q := by
          apply abs_le.mpr
          have h1 : -q≤l := by dsimp [q]; linarith [neg_abs_le l,le_max_left |l| |u|]
          have h2 : u≤q := (le_abs_self _).trans (le_max_right _ _)
          exact ⟨h1.trans hd.1.le,hd.2.trans h2⟩
        have hdist : B-q ≤ |-d-p.1| := by
          have hh := abs_sub_abs_le_abs_sub p.1 (-d)
          rw [abs_neg,abs_sub_comm] at hh
          linarith [hp.2.2.2]
        have hclear : 0 < B-q := by dsimp [B]; linarith [Real.sqrt_nonneg (3*U/Real.exp G)]
        have hn : -d ≠ p.1 := by
          intro h
          rw [h,sub_self,abs_zero] at hdist
          linarith
        have hsq : 3*U/Real.exp G ≤ (-d-p.1)^2 := by
          have hr : 0 ≤ 3*U/Real.exp G := by positivity
          have hh := Real.sq_sqrt hr
          have hh' := Real.sqrt_nonneg (3*U/Real.exp G)
          dsimp [B] at hdist
          nlinarith [sq_abs (-d-p.1),abs_nonneg (-d-p.1)]
        have hbound : density d p ≤ Real.exp G := by
          apply (density_tail_envelope hp.1 hn).trans
          apply (div_le_iff₀ (sq_pos_of_ne_zero (sub_ne_zero.mpr hn))).mpr
          have hh := (div_le_iff₀ (Real.exp_pos G)).mp hsq
          nlinarith [hp.2.2.1]
        rw [show g d = G from ite_eq_left hd]
        exact (Real.log_le_iff_le_exp hpos).mpr hbound
      · rw [show g d = K from ite_eq_right hd]
        apply Real.log_le_log hpos
        exact (density_bound hp.1).trans (div_le_div_of_nonneg_left (by norm_num) hL hp.2.1)
    · exact bot_le
  · have he : g = fun d ↦ A.indicator (fun _ ↦ G-K) d+K := by
      funext d
      by_cases h : d ∈ A <;> simp [g,h]
    rw [he,integral_add ((integrable_const _).indicator measurableSet_Ioc) (integrable_const _),
      integral_indicator measurableSet_Ioc,setIntegral_const,smul_eq_mul,hA]
    simp [G,T]
    linarith


/-- The full three-coordinate GEV domain is confined whenever the truth
has an integrable log likelihood and its continuous CDF attains all
interior probabilities. No restriction on the sign of fitted shape. -/
theorem universal_confinement
    (hquant : ∀ u : ℝ, 0<u → u<1 → ∃ x, ν.real (Iic x)=u)
    (s : IIDSample P ν) :
    ∃ K : Set Param, IsCompact K ∧ K⊆fitDomain ∧
      ∃ δ>0, Excludes P (extendedMeanGap s t logDensity) (fitDomain \ K) δ := by
  obtain ⟨L,hL,δl,hδl,hl⟩ := universal_small_scale_excludes htm hti hquant s
  obtain ⟨U,hU,δu,hδu,hu⟩ := universal_large_scale_excludes htm hti s
  obtain ⟨B,hB,δb,hδb,hb⟩ := universal_location_excludes htm hti hquant hL hU s
  let K : Set Param := Icc (-B) B ×ˢ (Icc L U ×ˢ Icc (-1) 1)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,
    min (min δl δu) δb,lt_min (lt_min hδl hδu) hδb,?_⟩
  · intro p hp
    exact ⟨hL.trans_le hp.2.1.1,hp.2.2.1,hp.2.2.2⟩
  · apply ((hl.union hu).union hb).mono _ le_rfl
    intro p hp
    by_cases hn : p.2.1≤L
    · exact Or.inl (Or.inl ⟨hp.1,hn⟩)
    · by_cases hx : U≤p.2.1
      · exact Or.inl (Or.inr ⟨hp.1,hx⟩)
      · right
        refine ⟨hp.1,le_of_not_ge hn,le_of_not_ge hx,?_⟩
        by_contra! h
        exact hp.2 ⟨⟨(abs_lt.mp h).1.le,(abs_lt.mp h).2.le⟩,
          ⟨le_of_not_ge hn,le_of_not_ge hx⟩,hp.1.2⟩

end Asymptotics.Endpoint.GEV

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem reflected_quantile_exists {p : Param} (hp : p∈fitDomain) {u : ℝ}
    (hu : 0<u) (hu' : u<1) : ∃ x, (reflectedLaw p).real (Iic x)=u := by
  let := law_probability hp
  obtain ⟨x,hx⟩ := law_quantile_exists hp (u:=1-u) (by linarith) (by linarith)
  refine ⟨-x,?_⟩
  rw [reflectedLaw,measureReal_def,Measure.map_apply measurable_neg measurableSet_Iic]
  have he : (fun d : ℝ ↦ -d) ⁻¹' Iic (-x)=Ici x := by ext d; simp
  rw [he,← measureReal_def,← compl_Iio,measureReal_compl measurableSet_Iio,probReal_univ]
  have h : (law p).real (Iio x)=(law p).real (Iic x) := by
    rw [← show Iio x ∪ {x}=Iic x from by ext y; simp [le_iff_lt_or_eq],measureReal_union (by simp) (measurableSet_singleton _),
      measureReal_def (s:={x}),law_singleton hp x,ENNReal.toReal_zero,add_zero]
  rw [h,hx]
  ring

/-- Full GEV competitors, not just the positive-shape Fréchet chart,
are excluded away from a positive-shape truth. -/
theorem reflected_full_gev_excludes {p : Param} (hp : p∈fitDomain)
    (s : IIDSample P (reflectedLaw p)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun d ↦ Real.log (Endpoint.GEV.density d (toGEV p)))
      Endpoint.GEV.logDensity) (Endpoint.GEV.fitDomain ∩ {q | ε≤dist q (toGEV p)}) δ := by
  let := reflectedLaw_probability hp
  obtain ⟨K,hK,hdom,δ,hδ,hE⟩ := Endpoint.GEV.universal_confinement
    ((Endpoint.GEV.density_measurable_on_data (toGEV p)).log)
    (reflected_log_integrable hp) (fun _ ↦ reflected_quantile_exists hp) s
  obtain ⟨η,hη,hS⟩ := compact_separation hp s K hK hdom ε hε
  refine ⟨min δ η,lt_min hδ hη,(hE.union hS).mono ?_ le_rfl⟩
  intro q hq
  by_cases hk : q∈K
  · exact Or.inr ⟨hk,hq.2⟩
  · exact Or.inl ⟨hq.1,hk⟩

end Asymptotics.Frechet
end
