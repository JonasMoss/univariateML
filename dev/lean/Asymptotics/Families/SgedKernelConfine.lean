module

public import Asymptotics.Families.SgedKernelMoments

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedKernel

theorem excludes_large_width {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν) :
    ∃ B > (0 : ℝ), ∃ δ > (0 : ℝ),
      Excludes P (meanGap sample logDensity truth)
        {p ∈ domain | B ≤ width p} δ := by
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let B := exp (1-t+log 2)/(2*c)
  have hB : 0 < B := by dsimp [B]; positivity
  have he : 2*c*B = exp (1-t+log 2) := by dsimp [B]; field_simp
  refine ⟨B,hB,?_⟩
  apply excludes_of_envelope sample hm hi (g := fun _ ↦ t-1)
    measurable_const (integrable_const _)
  · filter_upwards [] with x
    intro p hp
    have hs := Ged.logDensity_le hc hG (totalChart_mem hp.1) x
    have hh := logDensity_le_ged hp.1 x
    change Ged.logDensity x (totalChart p) ≤ -log (2*c*(width p)) at hs
    have h := log_le_log (show 0 < 2*c*B by positivity)
      (mul_le_mul_of_nonneg_left hp.2 (by positivity : 0 ≤ 2*c))
    rw [he,log_exp] at h
    linarith
  · simp [t]

theorem excludes_large_location {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    (hx : Integrable (fun x : ℝ ↦ |x|) ν) {a B : ℝ} (ha : 0 < a) (hB : 0 < B) :
    ∃ M > (0 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | a ≤ width p ∧ width p ≤ B ∧ M ≤ |p.2.1|} δ := by
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let e := ∫ x : ℝ, |x| ∂ν
  let K := -log (2*c*a)+1+log 2
  let M := max 1 (B*(K-t+1)+e)
  have hM : 0 < M := zero_lt_one.trans_le (le_max_left _ _)
  let g (x : ℝ) := K-M/B+|x|/B
  have hgi : Integrable g ν := (integrable_const _).add (hx.div_const B)
  refine ⟨M,hM,?_⟩
  apply excludes_of_envelope sample hm hi (g := g) (by dsimp [g]; fun_prop) hgi
  · filter_upwards [] with x
    intro p hp
    have h := Ged.location_envelope hc hG ha hB (totalChart_mem hp.1) hp.2.1 hp.2.2.1 hp.2.2.2 x
    have hh := logDensity_le_ged hp.1 x
    dsimp [g,K]
    rw [sub_div] at h
    linarith
  · change (∫ x, K-M/B+|x|/B ∂ν) < t
    rw [integral_add (integrable_const _) (hx.div_const B), integral_const, integral_div]
    simp only [probReal_univ, one_smul]
    change K-M/B+e/B < t
    have h := le_max_right 1 (B*(K-t+1)+e)
    have h' : K-t+1 ≤ (M-e)/B := (le_div_iff₀ hB).2 (by dsimp [M]; linarith)
    rw [sub_div] at h'
    linarith

theorem excludes_large_shape {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    {a B M : ℝ} (ha : 0 < a) (hB : 0 < B)
    (htail : 0 < ν.real {x : ℝ | M+2*B ≤ |x|}) :
    ∃ V ≥ (1 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | a ≤ width p ∧ width p ≤ B ∧ |p.2.1| ≤ M ∧ V ≤ p.1} δ := by
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let A : Set ℝ := {x | M+2*B ≤ |x|}
  have hA : MeasurableSet A := measurableSet_le measurable_const continuous_abs.measurable
  let K := -log (2*c*a)+log 2
  obtain ⟨V,hV⟩ := (tendsto_atTop_atTop.mp
    (tendsto_rpow_atTop_of_base_gt_one 2 (by norm_num))) ((K-t+1)/ν.real A)
  let W := max 1 V
  have hW : (K-t+1)/ν.real A ≤ (2:ℝ)^W := hV W (le_max_right _ _)
  let g (x : ℝ) := K - A.indicator (fun _ ↦ (2:ℝ)^W) x
  have hgi : Integrable g ν := (integrable_const _).sub ((integrable_const _).indicator hA)
  refine ⟨W,le_max_left _ _,?_⟩
  apply excludes_of_envelope sample hm hi (g := g)
    (measurable_const.sub (measurable_const.indicator hA)) hgi
  · filter_upwards [] with x
    intro p hp
    have h := Ged.large_shape_tail_envelope hc hG ha hB (totalChart_mem hp.1) hp.2.1 hp.2.2.1
      hp.2.2.2.1 hp.2.2.2.2 x
    have hh := (logDensity_le_ged hp.1 x).trans (add_le_add h (le_refl (log 2)))
    by_cases hx : x ∈ A
    · have hx' : M+2*B ≤ |x| := hx
      simp only [g,K,Set.indicator_of_mem hx]
      rw [if_pos hx'] at hh
      linarith
    · have hx' : ¬ M+2*B ≤ |x| := hx
      simp only [g,K,Set.indicator_of_notMem hx]
      rw [if_neg hx'] at hh
      linarith
  · change (∫ x, K-A.indicator (fun _ ↦ (2:ℝ)^W) x ∂ν) < t
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator hA),
      integral_const, integral_indicator_const _ hA]
    simp only [probReal_univ, one_smul, smul_eq_mul]
    have hh := (div_le_iff₀ htail).1 hW
    linarith

theorem excludes_small_width {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    (hne : ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ ν), z 0 ≠ z 1)
    (hd : Integrable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hl : Integrable (fun z : Fin 2 → ℝ ↦ log |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hpos : 0 < ∫ z : Fin 2 → ℝ, |z 0-z 1| ∂(Measure.pi fun _ : Fin 2 ↦ ν)) :
    ∃ B > (0 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | width p ≤ B} δ := by
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let μ := Measure.pi fun _ : Fin 2 ↦ ν
  let d (z : Fin 2 → ℝ) := |z 0-z 1|
  let f (z : Fin 2 → ℝ) := -2*(log c + log (d z)-log 2)+2*log 2
  have hfi : Integrable f μ :=
    ((((integrable_const _).add hl).sub (integrable_const _)).const_mul _).add (integrable_const _)
  let t := 2*∫ x, logDensity x truth ∂ν
  let A := ∫ z, f z ∂μ
  let D := ∫ z, d z ∂μ
  let B := D/(2*(|A-t|+1))
  have hB : 0 < B := by dsimp [B,D,d,μ]; positivity
  let g (z : Fin 2 → ℝ) := f z-d z/(2*B)
  have hgi : Integrable g μ := hfi.sub (hd.div_const _)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope sample (k := 2) (by norm_num) hm hi (g := g)
    (by dsimp [g,f,d]; fun_prop) hgi
  · filter_upwards [hne] with z hz
    intro p hp
    have h := Ged.small_width_pair_envelope hc hG hB (totalChart_mem hp.1) hp.2 hz
    have h₀ := logDensity_le_ged hp.1 (z 0)
    have h₁ := logDensity_le_ged hp.1 (z 1)
    have hlog : log (c*|z 0-z 1|/2) = log c+log |z 0-z 1|-log 2 := by
      rw [log_div (mul_pos hc (abs_pos.mpr (sub_ne_zero.mpr hz))).ne'
        (by norm_num : (2:ℝ) ≠ 0),
        log_mul hc.ne' (abs_pos.mpr (sub_ne_zero.mpr hz)).ne']
    rw [hlog,log_abs] at h
    simp [finLogLikelihood,Fin.sum_univ_two,g,f,d]
    linarith
  · change (∫ z, f z-d z/(2*B) ∂μ) < t
    rw [integral_sub hfi (hd.div_const _),integral_div]
    change A-D/(2*B) < t
    have hD : 0 < D := hpos
    have he : D/(2*B) = |A-t|+1 := by
      dsimp [B]
      field_simp [hD.ne']
    rw [he]
    linarith [le_abs_self (A-t)]


def sideWidth (left : Bool) (p : Parameter) : ℝ :=
  if left then p.2.2.1 else p.2.2.2

def sideTail (left : Bool) (M : ℝ) : Set ℝ :=
  if left then Iic (-M-1) else Ici (M+1)

theorem sideTail_measurable (left : Bool) (M : ℝ) : MeasurableSet (sideTail left M) := by
  cases left <;> simp [sideTail]

theorem sideTail_positive {p : Parameter} (hp : p ∈ domain) (left : Bool) (M : ℝ) :
    0 < (law p).real (sideTail left M) := by
  cases left
  · apply positive_mass_of_interval hp (a := M+1) (b := M+2) (by linarith)
    intro x hx
    simpa [sideTail] using hx.1.le
  · apply positive_mass_of_interval hp (a := -M-2) (b := -M-1) (by linarith)
    intro x hx
    simpa [sideTail] using hx.2.le

/-- A vanishing side width is uniformly excluded by positive mass on
the corresponding side of the bounded join range. -/
theorem excludes_small_side {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    {a M : ℝ} (ha : 0 < a) (left : Bool)
    (htail : 0 < ν.real (sideTail left M)) :
    ∃ b > (0:ℝ), ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | a ≤ width p ∧ |p.2.1| ≤ M ∧ sideWidth left p ≤ b} δ := by
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let A := sideTail left M
  have hA : MeasurableSet A := sideTail_measurable left M
  let K := -log (2*c*a)+log 2
  let C := max 1 ((K-t+1)/ν.real A)
  have hC : 1 ≤ C := le_max_left _ _
  let b := (C+1)⁻¹
  have hb : 0 < b := inv_pos.mpr (by linarith)
  let g (x : ℝ) := K-A.indicator (fun _ ↦ C) x
  have hgi : Integrable g ν := (integrable_const _).sub ((integrable_const _).indicator hA)
  refine ⟨b,hb,?_⟩
  apply excludes_of_envelope sample hm hi (g := g)
    (measurable_const.sub (measurable_const.indicator hA)) hgi
  · filter_upwards [] with x
    intro p hp
    have hpeak : -log (width p)-log (Gamma (1+1/p.1)) ≤ K := by
      have hG' := hG p.1 hp.1.1
      have hW := width_pos hp.1
      have hgp := lt_of_lt_of_le hc hG'
      have hh : 2*c*a ≤ 2*width p*Gamma (1+1/p.1) := by
        calc
          _ ≤ 2*c*width p := mul_le_mul_of_nonneg_left hp.2.1 (by positivity)
          _ = 2*width p*c := by ring
          _ ≤ _ := mul_le_mul_of_nonneg_left hG' (by positivity)
      have hl := log_le_log (show 0 < 2*c*a by positivity) hh
      rw [log_mul (mul_ne_zero (by norm_num) hW.ne') hgp.ne',
        log_mul (by norm_num) hW.ne'] at hl
      dsimp [K]
      linarith
    by_cases hx : x ∈ A
    · have hres : C ≤ loss x p := by
        have hloc := abs_le.mp hp.2.2.1
        have hl : 0 < p.2.2.1 := hp.1.2.1
        have hr : 0 < p.2.2.2 := hp.1.2.2
        cases left
        · have hx' : M+1 ≤ x := hx
          have hside : p.2.2.2 ≤ b := hp.2.2.2
          have hdist : 1 ≤ x-p.2.1 := by linarith [hloc.2]
          rw [loss_right hp.1 (by linarith : p.2.1 ≤ x)]
          have hratio := div_le_div_of_nonneg_left (show (0:ℝ) ≤ 1 by norm_num) hr hside
          have hratio' := div_le_div_of_nonneg_right hdist hr.le
          have hh := Ged.linear_loss (div_nonneg (by linarith : 0 ≤ x-p.2.1) hr.le) hp.1.1
          have he : 1/b = C+1 := by dsimp [b]; simp
          rw [he] at hratio
          linarith
        · have hx' : x ≤ -M-1 := hx
          have hside : p.2.2.1 ≤ b := hp.2.2.2
          have hdist : 1 ≤ p.2.1-x := by linarith [hloc.1]
          rw [loss_left hp.1 (by linarith : x ≤ p.2.1)]
          have hratio := div_le_div_of_nonneg_left (show (0:ℝ) ≤ 1 by norm_num) hl hside
          have hratio' := div_le_div_of_nonneg_right hdist hl.le
          have hh := Ged.linear_loss (div_nonneg (by linarith : 0 ≤ p.2.1-x) hl.le) hp.1.1
          have he : 1/b = C+1 := by dsimp [b]; simp
          rw [he] at hratio
          linarith
      unfold logDensity g
      rw [indicator_of_mem hx]
      linarith
    · unfold logDensity g
      rw [indicator_of_notMem hx]
      linarith [loss_nonneg hp.1 x]
  · change (∫ x, K-A.indicator (fun _ ↦ C) x ∂ν) < t
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator hA),
      integral_const, integral_indicator_const _ hA]
    simp only [probReal_univ, one_smul, smul_eq_mul]
    have hh := (div_le_iff₀ htail).1 (le_max_right 1 ((K-t+1)/ν.real A))
    linarith

/-- Whole-domain SGED confinement, not just pointwise limits along
symmetric or fixed-skew paths. Both unequal widths have positive lower
bounds. -/
theorem confines_at_truth {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p) (domain \ K) δ := by
  letI := probability hp
  have hm := logDensity_measurable p
  have hi := integrable_logDensity hp hp
  obtain ⟨a,ha,d₁,hd₁,h₁⟩ := excludes_small_width sample p hm hi (pair_ae_ne hp)
    (pair_distance_integrable hp) (pair_log_distance_integrable hp) (pair_distance_integral_pos hp)
  obtain ⟨B,hB,d₂,hd₂,h₂⟩ := excludes_large_width sample p hm hi
  obtain ⟨M,hM,d₃,hd₃,h₃⟩ := excludes_large_location sample p hm hi (integrable_abs_observation hp) ha hB
  obtain ⟨V,hV,d₄,hd₄,h₄⟩ := excludes_large_shape sample p hm hi ha hB (positive_tail hp (M+2*B))
  obtain ⟨l,hl,d₅,hd₅,h₅⟩ := excludes_small_side sample p hm hi ha true (sideTail_positive hp true M)
  obtain ⟨r,hr,d₆,hd₆,h₆⟩ := excludes_small_side sample p hm hi ha false (sideTail_positive hp false M)
  let K : Set Parameter := Icc 1 V ×ˢ (Icc (-M) M ×ˢ (Icc l B ×ˢ Icc r B))
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)),?_,?_⟩
  · intro q hq
    exact ⟨hq.1.1,hl.trans_le hq.2.2.1.1,hr.trans_le hq.2.2.2.1⟩
  refine ⟨min (min (min (min (min d₁ d₂) d₃) d₄) d₅) d₆,
    lt_min (lt_min (lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄) hd₅) hd₆,?_⟩
  apply (((((h₁.union h₂).union h₃).union h₄).union h₅).union h₆).mono _ le_rfl
  intro q hq
  by_cases hw : width q ≤ a
  · exact Or.inl (Or.inl (Or.inl (Or.inl (Or.inl ⟨hq.1,hw⟩))))
  by_cases hw' : B ≤ width q
  · exact Or.inl (Or.inl (Or.inl (Or.inl (Or.inr ⟨hq.1,hw'⟩))))
  have ha' := (lt_of_not_ge hw).le
  have hB' := (lt_of_not_ge hw').le
  by_cases hm' : M ≤ |q.2.1|
  · exact Or.inl (Or.inl (Or.inl (Or.inr ⟨hq.1,ha',hB',hm'⟩)))
  have hm'' := (lt_of_not_ge hm').le
  by_cases hv : V ≤ q.1
  · exact Or.inl (Or.inl (Or.inr ⟨hq.1,ha',hB',hm'',hv⟩))
  by_cases hl' : sideWidth true q ≤ l
  · exact Or.inl (Or.inr ⟨hq.1,ha',hm'',hl'⟩)
  by_cases hr' : sideWidth false q ≤ r
  · exact Or.inr ⟨hq.1,ha',hm'',hr'⟩
  exfalso
  apply hq.2
  have hql : l ≤ q.2.2.1 := (lt_of_not_ge hl').le
  have hqr : r ≤ q.2.2.2 := (lt_of_not_ge hr').le
  have hWB : q.2.2.1+q.2.2.2 ≤ B := hB'
  exact ⟨⟨hq.1.1,(lt_of_not_ge hv).le⟩,abs_le.mp hm'',
    ⟨hql,by linarith [hq.1.2.2]⟩,⟨hqr,by linarith [hq.1.2.1]⟩⟩

end Asymptotics.SgedKernel
end
