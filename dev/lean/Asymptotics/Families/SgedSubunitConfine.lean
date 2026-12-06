module
public import Asymptotics.Families.SgedSubunitConsistency
public import Asymptotics.Families.SgedKernelConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity law logDensity_measurable law_null_iff sideTail sideWidth sideTail_measurable)

def fixedDomain (v : ℝ) : Set Parameter := {q ∈ domain | q.1=v}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem positive_interval {p : Parameter} (hp : p∈domain) {a b : ℝ} (hab : a<b) :
    0<(law p).real (Ioo a b) := by
  let := probability hp
  apply ENNReal.toReal_pos
  · intro h
    have hz := (law_null_iff p _).mp h
    exact hab.not_ge (by simpa using hz)
  · exact measure_ne_top _ _

theorem positive_mass {p : Parameter} (hp : p∈domain) {a b : ℝ} (hab : a<b)
    {A : Set ℝ} (hA : Ioo a b⊆A) : 0<(law p).real A := by
  let := probability hp
  exact (positive_interval hp hab).trans_le (measureReal_mono hA)

theorem small_width_real_bound {v Q : ℝ} (hv : 0<v) (hQ : 0<Q) (K E : ℝ) :
    ∃ B>0, ∀ W, 0<W → W≤B → -log W+K-Q*(1/W)^v<E := by
  let c := v*Q/2
  have hc : 0<c := by dsimp [c]; positivity
  let C := K+(-1-log c)/v
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hv).eventually_gt_atTop ((C-E+1)/(Q/2)))).exists
  refine ⟨1/R,one_div_pos.mpr hR,?_⟩
  intro W hW hWB
  let y := (1/W)^v
  have hy : 0<y := rpow_pos_of_pos (one_div_pos.mpr hW) _
  have hlog := log_le_sub_one_of_pos (mul_pos hc hy)
  rw [log_mul hc.ne' hy.ne',show log y = v*(-log W) by
    dsimp [y]; rw [log_rpow (one_div_pos.mpr hW),one_div,log_inv]] at hlog
  have hyR : R^v≤y := rpow_le_rpow hR.le (by
    apply (le_div_iff₀ hW).mpr
    have h := (le_div_iff₀ hR).mp hWB
    linarith [mul_comm W R]) hv.le
  have hbig := (div_lt_iff₀ (half_pos hQ)).mp hRbig
  have hh := mul_le_mul_of_nonneg_right hyR (half_pos hQ).le
  have hlin : -log W≤(Q/2)*y+(-1-log c)/v := by
    have hh : v*(-log W)≤v*((Q/2)*y+(-1-log c)/v) := by
      have he : v*((Q/2)*y+(-1-log c)/v)=c*y-1-log c := by
        dsimp [c]; field_simp; ring
      rw [he]
      linarith
    by_contra! hn
    have := mul_lt_mul_of_pos_left hn hv
    linarith
  dsimp [C] at hbig
  linarith

theorem fixed_small_width {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap sample logDensity p)
      {q ∈ fixedDomain p.1 | width q≤B} δ := by
  let := probability hp
  let A : Set ℝ := Iic (-1)
  let D : Set ℝ := Ici 1
  let f := A.indicator (fun _ : ℝ ↦ (1:ℝ))
  let g := D.indicator (fun _ : ℝ ↦ (1:ℝ))
  have hA : MeasurableSet A := measurableSet_Iic
  have hD : MeasurableSet D := measurableSet_Ici
  have hf : Measurable f := measurable_const.indicator hA
  have hg : Measurable g := measurable_const.indicator hD
  have hfi : Integrable f (law p) := (integrable_const _).indicator hA
  have hgi : Integrable g (law p) := (integrable_const _).indicator hD
  have hF : 0<(∫ x,f x ∂law p) := by
    rw [integral_indicator hA,integral_const,smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply_univ]
    change 0<(law p).real A
    exact positive_mass hp (A := A) (a := -2) (b := -1) (by norm_num) (fun x hx ↦ hx.2.le)
  have hG : 0<(∫ x,g x ∂law p) := by
    rw [integral_indicator hD,integral_const,smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply_univ]
    change 0<(law p).real D
    exact positive_mass hp (A := D) (a := 1) (b := 2) (by norm_num) (fun x hx ↦ hx.1.le)
  let Q := min (∫ x,f x ∂law p) (∫ x,g x ∂law p)/2
  have hQ : 0<Q := half_pos (lt_min hF hG)
  let E := ∫ x,logDensity x p ∂law p
  let K := -log (Gamma (1+1/p.1))
  obtain ⟨B,hB,hsmall⟩ := small_width_real_bound hp.1 hQ K (E-2)
  let good (n : ℕ) : Set Ω := {ω | 0<n ∧ Q<empiricalMean sample f n ω ∧
    Q<empiricalMean sample g n ω ∧ E-1<empiricalMean sample (fun x ↦ logDensity x p) n ω}
  refine ⟨B,hB,1,one_pos,good,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      have mm {h : ℝ → ℝ} (hh : Measurable h) : AEMeasurable (empiricalMean sample h n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hh.comp_aemeasurable
          (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      change NullMeasurableSet ({ω | 0<n} ∩ ({ω | Q<empiricalMean sample f n ω} ∩
        ({ω | Q<empiricalMean sample g n ω} ∩ {ω | E-1<empiricalMean sample (fun x ↦ logDensity x p) n ω}))) P
      exact (MeasurableSet.const _).nullMeasurableSet.inter
        ((nullMeasurableSet_lt aemeasurable_const (mm hf)).inter
          ((nullMeasurableSet_lt aemeasurable_const (mm hg)).inter
            (nullMeasurableSet_lt aemeasurable_const (mm (logDensity_measurable p)))))
    · filter_upwards [sample.empiricalMean_tendsto_ae hf hfi,sample.empiricalMean_tendsto_ae hg hgi,
        sample.empiricalMean_tendsto_ae (logDensity_measurable p) (integrable_logDensity hp hp)] with ω hω hω' ht
      have hqf : Q<(∫ x,f x ∂law p) := by dsimp [Q]; linarith [min_le_left (∫ x,f x ∂law p) (∫ x,g x ∂law p)]
      have hqg : Q<(∫ x,g x ∂law p) := by dsimp [Q]; linarith [min_le_right (∫ x,f x ∂law p) (∫ x,g x ∂law p)]
      filter_upwards [eventually_gt_atTop (0:ℕ),hω.eventually (Ioi_mem_nhds hqf),
        hω'.eventually (Ioi_mem_nhds hqg),ht.eventually (Ioi_mem_nhds (show E-1<E by linarith))] with n hn hfn hgn htn
      exact ⟨hn,hfn,hgn,htn⟩
  · intro n ω hω q hq
    have hq' := hq.1.1
    have hv := hq.1.2
    have hW := width_pos hq'
    let y := (1/width q)^p.1
    have hy : 0<y := rpow_pos_of_pos (one_div_pos.mpr hW) _
    have bound (x : ℝ) : logDensity x q≤ -log (width q)+K-
        y*(if 0≤q.2.1 then f x else g x) := by
      have hl := total_loss_bound hq' x
      rw [hv] at hl
      unfold logDensity
      rw [hv]
      have hn := loss_nonneg hq' x
      by_cases hjoin : 0≤q.2.1
      · rw [ite_eq_left hjoin]
        by_cases hx : x∈A
        · have hx' : x≤ -1 := hx
          have hd : 1≤|x-q.2.1| := by rw [abs_of_nonpos (by linarith)]; linarith
          have hpow := rpow_le_rpow (div_nonneg zero_le_one hW.le)
            (div_le_div_of_nonneg_right hd hW.le) hp.1.le
          rw [show f x=1 from indicator_of_mem hx _]
          dsimp [y,K] at *
          linarith
        · rw [show f x=0 from indicator_of_notMem hx _]
          dsimp [K]
          linarith
      · rw [ite_eq_right hjoin]
        by_cases hx : x∈D
        · have hx' : 1≤x := hx
          have hd : 1≤|x-q.2.1| := by rw [abs_of_nonneg (by linarith [lt_of_not_ge hjoin])]; linarith [lt_of_not_ge hjoin]
          have hpow := rpow_le_rpow (div_nonneg zero_le_one hW.le)
            (div_le_div_of_nonneg_right hd hW.le) hp.1.le
          rw [show g x=1 from indicator_of_mem hx _]
          dsimp [y,K] at *
          linarith
        · rw [show g x=0 from indicator_of_notMem hx _]
          dsimp [K]
          linarith
    let h := if 0≤q.2.1 then f else g
    have hqmean : Q<empiricalMean sample h n ω := by
      dsimp [h]
      split
      · exact hω.2.1
      · exact hω.2.2.1
    have hmean : empiricalMean sample (fun x ↦ logDensity x q) n ω≤
        -log (width q)+K-y*empiricalMean sample h n ω := by
      unfold empiricalMean
      have hn : 0<(n:ℝ) := by exact_mod_cast hω.1
      have hsum := Finset.sum_le_sum (s := Finset.range n) (fun i _ ↦ bound (sample.obs i ω))
      have hh := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr hn.le)
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at hh
      convert hh using 1
      simp only [smul_eq_mul, h]
      field_simp
      split_ifs <;> ring
    have hsmall' := hsmall (width q) hW hq.2
    have hmul := mul_lt_mul_of_pos_left hqmean hy
    change 1<empiricalMean sample (fun x ↦ logDensity x p) n ω-
      empiricalMean sample (fun x ↦ logDensity x q) n ω
    have ht := hω.2.2.2
    change Q<empiricalMean sample h n ω at hqmean
    change -log (width q)+K-Q*y<E-2 at hsmall'
    linarith [mul_comm Q y]

theorem fixed_peak {p q : Parameter} (hp : p∈domain) (hq : q∈fixedDomain p.1)
    {a : ℝ} (ha : 0<a) (haq : a≤width q) :
    -log (width q)-log (Gamma (1+1/q.1))≤-log a-log (Gamma (1+1/p.1)) := by
  rw [hq.2]
  linarith [log_le_log ha haq]

theorem fixed_large_width {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap sample logDensity p)
      {q ∈ fixedDomain p.1 | B≤width q} δ := by
  let := probability hp
  let E := ∫ x,logDensity x p ∂law p
  let B := exp (1-E-log (Gamma (1+1/p.1)))
  have hB : 0<B := exp_pos _
  refine ⟨B,hB,?_⟩
  apply excludes_of_envelope sample (logDensity_measurable p) (integrable_logDensity hp hp)
    (g := fun _ ↦ E-1) measurable_const (integrable_const _)
  · filter_upwards [] with x
    intro q hq
    have hk := fixed_peak hp hq.1 hB hq.2
    dsimp [B] at hk
    rw [log_exp] at hk
    unfold logDensity
    linarith [loss_nonneg hq.1.1 x]
  · simp [E]

theorem fixed_large_location {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    {a B : ℝ} (ha : 0<a) (hB : 0<B) :
    ∃ M>0, ∃ δ>0, Excludes P (meanGap sample logDensity p)
      {q ∈ fixedDomain p.1 | a≤width q ∧ width q≤B ∧ M≤|q.2.1|} δ := by
  let := probability hp
  let E := ∫ x,logDensity x p ∂law p
  let K := -log a-log (Gamma (1+1/p.1))
  let A := Icc (-1:ℝ) 1
  let Q := (law p).real A
  have hQ : 0<Q := positive_mass hp (A := A) (a := -1) (b := 1) (by norm_num)
    (fun x hx ↦ ⟨hx.1.le,hx.2.le⟩)
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hp.1).eventually_gt_atTop ((K-E+1)/Q))).exists
  let M := 1+B*R
  have hM : 0<M := by dsimp [M]; positivity
  let g := fun x : ℝ ↦ K-A.indicator (fun _ ↦ R^p.1) x
  refine ⟨M,hM,?_⟩
  apply excludes_of_envelope sample (logDensity_measurable p) (integrable_logDensity hp hp)
    (g := g) (measurable_const.sub (measurable_const.indicator measurableSet_Icc))
    ((integrable_const _).sub ((integrable_const _).indicator measurableSet_Icc))
  · filter_upwards [] with x
    intro q hq
    have hpeak := fixed_peak hp hq.1 ha hq.2.1
    have hw := width_pos hq.1.1
    have hl := total_loss_bound hq.1.1 x
    rw [hq.1.2] at hl
    unfold logDensity g
    by_cases hx : x∈A
    · rw [indicator_of_mem hx]
      have hx' : |x|≤1 := abs_le.mpr hx
      have hdist := abs_sub_le q.2.1 x 0
      simp only [sub_zero,abs_sub_comm q.2.1 x] at hdist
      have ht := hq.2.2.2
      dsimp [M] at ht
      have hR' : R≤|x-q.2.1|/width q := (le_div_iff₀ hw).mpr (by
        nlinarith [mul_le_mul_of_nonneg_right hq.2.2.1 hR.le])
      have hpow := rpow_le_rpow hR.le hR' hp.1.le
      dsimp [K]
      linarith
    · rw [indicator_of_notMem hx]
      dsimp [K]
      linarith [loss_nonneg hq.1.1 x]
  · unfold g
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator measurableSet_Icc),
      integral_const,integral_indicator measurableSet_Icc,integral_const]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,measure_univ,ENNReal.toReal_one,one_mul]
    have h := (div_lt_iff₀ hQ).mp hRbig
    change K-Q*R^p.1<E
    linarith [mul_comm Q (R^p.1)]

theorem sideTail_positive {p : Parameter} (hp : p∈domain) (left : Bool) (M : ℝ) :
    0<(law p).real (sideTail left M) := by
  cases left
  · apply positive_mass hp (a := M+1) (b := M+2) (by linarith)
    intro x hx
    simpa [sideTail] using hx.1.le
  · apply positive_mass hp (a := -M-2) (b := -M-1) (by linarith)
    intro x hx
    simpa [sideTail] using hx.2.le

theorem fixed_small_side {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    {a M : ℝ} (ha : 0<a) (left : Bool) :
    ∃ b>0, ∃ δ>0, Excludes P (meanGap sample logDensity p)
      {q ∈ fixedDomain p.1 | a≤width q ∧ |q.2.1|≤M ∧ sideWidth left q≤b} δ := by
  let := probability hp
  let E := ∫ x,logDensity x p ∂law p
  let A := sideTail left M
  have hA : MeasurableSet A := sideTail_measurable left M
  let Q := (law p).real A
  have hQ : 0<Q := sideTail_positive hp left M
  let K := -log a-log (Gamma (1+1/p.1))
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hp.1).eventually_gt_atTop ((K-E+1)/Q))).exists
  let b := 1/R
  have hb : 0<b := one_div_pos.mpr hR
  let g := fun x : ℝ ↦ K-A.indicator (fun _ ↦ R^p.1) x
  refine ⟨b,hb,?_⟩
  apply excludes_of_envelope sample (logDensity_measurable p) (integrable_logDensity hp hp)
    (g := g) (measurable_const.sub (measurable_const.indicator hA))
    ((integrable_const _).sub ((integrable_const _).indicator hA))
  · filter_upwards [] with x
    intro q hq
    have hpeak := fixed_peak hp hq.1 ha hq.2.1
    have hqd := hq.1.1
    have hloc := abs_le.mp hq.2.2.1
    unfold logDensity g
    by_cases hx : x∈A
    · rw [indicator_of_mem hx]
      have hres : R^p.1≤loss x q := by
        cases left
        · have hx' : M+1≤x := hx
          have hdist : 1≤x-q.2.1 := by linarith [hloc.2]
          have hs : q.2.2.2≤b := hq.2.2.2
          have hratio : R≤(x-q.2.1)/q.2.2.2 := by
            apply (le_div_iff₀ hqd.2.2).mpr
            have h := (le_div_iff₀ hR).mp hs
            nlinarith [mul_comm R q.2.2.2]
          rw [loss_right hqd (by linarith),hq.1.2]
          exact rpow_le_rpow hR.le hratio hp.1.le
        · have hx' : x≤ -M-1 := hx
          have hdist : 1≤q.2.1-x := by linarith [hloc.1]
          have hs : q.2.2.1≤b := hq.2.2.2
          have hratio : R≤(q.2.1-x)/q.2.2.1 := by
            apply (le_div_iff₀ hqd.2.1).mpr
            have h := (le_div_iff₀ hR).mp hs
            nlinarith [mul_comm R q.2.2.1]
          rw [loss_left hqd (by linarith),hq.1.2]
          exact rpow_le_rpow hR.le hratio hp.1.le
      dsimp [K]
      linarith
    · rw [indicator_of_notMem hx]
      dsimp [K]
      linarith [loss_nonneg hqd x]
  · unfold g
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator hA),
      integral_const,integral_indicator hA,integral_const]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,measure_univ,ENNReal.toReal_one,one_mul]
    have h := (div_lt_iff₀ hQ).mp hRbig
    change K-Q*R^p.1<E
    linarith [mul_comm Q (R^p.1)]

theorem fixed_confines {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K⊆fixedDomain p.1 ∧
      ∃ δ>0, Excludes P (meanGap sample logDensity p) (fixedDomain p.1 \ K) δ := by
  obtain ⟨a,ha,d₁,hd₁,h₁⟩ := fixed_small_width hp sample
  obtain ⟨B,hB,d₂,hd₂,h₂⟩ := fixed_large_width hp sample
  obtain ⟨M,hM,d₃,hd₃,h₃⟩ := fixed_large_location hp sample ha hB
  obtain ⟨l,hl,d₄,hd₄,h₄⟩ := fixed_small_side hp sample (M := M) ha true
  obtain ⟨r,hr,d₅,hd₅,h₅⟩ := fixed_small_side hp sample (M := M) ha false
  let K : Set Parameter := {p.1} ×ˢ (Icc (-M) M ×ˢ (Icc l B ×ˢ Icc r B))
  refine ⟨K,isCompact_singleton.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)),?_,?_⟩
  · intro q hq
    exact ⟨⟨by have h : q.1=p.1 := hq.1; rw [h]; exact hp.1,hl.trans_le hq.2.2.1.1,hr.trans_le hq.2.2.2.1⟩,hq.1⟩
  refine ⟨min (min (min (min d₁ d₂) d₃) d₄) d₅,
    lt_min (lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄) hd₅,?_⟩
  apply ((((h₁.union h₂).union h₃).union h₄).union h₅).mono _ le_rfl
  intro q hq
  by_cases hw : width q≤a
  · exact Or.inl (Or.inl (Or.inl (Or.inl ⟨hq.1,hw⟩)))
  by_cases hw' : B≤width q
  · exact Or.inl (Or.inl (Or.inl (Or.inr ⟨hq.1,hw'⟩)))
  have ha' := (lt_of_not_ge hw).le
  have hB' := (lt_of_not_ge hw').le
  by_cases hm' : M≤|q.2.1|
  · exact Or.inl (Or.inl (Or.inr ⟨hq.1,ha',hB',hm'⟩))
  have hm'' := (lt_of_not_ge hm').le
  by_cases hl' : sideWidth true q≤l
  · exact Or.inl (Or.inr ⟨hq.1,ha',hm'',hl'⟩)
  by_cases hr' : sideWidth false q≤r
  · exact Or.inr ⟨hq.1,ha',hm'',hr'⟩
  exfalso
  apply hq.2
  have hql : l≤q.2.2.1 := (lt_of_not_ge hl').le
  have hqr : r≤q.2.2.2 := (lt_of_not_ge hr').le
  have hWB : q.2.2.1+q.2.2.2≤B := hB'
  exact ⟨hq.1.2,abs_le.mp hm'',⟨hql,by linarith [hq.1.1.2.2]⟩,⟨hqr,by linarith [hq.1.1.2.1]⟩⟩

end Asymptotics.SgedSubunit
end
