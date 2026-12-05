module

public import Asymptotics.Families.CuspCriticalWindow
import all Asymptotics.Families.CuspCriticalWindow
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Cusp

/-- The lower secant bound approaches the exact derivative coefficient
when the observation distance dominates the local displacement. -/
theorem critical_sharp_lower {h x K : ℝ} (hh : 0<h) (hK : 1≤K) (hx : K*h≤x) :
    h^2/(4*(1+1/K)*x) ≤ (sqrt (x+h)-sqrt x)^2 := by
  have hk : 0<K := zero_lt_one.trans_le hK
  have hx0 : 0<x := (mul_pos hk hh).trans_le hx
  have hs := sqrt_nonneg x
  have ht := sqrt_nonneg (x+h)
  have hsq := sq_sqrt hx0.le
  have htq := sq_sqrt (show 0≤x+h by positivity)
  have hst := sqrt_le_sqrt (show x≤x+h by linarith)
  have he : (sqrt (x+h)-sqrt x)*(sqrt (x+h)+sqrt x)=h := by nlinarith
  have hp : 0<sqrt (x+h)+sqrt x := by positivity
  have hquot : sqrt (x+h)-sqrt x=h/(sqrt (x+h)+sqrt x) := (eq_div_iff hp.ne').mpr he
  have hd : (sqrt (x+h)+sqrt x)^2 ≤ 4*(x+h) := by nlinarith [mul_nonneg ht (sub_nonneg.mpr hst),sq_nonneg (sqrt (x+h)-sqrt x)]
  have hhx : h≤x/K := by apply (le_div_iff₀ hk).mpr; nlinarith only [hx]
  have hd' : 4*(x+h)≤4*(1+1/K)*x := by
    rw [show 4*(1+1/K)*x=4*(x+x/K) by ring]
    linarith
  rw [hquot,div_pow]
  exact div_le_div_of_nonneg_left (sq_nonneg h) (by positivity) (hd.trans hd')

noncomputable def positiveCriticalIncrement (h x : ℝ) :=
  (sqrt (max (x+h) 0)-sqrt (max x 0))^2

theorem positiveCriticalIncrement_continuous (h : ℝ) :
    Continuous (positiveCriticalIncrement h) := by
  unfold positiveCriticalIncrement
  fun_prop

theorem positiveCriticalIntegral_integrable {f : ℝ → ℝ} (hf : Integrable f)
    (hf0 : ∀ x, 0≤f x) {h : ℝ} (hh : 0<h) :
    Integrable (fun x ↦ f x*positiveCriticalIncrement h x) := by
  apply (hf.mul_const h).mono' (hf.aestronglyMeasurable.mul
    (positiveCriticalIncrement_continuous h).aestronglyMeasurable)
  exact ae_of_all _ fun x ↦ by
    change ‖f x*positiveCriticalIncrement h x‖ ≤ f x*h
    unfold positiveCriticalIncrement
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    exact mul_le_mul_of_nonneg_left (critical_positive_increment_bound hh) (hf0 x)

theorem critical_local_lower {f : ℝ → ℝ} (hf : Integrable f)
    (hf0 : ∀ x, 0≤f x) {h δ K c : ℝ}
    (hh : 0<h) (hK : 1≤K) (hδ : K*h≤δ) (hc : 0≤c)
    (hb : ∀ x∈Ioc (K*h) δ, c≤f x) :
    c*h^2/(4*(1+1/K))*log (δ/(K*h)) ≤
      ∫ x,f x*positiveCriticalIncrement h x := by
  have hk : 0<K := zero_lt_one.trans_le hK
  have hkh : 0<K*h := mul_pos hk hh
  have hi : IntegrableOn (fun x : ℝ ↦ x⁻¹) (Ioc (K*h) δ) := by
    have hi := (intervalIntegral.intervalIntegrable_rpow (μ:=volume) (a:=K*h) (b:=δ)
      (r:=(-1:ℝ)) (Or.inr (by rw [uIcc_of_le hδ]; exact fun hz ↦ hkh.not_ge hz.1))).1
    simpa only [rpow_neg_one] using hi
  let A := c*h^2/(4*(1+1/K))
  have hA : 0≤A := by dsimp [A]; positivity
  have hpt : ∀ᵐ x ∂volume.restrict (Ioc (K*h) δ),
      A*x⁻¹≤f x*positiveCriticalIncrement h x := by
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
    have hx0 := hkh.trans hx.1
    unfold positiveCriticalIncrement
    rw [max_eq_left hx0.le,max_eq_left (by positivity : 0≤x+h)]
    calc
      _ = c*(h^2/(4*(1+1/K)*x)) := by dsimp [A]; field_simp <;> ring
      _ ≤ c*(sqrt (x+h)-sqrt x)^2 :=
        mul_le_mul_of_nonneg_left (critical_sharp_lower hh hK hx.1.le) hc
      _ ≤ _ := mul_le_mul_of_nonneg_right (hb x hx) (sq_nonneg _)
  have hI := positiveCriticalIntegral_integrable hf hf0 hh
  have H := integral_mono_ae (hi.const_mul A) hI.integrableOn hpt
  have hlog : (∫ x in Ioc (K*h) δ,A*x⁻¹) = A*log (δ/(K*h)) := by
    rw [← intervalIntegral.integral_of_le hδ,intervalIntegral.integral_const_mul,
      integral_inv_of_pos hkh (hkh.trans_le hδ)]
  rw [hlog] at H
  exact H.trans (setIntegral_le_integral hI (ae_of_all _ fun x ↦ mul_nonneg (hf0 x) (sq_nonneg _)))

/-- Away from a neighbourhood of the cusp the second moment is only
of order h². This controls the part discarded in the log window. -/
theorem critical_far_bound {f : ℝ → ℝ} (hf : Integrable f) (hf0 : ∀ x, 0≤f x)
    {δ h : ℝ} (hh : 0<h) (hδ : h≤δ) :
    (∫ x in (Icc (-δ) δ)ᶜ,f x*positiveCriticalIncrement h x) ≤
      h^2/(4*δ)*(∫ x,f x) := by
  have hd := hh.trans_le hδ
  have hI := positiveCriticalIntegral_integrable hf hf0 hh
  have hm := integral_mono_ae hI.integrableOn ((hf.const_mul (h^2/(4*δ))).integrableOn)
    (show ∀ᵐ x ∂volume.restrict (Icc (-δ) δ)ᶜ,
      f x*positiveCriticalIncrement h x≤(h^2/(4*δ))*f x from by
      filter_upwards [ae_restrict_mem measurableSet_Icc.compl] with x hx
      by_cases hx0 : x≤-δ
      · unfold positiveCriticalIncrement
        rw [max_eq_right (by linarith : x+h≤0),max_eq_right (by linarith : x≤0)]
        norm_num [sqrt_zero]
        exact mul_nonneg (div_nonneg (sq_nonneg h) (by positivity : 0≤4*δ)) (hf0 x)
      · have hx' : δ<x := by
          by_contra! h
          exact hx ⟨by linarith,h⟩
        unfold positiveCriticalIncrement
        rw [max_eq_left ((hd.trans hx').le),max_eq_left (by linarith : 0≤x+h)]
        have hB := (critical_increment_bounds hh (hδ.trans hx'.le)).2
        have hB' := hB.trans (div_le_div_of_nonneg_left (sq_nonneg h) (by positivity : 0<4*δ)
          (by linarith : 4*δ≤4*x))
        nlinarith only [mul_le_mul_of_nonneg_left hB' (hf0 x)])
  rw [integral_const_mul] at hm
  exact hm.trans (mul_le_mul_of_nonneg_left (setIntegral_le_integral hf (ae_of_all _ hf0)) (by positivity))

theorem critical_local_upper {f : ℝ → ℝ} (hf : Integrable f)
    (hf0 : ∀ x, 0≤f x) {h δ C : ℝ}
    (hh : 0<h) (hh1 : h≤1) (hδ : h≤δ) (hC : 0≤C)
    (hb : ∀ x∈Icc (-δ) δ, f x≤C) :
    (∫ x,f x*positiveCriticalIncrement h x) ≤
      2*C*h^2+C*h^2/4*log (1/h)+h^2/4*(∫ x,f x)+h^2/(4*δ)*(∫ x,f x) := by
  let A := Icc (-δ) δ
  let g := A.indicator f
  have hg : Integrable g := hf.indicator measurableSet_Icc
  have hg0 (x : ℝ) : 0≤g x := by
    by_cases hx : x∈A <;> simp [g,hx,hf0]
  have hgC (x : ℝ) : g x≤C := by
    by_cases hx : x∈A
    · change A.indicator f x≤C; rw [indicator_of_mem hx]; exact hb x hx
    · simp [g,hx,hC]
  have hlocal := critical_positive_weighted_upper hg hg0 hgC hh hh1
  have hI := positiveCriticalIntegral_integrable hf hf0 hh
  have hsplit : (∫ x,f x*positiveCriticalIncrement h x) =
      (∫ x,g x*positiveCriticalIncrement h x)+(∫ x in Aᶜ,f x*positiveCriticalIncrement h x) := by
    have he : (fun x ↦ g x*positiveCriticalIncrement h x) =
        A.indicator (fun x ↦ f x*positiveCriticalIncrement h x) := by
      ext x
      by_cases hx : x∈A <;> simp [g,hx]
    rw [he,integral_indicator measurableSet_Icc,integral_add_compl measurableSet_Icc hI]
  have hgInt : (∫ x,g x) ≤ ∫ x,f x := by
    rw [show g=A.indicator f from rfl,integral_indicator measurableSet_Icc]
    exact setIntegral_le_integral hf (ae_of_all _ hf0)
  have hfar := critical_far_bound hf hf0 hh hδ
  rw [hsplit]
  change (∫ x,g x*positiveCriticalIncrement h x) ≤ _ at hlocal
  exact (add_le_add hlocal hfar).trans (by nlinarith only [mul_le_mul_of_nonneg_left hgInt (by positivity : 0≤h^2/4)])

/-- Exact critical positive-part coefficient for a family of weights:
uniform local approximation and a fixed total mass suffice. This
allows a weight translated by O(h) as needed for polarization. -/
theorem critical_positive_equivalent {f : ℝ → ℝ → ℝ} {c M : ℝ}
    (hc : 0<c) (hM : 0≤M)
    (hf : ∀ h, Integrable (f h)) (hf0 : ∀ h x, 0≤f h x)
    (hfM : ∀ h, (∫ x,f h x)≤M)
    (hlocal : ∀ η>0, ∃ δ>0, ∀ᶠ h in 𝓝[>] (0:ℝ),
      ∀ x∈Icc (-δ) δ, |f h x-c|<η) :
    Tendsto (fun h : ℝ ↦ (∫ x,f h x*positiveCriticalIncrement h x)/(h^2*log (1/h)))
      (𝓝[>] 0) (𝓝 (c/4)) := by
  have hLog : Tendsto (fun h : ℝ ↦ log (1/h)) (𝓝[>] 0) atTop := by
    simpa [one_div,Function.comp_def] using tendsto_log_atTop.comp
      (tendsto_inv_nhdsGT_zero : Tendsto (fun h : ℝ ↦ h⁻¹) (𝓝[>] 0) atTop)
  have h0 : Tendsto (fun h : ℝ ↦ h) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hInv := hLog.inv_tendsto_atTop
  rw [Metric.tendsto_nhds]
  intro ε hε
  let η := min (c/2) ε
  have hη : 0<η := lt_min (by positivity) hε
  have hηc : η≤c/2 := min_le_left _ _
  have hηε : η≤ε := min_le_right _ _
  let K := max 1 (c/ε)
  have hK : 1≤K := le_max_left _ _
  have hk : 0<K := zero_lt_one.trans_le hK
  have hratio : c/K≤ε := (div_le_iff₀ hk).mpr (by
    have h := le_max_right 1 (c/ε)
    exact (div_le_iff₀ hε).mp h |>.trans_eq (mul_comm _ _))
  obtain ⟨δ,hδ,hd⟩ := hlocal η hη
  let A := (c-η)/(4*(1+1/K))
  have hA : c/4-ε<A := by
    dsimp [A]
    have hden : 0<4*(1+1/K) := by positivity
    apply (lt_div_iff₀ hden).mpr
    have hEta : η≤ε := hηε
    have hM1 : 0≤ε/K := by positivity
    have he : c/4* (4*(1+1/K)) = c+c/K := by ring
    rw [sub_mul,he]
    nlinarith [mul_nonneg (show 0≤ε by positivity) (show 0≤1/K by positivity)]
  have hlu : Tendsto (fun h : ℝ ↦ log (δ/(K*h))/log (1/h)) (𝓝[>] 0) (𝓝 1) := by
    have h := (hInv.const_mul (log δ-log K)).const_add 1
    simp only [mul_zero,add_zero] at h
    apply h.congr'
    filter_upwards [self_mem_nhdsWithin,hLog.eventually (eventually_gt_atTop 0)] with r hr hlog
    have hr' : 0<r := hr
    have hln : log (1/r)≠0 := ne_of_gt hlog
    change 1+(log δ-log K)*(log (1/r))⁻¹ = log (δ/(K*r))/log (1/r)
    rw [log_div hδ.ne' (mul_ne_zero hk.ne' hr'.ne'),log_mul hk.ne' hr'.ne',log_div one_ne_zero hr'.ne',log_one,zero_sub]
    have hrlog : log r≠0 := by intro he; rw [log_div one_ne_zero hr'.ne',log_one,he,sub_zero] at hlog; linarith
    field_simp [hrlog]
    <;> ring
  let U := 2*(c+η)+M/4+M/(4*δ)
  have hUpper : Tendsto (fun h : ℝ ↦ (c+η)/4+U/(log (1/h))) (𝓝[>] 0) (𝓝 ((c+η)/4)) := by
    have h := (hInv.const_mul U).const_add ((c+η)/4)
    simpa [div_eq_mul_inv] using h
  have hLower := hlu.const_mul A
  rw [mul_one] at hLower
  have hU : (c+η)/4<c/4+ε := by linarith
  have hSmall : ∀ᶠ h : ℝ in 𝓝[>] 0, h<min 1 (δ/K) := h0.eventually (Iio_mem_nhds (lt_min one_pos (div_pos hδ hk)))
  filter_upwards [self_mem_nhdsWithin,hLog.eventually (eventually_gt_atTop 0),hd,hSmall,
    hLower.eventually (Ioi_mem_nhds hA),hUpper.eventually (Iio_mem_nhds hU)] with h hh hl hb hs hLo hHi
  have hh' : 0<h := hh
  have hl' : 0<log (1/h) := hl
  have hKδ : K*h≤δ := by
    have h := (lt_div_iff₀ hk).mp ((lt_min_iff.mp hs).2)
    nlinarith only [h]
  have hhδ : h≤δ := (by nlinarith only [mul_le_mul_of_nonneg_right hK hh'.le,hKδ] : h≤δ)
  have hlo := critical_local_lower (hf h) (hf0 h) hh' hK hKδ (show 0≤c-η by linarith) (fun x hx ↦ by
    have hh := abs_lt.mp (hb x ⟨by linarith [hx.1,mul_pos hk hh'],hx.2⟩)
    linarith)
  have hhi := critical_local_upper (hf h) (hf0 h) hh' ((lt_min_iff.mp hs).1.le) hhδ
    (show 0≤c+η by positivity) (fun x hx ↦ by linarith [(abs_lt.mp (hb x hx)).2])
  have hhlo := (div_le_div_of_nonneg_right hlo (by positivity : 0≤h^2*log (1/h)))
  have hhhi := (div_le_div_of_nonneg_right hhi (by positivity : 0≤h^2*log (1/h)))
  have hElo : (c-η)*h^2/(4*(1+1/K))*log (δ/(K*h))/(h^2*log (1/h)) =
      A*(log (δ/(K*h))/log (1/h)) := by dsimp [A]; field_simp <;> ring
  rw [hElo] at hhlo
  have hEhi : (2*(c+η)*h^2+(c+η)*h^2/4*log (1/h)+h^2/4*(∫ x,f h x)+
       h^2/(4*δ)*(∫ x,f h x))/(h^2*log (1/h)) ≤ (c+η)/4+U/log (1/h) := by
    apply (div_le_iff₀ (show 0<h^2*log (1/h) by positivity)).mpr
    dsimp [U]
    have he : ((c+η)/4+(2*(c+η)+M/4+M/(4*δ))/log (1/h))*(h^2*log (1/h)) =
        (c+η)/4*h^2*log (1/h)+(2*(c+η)+M/4+M/(4*δ))*h^2 := by field_simp [ne_of_gt hl'] <;> ring
    rw [he]
    calc
      _ ≤ 2*(c+η)*h^2+(c+η)*h^2/4*log (1/h)+h^2/4*M+h^2/(4*δ)*M :=
        add_le_add (add_le_add (le_refl _) (mul_le_mul_of_nonneg_left (hfM h) (by positivity)))
          (mul_le_mul_of_nonneg_left (hfM h) (by positivity))
      _ = _ := by ring
  rw [Real.dist_eq,abs_lt]
  constructor
  · linarith only [hLo,hhlo]
  · linarith only [hHi,hhhi.trans hEhi]


theorem critical_cross_bound {f : ℝ → ℝ} (hf : Integrable f) {C h : ℝ}
    (hf0 : ∀ x, 0≤f x) (hfC : ∀ x,f x≤C) (hh : 0<h) :
    let R (x : ℝ) := sqrt (max (x+h) 0)-sqrt (max x 0)
    let L (x : ℝ) := sqrt (max (-(x+h)) 0)-sqrt (max (-x) 0)
    Integrable (fun x ↦ f x*(L x*R x)) ∧
    |∫ x,f x*(L x*R x)|≤C*h^2 := by
  intro R L
  have hC : 0≤C := (hf0 0).trans (hfC 0)
  let G := fun x ↦ f x*(L x*R x)
  let A := Icc (-h) 0
  let B := A.indicator (fun _ ↦ C*h)
  have hB : Integrable B := by
    apply (integrable_indicator_iff (s := A) measurableSet_Icc).mpr
    exact integrableOn_const (by dsimp [A]; rw [Real.volume_Icc]; exact ENNReal.ofReal_lt_top.ne) (by finiteness)
  have hbound (x : ℝ) : ‖G x‖≤B x := by
    by_cases hx : x∈A
    · rw [show B x=C*h from indicator_of_mem hx _]
      have hR := critical_positive_increment_bound (x:=x) hh
      have hL := critical_positive_increment_bound (x:= -x-h) hh
      rw [show -x-h+h= -x by ring] at hL
      have hR' : |R x|^2≤h := by simpa [R,sq_abs] using hR
      have hL' : |L x|^2≤h := by
        rw [sq_abs]
        dsimp [L]
        rw [show -(x+h)= -x-h by ring]
        linarith
      have hab : |L x| * |R x|≤h := by nlinarith [sq_nonneg (|L x|-|R x|)]
      dsimp [G]
      rw [abs_mul,abs_mul,abs_of_nonneg (hf0 x)]
      calc
        _ ≤ f x*h := mul_le_mul_of_nonneg_left hab (hf0 x)
        _ ≤ _ := mul_le_mul_of_nonneg_right (hfC x) hh.le
    · rw [show B x=0 from indicator_of_notMem hx _]
      have hzero : L x=0 ∨ R x=0 := by
        by_cases hx0 : 0≤x
        · left
          dsimp [L]
          rw [max_eq_right (by linarith : -(x+h)≤0),max_eq_right (by linarith : -x≤0),sub_self]
        · right
          have hx' : x< -h := by
            by_contra! he
            exact hx ⟨he,(not_le.mp hx0).le⟩
          simp [R,max_eq_right (by linarith : x+h≤0),max_eq_right (by linarith : x≤0)]
      rcases hzero with he|he <;> simp [G,he]
  have hG : Integrable G := hB.mono' (hf.aestronglyMeasurable.mul (by dsimp [L,R]; fun_prop)) (ae_of_all _ hbound)
  refine ⟨hG,?_⟩
  rw [← Real.norm_eq_abs]
  calc
    _ ≤ ∫ x,‖G x‖ := norm_integral_le_integral_norm _
    _ ≤ ∫ x,B x := integral_mono hG.norm hB hbound
    _ = _ := by
      rw [show B=A.indicator (fun _ ↦ C*h) from rfl,integral_indicator measurableSet_Icc,
        integral_const,smul_eq_mul,Measure.real,Measure.restrict_apply_univ,Real.volume_Icc,
        ENNReal.toReal_ofReal (by linarith : 0≤0-(-h))]
      ring

/-- Exact two-piece log window. The opposite-side cross product lives
only in the crossing window and hence disappears at logarithmic scale. -/
theorem critical_twoPiece_equivalent {f : ℝ → ℝ → ℝ} {c M C : ℝ}
    (hc : 0<c) (hM : 0≤M)
    (hf : ∀ h, Integrable (f h)) (hf0 : ∀ h x, 0≤f h x)
    (hfC : ∀ h x,f h x≤C) (hfM : ∀ h, (∫ x,f h x)≤M)
    (hlocal : ∀ η>0, ∃ δ>0, ∀ᶠ h in 𝓝[>] (0:ℝ),
      ∀ x∈Icc (-δ) δ, |f h x-c|<η) (a b : ℝ) :
    Tendsto (fun h : ℝ ↦ (∫ x,f h x*(criticalKernel a b (x+h)-criticalKernel a b x)^2)/(h^2*log (1/h)))
      (𝓝[>] 0) (𝓝 ((a^2+b^2)*c/4)) := by
  let R (h x : ℝ) := sqrt (max (x+h) 0)-sqrt (max x 0)
  let L (h x : ℝ) := sqrt (max (-(x+h)) 0)-sqrt (max (-x) 0)
  let g (h x : ℝ) := f h (-x-h)
  have hneg := Measure.measurePreserving_neg (volume : Measure ℝ)
  have hg (h : ℝ) : Integrable (g h) := by
    have hi := hneg.integrable_comp_of_integrable ((measurePreserving_add_right (volume : Measure ℝ) (-h)).integrable_comp_of_integrable (hf h))
    simpa [g,Function.comp_def,sub_eq_add_neg] using hi
  have hgM (h : ℝ) : (∫ x,g h x) ≤ M := by
    have h1 := hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding (fun x ↦ f h (x-h))
    have h2 := (measurePreserving_add_right (volume : Measure ℝ) (-h)).integral_comp
      (Homeomorph.addRight (-h)).measurableEmbedding (f h)
    have h : (∫ x,g h x)=∫ x,f h x := h1.trans (by simpa [sub_eq_add_neg] using h2)
    rw [h]
    exact hfM _
  have hglocal : ∀ η>0, ∃ δ>0, ∀ᶠ h in 𝓝[>] (0:ℝ),
      ∀ x∈Icc (-δ) δ, |g h x-c|<η := by
    intro η hη
    obtain ⟨δ,hδ,he⟩ := hlocal η hη
    refine ⟨δ/2,by positivity,?_⟩
    have h0 : Tendsto (fun h : ℝ ↦ h) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    filter_upwards [he,self_mem_nhdsWithin,h0.eventually (Iio_mem_nhds (half_pos hδ))] with h hh hp hs
    intro x hx
    exact hh (-x-h) ⟨by linarith [hx.2],by have hp' : 0<h := hp; linarith [hx.1]⟩
  have hR := critical_positive_equivalent hc hM hf hf0 hfM hlocal
  have hL := critical_positive_equivalent hc hM hg (fun h x ↦ hf0 _ _) hgM hglocal
  have hL' : Tendsto (fun h : ℝ ↦ (∫ x,f h x*(L h x)^2)/(h^2*log (1/h)))
      (𝓝[>] 0) (𝓝 (c/4)) := by
    apply hL.congr
    intro h
    congr 1
    let G := fun x ↦ f h x*(L h x)^2
    have h1 := hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding (fun x ↦ G (x-h))
    have h2 := (measurePreserving_add_right (volume : Measure ℝ) (-h)).integral_comp
      (Homeomorph.addRight (-h)).measurableEmbedding G
    have htrans : (∫ x,G (-x-h))=∫ x,G x := h1.trans (by simpa [sub_eq_add_neg] using h2)
    have he (x : ℝ) : G (-x-h)=g h x*positiveCriticalIncrement h x := by
      dsimp [G,g,L,positiveCriticalIncrement]
      rw [show -(-x-h+h)=x by ring,show -(-x-h)=x+h by ring]
      ring
    simp_rw [he] at htrans
    exact htrans
  have hLog : Tendsto (fun h : ℝ ↦ log (1/h)) (𝓝[>] 0) atTop := by
    simpa [one_div,Function.comp_def] using tendsto_log_atTop.comp
      (tendsto_inv_nhdsGT_zero : Tendsto (fun h : ℝ ↦ h⁻¹) (𝓝[>] 0) atTop)
  have hCross : Tendsto (fun h : ℝ ↦ (∫ x,f h x*(L h x*R h x))/(h^2*log (1/h)))
      (𝓝[>] 0) (𝓝 0) := by
    have hLim := hLog.inv_tendsto_atTop.const_mul C
    rw [mul_zero] at hLim
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [self_mem_nhdsWithin,hLog.eventually (eventually_gt_atTop 0),
      hLim.eventually (Iio_mem_nhds hε)] with h hh hl hsm
    have hh' : 0<h := hh
    have hb := (critical_cross_bound (hf h) (hf0 h) (hfC h) hh').2
    rw [Real.dist_eq,sub_zero,abs_div,abs_of_pos (by positivity : 0<h^2*log (1/h))]
    refine (div_le_div_of_nonneg_right hb (by positivity : 0≤h^2*log (1/h))).trans_lt ?_
    have he : C*h^2/(h^2*log (1/h))=C*(log (1/h))⁻¹ := by field_simp
    rw [he]
    exact hsm
  have hsum := ((hL'.const_mul (a^2)).add (hR.const_mul (b^2))).add (hCross.const_mul (2*a*b))
  have he : a^2*(c/4)+b^2*(c/4)+2*a*b*0=(a^2+b^2)*c/4 := by ring
  rw [he] at hsum
  apply hsum.congr'
  filter_upwards [self_mem_nhdsWithin] with h hh
  have hh' : 0<h := hh
  have hRI := positiveCriticalIntegral_integrable (hf h) (hf0 h) hh'
  have hLI : Integrable (fun x ↦ f h x*(L h x)^2) := by
    apply ((hf h).mul_const h).mono' ((hf h).aestronglyMeasurable.mul (by dsimp [L]; fun_prop))
    filter_upwards [] with x
    change ‖f h x*(L h x)^2‖≤f h x*h
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 h x) (sq_nonneg _))]
    apply mul_le_mul_of_nonneg_left _ (hf0 h x)
    have he := critical_positive_increment_bound (x:= -x-h) hh'
    rw [show -x-h+h= -x by ring] at he
    dsimp [L]
    rw [show -(x+h)= -x-h by ring]
    linarith [he]
  have hCI : Integrable (fun x ↦ f h x*(L h x*R h x)) := (critical_cross_bound (hf h) (hf0 h) (hfC h) hh').1
  have hID : (∫ x,f h x*(criticalKernel a b (x+h)-criticalKernel a b x)^2)=
      a^2*(∫ x,f h x*(L h x)^2)+b^2*(∫ x,f h x*(R h x)^2)+2*a*b*(∫ x,f h x*(L h x*R h x)) := by
    simp_rw [show ∀ x, f h x*(criticalKernel a b (x+h)-criticalKernel a b x)^2=
      a^2*(f h x*(L h x)^2)+b^2*(f h x*(R h x)^2)+2*a*b*(f h x*(L h x*R h x)) by
        intro x; dsimp [criticalKernel,L,R]; ring]
    have hRI' : Integrable (fun x ↦ f h x*(R h x)^2) := hRI
    have hi := integral_add ((hLI.const_mul (a^2)).add (hRI'.const_mul (b^2))) (hCI.const_mul (2*a*b))
    simp only [Pi.add_apply] at hi
    rw [hi,integral_add (hLI.const_mul (a^2)) (hRI'.const_mul (b^2))]
    simp only [integral_const_mul]
  rw [hID]
  change a^2*((∫ x,f h x*(L h x)^2)/(h^2*log (1/h)))+
    b^2*((∫ x,f h x*(R h x)^2)/(h^2*log (1/h)))+
    2*a*b*((∫ x,f h x*(L h x*R h x))/(h^2*log (1/h)))=_
  ring


theorem critical_translated_equivalent {f : ℝ → ℝ} {m : ℝ}
    (hf : Integrable f) (hc : ContinuousAt f m) (hfm : 0<f m)
    {C : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x,f x≤C)
    (a b u : ℝ) :
    Tendsto (fun h : ℝ ↦
      (∫ x,f x*(criticalKernel a b (x-(m+h*u)+h)-criticalKernel a b (x-(m+h*u)))^2)/
        (h^2*log (1/h))) (𝓝[>] 0) (𝓝 ((a^2+b^2)*f m/4)) := by
  let g (h x : ℝ) := f (x+(m+h*u))
  have hg (h : ℝ) : Integrable (g h) :=
    (measurePreserving_add_right (volume : Measure ℝ) (m+h*u)).integrable_comp_of_integrable hf
  have hgI (h : ℝ) : (∫ x,g h x)=∫ x,f x :=
    (measurePreserving_add_right (volume : Measure ℝ) (m+h*u)).integral_comp
      (Homeomorph.addRight (m+h*u)).measurableEmbedding f
  have hlocal : ∀ η>0, ∃ δ>0, ∀ᶠ h in 𝓝[>] (0:ℝ),
      ∀ x∈Icc (-δ) δ, |g h x-f m|<η := by
    intro η hη
    obtain ⟨r,hr,he⟩ := Metric.continuousAt_iff.mp hc η hη
    let δ := r/3
    have hδ : 0<δ := by dsimp [δ]; positivity
    refine ⟨δ,hδ,?_⟩
    have h0 : Tendsto (fun h : ℝ ↦ h*u) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto (fun h : ℝ ↦ h) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
      simpa using h.mul_const u
    filter_upwards [Metric.tendsto_nhds.mp h0 δ hδ] with h hh
    intro x hx
    have hx' := abs_le.mpr hx
    have hh' : |h*u|<δ := by simpa [Real.dist_eq] using hh
    have hd : dist (x+(m+h*u)) m<r := by
      rw [Real.dist_eq,show x+(m+h*u)-m=x+h*u by ring]
      exact (abs_add_le _ _).trans_lt (by dsimp [δ] at *; linarith)
    simpa [g,Real.dist_eq] using he hd
  have h := critical_twoPiece_equivalent hfm (integral_nonneg hf0) hg
    (fun h x ↦ hf0 _) (fun h x ↦ hfC _) (fun h ↦ (hgI h).le) hlocal a b
  apply h.congr
  intro h
  congr 1
  let F := fun x ↦ f x*(criticalKernel a b (x-(m+h*u)+h)-criticalKernel a b (x-(m+h*u)))^2
  have H := (measurePreserving_add_right (volume : Measure ℝ) (m+h*u)).integral_comp
    (Homeomorph.addRight (m+h*u)).measurableEmbedding F
  have E (x : ℝ) : F (x+(m+h*u))=g h x*(criticalKernel a b (x+h)-criticalKernel a b x)^2 := by
    dsimp [F,g]
    rw [add_sub_cancel_right]
  simp_rw [E] at H
  exact H


theorem critical_step_ratio {d : ℝ} (hd : 0<d) :
    Tendsto (fun h : ℝ ↦ ((h*d)^2*log (1/(h*d)))/(h^2*log (1/h)))
      (𝓝[>] 0) (𝓝 (d^2)) := by
  have hLog : Tendsto (fun h : ℝ ↦ log (1/h)) (𝓝[>] 0) atTop := by
    simpa [one_div,Function.comp_def] using tendsto_log_atTop.comp
      (tendsto_inv_nhdsGT_zero : Tendsto (fun h : ℝ ↦ h⁻¹) (𝓝[>] 0) atTop)
  have H := (tendsto_const_nhds (x:=(1:ℝ))).sub (hLog.inv_tendsto_atTop.const_mul (log d))
  simp only [mul_zero,sub_zero] at H
  have H' := H.const_mul (d^2)
  rw [mul_one] at H'
  apply H'.congr'
  filter_upwards [self_mem_nhdsWithin,hLog.eventually (eventually_gt_atTop 0)] with h hh hl
  have hh' : 0<h := hh
  change d^2*(1-log d*(log (1/h))⁻¹)=_
  rw [log_div one_ne_zero (mul_ne_zero hh'.ne' hd.ne'),log_mul hh'.ne' hd.ne']
  have he : -log h=log (1/h) := by rw [one_div,log_inv]
  rw [log_one,zero_sub,show -(log h+log d)= -log h-log d by ring,he]
  field_simp [ne_of_gt hl,hh'.ne']
  <;> ring

/-- Exact critical two-index difference moments, including both signs
of the local displacement. -/
theorem critical_difference_equivalent {f : ℝ → ℝ} {m : ℝ}
    (hf : Integrable f) (hc : ContinuousAt f m) (hfm : 0<f m)
    {C : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x,f x≤C)
    (a b s t : ℝ) :
    Tendsto (fun h : ℝ ↦
      (∫ x,f x*(criticalKernel a b (x-(m+h*s))-criticalKernel a b (x-(m+h*t)))^2)/
        (h^2*log (1/h))) (𝓝[>] 0) (𝓝 ((a^2+b^2)*f m/4*(s-t)^2)) := by
  have aux (s t : ℝ) (hst : s<t) :
      Tendsto (fun h : ℝ ↦
        (∫ x,f x*(criticalKernel a b (x-(m+h*s))-criticalKernel a b (x-(m+h*t)))^2)/
          (h^2*log (1/h))) (𝓝[>] 0) (𝓝 ((a^2+b^2)*f m/4*(s-t)^2)) := by
    let d := t-s
    have hd : 0<d := sub_pos.mpr hst
    have H : Tendsto (fun h : ℝ ↦ h*d) (𝓝[>] 0) (𝓝[>] 0) := by
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_,?_⟩
      · have ht : Tendsto (fun h : ℝ ↦ h) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
        simpa using ht.mul_const d
      · filter_upwards [self_mem_nhdsWithin] with h hh
        exact mul_pos (show 0<h from hh) hd
    have h1 := (critical_translated_equivalent hf hc hfm hf0 hfC a b (t/d)).comp H
    have h2 := critical_step_ratio hd
    have H' := h1.mul h2
    have he : ((a^2+b^2)*f m/4)*d^2 = (a^2+b^2)*f m/4*(s-t)^2 := by dsimp [d]; ring
    rw [he] at H'
    apply H'.congr'
    have hLog : Tendsto (fun h : ℝ ↦ log (1/(h*d))) (𝓝[>] 0) atTop := by
      have ht : Tendsto (fun h : ℝ ↦ log (1/h)) (𝓝[>] 0) atTop := by
        simpa [one_div,Function.comp_def] using tendsto_log_atTop.comp
          (tendsto_inv_nhdsGT_zero : Tendsto (fun h : ℝ ↦ h⁻¹) (𝓝[>] 0) atTop)
      exact ht.comp H
    filter_upwards [self_mem_nhdsWithin,hLog.eventually (eventually_gt_atTop 0)] with h hh hl
    have hh' : 0<h := hh
    dsimp only [Function.comp_apply]
    have hE : m+(h*d)*(t/d)=m+h*t := by field_simp [hd.ne']
    rw [hE]
    have hE' (x : ℝ) : x-(m+h*t)+h*d=x-(m+h*s) := by dsimp [d]; ring
    simp_rw [hE']
    field_simp [ne_of_gt hl,hh'.ne',hd.ne']
    <;> ring
  rcases lt_trichotomy s t with h|rfl|h
  · exact aux s t h
  · simp
  · have H := aux t s h
    rw [show (t-s)^2=(s-t)^2 by ring] at H
    apply H.congr
    intro h
    congr 1
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by ring


end Asymptotics.Cusp
end
