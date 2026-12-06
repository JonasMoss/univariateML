module
public import Asymptotics.Families.LeftInvBurrCollar
public import Asymptotics.Families.BurrFace
public import Asymptotics.Special.Binet

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrStable
open Burr
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem burr_norm {q : Chart} (hq : q∈domain) :
    Integrable (fun y ↦ exp (logDensity y q)) ∧ (∫ y,exp (logDensity y q))=1 := by
  have h := (law_probability hq).measure_univ
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  have hm : AEStronglyMeasurable (fun y ↦ exp (logDensity y q)) volume := (continuous_exp.comp (continuous_logDensity q)).aestronglyMeasurable
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm
    (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (h ▸ ENNReal.one_ne_top)
  exact ⟨hi,by rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (exp_pos _).le) hm,h,ENNReal.toReal_one]⟩

theorem weibull_norm {b : ℝ} (hb : 0<b) (v : ℝ) :
    Integrable (fun y ↦ exp (weibullLog b v y)) ∧ (∫ y,exp (weibullLog b v y))=1 := by
  have h := weibull_integral_one hb v
  have hm : AEStronglyMeasurable (fun y ↦ exp (weibullLog b v y)) volume := (continuous_exp.comp (continuous_weibullLog b v)).aestronglyMeasurable
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm
    (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (h ▸ ENNReal.one_ne_top)
  exact ⟨hi,by rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (exp_pos _).le) hm,h,ENNReal.toReal_one]⟩

theorem reflection_norm {f : ℝ→ℝ} (h : Integrable (fun y ↦ exp (f y)) ∧ (∫ y,exp (f y))=1) :
    Integrable (fun y ↦ exp (f (-y))) ∧ (∫ y,exp (f (-y)))=1 := by
  exact ⟨by simpa using (integrable_comp_mul_left_iff (fun y ↦ exp (f y)) (show (-1:ℝ)≠0 by norm_num)).mpr h.1,
    by simpa [h.2] using Measure.integral_comp_mul_left (fun y ↦ exp (f y)) (-1)⟩

theorem compact_exclusion (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set Chart} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈K,
        (∑ i : Fin n,logDensity (s.obs i w) q)<∑ i : Fin n,(log a-a*s.obs i w) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : Chart ↦ q.2.1) continuous_snd.fst.continuousOn
  have h := LeftPowerCompact.compact_log_exclusion ha s hK (p₀:=(0,0,0))
    (by intro H; have h := (hKD H).1; norm_num at h) (fun y q ↦ logDensity (-y) q)
    (fun q _ ↦ (continuous_logDensity q).comp continuous_neg)
    (fun q hq ↦ (reflection_norm (burr_norm (hKD hq))).1)
    (fun q hq ↦ (reflection_norm (burr_norm (hKD hq))).2)
    (fun y ↦ (continuousOn_logDensity (-y)).mono hKD) (log (max 1 B))
    (fun y q hq ↦ (logDensity_upper (-y) (hKD hq)).trans (by
      have H := log_le_log (hKD hq).2.1 ((hB ⟨q,hq,rfl⟩).trans (le_max_right (1:ℝ) B))
      linarith))
  simpa only [neg_neg] using h

def stableDomain : Set Chart := Ici 0 ×ˢ (Ioi 0 ×ˢ univ)
noncomputable def uncompact (p : Chart) : Chart := (p.1⁻¹,p.2.1,p.2.2+log p.1⁻¹/p.2.1)
noncomputable def stableLog (y : ℝ) (p : Chart) :=
  let w := p.2.1*(y-p.2.2)
  log p.2.1+w-(1+p.1)*exp w*Binet.logQuot (p.1*exp w)

theorem uncompact_mem {p : Chart} (hp : p∈stableDomain) (h : p.1≠0) :
    uncompact p∈domain := ⟨inv_pos.mpr (lt_of_le_of_ne hp.1 h.symm),hp.2.1,mem_univ _⟩

theorem stable_eq_face (b m y : ℝ) :
    stableLog y (0,b,m)=weibullLog b m y := by simp [stableLog,Binet.logQuot_zero,weibullLog]

theorem stable_eq_burr {q : Chart} (hq : q∈domain) (y : ℝ) :
    stableLog y (compactify q)=logDensity y q := by
  have hk : 0<q.1 := hq.1
  have hb : 0<q.2.1 := hq.2.1
  have hw := shiftedLocation_eq hq y
  unfold stableLog compactify
  dsimp only
  rw [← hw]
  have he : q.1⁻¹*exp (z y q+log q.1)=exp (z y q) := by
    rw [exp_add,exp_log hk]
    field_simp
  rw [he,Binet.logQuot_formula (exp_ne_zero _),exp_add,exp_log hk]
  unfold logDensity UnivariateML.BurrHeld.softplus
  field_simp
  ring

theorem compactify_uncompact {p : Chart} (hp : p∈stableDomain) (h : p.1≠0) :
    compactify (uncompact p)=p := by
  unfold compactify uncompact shiftedLocation
  simp [inv_inv]

theorem stable_continuousOn (y : ℝ) : ContinuousOn (stableLog y) stableDomain := by
  intro p hp
  let w (q : Chart) := q.2.1*(y-q.2.2)
  have hw : Continuous w := by unfold w; fun_prop
  have harg : Continuous (fun q : Chart ↦ q.1*exp (w q)) := by fun_prop
  have hx : -1<p.1*exp (w p) := by linarith [mul_nonneg hp.1 (exp_pos (w p)).le]
  have hL := (Binet.logQuot_analytic hx).continuousAt.comp (f:=fun q : Chart ↦ q.1*exp (w q)) (x:=p) harg.continuousAt
  have hlog : ContinuousAt (fun q : Chart ↦ log q.2.1) p :=
    continuous_snd.fst.continuousAt.log hp.2.1.ne'
  exact ((hlog.add hw.continuousAt).sub
    (((continuous_const.add continuous_fst).continuousAt.mul
      (continuous_exp.comp hw).continuousAt).mul hL)).continuousWithinAt

theorem stable_normalized {p : Chart} (hp : p∈stableDomain) :
    Continuous (fun y ↦ stableLog y p) ∧ Integrable (fun y ↦ exp (stableLog y p)) ∧
    (∫ y,exp (stableLog y p))=1 ∧ ∀ y,stableLog y p≤log p.2.1-1 := by
  by_cases h : p.1=0
  · have he : p=(0,p.2.1,p.2.2) := Prod.ext h rfl
    have H : (fun y ↦ stableLog y p)=weibullLog p.2.1 p.2.2 := by
      funext y
      exact he ▸ stable_eq_face _ _ _
    simp_rw [show ∀ y,stableLog y p=weibullLog p.2.1 p.2.2 y from fun y ↦ congrFun H y]
    refine ⟨continuous_weibullLog _ _,(weibull_norm hp.2.1 _).1,(weibull_norm hp.2.1 _).2,fun y ↦ ?_⟩
    unfold weibullLog
    linarith [add_one_le_exp (p.2.1*(y-p.2.2))]
  · have hq := uncompact_mem hp h
    have H : (fun y ↦ stableLog y p)=fun y ↦ logDensity y (uncompact p) := by
      funext y
      rw [← stable_eq_burr hq,compactify_uncompact hp h]
    simp_rw [show ∀ y,stableLog y p=logDensity y (uncompact p) from fun y ↦ congrFun H y]
    exact ⟨continuous_logDensity _,(burr_norm hq).1,(burr_norm hq).2,fun y ↦ logDensity_upper y hq⟩

theorem stable_compact_exclusion (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set Chart} (hK : IsCompact K) (hKD : K⊆stableDomain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈K,
        (∑ i : Fin n,stableLog (s.obs i w) q)<∑ i : Fin n,(log a-a*s.obs i w) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : Chart ↦ q.2.1) continuous_snd.fst.continuousOn
  have h := LeftPowerCompact.compact_log_exclusion ha s hK (p₀:=(0,0,0))
    (by intro H; have h := (hKD H).2.1; norm_num at h) (fun y q ↦ stableLog (-y) q)
    (fun q hq ↦ (stable_normalized (hKD hq)).1.comp continuous_neg)
    (fun q hq ↦ (reflection_norm ⟨(stable_normalized (hKD hq)).2.1,(stable_normalized (hKD hq)).2.2.1⟩).1)
    (fun q hq ↦ (reflection_norm ⟨(stable_normalized (hKD hq)).2.1,(stable_normalized (hKD hq)).2.2.1⟩).2)
    (fun y ↦ (stable_continuousOn (-y)).mono hKD) (log (max 1 B))
    (fun y q hq ↦ ((stable_normalized (hKD hq)).2.2.2 (-y)).trans (by
      have H := log_le_log (hKD hq).2.1 ((hB ⟨q,hq,rfl⟩).trans (le_max_right (1:ℝ) B))
      linarith))
  simpa only [neg_neg] using h

/-- The entire high-shape stable chart (including the Weibull face)
and every bounded-power low-shape competitor are excluded. -/
theorem unbounded_power_collar (ha : 0<a) (s : IIDSample P (expMeasure a)) (R : ℝ) (hR : 0<R) :
    ∃ lo hi B : ℝ,0<lo ∧ 0<hi ∧ 0<B ∧
      ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈domain,
      (∑ i : Fin n,(log a-a*s.obs i w))≤∑ i : Fin n,logDensity (s.obs i w) q →
      q.1<2 ∧ R<q.2.1 ∧ q.1*q.2.1∈Icc lo hi ∧ |q.2.2-3|≤B := by
  obtain ⟨lo,hi,B,l,u,D,hlo,hhi,hB,hl,hu,hD,G,hG,hb⟩ := LeftInvBurrCollar.preliminary_collars ha s
  let K : Set Chart := Icc (lo/R) 2 ×ˢ (Icc (lo/2) R ×ˢ Icc (3-B) (3+B))
  have hKD : K⊆domain := fun q hq ↦ ⟨(div_pos hlo hR).trans_le hq.1.1,(half_pos hlo).trans_le hq.2.1.1,mem_univ _⟩
  obtain ⟨H,hH,he⟩ := compact_exclusion ha s (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc) : IsCompact K) hKD
  let C : Set Chart := Icc 0 (1/2) ×ˢ (Icc l u ×ˢ Icc (3-D) (3+D))
  have hCD : C⊆stableDomain := fun q hq ↦ ⟨hq.1.1,hl.trans_le hq.2.1.1,mem_univ _⟩
  obtain ⟨J,hJ,hj⟩ := stable_compact_exclusion ha s (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc) : IsCompact C) hCD
  refine ⟨lo,hi,B,hlo,hhi,hB,fun n ↦ (G n∩H n)∩J n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hH) hJ,?_⟩
  intro n w hn hw q hq hwin
  have hcol := hb n w hn hw.1.1 q hq hwin
  have hk : q.1<2 := by
    by_contra! h
    have hC : compactify q∈C := by
      obtain ⟨hbu,hv⟩ := hcol.2 h
      refine ⟨⟨inv_nonneg.mpr hq.1.le,?_⟩,hbu,?_⟩
      · change q.1⁻¹≤1/2
        rw [one_div]
        exact (inv_le_inv₀ hq.1 (by norm_num : (0:ℝ)<2)).mpr h
      · change shiftedLocation q∈Icc (3-D) (3+D)
        have H := abs_le.mp hv
        exact ⟨by linarith [H.1],by linarith [H.2]⟩
    have H := hj n w hn hw.2 (compactify q) hC
    simp_rw [stable_eq_burr hq] at H
    exact H.not_ge hwin
  obtain ⟨hA,hv⟩ := hcol.1 hk.le
  refine ⟨hk,?_,hA,hv⟩
  by_contra! h
  have hklo : lo/R≤q.1 := (div_le_iff₀ hR).mpr (hA.1.trans
    (mul_le_mul_of_nonneg_left h hq.1.le))
  have hb : lo/2≤q.2.1 := by
    have H := hA.1.trans (mul_le_mul_of_nonneg_right hk.le hq.2.1.le)
    linarith
  have H := abs_le.mp hv
  have hK : q∈K := ⟨⟨hklo,hk.le⟩,⟨hb,h⟩,⟨by linarith [H.1],by linarith [H.2]⟩⟩
  exact (he n w hn hw.1.2 q hK).not_ge hwin

#print axioms unbounded_power_collar
end Asymptotics.LeftInvBurrStable
