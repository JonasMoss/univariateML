module
public import Asymptotics.Families.HalfStudentNormalRate
public import Asymptotics.Families.HalfTNormalInformation

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalBulk
open HalfStudentNormalConfine
open HalfStudentNormalRate
open SgedHalfFaceExperiment (halfLaw)

noncomputable def bulkLog (u t y : ℝ) :=
  log (1+u)/2+Binet.tRatioExt t-
    (1+t)*(1+u)*y^2*Binet.logQuot (t*(1+u)*y^2)/2+y^2/2

noncomputable def uScore (y : ℝ) := (1-y^2)/2
noncomputable def tScore (y : ℝ) := (y^4-2*y^2-1)/4
noncomputable def crossCoeff (y : ℝ) := (y^4-y^2)/2
noncomputable def tCoeff (y : ℝ) := y^4/4-y^6/6

noncomputable def polynomial (u t y : ℝ) :=
  u*uScore y+t*tScore y-u^2/4+u*t*crossCoeff y+t^2*tCoeff y

theorem log_second_bound {ε : ℝ} (he : 0<ε) :
    ∃ δ>0,∀ u : ℝ,|u|<δ → |log (1+u)/2-(u/2-u^2/4)|≤ε*u^2 := by
  have h := Binet.logQuot_first
  have hsmall := h.isLittleO
  have hsmall' := hsmall.def (show 0<2*ε by positivity)
  obtain ⟨δ,hδ,hsub⟩ := Metric.mem_nhds_iff.mp hsmall'
  refine ⟨δ,hδ,fun u hu ↦ ?_⟩
  by_cases hz : u=0
  · simp [hz]
  have h := hsub (show u∈Metric.ball (0:ℝ) δ by simpa [Metric.mem_ball,Real.dist_eq] using hu)
  have heq : log (1+u)/2-(u/2-u^2/4)=u/2*(Binet.logQuot u-(1-u/2)) := by
    rw [Binet.logQuot_formula hz]
    field_simp [hz]
    ring
  rw [heq,abs_mul,abs_div,abs_of_nonneg (by norm_num : 0≤(2:ℝ))]
  change ‖Binet.logQuot u-Binet.logQuot 0-(u-0) • (-1/2:ℝ)‖≤2*ε*‖u-0‖ at h
  simp only [Binet.logQuot_zero,sub_zero,smul_eq_mul] at h
  have hh : |Binet.logQuot u-(1-u/2)|≤2*ε*|u| := by
    simpa [Real.norm_eq_abs,show Binet.logQuot u-1-u*(-1/2:ℝ)=Binet.logQuot u-(1-u/2) by ring] using h
  calc
    _ ≤ |u|/2*(2*ε*|u|) := mul_le_mul_of_nonneg_left hh (by positivity)
    _ = ε*u^2 := by rw [show |u|/2*(2*ε*|u|)=ε*|u|^2 by ring,sq_abs]

theorem abs_poly_first {u t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |u^2+2*t*u+t*u^2|≤3*u^2+t^2 := by
  calc
    _ ≤ |u^2+2*t*u|+|t*u^2| := abs_add_le _ _
    _ ≤ |u^2|+|2*t*u|+|t*u^2| := add_le_add (abs_add_le _ _) le_rfl
    _ = u^2+2*t*|u|+t*u^2 := by
      rw [abs_mul (2*t) u,abs_mul t (u^2),abs_of_nonneg (sq_nonneg u),
        abs_of_nonneg ht.1,abs_of_nonneg (show 0≤2*t from mul_nonneg (by norm_num) ht.1)]
    _ ≤ _ := by
      have h := mul_le_mul_of_nonneg_right ht.2 (sq_nonneg u)
      nlinarith [sq_nonneg (|u|-t),sq_abs u]

theorem abs_poly_second {u t δ : ℝ} (hδ : δ≤1) (hu : |u|≤δ) (ht : t∈Icc (0:ℝ) δ) :
    |(1+t)*(1+u)^3-1|≤15*δ := by
  have ha : 0≤1+u := by linarith [neg_abs_le u]
  have ha' : 1+u≤2 := by linarith [le_abs_self u]
  have hsq := pow_le_pow_left₀ ha ha' 2
  have hc := pow_le_pow_left₀ ha ha' 3
  have he : (1+t)*(1+u)^3-1 = u*((1+u)^2+(1+u)+1)+t*(1+u)^3 := by ring
  rw [he]
  calc
    _ ≤ |u*((1+u)^2+(1+u)+1)|+|t*(1+u)^3| := abs_add_le _ _
    _ = |u| *((1+u)^2+(1+u)+1)+t*(1+u)^3 := by
      rw [abs_mul u _,abs_mul t _,abs_of_nonneg ht.1,abs_of_nonneg (pow_nonneg ha _),
        abs_of_nonneg (show 0≤(1+u)^2+(1+u)+1 by linarith [sq_nonneg (1+u)])]
    _ ≤ δ*7+δ*8 := add_le_add
      (mul_le_mul hu (by linarith) (by positivity) ((abs_nonneg u).trans hu))
      (mul_le_mul ht.2 (by norm_num at hc ⊢; exact hc) (pow_nonneg ha _) ((abs_nonneg u).trans hu))
    _ = _ := by ring

theorem kernel_remainder {u t y δ : ℝ} (hδ : 0<δ) (hδ1 : δ≤1/2)
    (hu : |u|≤δ) (ht : t∈Icc (0:ℝ) δ) :
    |-(1+t)*(1+u)*y^2*Binet.logQuot (t*(1+u)*y^2)/2+y^2/2 -
      (-u*y^2/2+t*(y^4-2*y^2)/4+u*t*crossCoeff y+t^2*tCoeff y)|≤
      δ*(u^2+t^2)*(y^4+3*y^6+8*y^8) := by
  let a := 1+u
  let z := t*a*y^2
  have ha : 0≤a := by dsimp [a]; linarith [neg_abs_le u]
  have ha' : a≤2 := by dsimp [a]; linarith [le_abs_self u]
  have hz : 0≤z := mul_nonneg (mul_nonneg ht.1 ha) (sq_nonneg _)
  have ht1 : t≤1 := ht.2.trans (hδ1.trans (by norm_num))
  have hA : 0≤(1+t)*a*y^2/2 := by positivity [ht.1]
  have hA' : (1+t)*a*y^2/2≤2*y^2 := by
    have hh := mul_le_mul (show 1+t≤2 by linarith) ha' ha (by norm_num : 0≤(2:ℝ))
    nlinarith [mul_le_mul_of_nonneg_right hh (sq_nonneg y)]
  have hR := Binet.logQuot_remainder_bound hz
  have hR' : |-(1+t)*a*y^2/2*(Binet.logQuot z-(1-z/2+z^2/3))|≤8*δ*t^2*y^8 := by
    rw [abs_mul,show -(1+t)*a*y^2/2= -((1+t)*a*y^2/2) by ring,abs_neg,abs_of_nonneg hA]
    have hh : z^3/4≤2*t^3*y^6 := by
      dsimp [z]
      rw [mul_pow,mul_pow]
      have h := pow_le_pow_left₀ ha ha' 3
      norm_num at h
      have hn : 0≤t^3 := pow_nonneg ht.1 _
      have hy : 0≤(y^2)^3 := pow_nonneg (sq_nonneg y) _
      calc
        _ ≤ t^3*8*(y^2)^3/4 := div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left h hn) hy) (by norm_num)
        _ = _ := by ring
    calc
      _ ≤ (1+t)*a*y^2/2*(2*t^3*y^6) := mul_le_mul_of_nonneg_left (hR.trans hh) hA
      _ ≤ (2*y^2)*(2*t^3*y^6) := mul_le_mul_of_nonneg_right hA' (by positivity [ht.1])
      _ = 4*t^3*y^8 := by ring
      _ ≤ 4*δ*t^2*y^8 := by
        have hh := mul_le_mul_of_nonneg_right ht.2 (sq_nonneg t)
        have h := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hh (show 0≤y^8 by positivity)) (show 0≤(4:ℝ) by norm_num)
        convert h using 1 <;> ring
      _ ≤ _ := by nlinarith [show 0≤δ*t^2*y^8 by positivity]
  have he : -(1+t)*(1+u)*y^2*Binet.logQuot (t*(1+u)*y^2)/2+y^2/2 -
      (-u*y^2/2+t*(y^4-2*y^2)/4+u*t*crossCoeff y+t^2*tCoeff y)=
      -(1+t)*a*y^2/2*(Binet.logQuot z-(1-z/2+z^2/3))+
      t*y^4/4*(u^2+2*t*u+t*u^2)-t^2*y^6/6*((1+t)*(1+u)^3-1) := by
    unfold crossCoeff tCoeff a z
    ring
  have h1 : |t*y^4/4*(u^2+2*t*u+t*u^2)|≤δ*(u^2+t^2)*y^4 := by
    rw [abs_mul,abs_of_nonneg (by positivity [ht.1])]
    have hcoef : t*y^4/4≤δ*y^4/4 := by gcongr; exact ht.2
    calc
      _ ≤ δ*y^4/4*(3*u^2+t^2) := mul_le_mul hcoef (abs_poly_first ⟨ht.1,ht1⟩)
        (abs_nonneg _) (by positivity)
      _ ≤ _ := by nlinarith [show 0≤δ*u^2*y^4 by positivity,show 0≤δ*t^2*y^4 by positivity]
  have h2 : |t^2*y^6/6*((1+t)*(1+u)^3-1)|≤3*δ*(u^2+t^2)*y^6 := by
    rw [abs_mul,abs_of_nonneg (by positivity)]
    have hh := mul_le_mul_of_nonneg_left (abs_poly_second (hδ1.trans (by norm_num)) hu ht)
      (show 0≤t^2*y^6/6 by positivity)
    exact hh.trans (by nlinarith [show 0≤δ*u^2*y^6 by positivity,show 0≤δ*t^2*y^6 by positivity])
  rw [he]
  calc
    _ ≤ |-(1+t)*a*y^2/2*(Binet.logQuot z-(1-z/2+z^2/3))+t*y^4/4*(u^2+2*t*u+t*u^2)|+
        |t^2*y^6/6*((1+t)*(1+u)^3-1)| := abs_sub _ _
    _ ≤ _ := (add_le_add (abs_add_le _ _) le_rfl).trans
      ((add_le_add (add_le_add hR' h1) h2).trans (by nlinarith [show 0≤δ*u^2*y^8 by positivity]))

theorem bulk_remainder {ε : ℝ} (he : 0<ε) :
    ∃ δ>0,δ≤1/2 ∧ ∀ u t y : ℝ,|u|<δ → t∈Icc (0:ℝ) δ →
      |bulkLog u t y-polynomial u t y|≤ε*(u^2+t^2)*(1+y^4+3*y^6+8*y^8) := by
  obtain ⟨c,hc,hc'⟩ := Binet.tRatioExt_cubic_bound
  obtain ⟨r,hr,hr'⟩ := log_second_bound (show 0<ε/2 by positivity)
  let δ := min r (min (1/2) (min ε (ε/(2*(c+1)))))
  have hd : 0<δ := by dsimp [δ]; positivity
  have hd1 : δ≤1/2 := (min_le_right _ _).trans (min_le_left _ _)
  have hde : δ≤ε := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hdc : δ≤ε/(2*(c+1)) := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  refine ⟨δ,hd,hd1,fun u t y hu ht ↦ ?_⟩
  have h0 := hr' u (hu.trans_le (min_le_left _ _))
  have h1 := hc' t ⟨ht.1,ht.2.trans (hd1.trans (by norm_num))⟩
  have hδc : c*δ≤ε/2 := by
    have h := (le_div_iff₀ (show 0<2*(c+1) by positivity)).mp hdc
    nlinarith
  have h1' : |Binet.tRatioExt t+t/4|≤ε/2*t^2 := h1.trans (by
    have hh := mul_le_mul_of_nonneg_left ht.2 hc
    have hh' := mul_le_mul_of_nonneg_right (hh.trans hδc) (sq_nonneg t)
    nlinarith)
  have h2 := kernel_remainder hd hd1 hu.le ht (y:=y)
  have h2' : |-(1+t)*(1+u)*y^2*Binet.logQuot (t*(1+u)*y^2)/2+y^2/2 -
      (-u*y^2/2+t*(y^4-2*y^2)/4+u*t*crossCoeff y+t^2*tCoeff y)| ≤ ε*(u^2+t^2)*(y^4+3*y^6+8*y^8) := h2.trans (by gcongr)
  have heq : bulkLog u t y-polynomial u t y=
      (log (1+u)/2-(u/2-u^2/4))+(Binet.tRatioExt t+t/4)+
        (-(1+t)*(1+u)*y^2*Binet.logQuot (t*(1+u)*y^2)/2+y^2/2 -
          (-u*y^2/2+t*(y^4-2*y^2)/4+u*t*crossCoeff y+t^2*tCoeff y)) := by
    unfold bulkLog polynomial uScore tScore
    ring
  rw [heq]
  exact (abs_add_le _ _).trans ((add_le_add (abs_add_le _ _) le_rfl).trans
    ((add_le_add (add_le_add h0 h1') h2').trans (by nlinarith [show 0≤ε*u^2 by positivity,show 0≤ε*t^2 by positivity])))

theorem even_moment {b : ℝ} (hb : 0<b) (k : ℕ) :
    (∫ x,(x/b)^(2*k) ∂Q b)=2^k*Gamma ((k:ℝ)+1/2)/Gamma (1/2) := by
  have hb' : 0<sqrt 2*b := by positivity
  have h := HalfFaceGedBulk.power_moment (v:=2) (b:=sqrt 2*b) (k:=2*(k:ℝ)) (by norm_num) hb' (by linarith [Nat.cast_nonneg (α:=ℝ) k])
  have hpow (x : ℝ) : (x/b)^(2*k)=(2:ℝ)^k*(x/(sqrt 2*b))^(2*k) := by
    have he : x/b=sqrt 2*(x/(sqrt 2*b)) := by field_simp <;> ring
    rw [he,mul_pow,pow_mul (sqrt (2:ℝ)),sq_sqrt (by norm_num)]
  have heq : ∀ x : ℝ,(x/b)^(2*k)=(2:ℝ)^k*(x/(sqrt 2*b))^(2*k) := hpow
  simp_rw [heq,integral_const_mul]
  change (2:ℝ)^k*(∫ x,(x/(sqrt 2*b))^(2*k) ∂halfLaw 2 (sqrt 2*b))=_
  have h' : (∫ x,(x/(sqrt 2*b))^(2*k) ∂halfLaw 2 (sqrt 2*b))=Gamma ((2*(k:ℝ)+1)/2)/Gamma (1/2) := by
    have he : ∀ x : ℝ,(x/(sqrt 2*b))^(2*(k:ℝ))=(x/(sqrt 2*b))^(2*k:ℕ) := by
      intro x
      rw [← Real.rpow_natCast, Nat.cast_mul,Nat.cast_ofNat]
    simpa only [he] using h
  rw [h',show (2*(k:ℝ)+1)/2=(k:ℝ)+1/2 by ring]
  ring

theorem moment_recurrence {b : ℝ} (hb : 0<b) (k : ℕ) :
    (∫ x,(x/b)^(2*(k+1)) ∂Q b)=(2*(k:ℝ)+1)*(∫ x,(x/b)^(2*k) ∂Q b) := by
  rw [even_moment hb,even_moment hb,Nat.cast_add,Nat.cast_one,
    show (k:ℝ)+1+1/2=(k:ℝ)+1/2+1 by ring,Gamma_add_one (by positivity),pow_succ]
  ring

theorem even_integrable {b : ℝ} (hb : 0<b) (k : ℕ) :
    Integrable (fun x ↦ (x/b)^(2*k)) (Q b) := by
  apply Integrable.of_integral_ne_zero
  rw [even_moment hb]
  exact (div_pos (mul_pos (by positivity) (Gamma_pos_of_pos (by positivity))) (Gamma_pos_of_pos (by norm_num))).ne'

theorem moments {b : ℝ} (hb : 0<b) :
    (∫ x,(x/b)^2 ∂Q b)=1 ∧ (∫ x,(x/b)^4 ∂Q b)=3 ∧
      (∫ x,(x/b)^6 ∂Q b)=15 ∧ (∫ x,(x/b)^8 ∂Q b)=105 := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  have h0 := moment_recurrence hb 0
  have h1 := moment_recurrence hb 1
  have h2 := moment_recurrence hb 2
  have h3 := moment_recurrence hb 3
  norm_num [integral_const] at h0 h1 h2 h3
  exact ⟨by linarith,by linarith,by linarith,by linarith⟩

theorem score_means {b : ℝ} (hb : 0<b) :
    (∫ x,uScore (x/b) ∂Q b)=0 ∧ (∫ x,tScore (x/b) ∂Q b)=0 := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  obtain ⟨h2,h4,_,_⟩ := moments hb
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  constructor
  · unfold uScore
    rw [integral_div,integral_sub (integrable_const _) i2,integral_const,h2]
    simp
  · unfold tScore
    rw [integral_div]
    have he := integral_sub (i4.sub (i2.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,(x/b)^4-2*(x/b)^2-1 ∂Q b)=(∫ x,(x/b)^4-2*(x/b)^2 ∂Q b)-∫ x,(1:ℝ) ∂Q b at he
    rw [he,integral_sub i4 (i2.const_mul 2),integral_const_mul,integral_const,h4,h2]
    norm_num

theorem coeff_means {b : ℝ} (hb : 0<b) :
    (∫ x,crossCoeff (x/b) ∂Q b)=1 ∧ (∫ x,tCoeff (x/b) ∂Q b)= -7/4 := by
  obtain ⟨h2,h4,h6,_⟩ := moments hb
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  constructor
  · unfold crossCoeff
    rw [integral_div,integral_sub i4 i2,h4,h2]
    norm_num
  · unfold tCoeff
    rw [integral_sub (i4.div_const 4) (i6.div_const 6),integral_div,integral_div,h4,h6]
    norm_num

theorem score_integrable_sq {b : ℝ} (hb : 0<b) :
    Integrable (fun x ↦ (uScore (x/b))^2) (Q b) ∧
      Integrable (fun x ↦ (tScore (x/b))^2) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  have i8 : Integrable (fun x ↦ (x/b)^8) (Q b) := even_integrable hb 4
  constructor
  · apply (((integrable_const (1:ℝ)).sub (i2.const_mul 2)).add i4).div_const 4 |>.congr
    exact ae_of_all _ fun x ↦ by
      simp only [Pi.add_apply,Pi.sub_apply,uScore]
      ring
  · apply (((((i8.sub (i6.const_mul 4)).add (i4.const_mul 2)).add (i2.const_mul 4)).add (integrable_const (1:ℝ))).div_const 16).congr
    exact ae_of_all _ fun x ↦ by
      simp only [Pi.add_apply,Pi.sub_apply,tScore]
      ring

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem score_tight {ν : Measure ℝ} (s : IIDSample P ν) {f : ℝ→ℝ}
    (hm : Measurable f) (hi : Integrable (fun x ↦ (f x)^2) ν)
    (hmean : (∫ x,f x ∂ν)=0) : BoundedInProbability P (normalizedScore s f) := by
  let X (i : ℕ) (ω : Ω) := f (s.obs i ω)
  have hmem : MemLp f 2 ν := (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr hi
  have hmem' : MemLp (X 0) 2 P := (s.law 0).memLp_comp hmem
  have hm' : (∫ ω,X 0 ω ∂P)=0 := by
    change (∫ ω,(f ∘ s.obs 0) ω ∂P)=0
    rw [(s.law 0).integral_comp hm.aestronglyMeasurable,hmean]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 Var[X 0;P].toNNReal) := ⟨measurable_id.aemeasurable,Measure.map_id⟩
  have hCLT := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hG hmem'
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hm)) (fun i ↦ (s.identDistrib i 0).comp hm)
  rw [hm'] at hCLT
  apply boundedInProbability_of_limit (Z:=id) (Q:=gaussianReal 0 Var[X 0;P].toNNReal)
  exact hCLT.congr (fun n ↦ ae_of_all _ fun ω ↦ by simp [normalizedScore,X]) (ae_of_all _ fun _ ↦ rfl)

theorem bulk_scores_tight {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    BoundedInProbability P (normalizedScore s (fun x ↦ uScore (x/b))) ∧
    BoundedInProbability P (normalizedScore s (fun x ↦ tScore (x/b))) := by
  obtain ⟨hU,hT⟩ := score_means hb
  obtain ⟨iU,iT⟩ := score_integrable_sq hb
  exact ⟨score_tight s (by unfold uScore; fun_prop) iU hU,
    score_tight s (by unfold tScore; fun_prop) iT hT⟩

noncomputable def uCoord (b : ℝ) (q : TwoPieceStudentRegular.V) := b^2/(q 2)^2-1

theorem bulk_log_eq {b : ℝ} (hb : 0<b) {q : TwoPieceStudentRegular.V} (hq : q∈D)
    (hr : 0<q 2) {x : ℝ} (hx : 0<x) :
    log (density x (sameBulk q))-log (H b x)=bulkLog (uCoord b q) (q 3) (x/b) := by
  have ht : q 3∈Icc (0:ℝ) 1 := ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩
  rw [sameBulk_density hr hx,log_mul (by positivity) (kernel_pos _ _).ne',kernel_eq ht,show H b x=density x (truth b) from (truth_density hb hx).symm]
  have htruth : density x (truth b)=2/b*TwoPieceStudentRegular.kernel 0 (x/b) := by
    simp [density,truth,side,hx,not_lt_of_ge hx.le,hb.ne']
  rw [htruth,log_mul (by positivity) (kernel_pos _ _).ne',kernel_eq (by norm_num : (0:ℝ)∈Icc 0 1)]
  unfold SkewStudentNormalCDF.kernelExt
  rw [log_exp,log_exp]
  simp only [Binet.tRatioExt_zero,zero_mul,Binet.logQuot_zero,add_zero,zero_add,one_mul,mul_one]
  have he : 1+uCoord b q=(b/q 2)^2 := by unfold uCoord; rw [div_pow]; ring
  have hs : (1+uCoord b q)*(x/b)^2=(x/q 2)^2 := by rw [he]; field_simp
  have hlog : log (2/q 2)-log (2/b)=log (1+uCoord b q)/2 := by
    rw [he,log_pow,log_div hb.ne' hr.ne',log_div two_ne_zero hr.ne',log_div two_ne_zero hb.ne']
    ring
  unfold bulkLog
  rw [show (q 3)*(1+uCoord b q)*(x/b)^2=q 3*((1+uCoord b q)*(x/b)^2) by ring,hs]
  rw [show (1+q 3)*(1+uCoord b q)*(x/b)^2=(1+q 3)*((1+uCoord b q)*(x/b)^2) by ring,hs]
  linarith

theorem bulk_lower {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : TwoPieceStudentRegular.V} (hf : globalFit s n ω q)
    (hr : 0<q 2) (hT : q 1+q 2≤100/99*b)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b) :
    -((81/100)*(n:ℝ)*q 0/b)≤∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b) := by
  have hd := mode_nonneg hb s hn ω hobs hr hf
  have hcomp := global_competitive hb s n ω hobs hf
  have hp : 0<∏ i∈Finset.range n,H b (s.obs i ω) := Finset.prod_pos fun i _ ↦ H_pos hb _
  have hprod := hcomp.2
  rw [Finset.prod_div_distrib] at hprod
  have hprod' := (one_le_div hp).mp hprod
  have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<density (s.obs i ω) q := by
    apply lt_of_le_of_ne (density_nonneg hf.1 _)
    intro hz
    have hz' : ∏ j∈Finset.range n,density (s.obs j ω) q=0 := Finset.prod_eq_zero hi hz.symm
    linarith
  have hlog := log_le_log hp hprod'
  rw [log_prod (fun i _ ↦ (H_pos hb _).ne'),log_prod (fun i hi ↦ (hpos i hi).ne')] at hlog
  have hpoint (i : ℕ) (hi : i∈Finset.range n) :
      log (density (s.obs i ω) q)-log (H b (s.obs i ω))≤
        bulkLog (uCoord b q) (q 3) (s.obs i ω/b)+(1+q 3)*q 0*s.obs i ω/(q 2)^2 := by
    have h := contrast_formula hf.1 hr (hobs i) (hpos i hi)
    have h' := bulk_log_eq hb hf.1 hr (hobs i)
    have hg := gain_upper hf.1 hr (hobs i) hd
    have hw := log_nonneg (show 1≤1+q 1/q 2 by linarith [div_nonneg hf.1.1 hr.le])
    have hc := Twopiece2HalfJoint.studentLoss_nonneg hf.1.2.2.2.1 (max (q 0-s.obs i ω) 0/q 1)
    linarith
  have h := Finset.sum_le_sum hpoint
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib] at h
  have he : ∑ i∈Finset.range n,(1+q 3)*q 0*s.obs i ω/(q 2)^2 =
      (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2) := by
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq,← Finset.sum_div,← Finset.mul_sum]
    field_simp [Nat.cast_ne_zero.mpr hn.ne',hr.ne']
  rw [he] at h
  have hB := mul_le_mul_of_nonneg_left hM (mul_nonneg (Nat.cast_nonneg n) hd)
  have hB' : (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2)≤(81/100)*(n:ℝ)*q 0/b := by convert hB using 1 <;> ring
  linarith

noncomputable def env (y : ℝ) := 1+y^4+3*y^6+8*y^8

theorem env_integrable {b : ℝ} (hb : 0<b) : Integrable (fun x ↦ env (x/b)) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  exact (((integrable_const (1:ℝ)).add (even_integrable hb 2)).add ((even_integrable hb 3).const_mul 3)).add ((even_integrable hb 4).const_mul 8)

theorem env_mean {b : ℝ} (hb : 0<b) : (∫ x,env (x/b) ∂Q b)=889 := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  obtain ⟨_,h4,h6,h8⟩ := moments hb
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  have i8 : Integrable (fun x ↦ (x/b)^8) (Q b) := even_integrable hb 4
  unfold env
  have h := integral_add (((integrable_const (1:ℝ)).add i4).add (i6.const_mul 3)) (i8.const_mul 8)
  change (∫ x,1+(x/b)^4+3*(x/b)^6+8*(x/b)^8 ∂Q b)=(∫ x,1+(x/b)^4+3*(x/b)^6 ∂Q b)+∫ x,8*(x/b)^8 ∂Q b at h
  rw [h]
  have h' := integral_add ((integrable_const (1:ℝ)).add i4) (i6.const_mul 3)
  change (∫ x,1+(x/b)^4+3*(x/b)^6 ∂Q b)=(∫ x,1+(x/b)^4 ∂Q b)+∫ x,3*(x/b)^6 ∂Q b at h'
  rw [h',integral_add (integrable_const _) i4,integral_const_mul,integral_const_mul,integral_const,h4,h6,h8]
  norm_num

theorem empirical_near {ν : Measure ℝ} [IsProbabilityMeasure ν] (s : IIDSample P ν)
    {f : ℝ→ℝ} (hm : Measurable f) (hi : Integrable f ν) {e : ℝ} (he : 0<e) :
    Tendsto (fun n ↦ P {ω | ¬|empiricalMean s f n ω-(∫ x,f x ∂ν)|<e}) atTop (𝓝 0) := by
  change Tendsto (fun n ↦ P ({ω | |empiricalMean s f n ω-(∫ x,f x ∂ν)|<e})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    have h : AEMeasurable (empiricalMean s f n) P := by
      unfold empiricalMean
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
    exact nullMeasurableSet_lt (h.sub_const _).norm aemeasurable_const
  · filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
    exact ((hω.sub_const _).abs).eventually (Iio_mem_nhds (by simpa using he))

noncomputable def momentsEvent {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :=
  |empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω-1|<1/100 ∧
    |empiricalMean s (fun x ↦ tCoeff (x/b)) n ω-(-7/4)|<1/100 ∧
    empiricalMean s (fun x ↦ env (x/b)) n ω≤1000

theorem moments_event {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    Tendsto (fun n ↦ P {ω | ¬momentsEvent s n ω}) atTop (𝓝 0) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  have i2 : Integrable (fun x ↦ (x/b)^2) (Q b) := even_integrable hb 1
  have i4 : Integrable (fun x ↦ (x/b)^4) (Q b) := even_integrable hb 2
  have i6 : Integrable (fun x ↦ (x/b)^6) (Q b) := even_integrable hb 3
  obtain ⟨hC,hT⟩ := coeff_means hb
  have h1 := empirical_near s (f:=fun x ↦ crossCoeff (x/b)) (by unfold crossCoeff; fun_prop) ((i4.sub i2).div_const 2) (e:=1/100) (by norm_num)
  have h2 := empirical_near s (f:=fun x ↦ tCoeff (x/b)) (by unfold tCoeff; fun_prop) ((i4.div_const 4).sub (i6.div_const 6)) (e:=1/100) (by norm_num)
  have h3 := empirical_near s (f:=fun x ↦ env (x/b)) (by unfold env; fun_prop) (env_integrable hb) (e:=100) (by norm_num)
  rw [hC] at h1
  rw [hT] at h2
  rw [env_mean hb] at h3
  have ht := (h1.add h2).add h3
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa only [add_zero,bot_eq_zero] using ht) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  let A := {ω | ¬|empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω-1|<1/100}
  let B := {ω | ¬|empiricalMean s (fun x ↦ tCoeff (x/b)) n ω-(-7/4)|<1/100}
  let C := {ω | ¬|empiricalMean s (fun x ↦ env (x/b)) n ω-889|<100}
  have hsub : {ω | ¬momentsEvent s n ω}⊆(A∪B)∪C := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,A,B,C,mem_setOf_eq,not_not] at hbad
    apply hω
    refine ⟨hbad.1.1,?_,?_⟩
    · exact hbad.1.2
    · linarith [(abs_lt.mp hbad.2).2]
  change P {ω | ¬momentsEvent s n ω}≤P A+P B+P C
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

theorem poly_quadratic {u t c d : ℝ} (ht : 0≤t)
    (hc : |c-1|<1/100) (hd : |d+7/4|<1/100) :
    -u^2/4+u*t*c+t^2*d≤-(1/24)*(u^2+t^2) := by
  have h0 : -u^2/4+u*t-7/4*t^2≤-(1/16)*(u^2+t^2) := by
    nlinarith [sq_nonneg (u-3*t),sq_nonneg (u-2*t)]
  have h1 : u*t*(c-1)≤(u^2+t^2)/200 := by
    calc
      _ ≤ |u*t*(c-1)| := le_abs_self _
      _ = |u| *t*|c-1| := by rw [abs_mul (u*t) (c-1),abs_mul u t,abs_of_nonneg ht]
      _ ≤ |u| *t*(1/100) := mul_le_mul_of_nonneg_left hc.le (by positivity)
      _ ≤ _ := by nlinarith [sq_nonneg (|u|-t),sq_abs u]
  have h2 : t^2*(d+7/4)≤t^2/100 := by
    have hh := mul_le_mul_of_nonneg_left (abs_lt.mp hd).2.le (sq_nonneg t)
    nlinarith
  nlinarith [sq_nonneg u,sq_nonneg t]

theorem sum_polynomial {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω) (u t : ℝ) :
    (∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))=
    u*(∑ i∈Finset.range n,uScore (s.obs i ω/b))+
      t*(∑ i∈Finset.range n,tScore (s.obs i ω/b))+
      (n:ℝ)*(-u^2/4+u*t*empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω+
        t^2*empiricalMean s (fun x ↦ tCoeff (x/b)) n ω) := by
  unfold polynomial empiricalMean
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul,smul_eq_mul,← Finset.mul_sum]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  ring

theorem bulk_upper {b : ℝ} (s : IIDSample P (Q b)) :
    ∃ δ>0,δ≤1/2 ∧ ∀ {n : ℕ},0<n→∀ (ω : Ω) (u t : ℝ),
      |u|<δ → t∈Icc (0:ℝ) δ → momentsEvent s n ω →
      (∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b))≤
        u*(∑ i∈Finset.range n,uScore (s.obs i ω/b))+
        t*(∑ i∈Finset.range n,tScore (s.obs i ω/b))-
        (1/32)*(n:ℝ)*(u^2+t^2) := by
  obtain ⟨δ,hδ,hδ1,hrem⟩ := bulk_remainder (ε:=1/100000) (by norm_num)
  refine ⟨δ,hδ,hδ1,fun {n} hn ω u t hu ht hE ↦ ?_⟩
  have hpoly := poly_quadratic (u:=u) ht.1 hE.1 (by
    have h := hE.2.1
    rwa [show ∀ x : ℝ,x-(-7/4)=x+7/4 by intro x; ring] at h)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hR : (∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b))≤
      (∑ i∈Finset.range n,polynomial u t (s.obs i ω/b))+
      (1/100000:ℝ)*(u^2+t^2)*(∑ i∈Finset.range n,env (s.obs i ω/b)) := by
    have h := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦
      (le_abs_self (bulkLog u t (s.obs i ω/b)-polynomial u t (s.obs i ω/b))).trans (hrem u t _ hu ht)
    simp only [Finset.sum_sub_distrib,← Finset.mul_sum] at h
    unfold env
    linarith
  have he : (∑ i∈Finset.range n,env (s.obs i ω/b))=
      (n:ℝ)*empiricalMean s (fun x ↦ env (x/b)) n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul]
    field_simp [hn'.ne']
  rw [he,sum_polynomial s hn] at hR
  have hQ := mul_le_mul_of_nonneg_left hpoly hn'.le
  have hEnv := mul_le_mul_of_nonneg_left hE.2.2 (show 0≤(1/100000:ℝ)*(u^2+t^2)*(n:ℝ) by positivity)
  have hEnv' : (1/100000:ℝ)*(u^2+t^2)*((n:ℝ)*empiricalMean s (fun x ↦ env (x/b)) n ω)≤
      (1/100)*(n:ℝ)*(u^2+t^2) := by convert hEnv using 1 <;> ring
  have hQ' : (n:ℝ)*(-u^2/4+u*t*empiricalMean s (fun x ↦ crossCoeff (x/b)) n ω+
        t^2*empiricalMean s (fun x ↦ tCoeff (x/b)) n ω)≤ -(1/24)*(n:ℝ)*(u^2+t^2) := by
    convert hQ using 1 <;> ring
  have hnon : 0≤(n:ℝ)*(u^2+t^2) := by positivity
  linarith only [hR,hEnv',hQ',hnon]

theorem scaled_score_eq {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (f : ℝ→ℝ) :
    ∑ i∈Finset.range n,f (s.obs i ω)=sqrt n*normalizedScore s f n ω := by
  unfold normalizedScore
  simp only [smul_eq_mul]
  rw [← mul_assoc,mul_inv_cancel₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn)).ne',one_mul]

/-- A deterministic quadratic coercivity bound with the edge gain
controlled by the actual n-rate. -/
theorem coercive {X Y U T B : ℝ} (hB : 0≤B)
    (hX : |X|≤B) (hY : |Y|≤B)
    (h : -(B:ℝ)≤U*X+T*Y-(1/32)*(U^2+T^2)) :
    max |U| |T|≤128*(B+1) := by
  let M := max |U| |T|
  have hm : 0≤M := (abs_nonneg U).trans (le_max_left _ _)
  have hu : |U|≤M := le_max_left _ _
  have ht : |T|≤M := le_max_right _ _
  have hU : U*X≤M*B := by
    calc
      _ ≤ |U*X| := le_abs_self _
      _ = |U| *|X| := abs_mul _ _
      _ ≤ _ := mul_le_mul hu hX (abs_nonneg _) hm
  have hT : T*Y≤M*B := by
    calc
      _ ≤ |T*Y| := le_abs_self _
      _ = |T| *|Y| := abs_mul _ _
      _ ≤ _ := mul_le_mul ht hY (abs_nonneg _) hm
  have hsq : M^2≤U^2+T^2 := by
    dsimp [M]
    rcases le_total |U| |T| with hh|hh
    · rw [max_eq_right hh,sq_abs]; nlinarith [sq_nonneg U]
    · rw [max_eq_left hh,sq_abs]; nlinarith [sq_nonneg T]
  change M≤128*(B+1)
  by_contra! hm'
  have hM : 0<M := (by linarith : 0<128*(B+1)).trans hm'
  have hM' : 1<M := by linarith
  have hbig := mul_lt_mul_of_pos_left hm' hM
  have hsmall : B≤M*B := le_mul_of_one_le_left hB hM'.le
  nlinarith only [h,hU,hT,hsq,hbig,hsmall,hM,hB,mul_nonneg hm hB]

theorem bulk_ball {b δ : ℝ} (hb : 0<b) (hδ : 0<δ) :
    ∃ r>0,∀ q : TwoPieceStudentRegular.V,dist q (truth b)<r →
      0<q 2 ∧ q 1+q 2≤100/99*b ∧
      (1+q 3)*(4/5*b)/(q 2)^2≤(81/100)/b ∧ |uCoord b q|<δ ∧ q 3<δ := by
  obtain ⟨r,hr,hr'⟩ := local_ball hb (δ:=1) (by norm_num)
  have hc (i : Fin 4) : Continuous (fun q : TwoPieceStudentRegular.V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hu : ContinuousAt (uCoord b) (truth b) := by
    unfold uCoord
    exact (continuousAt_const.div ((hc 2).continuousAt.pow 2) (pow_ne_zero _ hb.ne')).sub_const _
  have hz : uCoord b (truth b)=0 := by simp [uCoord,truth,hb.ne']
  have he := hu.abs.eventually (Iio_mem_nhds (show |uCoord b (truth b)|<δ by rw [hz,abs_zero]; exact hδ))
  have ht := (hc 3).continuousAt.eventually (Iio_mem_nhds (show (truth b) 3<δ from hδ))
  obtain ⟨e,he',hE⟩ := Metric.mem_nhds_iff.mp (he.and ht)
  refine ⟨min r e,lt_min hr he',fun q hq ↦ ?_⟩
  obtain ⟨ha,hb',_,hc',_⟩ := hr' q (hq.trans_le (min_le_left _ _))
  obtain ⟨hd',he''⟩ := hE (hq.trans_le (min_le_right _ _))
  exact ⟨ha,hb',hc',hd',he''⟩

/-- The all-free SSTD estimator has the full two-rate localization:
n-rate for the inward mode and vanishing width, sqrt-n for the
surviving width coordinate and inverse degrees of freedom. -/
theorem global_bulk_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω TwoPieceStudentRegular.V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦ (sqrt n*uCoord b (m.estimate n ω),sqrt n*(m.estimate n ω) 3)) := by
  obtain ⟨δ,hδ,hδ1,hup⟩ := bulk_upper s
  obtain ⟨r,hr,hball⟩ := bulk_ball hb hδ
  have hloc := global_consistent hb s m hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | dist (m.estimate n ω) (truth b)<r}
  let J (n : ℕ) := {ω | empiricalMean s id n ω<4/5*b}
  let F (n : ℕ) := {ω | ¬globalFit s n ω (m.estimate n ω)}
  let E := {ω | ∀ i,0<s.obs i ω}
  let M (n : ℕ) := {ω | ¬momentsEvent s n ω}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    change Tendsto (fun n ↦ P {ω | ¬dist (m.estimate n ω) (truth b)<r}) atTop (𝓝 0)
    simpa only [not_lt] using hloc r hr
  have hb' : 0<sqrt 2*b := by positivity
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    have h := HalfNormalProfileRate.mean_upper_event hb' s (e:=4/5*b-HalfNormalProfileRate.m (sqrt 2*b))
      (sub_pos.mpr (mean_bounds hb))
    have he : HalfNormalProfileRate.m (sqrt 2*b)+(4/5*b-HalfNormalProfileRate.m (sqrt 2*b))=4/5*b := by ring
    rwa [he] at h
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hf
  have hE : P Eᶜ=0 := ae_iff.mp (positive_sample s)
  have hMom : Tendsto (fun n ↦ P (M n)) atTop (𝓝 0) := moments_event hb s
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P (M n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (((hG.add hJ).add hF).add hMom)
  let X := normalizedScore s (fun x ↦ uScore (x/b))
  let Y := normalizedScore s (fun x ↦ tScore (x/b))
  let Z (n : ℕ) (ω : Ω) := ((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1)
  obtain ⟨hX,hY⟩ := bulk_scores_tight hb s
  have hZ := global_edge_rate hb s m hf
  have htight : BoundedInProbability P (fun n ω ↦ (Z n ω,X n ω,Y n ω)) :=
    HalfNormalMLE.tight_prod _ _ hZ (HalfNormalMLE.tight_prod _ _ hX hY)
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have heη : e+e≤η := by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _
  obtain ⟨B,hB,hBt⟩ := htight e he
  let B' := (1+(81/100)/b)*B
  have hB' : 0≤B' := by dsimp [B']; positivity
  refine ⟨128*(B'+1),by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Iio_mem_nhds he),hBt] with n hn hnG hnB
  let Bad := {ω | B<‖(Z n ω,X n ω,Y n ω)‖}
  have hsub : {ω | 128*(B'+1)<‖(sqrt n*uCoord b (m.estimate n ω),sqrt n*(m.estimate n ω) 3)‖}⊆
      ((((G n)ᶜ∪(J n)ᶜ)∪F n)∪M n)∪Eᶜ∪Bad := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    obtain ⟨⟨⟨⟨⟨hg,hj⟩,hfit⟩,hMom'⟩,hobs⟩,hnot⟩ := hbad
    let q := m.estimate n ω
    have hf' : globalFit s n ω q := by simpa [F,q] using hfit
    have hme : momentsEvent s n ω := by simpa [M] using hMom'
    obtain ⟨hr',hT,hcoef,hu,ht'⟩ := hball q hg
    have hcoef' : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b := by
      apply le_trans _ hcoef
      gcongr
      · linarith [hf'.1.2.2.2.1]
      · exact (show empiricalMean s id n ω<4/5*b from hj).le
    have hlo := bulk_lower hb s hn ω hobs hf' hr' hT hcoef'
    have hhi := hup hn ω (uCoord b q) (q 3) hu ⟨hf'.1.2.2.2.1,ht'.le⟩ hme
    have hnorm : ‖(Z n ω,X n ω,Y n ω)‖≤B := not_lt.mp hnot
    rw [Prod.norm_def,Prod.norm_def,Prod.norm_def,max_le_iff,max_le_iff,max_le_iff] at hnorm
    have hd := mode_nonneg hb s hn ω hobs hr' hf'
    have hdB : (n:ℝ)*q 0≤B := by
      have h := hnorm.1.1
      change ‖(n:ℝ)*q 0‖≤B at h
      simpa [Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg n) hd)] using h
    have hXB : |X n ω|≤B' := (by simpa [Real.norm_eq_abs] using hnorm.2.1 : |X n ω|≤B).trans (by
      dsimp [B']; nlinarith [mul_nonneg (div_nonneg (by norm_num : (0:ℝ)≤81/100) hb.le) hB])
    have hYB : |Y n ω|≤B' := (by simpa [Real.norm_eq_abs] using hnorm.2.2 : |Y n ω|≤B).trans (by
      dsimp [B']; nlinarith [mul_nonneg (div_nonneg (by norm_num : (0:ℝ)≤81/100) hb.le) hB])
    have hdB' : (81/100)*(n:ℝ)*q 0/b≤B' := by
      have hh := mul_le_mul_of_nonneg_left hdB (show 0≤(81/100:ℝ)/b by positivity)
      dsimp [B']
      ring_nf at hh ⊢
      linarith
    rw [scaled_score_eq s hn ω (fun x ↦ uScore (x/b)),scaled_score_eq s hn ω (fun x ↦ tScore (x/b))] at hhi
    have hsq : (sqrt n*uCoord b q)^2+(sqrt n*q 3)^2=(n:ℝ)*((uCoord b q)^2+(q 3)^2) := by
      rw [mul_pow,mul_pow,sq_sqrt (Nat.cast_nonneg n)]
      ring
    have hquad : -B'≤(sqrt n*uCoord b q)*X n ω+(sqrt n*q 3)*Y n ω-
        (1/32)*((sqrt n*uCoord b q)^2+(sqrt n*q 3)^2) := by
      rw [hsq]
      have ht := hlo.trans hhi
      dsimp [X,Y]
      ring_nf at ht hdB' ⊢
      linarith
    have hco := coercive hB' hXB hYB hquad
    change 128*(B'+1)<‖(sqrt n*uCoord b q,sqrt n*q 3)‖ at hω
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hω
    exact not_lt_of_ge hco hω
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P (M n)+P Eᶜ+P Bad := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left
            ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)) _)
    _ < e+e := by
      rw [hE,add_zero]
      exact ENNReal.add_lt_add hnG hnB
    _ ≤ η := heη

end Sample
#print axioms global_bulk_rate
#print axioms bulk_remainder
#print axioms bulk_scores_tight
end Asymptotics.HalfStudentNormalBulk
end
