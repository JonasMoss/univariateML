module

public import Asymptotics.Families.GenGammaJets
public import Asymptotics.Families.GenGammaBlockWald
import all Asymptotics.Families.GenGamma
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Probability.Moments.IntegrableExpMul

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ContDiff

namespace Asymptotics.GenGamma

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

structure BoxBounds (A : ℝ) (q : Parameter) : Prop where
  scale_pos : q ∈ domain
  location : |q 0| ≤ A
  scale : q 1 ≤ A
  inv_scale : (q 1)⁻¹ ≤ A
  shape : |q 2| ≤ A
  peak₁ : |deriv peak (q 2)| ≤ A
  peak₂ : |deriv (deriv peak) (q 2)| ≤ A

theorem exists_box {p : Parameter} (hp : p ∈ domain) :
    ∃ r > 0, ∃ A ≥ 1, ∀ q ∈ Metric.closedBall p r, BoxBounds A q ∧
      (p 2 ≠ 0 → 0 < p 2*q 2) := by
  let r := min (p 1/2) (if p 2=0 then p 1/2 else |p 2|/2)
  have hs : 0 < p 1 := hp
  have hr : 0 < r := by
    dsimp [r]; split <;> simp_all [lt_min_iff,abs_pos]
  have hsub : Metric.closedBall p r ⊆ domain := by
    intro q hq
    have hd := Metric.mem_closedBall.mp hq
    rw [dist_eq_norm] at hd
    have h := (PiLp.norm_apply_le (q-p) 1).trans (hd.trans (min_le_left _ _))
    change |q 1-p 1| ≤ p 1/2 at h
    have h' := abs_le.mp h
    change 0 < q 1
    linarith
  let F (q : Parameter) := 1+|q 0|+q 1+ (q 1)⁻¹+|q 2|+
      |deriv peak (q 2)|+|deriv (deriv peak) (q 2)|
  have hc1 : Continuous (deriv peak) :=
    ((show ContDiff ℝ (1+1) peak from peak_contDiff).deriv').continuous
  have hc2 : Continuous (deriv (deriv peak)) :=
    ((show ContDiff ℝ (0+1) (deriv peak) from
      (show ContDiff ℝ (1+1) peak from peak_contDiff).deriv').deriv').continuous
  have hF : ContinuousOn F (Metric.closedBall p r) := by
    have h0 : ContinuousOn (fun q : Parameter ↦ q 0) (Metric.closedBall p r) := (pr 0).continuous.continuousOn
    have h1 : ContinuousOn (fun q : Parameter ↦ q 1) (Metric.closedBall p r) := (pr 1).continuous.continuousOn
    have h2 : ContinuousOn (fun q : Parameter ↦ q 2) (Metric.closedBall p r) := (pr 2).continuous.continuousOn
    have hinv := h1.inv₀ (fun q hq ↦ (show 0 < q 1 from hsub hq).ne')
    exact (((((continuousOn_const.add h0.abs).add h1).add hinv).add h2.abs).add
      (hc1.continuousOn.comp h2 (fun _ _ ↦ mem_univ _)).abs).add
      (hc2.continuousOn.comp h2 (fun _ _ ↦ mem_univ _)).abs
  obtain ⟨B,hB⟩ := (isCompact_closedBall p r).bddAbove_image hF
  refine ⟨r,hr,max 1 B,le_max_left _ _,fun q hq ↦ ?_⟩
  have h := (hB ⟨q,hq,rfl⟩).trans (le_max_right 1 B)
  have hq0 : 0 < q 1 := hsub hq
  have hi : 0 ≤ (q 1)⁻¹ := by positivity
  dsimp [F] at h
  refine ⟨⟨hsub hq,?_,?_,?_,?_,?_,?_⟩,?_⟩
  all_goals try linarith [abs_nonneg (q 0),abs_nonneg (q 2),abs_nonneg (deriv peak (q 2)),abs_nonneg (deriv (deriv peak) (q 2))]
  intro hp2
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have hh := (PiLp.norm_apply_le (q-p) 2).trans hd
  have hr' : r ≤ |p 2|/2 := by dsimp [r]; rw [if_neg hp2]; exact min_le_right _ _
  have hh := abs_le.mp (show |q 2-p 2| ≤ |p 2|/2 from hh.trans hr')
  rcases lt_or_gt_of_ne hp2 with ht|ht
  · have hq2 : q 2 < 0 := by rw [abs_of_neg ht] at hh; linarith
    exact mul_pos_of_neg_of_neg ht hq2
  · have hq2 : 0 < q 2 := by rw [abs_of_pos ht] at hh; linarith
    exact mul_pos ht hq2

theorem radius_linear {A : ℝ} (hA : 1 ≤ A) (y : ℝ) :
    jetRadius A y ≤ (1+A^2+4*A*(1+A)*A^2)*(1+|y|) := by
  have hA0 : 0 ≤ A := by linarith
  unfold jetRadius
  have h : |y|+A ≤ (1+A)*(1+|y|) := by
    nlinarith [mul_nonneg hA0 (abs_nonneg y)]
  have hh := mul_le_mul_of_nonneg_right h (show 0 ≤ 4*A*A^2 by positivity)
  nlinarith [mul_nonneg (show 0 ≤ 1+A^2 by positivity) (abs_nonneg y)]

private theorem normal_exp_y {p : Parameter} (hp : p ∈ domain) (hq : p 2=0) (t : ℝ) :
    Integrable (fun y ↦ exp (t*y)) (law p) := by
  have hm : AEStronglyMeasurable (fun z : ℝ ↦ exp ((t*p 1)*z))
      ((law p).map (standardized p)) := by fun_prop
  have hs : AEMeasurable (standardized p) (law p) := by unfold standardized; fun_prop
  have h : Integrable ((fun z : ℝ ↦ exp ((t*p 1)*z)) ∘ standardized p) (law p) := by
    rw [← integrable_map_measure hm hs,normal_standardize hp hq]
    exact integrable_exp_mul_gaussianReal _
  have he := h.const_mul (exp (t*p 0))
  apply he.congr
  exact ae_of_all _ fun y ↦ by
    change exp (t*p 0)*exp (t*p 1*((y-p 0)/p 1)) = exp (t*y)
    rw [← exp_add]
    congr 1
    have hs0 : 0 < p 1 := hp
    field_simp
    ring

private theorem nonzero_exp_y {p : Parameter} (hp : p ∈ domain) (hq : p 2≠0)
    (t : ℝ) (ht : 0 < 1/(p 2)^2+t*p 1/p 2) :
    Integrable (fun y ↦ exp (t*y)) (law p) := by
  have h := (integrable_exp_residual hp hq ht).const_mul (exp (t*p 0))
  apply h.congr
  exact ae_of_all _ fun y ↦ by
    change exp (t*p 0)*exp ((t*p 1/p 2)*logGammaResidual p y) = _
    rw [← exp_add]
    congr 1
    unfold logGammaResidual
    have hs : 0 < p 1 := hp
    field_simp
    ring

theorem moment_interior {p : Parameter} (hp : p ∈ domain) (t : ℝ)
    (ht : 0 ≤ t*p 2) : t ∈ _root_.interior (integrableExpSet (fun y : ℝ ↦ y) (law p)) := by
  by_cases hq : p 2=0
  · have h : integrableExpSet (fun y : ℝ ↦ y) (law p) = univ := by
      ext u
      simp only [mem_univ,iff_true]
      exact normal_exp_y hp hq u
    rw [h,interior_univ]
    exact mem_univ _
  · apply interior_mono (s := {u | 0 < 1/(p 2)^2+u*p 1/p 2})
    · intro u hu
      exact nonzero_exp_y hp hq u hu
    · have ho : IsOpen {u : ℝ | 0 < 1/(p 2)^2+u*p 1/p 2} := isOpen_lt continuous_const (by fun_prop)
      rw [ho.interior_eq]
      have hs : 0 < p 1 := hp
      have hh : 0 ≤ t*p 1/p 2 := by
        rw [show t*p 1/p 2=(t*p 2)*p 1/(p 2)^2 by field_simp]
        positivity
      exact add_pos_of_pos_of_nonneg (one_div_pos.mpr (sq_pos_of_ne_zero hq)) hh

theorem poly_exp_integrable {p : Parameter} (hp : p ∈ domain) {t : ℝ}
    (ht : 0 ≤ t*p 2) (k : ℕ) :
    Integrable (fun y ↦ (1+|y|)^k*exp (t*y)) (law p) := by
  have h := integrable_pow_mul_exp_of_mem_interior_integrableExpSet (moment_interior hp t ht) k
  have h_abs : Integrable (fun y : ℝ ↦ |y|^k*exp (t*y)) (law p) := by
    apply h.norm.congr
    exact ae_of_all _ fun y ↦ by dsimp; rw [abs_mul,abs_pow,abs_of_pos (exp_pos _)]
  have h0 := integrable_pow_mul_exp_of_mem_interior_integrableExpSet (moment_interior hp t ht) 0
  have h0' : Integrable (fun y : ℝ ↦ exp (t*y)) (law p) := by simpa using h0
  apply ((h_abs.add h0').const_mul (2^k:ℝ)).mono'
  · exact (show Continuous (fun y : ℝ ↦ (1+|y|)^k*exp (t*y)) from by fun_prop).aestronglyMeasurable
  · exact ae_of_all _ fun y ↦ by
      rw [Real.norm_of_nonneg (by positivity)]
      change (1+|y|)^k*exp (t*y) ≤ 2^k*(|y|^k*exp (t*y)+exp (t*y))
      have h1 : 1+|y| ≤ 2*max 1 |y| := by linarith [le_max_left (1:ℝ) |y|,le_max_right (1:ℝ) |y|]
      have h2 := pow_le_pow_left₀ (by positivity : 0 ≤ 1+|y|) h1 k
      rw [mul_pow] at h2
      have h3 : (max 1 |y|)^k ≤ 1+|y|^k := by
        rcases le_total |y| 1 with hh|hh
        · rw [max_eq_left hh,one_pow]; linarith [pow_nonneg (abs_nonneg y) k]
        · rw [max_eq_right hh]; linarith
      have h4 := mul_le_mul_of_nonneg_left h3 (by positivity : 0 ≤ (2:ℝ)^k)
      calc
        _ ≤ (2^k*(1+|y|^k))*exp (t*y) := mul_le_mul_of_nonneg_right (h2.trans h4) (exp_pos _).le
        _ = _ := by ring

noncomputable def signedUpper (p : Parameter) (A y : ℝ) : ℝ :=
  exp (A^3)*(1+(if 0 ≤ p 2 then exp (A^2*y) else 0)+
    (if p 2 ≤ 0 then exp (-A^2*y) else 0))

theorem signedUpper_integrable {p : Parameter} (hp : p ∈ domain) (A : ℝ) (k : ℕ) :
    Integrable (fun y ↦ (1+|y|)^k*signedUpper p A y) (law p) := by
  have h0 : Integrable (fun y : ℝ ↦ (1+|y|)^k) (law p) := by
    simpa using poly_exp_integrable hp (t := 0) (by simp) k
  have h1 : Integrable (fun y : ℝ ↦ (1+|y|)^k*(if 0 ≤ p 2 then exp (A^2*y) else 0)) (law p) := by
    split
    · exact poly_exp_integrable hp (mul_nonneg (sq_nonneg _) ‹0 ≤ p 2›) k
    · simpa using (integrable_zero _ _ _ : Integrable (fun _ : ℝ ↦ (0:ℝ)) (law p))
  have h2 : Integrable (fun y : ℝ ↦ (1+|y|)^k*(if p 2 ≤ 0 then exp (-A^2*y) else 0)) (law p) := by
    split
    · exact poly_exp_integrable hp (mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr (sq_nonneg _)) ‹p 2 ≤ 0›) k
    · simpa using (integrable_zero _ _ _ : Integrable (fun _ : ℝ ↦ (0:ℝ)) (law p))
  apply (((h0.add h1).add h2).const_mul (exp (A^3))).congr
  exact ae_of_all _ fun y ↦ by simp only [signedUpper,Pi.add_apply]; ring

theorem defect_signed_bound {p q : Parameter} {A : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q)
    (hsign : p 2 ≠ 0 → 0 < p 2*q 2) (y : ℝ) :
    1 ≤ signedUpper p A y ∧ expDefect (q 2*((y-q 0)/q 1)) ≤ signedUpper p A y := by
  have hA0 : 0 ≤ A := by linarith
  have hs : 0 < q 1 := hb.scale_pos
  let a := q 2/q 1
  have ha : |a| ≤ A^2 := by
    dsimp [a]
    rw [div_eq_mul_inv,abs_mul,abs_of_nonneg (inv_nonneg.mpr hs.le)]
    exact (mul_le_mul hb.shape hb.inv_scale (by positivity) hA0).trans_eq (by ring)
  have hm : -a*q 0 ≤ A^3 := by
    have h := mul_le_mul ha hb.location (abs_nonneg _) (sq_nonneg A)
    rw [show A^2*A=A^3 by ring] at h
    calc
      -a*q 0 = -(a*q 0) := by ring
      _ ≤ |a*q 0| := neg_le_abs _
      _ ≤ _ := by rwa [abs_mul]
  have hbase : exp (max 0 (a*y)) ≤
      1+(if 0 ≤ p 2 then exp (A^2*y) else 0)+(if p 2 ≤ 0 then exp (-A^2*y) else 0) := by
    have hpos : 0 ≤ (if 0 ≤ p 2 then exp (A^2*y) else 0) := by split <;> positivity
    have hneg : 0 ≤ (if p 2 ≤ 0 then exp (-A^2*y) else 0) := by split <;> positivity
    by_cases hy : 0 ≤ a*y
    · rw [max_eq_right hy]
      by_cases ha0 : 0 ≤ a
      · by_cases hy0 : 0 ≤ y
        · have hp0 : 0 ≤ p 2 := by
            by_contra! h
            have hq := hsign h.ne
            have haq : 0 ≤ q 2 := by have hh := (le_div_iff₀ hs).mp ha0; simpa using hh
            nlinarith [mul_nonpos_of_nonpos_of_nonneg h.le haq]
          have hh := exp_le_exp.mpr (mul_le_mul_of_nonneg_right ((le_abs_self a).trans ha) hy0)
          rw [if_pos hp0]
          linarith
        · have hh : a*y=0 := le_antisymm (mul_nonpos_of_nonneg_of_nonpos ha0 (le_of_not_ge hy0)) hy
          rw [hh,exp_zero]
          linarith
      · have ha0' : a ≤ 0 := le_of_not_ge ha0
        by_cases hy0 : y ≤ 0
        · have hp0 : p 2 ≤ 0 := by
            by_contra! h
            have hq := hsign h.ne'
            have haq : q 2 ≤ 0 := by
              have hh := (div_le_iff₀ hs).mp ha0'; simpa using hh
            nlinarith [mul_nonpos_of_nonneg_of_nonpos h.le haq]
          have hh := exp_le_exp.mpr (mul_le_mul_of_nonpos_right
            (show -A^2 ≤ a by linarith [neg_abs_le a]) hy0)
          rw [if_pos hp0]
          linarith
        · have hh : a*y=0 := le_antisymm (mul_nonpos_of_nonpos_of_nonneg ha0' (le_of_not_ge hy0)) hy
          rw [hh,exp_zero]
          linarith
    · rw [max_eq_left (le_of_not_ge hy),exp_zero]
      linarith
  have hC : 1 ≤ exp (A^3) := one_le_exp (by positivity)
  have hprod : 1 ≤ signedUpper p A y := by
    unfold signedUpper
    have hh : 1 ≤ 1+(if 0 ≤ p 2 then exp (A^2*y) else 0)+(if p 2 ≤ 0 then exp (-A^2*y) else 0) :=
      (one_le_exp (le_max_left _ _)).trans hbase
    simpa using mul_le_mul hC hh (by norm_num : 0 ≤ (1:ℝ)) (exp_pos _).le
  have he : q 2*((y-q 0)/q 1) = a*y-a*q 0 := by dsimp [a]; ring
  have hmax : max 0 (a*y-a*q 0) ≤ A^3+max 0 (a*y) := by
    apply max_le <;> linarith [le_max_left (0:ℝ) (a*y),le_max_right (0:ℝ) (a*y),pow_nonneg hA0 3]
  refine ⟨hprod,?_⟩
  rw [he]
  calc
    _ ≤ exp (max 0 (a*y-a*q 0)) := (defect_bounds _).2.2.2.2.2
    _ ≤ exp (A^3+max 0 (a*y)) := exp_le_exp.mpr hmax
    _ ≤ signedUpper p A y := by
      rw [exp_add,signedUpper]
      exact mul_le_mul_of_nonneg_left hbase (exp_pos _).le

noncomputable def radiusConstant (A : ℝ) := 1+A^2+4*A*(1+A)*A^2

theorem radiusConstant_pos {A : ℝ} (hA : 1 ≤ A) : 1 ≤ radiusConstant A := by
  have hA0 : 0 ≤ A := by linarith
  unfold radiusConstant
  have h : 0 ≤ 4*A*(1+A)*A^2 := by positivity
  linarith [sq_nonneg A]

theorem bounded_jets {A D : ℝ} (hA : 1 ≤ A) {q : Parameter} (hb : BoxBounds A q) (y : ℝ)
    (hD : 1 ≤ D) (hB : expDefect (q 2*((y-q 0)/q 1)) ≤ D) :
    ‖score y q‖ ≤ (300*(radiusConstant A)^6)*(1+|y|)^6*D ∧
    ‖hessian y q‖ ≤ (300*(radiusConstant A)^6)*(1+|y|)^6*D := by
  have h := score_hessian_bound hb.scale_pos y hA hb.location hb.shape hb.inv_scale hb.peak₁ hb.peak₂ hD hB
  have hR : 0 ≤ jetRadius A y := by
    unfold jetRadius
    have hA0 : 0 ≤ A := by linarith
    positivity
  have hR' := pow_le_pow_left₀ hR (radius_linear hA y) 6
  have hD0 : 0 ≤ D := by linarith
  have ht := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hR' (by norm_num : 0 ≤ (300:ℝ))) hD0
  rw [mul_pow] at ht
  have he : 300*((1+A^2+4*A*(1+A)*A^2)^6*(1+|y|)^6)*D =
      300*(radiusConstant A)^6*(1+|y|)^6*D := by unfold radiusConstant; ring
  rw [he] at ht
  exact ⟨h.1.trans ht,h.2.trans ht⟩

theorem localLikelihood_exists {p : Parameter} (hp : p ∈ domain) :
    Nonempty (LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian) := by
  obtain ⟨r,hr,A,hA,hbox⟩ := exists_box hp
  let hsub : Metric.closedBall p r ⊆ domain := fun q hq ↦ (hbox q hq).1.scale_pos
  let E (y : ℝ) := (300*(radiusConstant A)^6)*((1+|y|)^6*signedUpper p A y)
  have hi : Integrable E (law p) := (signedUpper_integrable hp A 6).const_mul _
  refine ⟨⟨r,hr,hsub,fun y q hq ↦ hasFDerivAt_logDensity (hsub hq) y,
    fun y q hq ↦ score_deriv (hsub hq) y,fun y ↦ (hessian_continuousOn y).mono hsub,
    fun q hq ↦ (hessian_continuous_data (hsub hq)).measurable,E,hi,?_⟩⟩
  intro y q hq
  obtain ⟨hb,hsign⟩ := hbox q hq
  obtain ⟨hD,hB⟩ := defect_signed_bound hA hb hsign y
  exact (bounded_jets hA hb y hD hB).2.trans_eq (by dsimp [E]; ring)

noncomputable def localLoss (q : Parameter) (y : ℝ) : ℝ :=
  ((y-q 0)/q 1)^2*expDefect (q 2*((y-q 0)/q 1))

theorem localLoss_nonneg (q : Parameter) (y : ℝ) : 0 ≤ localLoss q y :=
  mul_nonneg (sq_nonneg _) (defect_bounds _).1

theorem localLoss_eq (q : Parameter) (y : ℝ) :
    localLoss q y = regularLoss (q 2) ((y-q 0)/q 1) := by
  unfold localLoss regularLoss
  by_cases hq : q 2=0
  · rw [hq,ite_eq_left rfl,zero_mul,expDefect_zero]
    ring
  · rw [ite_eq_right hq,← expDefect_identity]
    field_simp [hq]

theorem defect_loss_bound {q : Parameter} {A : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q) (y : ℝ) :
    expDefect (q 2*((y-q 0)/q 1)) ≤ (1+exp A)*(1+localLoss q y) := by
  let z := (y-q 0)/q 1
  let w := q 2*z
  have hL := localLoss_nonneg q y
  have hB := defect_bounds w
  have hA0 : 0 ≤ A := by linarith
  have hE : 1 ≤ 1+exp A := by linarith [exp_pos A]
  by_cases hz : 1 ≤ |z|
  · have hz2 : 1 ≤ z^2 := by rw [← sq_abs]; nlinarith [abs_nonneg z]
    have hh : expDefect w ≤ localLoss q y := by
      change expDefect w ≤ z^2*expDefect w
      nlinarith [mul_nonneg (sub_nonneg.mpr hz2) hB.1]
    exact hh.trans (by nlinarith [mul_nonneg (exp_pos A).le hL])
  · have hw : |w| ≤ A := by
      dsimp [w]
      rw [abs_mul]
      exact (mul_le_mul hb.shape (le_of_not_ge hz) (abs_nonneg _) hA0).trans_eq (mul_one _)
    have hw' : max 0 w ≤ A := max_le hA0 ((le_abs_self w).trans hw)
    exact (hB.2.2.2.2.2.trans (exp_le_exp.mpr hw')).trans
      (by nlinarith [mul_nonneg (exp_pos A).le hL])

theorem loss_linear_lower {q : Parameter} {A : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q) (y : ℝ) :
    (exp (-1)/2)*(|y|/(A*(1+A))-A^2-1) ≤ localLoss q y := by
  rw [localLoss_eq]
  let d := q 1*(1+|q 2|)
  have hs : 0 < q 1 := hb.scale_pos
  have hd : 0 < d := by dsimp [d]; positivity
  have hA0 : 0 < A := by linarith
  have hD : d ≤ A*(1+A) := mul_le_mul hb.scale (by linarith [hb.shape]) (by positivity) hA0.le
  have hD' : d⁻¹ ≤ A := by
    dsimp [d]
    rw [mul_inv]
    have hh : (1+|q 2|)⁻¹ ≤ 1 := by apply (inv_le_one₀ (by positivity)).mpr; linarith [abs_nonneg (q 2)]
    exact (mul_le_mul hb.inv_scale hh (by positivity) hA0.le).trans_eq (mul_one _)
  have h := scaled_loss_lower (q 2) ((y-q 0)/d)
  have he : (1+|q 2|)*((y-q 0)/d) = (y-q 0)/q 1 := by
    dsimp [d]
    field_simp
  rw [he,abs_div,abs_of_pos hd] at h
  have ht : |y| ≤ |y-q 0|+|q 0| := by
    have ht := abs_add_le (y-q 0) (q 0)
    rw [sub_add_cancel] at ht
    exact ht
  have ht' := div_le_div_of_nonneg_right ht hd.le
  rw [add_div] at ht'
  have h₁ := div_le_div_of_nonneg_left (abs_nonneg y) hd hD
  have h₂ : |q 0|/d ≤ A^2 := by
    rw [div_eq_mul_inv]
    exact (mul_le_mul hb.location hD' (by positivity) hA0.le).trans_eq (by ring)
  have hlin : |y|/(A*(1+A))-A^2-1 ≤ |y-q 0|/d-1 := by linarith
  exact (mul_le_mul_of_nonneg_left hlin (by positivity)).trans h

theorem density_loss_bound {q : Parameter} {A C : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q)
    (hC : ∀ t : ℝ, peak t+log (1+|t|) ≤ C) (y : ℝ) :
    density q y*(1+localLoss q y)^2 ≤
      8*A*exp (C+(exp (-1)/4)*(A^2+1))*exp (-(exp (-1)/4)/(A*(1+A))*|y|) := by
  let L := localLoss q y
  have hL : 0 ≤ L := localLoss_nonneg q y
  have hA0 : 0 ≤ A := by linarith
  have hs : 0 < q 1 := hb.scale_pos
  have hpeak : peak (q 2) ≤ C := by
    linarith [hC (q 2),log_nonneg (show 1 ≤ 1+|q 2| by linarith [abs_nonneg (q 2)])]
  have hden : density q y ≤ A*exp C*exp (-L) := by
    unfold density
    rw [logDensity_smooth_formula hb.scale_pos y]
    change exp (-log (q 1)+peak (q 2)-L) ≤ _
    rw [sub_eq_add_neg,exp_add,exp_add,exp_neg,exp_log hs]
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul hb.inv_scale (exp_le_exp.mpr hpeak) (exp_pos _).le hA0) (exp_pos _).le
  have hpoly : (1+L)^2 ≤ 8*exp (L/2) := by
    nlinarith [quadratic_le_exp_of_nonneg (show 0 ≤ L/2 by linarith)]
  have hline := loss_linear_lower hA hb y
  have hExp : exp (-L/2) ≤ exp ((exp (-1)/4)*(A^2+1) - (exp (-1)/4)/(A*(1+A))*|y|) := by
    apply exp_le_exp.mpr
    change (exp (-1)/2)*(|y|/(A*(1+A))-A^2-1) ≤ L at hline
    rw [show (exp (-1)/4)/(A*(1+A))*|y| = (exp (-1)/4)*(|y|/(A*(1+A))) by ring]
    linarith
  calc
    _ ≤ (A*exp C*exp (-L))*(8*exp (L/2)) :=
      mul_le_mul hden hpoly (by positivity) (by positivity)
    _ = 8*A*exp C*exp (-L/2) := by
      rw [show -L/2 = -L+L/2 by ring,exp_add]
      ring
    _ ≤ _ := by
      rw [sub_eq_add_neg,exp_add] at hExp
      rw [exp_add]
      have hh := mul_le_mul_of_nonneg_left hExp (by positivity : 0 ≤ 8*A*exp C)
      convert hh using 1 <;> ring

theorem exp_abs_integrable {b : ℝ} (hb : 0 < b) :
    Integrable (fun y : ℝ ↦ exp (-b*|y|)) := by
  rw [← integrableOn_univ,← @Iio_union_Ici _ _ (0:ℝ),integrableOn_union,
    integrableOn_Ici_iff_integrableOn_Ioi]
  have hi := integrableOn_exp_mul_Ioi (a := -b) (neg_lt_zero.mpr hb) 0
  refine ⟨?_,hi.congr_fun (fun y hy ↦ by rw [abs_of_pos hy]) measurableSet_Ioi⟩
  rw [← (Measure.measurePreserving_neg (volume : Measure ℝ)).integrableOn_comp_preimage
      (Homeomorph.neg ℝ).measurableEmbedding]
  simp only [Function.comp_def,neg_preimage,neg_Iio,neg_zero,abs_neg]
  exact hi.congr_fun (fun y hy ↦ by rw [abs_of_pos hy]) measurableSet_Ioi

theorem poly_abs_exp_integrable {b : ℝ} (hb : 0 < b) (k : ℕ) :
    Integrable (fun y : ℝ ↦ (1+|y|)^k*exp (-b*|y|)) := by
  let c := b/2
  have hc : 0 < c := half_pos hb
  let K : ℝ := (k.factorial:ℝ)*exp c/c^k
  have hk : 0 < (k.factorial:ℝ) := by positivity
  have hck : 0 < c^k := by positivity
  apply ((exp_abs_integrable hc).const_mul K).mono'
  · exact (show Continuous (fun y : ℝ ↦ (1+|y|)^k*exp (-b*|y|)) from by fun_prop).aestronglyMeasurable
  · exact ae_of_all _ fun y ↦ by
      rw [Real.norm_of_nonneg (by positivity)]
      change (1+|y|)^k*exp (-b*|y|) ≤ K*exp (-c*|y|)
      have hh := (div_le_iff₀ hk).mp
        (pow_div_factorial_le_exp (c*(1+|y|)) (show 0 ≤ c*(1+|y|) by positivity) k)
      rw [mul_pow] at hh
      have hh' : (1+|y|)^k ≤ (k.factorial:ℝ)*exp (c*(1+|y|))/c^k :=
        (le_div_iff₀ hck).mpr (by nlinarith only [hh])
      have ht := mul_le_mul_of_nonneg_right hh' (exp_pos (-b*|y|)).le
      refine ht.trans_eq ?_
      dsimp [K]
      rw [show c*(1+|y|)=c+c*|y| by ring,exp_add]
      have he : exp (c*|y|)*exp (-b*|y|)=exp (-c*|y|) := by
        rw [← exp_add]
        congr 1
        dsimp [c]
        ring
      calc
        _ = ((k.factorial:ℝ)*exp c/c^k)*(exp (c*|y|)*exp (-b*|y|)) := by ring
        _ = _ := by rw [he]

noncomputable def weightedEnvelope (A C y : ℝ) : ℝ :=
  (2*(300*(radiusConstant A)^6*(1+exp A))^2*8*A*exp (C+(exp (-1)/4)*(A^2+1))) *
    ((1+|y|)^12*exp (-(exp (-1)/4)/(A*(1+A))*|y|))

theorem weightedEnvelope_integrable {A C : ℝ} (hA : 1 ≤ A) :
    Integrable (weightedEnvelope A C) := by
  have hA0 : 0 < A := by linarith
  have hb : 0 < (exp (-1)/4)/(A*(1+A)) := by positivity
  unfold weightedEnvelope
  simpa only [neg_div] using (poly_abs_exp_integrable hb 12).const_mul (2*(300*(radiusConstant A)^6*(1+exp A))^2*8*A*exp (C+(exp (-1)/4)*(A^2+1)))

theorem weighted_jets_bound {q : Parameter} {A C : ℝ} (hA : 1 ≤ A) (hb : BoxBounds A q)
    (hC : ∀ t : ℝ, peak t+log (1+|t|) ≤ C) (y : ℝ) :
    density q y*(‖score y q‖^2+‖hessian y q‖) ≤ weightedEnvelope A C y := by
  let L := localLoss q y
  let B := 300*(radiusConstant A)^6*(1+exp A)
  let T := B*(1+|y|)^6*(1+L)
  have hL : 0 ≤ L := localLoss_nonneg q y
  have hR := radiusConstant_pos hA
  have hD : 1 ≤ (1+exp A)*(1+L) := by nlinarith [exp_pos A,mul_nonneg (exp_pos A).le hL]
  have h := bounded_jets hA hb y hD (defect_loss_bound hA hb y)
  have he : 300*radiusConstant A^6*(1+|y|)^6*((1+exp A)*(1+L)) = T := by dsimp [T,B]; ring
  rw [he] at h
  have hB : 1 ≤ B := by
    have hR6 : 1 ≤ radiusConstant A^6 := one_le_pow₀ hR
    dsimp [B]
    nlinarith [exp_pos A,mul_nonneg (sub_nonneg.mpr hR6) (exp_pos A).le]
  have hy : 1 ≤ (1+|y|)^6 := one_le_pow₀ (by linarith [abs_nonneg y])
  have hT : 1 ≤ T := by
    dsimp [T]
    exact (one_le_mul_of_one_le_of_one_le hB hy).trans (le_mul_of_one_le_right
      (by positivity) (by linarith))
  have hT2 : ‖score y q‖^2+‖hessian y q‖ ≤ 2*T^2 := by
    nlinarith [pow_le_pow_left₀ (norm_nonneg _) h.1 2,h.2,sq_nonneg (T-1)]
  calc
    _ ≤ density q y*(2*T^2) := mul_le_mul_of_nonneg_left hT2 (density_pos q y).le
    _ = 2*B^2*(1+|y|)^12*(density q y*(1+L)^2) := by dsimp [T]; ring
    _ ≤ weightedEnvelope A C y := by
      have hh := mul_le_mul_of_nonneg_left (density_loss_bound hA hb hC y)
        (by positivity : 0 ≤ 2*B^2*(1+|y|)^12)
      unfold weightedEnvelope
      convert hh using 1 <;> dsimp [B,L] <;> ring

end Asymptotics.GenGamma
