module

public import Asymptotics.Families.PGWLocalDerivatives
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic loss)
local notation "V" => EuclideanSpace ℝ (Fin 3)

/-- Rectangular bounds in the physical coordinates. -/
@[expose] def box (a b : ℝ) : Set V := {p | ∀ i, a≤p i ∧ p i≤b}

theorem box_domain {a b : ℝ} (ha : 0<a) : box a b⊆vectorDomain :=
  fun p hp ↦ ⟨ha.trans_le (hp 0).1,ha.trans_le (hp 1).1,ha.trans_le (hp 2).1⟩

theorem box_log_bound {a b : ℝ} (ha : 0<a) {p : V} (hp : p∈box a b) :
    |log (p 1)|≤|log a|+|log b| := by
  have h1 := log_le_log ha (hp 1).1
  have h2 := log_le_log (ha.trans_le (hp 1).1) (hp 1).2
  rw [abs_le]
  constructor <;> linarith [neg_abs_le (log a),le_abs_self (log b),abs_nonneg (log a),abs_nonneg (log b)]

theorem softplus_nonneg (z : ℝ) : 0≤softplus z := log_nonneg (by linarith [exp_pos z])
theorem softplus_ge (z : ℝ) : z≤softplus z := by
  conv_lhs => rw [← log_exp z]
  exact log_le_log (exp_pos z) (by linarith)

theorem softplus_upper (z : ℝ) : softplus z≤log 2+max z 0 := by
  have h : 1+exp z≤2*exp (max z 0) := by
    have h1 := exp_le_exp.mpr (le_max_right z 0)
    rw [exp_zero] at h1
    linarith [exp_le_exp.mpr (le_max_left z 0)]
  have H := log_le_log (by positivity : 0<1+exp z) h
  rw [log_mul two_ne_zero (exp_ne_zero _),log_exp] at H
  exact H

theorem logistic_bounds (z : ℝ) : 0≤logistic z ∧ logistic z≤1 := by
  unfold logistic
  exact ⟨by positivity,(div_le_one (by positivity)).mpr (by linarith)⟩

theorem L_formula (y : ℝ) (p : V) :
    L y p=log (p 0)+log (p 2)+z y p-softplus (z y p)+
      p 2*softplus (z y p)+1-exp (p 2*softplus (z y p)) := by
  unfold L logParam physicalV logChartDensity logCore loss z
  ring

theorem box_z_upper {a b : ℝ} (ha : 0<a) {p : V} (hp : p∈box a b) (y : ℝ) :
    z y p≤b*(max y 0+|log a|+|log b|) := by
  unfold z
  have h := box_log_bound ha hp
  have H : y-log (p 1)≤max y 0+|log a|+|log b| := by
    linarith [neg_abs_le (log (p 1)),le_max_left y 0]
  exact (mul_le_mul_of_nonneg_left H (ha.trans_le (hp 0).1).le).trans
    (mul_le_mul_of_nonneg_right (hp 0).2 (by positivity))

theorem box_left_log_upper {a b : ℝ} (ha : 0<a) {p : V} (hp : p∈box a b)
    {y : ℝ} (hy : y≤0) :
    L y p≤2*log b+b*(|log a|+|log b|)+a*y := by
  have h0 := ha.trans_le (hp 0).1
  have hb : 0<b := (ha.trans_le (hp 0).1).trans_le (hp 0).2
  have h2 := ha.trans_le (hp 2).1
  have hz : z y p≤a*y+b*(|log a|+|log b|) := by
    unfold z
    have h := box_log_bound ha hp
    have H := mul_le_mul_of_nonneg_left (show -log (p 1)≤|log a|+|log b| by
      linarith [neg_abs_le (log (p 1))]) h0.le
    have H' := mul_le_mul_of_nonneg_right (hp 0).2 (show 0≤|log a|+|log b| by positivity)
    nlinarith only [H,H',mul_le_mul_of_nonpos_right (hp 0).1 hy]
  rw [L_formula]
  linarith [log_le_log h0 (hp 0).2,log_le_log h2 (hp 2).2,
    softplus_nonneg (z y p),add_one_le_exp (p 2*softplus (z y p))]

theorem box_right_log_upper {a b : ℝ} (ha : 0<a) {p : V} (hp : p∈box a b)
    {y : ℝ} (hy : 0≤y) :
    L y p≤2*log b+1+b*(log 2+b*(y+|log a|+|log b|))-
      exp (a*a*y-a*b*(|log a|+|log b|)) := by
  have h0 := ha.trans_le (hp 0).1
  have hb : 0<b := (ha.trans_le (hp 0).1).trans_le (hp 0).2
  have h2 := ha.trans_le (hp 2).1
  have hz := box_z_upper ha hp y
  rw [max_eq_left hy] at hz
  have hS := (softplus_upper (z y p)).trans
    (add_le_add_right (max_le hz (by positivity)) _)
  have hu := (mul_le_mul_of_nonneg_left hS h2.le).trans
    (mul_le_mul_of_nonneg_right (hp 2).2 (by positivity))
  have hlow : a*y-b*(|log a|+|log b|)≤z y p := by
    unfold z
    have h := box_log_bound ha hp
    have H := mul_le_mul_of_nonneg_left ((le_abs_self (log (p 1))).trans h) h0.le
    have H' := mul_le_mul_of_nonneg_right (hp 0).2 (show 0≤|log a|+|log b| by positivity)
    nlinarith only [H,H',mul_le_mul_of_nonneg_right (hp 0).1 hy]
  have hlow' : a*a*y-a*b*(|log a|+|log b|)≤p 2*softplus (z y p) := by
    have H := mul_le_mul_of_nonneg_left (hlow.trans (softplus_ge _)) ha.le
    have H' := mul_le_mul_of_nonneg_right (hp 2).1 (softplus_nonneg (z y p))
    nlinarith only [H,H']
  rw [L_formula]
  linarith [log_le_log h0 (hp 0).2,log_le_log h2 (hp 2).2,
    softplus_ge (z y p),exp_le_exp.mpr hlow']

theorem ball_box {p : V} (hp : p∈vectorDomain) :
    ∃ a b ρ : ℝ, 0<a ∧ 0<b ∧ 0<ρ ∧ Metric.closedBall p ρ⊆box a b := by
  let a := min (p 0) (min (p 1) (p 2))/2
  have ha : 0<a := half_pos (lt_min hp.1 (lt_min hp.2.1 hp.2.2))
  let b := ‖p‖+a+1
  refine ⟨a,b,a,ha,by positivity,ha,?_⟩
  intro q hq i
  have hd : ‖q-p‖≤a := Metric.mem_closedBall.mp hq
  have H := (PiLp.norm_apply_le (q-p) i).trans hd
  change |q i-p i|≤a at H
  have hpi : 2*a≤p i := by
    fin_cases i <;> dsimp [a] <;> linarith [min_le_left (p 0) (min (p 1) (p 2)),
      (min_le_right (p 0) (min (p 1) (p 2))).trans (min_le_left (p 1) (p 2)),
      (min_le_right (p 0) (min (p 1) (p 2))).trans (min_le_right (p 1) (p 2))]
  have H' := PiLp.norm_apply_le p i
  change |p i|≤‖p‖ at H'
  exact ⟨by linarith [(abs_le.mp H).1],by dsimp [b]; linarith [(abs_le.mp H).2,le_abs_self (p i)]⟩

/-- A right log-density bound with any prescribed exponential decay rate. -/
theorem box_right_linear_upper {a b : ℝ} (ha : 0<a) (hb : 0<b) (C : ℝ) :
    ∃ K : ℝ, ∀ p∈box a b, ∀ y≥0, L y p≤K-C*y := by
  let D := a*b*(|log a|+|log b|)
  let k := exp (-D)*(a*a)^2/2
  have hk : 0<k := by unfold k; positivity
  let Q := b*b+C
  let K := 2*log b+1+b*(log 2+b*(|log a|+|log b|))+Q^2/(4*k)
  refine ⟨K,?_⟩
  intro p hp y hy
  have H := box_right_log_upper ha hp hy
  have hE : k*y^2≤exp (a*a*y-D) := by
    rw [sub_eq_add_neg,exp_add,mul_comm]
    have h := quadratic_le_exp_of_nonneg (show 0≤a*a*y by positivity)
    have h' : (a*a*y)^2/2≤exp (a*a*y) := by nlinarith
    have H := mul_le_mul_of_nonneg_left h' (exp_pos (-D)).le
    unfold k
    nlinarith only [H]
  have hs := sq_nonneg (y-Q/(2*k))
  have hs' := mul_nonneg hk.le hs
  have he : k*(y-Q/(2*k))^2=k*y^2-Q*y+Q^2/(4*k) := by field_simp [hk.ne']; ring
  rw [he] at hs'
  unfold K Q at *
  change L y p≤_
  linarith

@[expose] noncomputable def tailMoment (C : ℝ) (n : ℕ) (y : ℝ) :=
  (1+|y|)^n*exp (C*max y 0)

theorem tailMoment_integrable {p : V} (hp : p∈vectorDomain) (C : ℝ) (n : ℕ) :
    Integrable (tailMoment C n) (LocalDensity.law L p) := by
  obtain ⟨a,b,r,ha,hb,hr,hbox⟩ := ball_box hp
  have hpB := hbox (Metric.mem_closedBall_self hr.le)
  have hL : Continuous (fun y ↦ L y p) := logChartDensity_continuous _
  rw [LocalDensity.law,integrable_withDensity_iff_integrable_smul'
    hL.measurable.exp.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  let K₀ := 2*log b+b*(|log a|+|log b|)
  obtain ⟨K₁,hK₁⟩ := box_right_linear_upper ha hb (C+a)
  have hme : Measurable (fun y ↦ exp (L y p)*tailMoment C n y) := by unfold tailMoment; fun_prop
  rw [← integrableOn_univ,← Iic_union_Ioi (a:= (0:ℝ)),integrableOn_union]
  have hnF : 0<((Nat.factorial n:ℕ):ℝ) := by exact_mod_cast Nat.factorial_pos n
  have hpoly (y : ℝ) :
      (1+|y|)^n≤((Nat.factorial n:ℕ):ℝ)/(a/2)^n*exp (a/2*(1+|y|)) := by
    have hh := pow_div_factorial_le_exp (a/2*(1+|y|)) (by positivity) n
    have h' := (div_le_iff₀ hnF).mp hh
    rw [mul_pow] at h'
    have H := (le_div_iff₀ (pow_pos (half_pos ha) n)).mpr
      (show (1+|y|)^n*(a/2)^n≤exp (a/2*(1+|y|))*((Nat.factorial n:ℕ):ℝ) by
        simpa [mul_comm] using h')
    simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc] using H
  let M := ((Nat.factorial n:ℕ):ℝ)/(a/2)^n
  constructor
  · refine ((integrableOn_exp_mul_Iic (half_pos ha) 0).const_mul (M*exp (K₀+a/2))).mono'
      hme.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
    have hY : y≤0 := hy
    have hL' := box_left_log_upper ha hpB hY
    have hp' := hpoly y
    rw [abs_of_nonpos hY] at hp'
    rw [Real.norm_of_nonneg (by unfold tailMoment; positivity)]
    unfold tailMoment
    rw [max_eq_right hY,mul_zero,exp_zero,mul_one,abs_of_nonpos hY]
    calc
      exp (L y p)*(1+-y)^n≤exp (K₀+a*y)*(M*exp (a/2*(1+-y))) :=
        mul_le_mul (exp_le_exp.mpr hL') hp' (pow_nonneg (by linarith : 0≤1+-y) _) (exp_pos _).le
      _ = M*exp ((K₀+a*y)+(a/2*(1+-y))) := by rw [exp_add (K₀+a*y) (a/2*(1+-y))]; ring
      _ = M*exp (K₀+a/2)*exp (a/2*y) := by
        rw [show (K₀+a*y)+(a/2*(1+-y))=K₀+a/2+a/2*y by ring,exp_add]
        ring
  · refine ((integrableOn_exp_mul_Ioi (show -(a/2)<0 by linarith) 0).const_mul
      (M*exp (K₁+a/2))).mono' hme.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    have hY : 0≤y := hy.le
    have hL' := hK₁ p hpB y hY
    have hp' := hpoly y
    rw [abs_of_nonneg hY] at hp'
    rw [Real.norm_of_nonneg (by unfold tailMoment; positivity)]
    unfold tailMoment
    rw [max_eq_left hY,abs_of_nonneg hY]
    calc
      exp (L y p)*((1+y)^n*exp (C*y))≤
        exp (K₁-(C+a)*y)*(M*exp (a/2*(1+y))*exp (C*y)) :=
        mul_le_mul (exp_le_exp.mpr hL') (mul_le_mul_of_nonneg_right hp' (exp_pos _).le)
          (by positivity) (exp_pos _).le
      _ = M*exp ((K₁-(C+a)*y)+(a/2*(1+y))+C*y) := by rw [exp_add,exp_add]; ring
      _ = M*exp (K₁+a/2)*exp (-(a/2)*y) := by
        rw [show (K₁-(C+a)*y)+(a/2*(1+y))+C*y=K₁+a/2+ -(a/2)*y by ring,exp_add]
        ring

end Asymptotics.PGW
end
