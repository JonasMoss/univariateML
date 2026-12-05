module

public import Asymptotics.Families.HyperFaceRecoveryChart
public import Asymptotics.Families.HypergeometricCells
import all Asymptotics.Families.CMPGeometricExpansion
import all Asymptotics.Families.HypergeometricCells
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Algebra.BigOperators.Intervals
import Mathlib.Data.Nat.Factorial.BigOperators

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal unitInterval
namespace Asymptotics.RateupHyperFaceScore

/-- Falling factorial on real arguments (no truncated subtraction). -/
noncomputable def falling (x : ℝ) (j : ℕ) : ℝ := ∏ i ∈ Finset.range j,(x-(i:ℝ))

theorem falling_succ (x : ℝ) (j : ℕ) :
    falling (x+1) (j+1)=(x+1)*falling x j := by
  rw [falling,Finset.prod_range_succ']
  simp only [Nat.cast_zero,sub_zero,Nat.cast_add,Nat.cast_one,add_sub_add_right_eq_sub]
  rw [falling,mul_comm]

theorem falling_zero_succ (j : ℕ) : falling 0 (j+1)=0 := by
  rw [falling,Finset.prod_range_succ']
  simp

theorem falling_nat (x j : ℕ) : falling (x:ℝ) j=x.descFactorial j := by
  induction j generalizing x with
  | zero => simp [falling]
  | succ j ih =>
    cases x with
    | zero => simp [falling_zero_succ]
    | succ x =>
      rw [Nat.cast_succ,falling_succ,Nat.succ_descFactorial_succ,ih,Nat.cast_mul,Nat.cast_succ]

noncomputable def binMass (m : ℕ) (p : ℝ) (x : ℕ) :=
  (m.choose x:ℝ)*p^x*(1-p)^(m-x)

theorem binMass_sum (m : ℕ) (p : ℝ) :
    (∑ x ∈ Finset.range (m+1),binMass m p x)=1 := by
  have h := add_pow p (1-p) m
  rw [show p+(1-p)=1 by ring,one_pow] at h
  rw [h]
  unfold binMass
  apply Finset.sum_congr rfl
  intro x _
  ring

/-- Exact factorial moments of all orders, including draws fewer
than the moment order. -/
theorem factorial_moment (m : ℕ) (p : ℝ) (j : ℕ) :
    (∑ x ∈ Finset.range (m+1),binMass m p x*falling (x:ℝ) j)=falling (m:ℝ) j*p^j := by
  induction j generalizing m with
  | zero => simpa [falling] using binMass_sum m p
  | succ j ih =>
    cases m with
    | zero => simp [falling_zero_succ]
    | succ m =>
      rw [Finset.sum_range_succ',Nat.cast_succ,falling_succ]
      simp only [Nat.cast_zero,falling_zero_succ,mul_zero,add_zero]
      calc
        _ = ((m:ℝ)+1)*p*(∑ x ∈ Finset.range (m+1),binMass m p x*falling (x:ℝ) j) := by
          rw [Finset.mul_sum]
          apply Finset.sum_congr rfl
          intro x hx
          rw [Nat.cast_succ,falling_succ]
          have hchoose : ((m+1).choose (x+1):ℝ)*((x:ℝ)+1)=((m:ℝ)+1)*(m.choose x:ℝ) := by
            exact_mod_cast (Nat.add_one_mul_choose_eq m x).symm
          unfold binMass
          rw [show m+1-(x+1)=m-x by omega,pow_succ]
          calc
            _ = (((m+1).choose (x+1):ℝ)*((x:ℝ)+1))*p*(p^x*(1-p)^(m-x)*falling (x:ℝ) j) := by ring
            _ = _ := by rw [hchoose]; ring
        _ = _ := by rw [ih,pow_succ]; ring

theorem integral_falling (m j : ℕ) (p : I) :
    (∫ x,falling (x:ℝ) j ∂binomial m p)=falling (m:ℝ) j*(p:ℝ)^j := by
  rw [integral_binomial,← m.range_succ_eq_Iic]
  simpa [binMass,smul_eq_mul] using factorial_moment m (p:ℝ) j

theorem falling_one (x : ℝ) : falling x 1=x := by simp [falling]
theorem falling_two (x : ℝ) : falling x 2=x*(x-1) := by norm_num [falling,Finset.prod_range_succ]
  <;> ring
theorem falling_three (x : ℝ) : falling x 3=x*(x-1)*(x-2) := by norm_num [falling,Finset.prod_range_succ]
  <;> ring
theorem falling_four (x : ℝ) : falling x 4=x*(x-1)*(x-2)*(x-3) := by norm_num [falling,Finset.prod_range_succ]
  <;> ring

/-- Ordinary p score and inverse-population score at the smooth
binomial face. The latter is the centered quadratic Krawtchouk score. -/
noncomputable def scoreP (m : ℕ) (p : ℝ) (x : ℕ) :=
  ((x:ℝ)-(m:ℝ)*p)/(p*(1-p))
noncomputable def scoreT (m : ℕ) (p : ℝ) (x : ℕ) :=
  (m:ℝ)*((m:ℝ)-1)/2-(x:ℝ)*((x:ℝ)-1)/(2*p)-
    ((m:ℝ)-(x:ℝ))*((m:ℝ)-(x:ℝ)-1)/(2*(1-p))

/-- Smooth log cell extension around (p,0). All factors in the
products are positive on a sufficiently small ordinary neighborhood. -/
noncomputable def logCell (m x : ℕ) (z : ℝ×ℝ) :=
  log (m.choose x:ℝ)+
    (∑ i ∈ Finset.range x,log (z.1-(i:ℝ)*z.2))+
    (∑ i ∈ Finset.range (m-x),log (1-z.1-(i:ℝ)*z.2))-
    (∑ i ∈ Finset.range m,log (1-(i:ℝ)*z.2))

theorem logCell_smooth {m x : ℕ} {p : ℝ} (hp : 0<p) (hp1 : p<1) :
    ContDiffAt ℝ 2 (logCell m x) (p,0) := by
  unfold logCell
  apply ContDiffAt.sub
  · apply ContDiffAt.add
    · apply ContDiffAt.add contDiffAt_const
      apply ContDiffAt.sum
      intro i _
      apply ContDiffAt.log
      · fun_prop
      · simp [hp.ne']
    · apply ContDiffAt.sum
      intro i _
      apply ContDiffAt.log
      · fun_prop
      · simp [show (1-p)≠0 by linarith]
  · apply ContDiffAt.sum
    intro i _
    apply ContDiffAt.log
    · fun_prop
    · simp

theorem sum_nat_cast (n : ℕ) : (∑ i ∈ Finset.range n,(i:ℝ))=(n:ℝ)*((n:ℝ)-1)/2 := by
  induction n with
  | zero => simp
  | succ n ih => rw [Finset.sum_range_succ,ih,Nat.cast_succ]; ring

theorem score_derivative {m x : ℕ} (hx : x≤m) {p : ℝ} (hp : 0<p) (hp1 : p<1) (h : ℝ×ℝ) :
    HasDerivAt (fun t : ℝ ↦ logCell m x (p+t*h.1,t*h.2))
      (scoreP m p x*h.1+scoreT m p x*h.2) 0 := by
  have h1 : HasDerivAt (fun t : ℝ ↦ ∑ i ∈ Finset.range x,log (p+t*h.1-(i:ℝ)*(t*h.2)))
      (∑ i ∈ Finset.range x,(h.1-(i:ℝ)*h.2)/p) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have H := ((hasDerivAt_const (0:ℝ) p).add ((hasDerivAt_id 0).mul_const h.1)).sub
      (((hasDerivAt_id (0:ℝ)).mul_const h.2).const_mul (i:ℝ))
    simpa using H.log (by simpa using hp.ne')
  have h2 : HasDerivAt (fun t : ℝ ↦ ∑ i ∈ Finset.range (m-x),log (1-(p+t*h.1)-(i:ℝ)*(t*h.2)))
      (∑ i ∈ Finset.range (m-x),(-h.1-(i:ℝ)*h.2)/(1-p)) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have H := ((hasDerivAt_const (0:ℝ) 1).sub ((hasDerivAt_const 0 p).add ((hasDerivAt_id 0).mul_const h.1))).sub
      (((hasDerivAt_id (0:ℝ)).mul_const h.2).const_mul (i:ℝ))
    simpa using H.log (by simpa using (sub_pos.mpr hp1).ne')
  have h3 : HasDerivAt (fun t : ℝ ↦ ∑ i ∈ Finset.range m,log (1-(i:ℝ)*(t*h.2)))
      (∑ i ∈ Finset.range m,-(i:ℝ)*h.2) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have H := (hasDerivAt_const (0:ℝ) 1).sub (((hasDerivAt_id (0:ℝ)).mul_const h.2).const_mul (i:ℝ))
    simpa using H.log (by simp)
  have H := (((hasDerivAt_const (0:ℝ) (log (m.choose x:ℝ))).add h1).add h2).sub h3
  convert H using 1
  · rfl
  simp only [zero_add,← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    ← Finset.sum_mul,Finset.sum_neg_distrib,sum_nat_cast,Nat.cast_sub hx,scoreP,scoreT]
  field_simp [hp.ne',(sub_pos.mpr hp1).ne']
  ring

noncomputable def linearResidual (m : ℕ) (p x : ℝ) := x-(m:ℝ)*p
noncomputable def quadraticResidual (m : ℕ) (p x : ℝ) :=
  falling x 2-2*((m:ℝ)-1)*p*x+(m:ℝ)*((m:ℝ)-1)*p^2

theorem scoreP_residual (m : ℕ) (p : ℝ) (x : ℕ) :
    scoreP m p x=linearResidual m p x/(p*(1-p)) := by unfold scoreP linearResidual; rfl

theorem scoreT_residual (m : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (x : ℕ) :
    scoreT m p x= -(quadraticResidual m p x)/(2*p*(1-p)) := by
  unfold scoreT quadraticResidual
  rw [falling_two]
  field_simp [hp.ne',(sub_pos.mpr hp1).ne']
  ring

/-- Integrate a quartic polynomial in the falling-factorial basis. -/
theorem integral_quartic (m : ℕ) (p : I) (c₀ c₁ c₂ c₃ c₄ : ℝ) :
    (∫ x : ℕ,c₀+c₁*falling (x:ℝ) 1+c₂*falling (x:ℝ) 2+
      c₃*falling (x:ℝ) 3+c₄*falling (x:ℝ) 4 ∂binomial m p)=
    c₀+c₁*falling (m:ℝ) 1*(p:ℝ)+c₂*falling (m:ℝ) 2*(p:ℝ)^2+
      c₃*falling (m:ℝ) 3*(p:ℝ)^3+c₄*falling (m:ℝ) 4*(p:ℝ)^4 := by
  have h (f : ℕ→ℝ) : Integrable f (binomial m p) := integrable_binomial f
  repeat rw [integral_add (h _) (h _)]
  simp only [integral_const,probReal_univ,one_smul,integral_const_mul,integral_falling,pow_one]
  ring

theorem residual_moments (m : ℕ) (p : I) :
    (∫ x,linearResidual m (p:ℝ) (x:ℝ) ∂binomial m p)=0 ∧
    (∫ x,quadraticResidual m (p:ℝ) (x:ℝ) ∂binomial m p)=0 ∧
    (∫ x,(linearResidual m (p:ℝ) (x:ℝ))^2 ∂binomial m p)=(m:ℝ)*(p:ℝ)*(1-p) ∧
    (∫ x,linearResidual m (p:ℝ) (x:ℝ)*quadraticResidual m (p:ℝ) (x:ℝ) ∂binomial m p)=0 ∧
    (∫ x,(quadraticResidual m (p:ℝ) (x:ℝ))^2 ∂binomial m p)=
      2*(m:ℝ)*((m:ℝ)-1)*(p:ℝ)^2*(1-p)^2 := by
  let M := (m:ℝ)
  let r := (p:ℝ)
  let L (x : ℕ) := linearResidual m r x
  let B (x : ℕ) := quadraticResidual m r x
  have exp (f : ℕ→ℝ) (c₀ c₁ c₂ c₃ c₄ : ℝ)
      (h : ∀ x : ℕ,f x=c₀+c₁*falling (x:ℝ) 1+c₂*falling (x:ℝ) 2+c₃*falling (x:ℝ) 3+c₄*falling (x:ℝ) 4) :
      (∫ x,f x ∂binomial m p)=c₀+c₁*falling M 1*r+c₂*falling M 2*r^2+c₃*falling M 3*r^3+c₄*falling M 4*r^4 := by
    simp_rw [h]
    exact integral_quartic m p c₀ c₁ c₂ c₃ c₄
  refine ⟨?_,?_,?_,?_,?_⟩
  · change (∫ x,L x ∂binomial m p)=0
    rw [exp L (-M*r) 1 0 0 0 (by intro x; simp [L,linearResidual,M,falling_one]; ring)]
    simp [falling_one]
  · change (∫ x,B x ∂binomial m p)=0
    rw [exp B (M*(M-1)*r^2) (-2*(M-1)*r) 1 0 0 (by
      intro x; simp only [B,quadraticResidual,falling_one,M]; ring)]
    rw [falling_one,falling_two]
    ring
  · change (∫ x,(L x)^2 ∂binomial m p)=M*r*(1-r)
    rw [exp (fun x ↦ (L x)^2) (M^2*r^2) (1-2*M*r) 1 0 0 (by
      intro x; simp only [L,linearResidual,falling_one,falling_two,M]; ring)]
    rw [falling_one,falling_two]
    ring
  · change (∫ x,L x*B x ∂binomial m p)=0
    rw [exp (fun x ↦ L x*B x) (-M^2*(M-1)*r^3) (3*M*(M-1)*r^2-2*(M-1)*r)
      (2-M*r-2*(M-1)*r) 1 0 (by
      intro x
      simp only [L,B,linearResidual,quadraticResidual,falling_one,falling_two,falling_three,M]; ring)]
    rw [falling_one,falling_two,falling_three]
    ring
  · change (∫ x,(B x)^2 ∂binomial m p)=2*M*(M-1)*r^2*(1-r)^2
    rw [exp (fun x ↦ (B x)^2) (M^2*(M-1)^2*r^4)
      (4*(M-1)^2*r^2-4*M*(M-1)^2*r^3)
      (2-8*(M-1)*r+2*M*(M-1)*r^2+4*(M-1)^2*r^2)
      (4-4*(M-1)*r) 1 (by
      intro x
      simp only [B,quadraticResidual,falling_one,falling_two,falling_three,falling_four,M]; ring)]
    rw [falling_one,falling_two,falling_three,falling_four]
    ring

/-- The two scores are orthogonal and their variances are the exact
face information entries. The condition m≥2 is needed for nonsingular
information (the binary model has no inverse-population information). -/
theorem information_entries (m : ℕ) (p : I) (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) :
    (∫ x,scoreP m p x ∂binomial m p)=0 ∧
    (∫ x,scoreT m p x ∂binomial m p)=0 ∧
    (∫ x,(scoreP m p x)^2 ∂binomial m p)=(m:ℝ)/((p:ℝ)*(1-p)) ∧
    (∫ x,scoreP m p x*scoreT m p x ∂binomial m p)=0 ∧
    (∫ x,(scoreT m p x)^2 ∂binomial m p)=(m:ℝ)*((m:ℝ)-1)/2 := by
  obtain ⟨ha,hb,hAA,hAB,hBB⟩ := residual_moments m p
  simp_rw [scoreP_residual,scoreT_residual m hp hp1]
  refine ⟨?_,?_,?_,?_,?_⟩
  · rw [integral_div,ha,zero_div]
  · rw [integral_div,integral_neg,hb,neg_zero,zero_div]
  · simp_rw [div_pow]
    rw [integral_div,hAA]
    field_simp [hp.ne',(sub_pos.mpr hp1).ne']
  · have he (x : ℕ) : linearResidual m p x/((p:ℝ)*(1-p))*
        (-quadraticResidual m p x/(2*(p:ℝ)*(1-p)))=
        -(linearResidual m p x*quadraticResidual m p x)/((p:ℝ)*(1-p)*(2*(p:ℝ)*(1-p))) := by
        rw [div_mul_div_comm,mul_neg]
    simp_rw [he]
    rw [integral_div,integral_neg,hAB,neg_zero,zero_div]
  · simp_rw [div_pow,neg_sq]
    rw [integral_div,hBB]
    field_simp [hp.ne',(sub_pos.mpr hp1).ne']


theorem integral_complement_falling (m : ℕ) (p : I) :
    (∫ x : ℕ,falling ((m:ℝ)-(x:ℝ)) 1 ∂binomial m p)=falling (m:ℝ) 1*(1-(p:ℝ)) ∧
    (∫ x : ℕ,falling ((m:ℝ)-(x:ℝ)) 2 ∂binomial m p)=falling (m:ℝ) 2*(1-(p:ℝ))^2 ∧
    (∫ x : ℕ,falling ((m:ℝ)-(x:ℝ)) 3 ∂binomial m p)=falling (m:ℝ) 3*(1-(p:ℝ))^3 := by
  let M := (m:ℝ)
  refine ⟨?_,?_,?_⟩
  · have he (x : ℕ) : falling (M-(x:ℝ)) 1=M+(-1)*falling (x:ℝ) 1+0*falling (x:ℝ) 2+
        0*falling (x:ℝ) 3+0*falling (x:ℝ) 4 := by simp [falling_one]; ring
    change (∫ x : ℕ,falling (M-(x:ℝ)) 1 ∂binomial m p)=falling M 1*(1-(p:ℝ))
    simp_rw [he]
    rw [integral_quartic]
    simp [falling_one]
    ring
  · have he (x : ℕ) : falling (M-(x:ℝ)) 2=falling M 2+(-2*(M-1))*falling (x:ℝ) 1+
        1*falling (x:ℝ) 2+0*falling (x:ℝ) 3+0*falling (x:ℝ) 4 := by
      rw [falling_two,falling_one,falling_two,falling_two]
      ring
    change (∫ x : ℕ,falling (M-(x:ℝ)) 2 ∂binomial m p)=falling M 2*(1-(p:ℝ))^2
    simp_rw [he]
    rw [integral_quartic,falling_one,falling_two]
    ring
  · have he (x : ℕ) : falling (M-(x:ℝ)) 3=falling M 3+(-3*(M-1)*(M-2))*falling (x:ℝ) 1+
        3*(M-2)*falling (x:ℝ) 2+(-1)*falling (x:ℝ) 3+0*falling (x:ℝ) 4 := by
      simp only [falling_three,falling_two,falling_one]; ring
    change (∫ x : ℕ,falling (M-(x:ℝ)) 3 ∂binomial m p)=falling M 3*(1-(p:ℝ))^3
    simp_rw [he]
    rw [integral_quartic,falling_one,falling_two,falling_three]
    ring

/-- Negative Hessian in a direction, expressed without truncated
natural subtraction, so the binomial expectation is polynomial. -/
noncomputable def quadPP (m : ℕ) (p : ℝ) (x : ℕ) :=
  (x:ℝ)/p^2+((m:ℝ)-(x:ℝ))/(1-p)^2
noncomputable def quadPT (m : ℕ) (p : ℝ) (x : ℕ) :=
  -falling (x:ℝ) 2/(2*p^2)+falling ((m:ℝ)-(x:ℝ)) 2/(2*(1-p)^2)
noncomputable def squareSum (x : ℝ) := falling x 3/3+falling x 2/2
noncomputable def quadTT (m : ℕ) (p : ℝ) (x : ℕ) :=
  squareSum (x:ℝ)/p^2+squareSum ((m:ℝ)-(x:ℝ))/(1-p)^2-squareSum (m:ℝ)
noncomputable def cellQuad (m : ℕ) (p : ℝ) (x : ℕ) (h : ℝ×ℝ) :=
  quadPP m p x*h.1^2+2*quadPT m p x*h.1*h.2+quadTT m p x*h.2^2

theorem squareSum_nat (n : ℕ) : squareSum (n:ℝ)=∑ i ∈ Finset.range n,(i:ℝ)^2 := by
  induction n with
  | zero => simp [squareSum,falling_zero_succ]
  | succ n ih =>
    rw [Finset.sum_range_succ,← ih,Nat.cast_succ]
    simp only [squareSum,falling_two,falling_three]
    ring

theorem quad_moments (m : ℕ) (p : I) (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) :
    (∫ x,quadPP m p x ∂binomial m p)=(m:ℝ)/((p:ℝ)*(1-p)) ∧
    (∫ x,quadPT m p x ∂binomial m p)=0 ∧
    (∫ x,quadTT m p x ∂binomial m p)=(m:ℝ)*((m:ℝ)-1)/2 := by
  obtain ⟨h1,h2,h3⟩ := integral_complement_falling m p
  have h (f : ℕ→ℝ) : Integrable f (binomial m p) := integrable_binomial f
  refine ⟨?_,?_,?_⟩
  · unfold quadPP
    rw [integral_add (h _) (h _),integral_div,integral_div,
      ← show (fun x : ℕ ↦ falling (x:ℝ) 1)=(fun x : ℕ ↦ (x:ℝ)) by funext x; rw [falling_one],
      ← show (fun x : ℕ ↦ falling ((m:ℝ)-(x:ℝ)) 1)=(fun x : ℕ ↦ (m:ℝ)-(x:ℝ)) by funext x; rw [falling_one],
      integral_falling,h1,falling_one,pow_one]
    field_simp [hp.ne',(sub_pos.mpr hp1).ne']
    ring
  · unfold quadPT
    rw [integral_add (h _) (h _),integral_div,integral_neg,integral_div,integral_falling,h2]
    field_simp [hp.ne',(sub_pos.mpr hp1).ne']
    ring
  · unfold quadTT squareSum
    rw [integral_sub (h _) (h _),integral_add (h _) (h _),integral_div,integral_div]
    repeat rw [integral_add (h _) (h _),integral_div,integral_div]
    rw [integral_falling,integral_falling,h3,h2,integral_const,probReal_univ,one_smul,
      falling_three,falling_two]
    simp only [integral_const,probReal_univ,one_smul]
    field_simp [hp.ne',(sub_pos.mpr hp1).ne']
    ring

theorem cellQuad_eq_sum {m x : ℕ} (hx : x≤m) {p : ℝ} (hp : 0<p) (hp1 : p<1) (h : ℝ×ℝ) :
    cellQuad m p x h =
      (∑ i ∈ Finset.range x,((h.1-(i:ℝ)*h.2)/p)^2)+
      (∑ i ∈ Finset.range (m-x),((-h.1-(i:ℝ)*h.2)/(1-p))^2)-
      ∑ i ∈ Finset.range m,(-(i:ℝ)*h.2)^2 := by
  have he₁ (i : ℕ) : (h.1-(i:ℝ)*h.2)^2=h.1^2-2*h.1*h.2*(i:ℝ)+h.2^2*(i:ℝ)^2 := by ring
  have he₂ (i : ℕ) : (-h.1-(i:ℝ)*h.2)^2=h.1^2+2*h.1*h.2*(i:ℝ)+h.2^2*(i:ℝ)^2 := by ring
  simp_rw [div_pow,← Finset.sum_div,he₁,he₂,neg_mul,neg_sq,mul_pow]
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    ← Finset.mul_sum,← Finset.sum_mul,sum_nat_cast,← squareSum_nat,Nat.cast_sub hx]
  unfold cellQuad quadPP quadPT quadTT
  simp only [falling_two]
  field_simp [hp.ne',(sub_pos.mpr hp1).ne']
  ring


/-- The smooth chart is the actual finite-population mass on cells
whose combinatorial support includes the observation. -/
theorem mass_falling {m x K N : ℕ} (hx : x≤m) (hK : K≤N) (hm : m≤N) :
    UnivariateML.Hypergeometric.mass K N m x=
      (m.choose x:ℝ)*falling (K:ℝ) x*falling ((N-K:ℕ):ℝ) (m-x)/falling (N:ℝ) m := by
  rw [HypergeometricCells.mass_choose_all hK hm hx,falling_nat,falling_nat,falling_nat]
  simp only [Nat.descFactorial_eq_factorial_mul_choose,Nat.cast_mul]
  have h : (m.choose x:ℝ)*(x.factorial:ℝ)*((m-x).factorial:ℝ)=(m.factorial:ℝ) := by
    exact_mod_cast Nat.choose_mul_factorial_mul_factorial hx
  have he : (m.choose x:ℝ)*((x.factorial:ℝ)*(K.choose x:ℝ))*
      (((m-x).factorial:ℝ)*((N-K).choose (m-x):ℝ)) =
      (m.factorial:ℝ)*((K.choose x:ℝ)*((N-K).choose (m-x):ℝ)) := by
    rw [← h]; ring
  rw [he,mul_div_mul_left _ _ (by positivity : (m.factorial:ℝ)≠0)]

theorem log_scaled_falling {a k : ℕ} (hk : k≤a) {N : ℝ} (hN : 0<N) :
    (∑ i ∈ Finset.range k,log (((a:ℝ)-(i:ℝ))/N))=log (falling (a:ℝ) k)-(k:ℝ)*log N := by
  have hpos (i : ℕ) (hi : i∈Finset.range k) : 0<(a:ℝ)-(i:ℝ) :=
    sub_pos.mpr (by exact_mod_cast ((Finset.mem_range.mp hi).trans_le hk))
  have he : (∑ i ∈ Finset.range k, log (((a:ℝ)-(i:ℝ))/N)) =
      ∑ i ∈ Finset.range k, (log ((a:ℝ)-(i:ℝ))-log N) := by
    apply Finset.sum_congr rfl
    intro i hi
    exact log_div (hpos i hi).ne' hN.ne'
  rw [he,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,falling,
    log_prod (fun i hi ↦ (hpos i hi).ne')]

theorem logCell_finite {m x K N : ℕ} (hx : x≤m) (hK : K≤N) (hm : m≤N) (hN : 0<N)
    (hleft : x≤K) (hright : m-x≤N-K) :
    logCell m x ((K:ℝ)/N,(N:ℝ)⁻¹)=log (UnivariateML.Hypergeometric.mass K N m x) := by
  have hNr : 0<(N:ℝ) := Nat.cast_pos.mpr hN
  have hpos (a k : ℕ) (hk : k≤a) : 0<falling (a:ℝ) k := by
    unfold falling
    exact Finset.prod_pos fun i hi ↦ sub_pos.mpr (by exact_mod_cast ((Finset.mem_range.mp hi).trans_le hk))
  unfold logCell
  have he₁ (i : ℕ) : (K:ℝ)/N-(i:ℝ)*(N:ℝ)⁻¹=((K:ℝ)-(i:ℝ))/N := by ring
  have he₂ (i : ℕ) : 1-(K:ℝ)/N-(i:ℝ)*(N:ℝ)⁻¹=(((N-K:ℕ):ℝ)-(i:ℝ))/N := by
    rw [Nat.cast_sub hK]
    field_simp [hNr.ne']
  have he₃ (i : ℕ) : 1-(i:ℝ)*(N:ℝ)⁻¹=((N:ℝ)-(i:ℝ))/N := by
    field_simp [hNr.ne']
  simp_rw [he₁,he₂,he₃]
  rw [log_scaled_falling hleft hNr,log_scaled_falling hright hNr,log_scaled_falling hm hNr,
    mass_falling hx hK hm,log_div (mul_ne_zero (mul_ne_zero (by exact_mod_cast (Nat.choose_pos hx).ne') (hpos K x hleft).ne') (hpos (N-K) (m-x) hright).ne') (hpos N m hm).ne']
  rw [log_mul (mul_ne_zero (by exact_mod_cast (Nat.choose_pos hx).ne') (hpos K x hleft).ne') (hpos (N-K) (m-x) hright).ne',
    log_mul (by exact_mod_cast (Nat.choose_pos hx).ne') (hpos K x hleft).ne',Nat.cast_sub hx]
  ring

theorem logCell_face {m x : ℕ} (hx : x≤m) {p : ℝ} (hp : 0<p) (hp1 : p<1) :
    logCell m x (p,0)=log (binMass m p x) := by
  unfold logCell binMass
  simp only [mul_zero,sub_zero,log_one,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_zero,sub_zero]
  rw [log_mul (mul_ne_zero (by exact_mod_cast (Nat.choose_pos hx).ne') (pow_ne_zero _ hp.ne')) (pow_ne_zero _ (sub_pos.mpr hp1).ne'),
    log_mul (by exact_mod_cast (Nat.choose_pos hx).ne') (pow_ne_zero _ hp.ne'),log_pow,log_pow]


theorem cellLinear_eq_sum {m x : ℕ} (hx : x≤m) {p : ℝ} (hp : 0<p) (hp1 : p<1) (h : ℝ×ℝ) :
    scoreP m p x*h.1+scoreT m p x*h.2 =
      (∑ i ∈ Finset.range x,(h.1-(i:ℝ)*h.2)/p)+
      (∑ i ∈ Finset.range (m-x),(-h.1-(i:ℝ)*h.2)/(1-p))-
      ∑ i ∈ Finset.range m,-(i:ℝ)*h.2 := by
  simp only [← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    ← Finset.sum_mul,Finset.sum_neg_distrib,sum_nat_cast,Nat.cast_sub hx,scoreP,scoreT]
  field_simp [hp.ne',(sub_pos.mpr hp1).ne']
  ring

theorem log_increment {a d : ℝ} (ha : 0<a) (hd : |d/a|≤1/2) :
    |log (a+d)-log a-d/a+(d/a)^2/2|≤2*|d/a|^3 := by
  have hpos : 0<1+d/a := by linarith [(abs_le.mp hd).1]
  have he : a+d=a*(1+d/a) := by field_simp
  rw [he,log_mul ha.ne' hpos.ne']
  convert CMPGeometric.log_remainder hd using 1 <;> ring

theorem log_sum_remainder (k : ℕ) {a B : ℝ} (ha : 0<a) (hB : B≤1/2)
    (d : ℕ→ℝ) (hd : ∀ i<k, |d i/a|≤B) :
    |(∑ i ∈ Finset.range k,log (a+d i))-(∑ i ∈ Finset.range k,log a)-
       (∑ i ∈ Finset.range k,d i/a)+(∑ i ∈ Finset.range k,(d i/a)^2)/2|
       ≤2*k*B^3 := by
  rw [← Finset.sum_sub_distrib,← Finset.sum_sub_distrib,Finset.sum_div,← Finset.sum_add_distrib]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ i ∈ Finset.range k, 2*B^3 := by
      apply Finset.sum_le_sum
      intro i hi
      have H := hd i (Finset.mem_range.mp hi)
      exact (log_increment ha (H.trans hB)).trans
        (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) H 3) (by norm_num))
    _ = _ := by simp; ring

/-- Cubic remainder uniformly over the finite support of the binomial face. -/
theorem cell_remainder {m : ℕ} {p : ℝ} (hp : 0<p) (hp1 : p<1) :
    ∃ A>0, ∀ x≤m, ∀ h : ℝ×ℝ, A*‖h‖≤1/2 →
      |logCell m x (p+h.1,h.2)-logCell m x (p,0)-
       (scoreP m p x*h.1+scoreT m p x*h.2)+cellQuad m p x h/2|
       ≤6*(m:ℝ)*(A*‖h‖)^3 := by
  let A : ℝ := (m+1)/min p (1-p)
  have hmin : 0<min p (1-p) := lt_min hp (by linarith)
  have hA : 0<A := div_pos (by positivity) hmin
  refine ⟨A,hA,?_⟩
  intro x hx h hh
  have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
  have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
  have hb (i : ℕ) (hi : i≤m) (d : ℝ) (hd : |d|≤(m+1)*‖h‖)
      (a : ℝ) (ha : min p (1-p)≤a) : |d/a|≤A*‖h‖ := by
    have ha' := hmin.trans_le ha
    rw [abs_div,abs_of_pos ha',show A*‖h‖=((m+1)*‖h‖)/min p (1-p) by dsimp [A]; ring]
    exact (div_le_div_of_nonneg_right hd ha'.le).trans
      (div_le_div_of_nonneg_left (by positivity) hmin ha)
  have hmul (i : ℕ) (hi : i≤m) : |(i:ℝ)*h.2|≤(m:ℝ)*‖h‖ := by
    rw [abs_mul,abs_of_nonneg (by positivity : 0≤(i:ℝ))]
    exact mul_le_mul (by exact_mod_cast hi) hv (abs_nonneg _) (by positivity)
  have h1 := log_sum_remainder x hp hh (fun i ↦ h.1-(i:ℝ)*h.2) (fun i hi ↦
    hb i (by omega) _ ((abs_sub _ _).trans (by linarith [hmul i (by omega)])) p (min_le_left _ _))
  have h2 := log_sum_remainder (m-x) (sub_pos.mpr hp1) hh (fun i ↦ -h.1-(i:ℝ)*h.2) (fun i hi ↦
    hb i (by omega) _ ((abs_sub _ _).trans (by rw [abs_neg]; linarith [hmul i (by omega)])) (1-p) (min_le_right _ _))
  have h3 := log_sum_remainder m (by norm_num : 0<(1:ℝ)) hh (fun i ↦ -(i:ℝ)*h.2) (fun i hi ↦
    hb i (by omega) _ (by rw [neg_mul,abs_neg]; linarith [hmul i (by omega),norm_nonneg h]) 1 ((min_le_left _ _).trans hp1.le))
  simp only [div_one] at h3
  rw [cellLinear_eq_sum hx hp hp1,cellQuad_eq_sum hx hp hp1]
  unfold logCell
  simp only [mul_zero,sub_zero]
  have he (i : ℕ) : 1-(p+h.1)-(i:ℝ)*h.2=1-p+(-h.1-(i:ℝ)*h.2) := by ring
  simp_rw [he,show ∀ i : ℕ, p+h.1-(i:ℝ)*h.2=p+(h.1-(i:ℝ)*h.2) by intro i; ring,
    show ∀ i : ℕ, 1-(i:ℝ)*h.2=1+(-(i:ℝ)*h.2) by intro i; ring]
  simp only [log_one,Finset.sum_const,Finset.card_range,nsmul_eq_mul,div_one,mul_zero,sub_zero] at *
  have H := (abs_le.mp h1)
  have H' := (abs_le.mp h2)
  have H'' := (abs_le.mp h3)
  have hxR : (x:ℝ)+(↑(m-x):ℝ)=(m:ℝ) := by rw [Nat.cast_sub hx]; ring
  have hnon : 0≤(m:ℝ)*(A*‖h‖)^3 := by positivity
  apply abs_le.mpr
  constructor <;> nlinarith [mul_nonneg (by positivity : 0≤(A*‖h‖)^3) (by positivity : 0≤(m:ℝ)),
    congrArg (fun y : ℝ ↦ y*(A*‖h‖)^3) hxR]

end Asymptotics.RateupHyperFaceScore
end
