module

public import UnivariateML.Family.GBTTrGamma
public import Mathlib.Analysis.Analytic.Order
public import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

/-! A joint small-power expansion. The observations may vary with power
and may have ties. The scaled gap has a continuous limit at zero power. -/

@[expose] public section

namespace UnivariateML.CT1GapLimit

open Real Filter Set
open scoped Topology

private theorem exp_jet :
    ∃ R : ℝ → ℝ, ContinuousAt R 0 ∧
      ∀ t, exp t = 1+t+t^2/2+t^3*R t := by
  obtain ⟨R,hR,he⟩ := (analyticAt_id.rexp').exists_eq_sum_add_pow_mul 3
  refine ⟨R,hR.continuousAt,fun t ↦ ?_⟩
  simpa [Finset.sum_range_succ, iteratedDeriv_succ,smul_eq_mul,Real.deriv_exp, add_assoc]
    using he t

private theorem log_jet :
    ∃ R : ℝ → ℝ, ContinuousAt R 0 ∧
      ∀ t, log (1+t) = t+t^2*R t := by
  have ha : AnalyticAt ℝ (fun t : ℝ ↦ log (1+t)) 0 :=
    (analyticAt_const.add analyticAt_id).log (by norm_num)
  have hd : HasDerivAt (fun t : ℝ ↦ log (1+t)) 1 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).const_add 1).log (by norm_num)
  obtain ⟨R,hR,he⟩ := ha.exists_eq_sum_add_pow_mul 2
  refine ⟨R,hR.continuousAt,fun t ↦ ?_⟩
  simpa [Finset.sum_range_succ,iteratedDeriv_succ,smul_eq_mul,hd.deriv]
    using he t

/-- Under joint perturbations of centered observations and nonzero power
tending to zero, the scaled cumulant tends to half the limiting variance. -/
theorem centered_limit {α : Type*} {l : Filter α} {n : ℕ} (hn : 0 < n)
    {u : α → Fin n → ℝ} {v : Fin n → ℝ} {p : α → ℝ}
    (hu : ∀ i, Tendsto (fun a ↦ u a i) l (𝓝 (v i)))
    (hp : Tendsto p l (𝓝 0)) (hp' : ∀ᶠ a in l, p a ≠ 0)
    (hc : ∀ᶠ a in l, Gamma.avg (u a) = 0) :
    Tendsto (fun a ↦ log (Gamma.avg (fun i ↦ exp (p a*u a i)))/(p a)^2) l
      (𝓝 (Gamma.avg (fun i ↦ (v i)^2)/2)) := by
  obtain ⟨R,hR,hExp⟩ := exp_jet
  obtain ⟨S,hS,hLog⟩ := log_jet
  let U (a : α) : ℝ := Gamma.avg (fun i ↦ (u a i)^2/2+p a*(u a i)^3*R (p a*u a i))
  let V : ℝ := Gamma.avg (fun i ↦ (v i)^2)/2
  have hU : Tendsto U l (𝓝 V) := by
    let g (i : Fin n) : α → ℝ := fun a ↦ (u a i)^2/2+p a*(u a i)^3*R (p a*u a i)
    have h (i : Fin n) : Tendsto (g i) l (𝓝 ((v i)^2/2)) := by
      have hpr : Tendsto (fun a ↦ p a*u a i) l (𝓝 0) := by simpa using hp.mul (hu i)
      have hr := hR.tendsto.comp hpr
      simpa [g,Function.comp_def] using
        ((hu i).pow 2 |>.div_const 2).add ((hp.mul ((hu i).pow 3)).mul hr)
    have hs := (tendsto_finsetSum Finset.univ (fun i _ ↦ h i)).div_const (n : ℝ)
    have he : (∑ i, (v i)^2/2)/(n : ℝ) = V := by
      unfold V Gamma.avg
      rw [← Finset.sum_div]
      ring
    rwa [he] at hs
  have hE : ∀ᶠ a in l, Gamma.avg (fun i ↦ exp (p a*u a i)) = 1+(p a)^2*U a := by
    filter_upwards [hc] with a ha
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    change (∑ i, u a i)/(n : ℝ) = 0 at ha
    have ha' : (∑ i, u a i) = 0 := (div_eq_zero_iff.mp ha).resolve_right hn'
    have he (i : Fin n) : exp (p a*u a i) =
        1 + p a * u a i + (p a)^2 *
          ((u a i)^2/2+p a*(u a i)^3*R (p a*u a i)) := by
      rw [hExp]
      ring
    simp only [Gamma.avg,U,he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one,← Finset.mul_sum,ha',mul_zero,add_zero]
    field_simp [hn']
    <;> ring
  have hq : Tendsto (fun a ↦ p a^2*U a) l (𝓝 0) := by
    simpa using ((hp.pow 2).mul hU)
  have hT := hU.add (((hp.pow 2).mul (hU.pow 2)).mul (hS.tendsto.comp hq))
  simp only [zero_pow (by decide : 2 ≠ 0),zero_mul,add_zero,Function.comp_def] at hT
  apply hT.congr'
  filter_upwards [hE,hp'] with a ha hpa
  change U a + p a^2 * U a^2 * S (p a^2 * U a) = _
  rw [ha,hLog]
  field_simp [hpa]
  <;> ring

private theorem cumulant_eq {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (p : ℝ) :
    Gamma.jensenGap (TransformedGamma.powerSample x p) =
      log (Gamma.avg (fun i ↦ exp (p*(log (x i)-Gamma.avgLog x)))) := by
  let m := Gamma.avgLog x
  let y := TransformedGamma.powerSample x p
  have hM : Gamma.avg (fun i ↦ exp (p*(log (x i)-m))) = exp (-(p*m))*Gamma.avg y := by
    simp only [y,mul_sub,exp_sub,TransformedGamma.powerSample,Gamma.avg,div_eq_mul_inv,exp_neg]
    simp_rw [show ∀ i, exp (p*log (x i))*(exp (p*m))⁻¹ =
      (exp (p*m))⁻¹*exp (p*log (x i)) from fun _ ↦ mul_comm _ _, ← Finset.mul_sum]
    ring
  have hy : 0 < Gamma.avg y := by
    exact div_pos (Finset.sum_pos (fun _ _ ↦ exp_pos _)
      ⟨⟨0,hn⟩,Finset.mem_univ _⟩) (by exact_mod_cast hn)
  have hm : Gamma.avgLog y = p*m := by
    simp only [y,m,Gamma.avgLog,Gamma.avg,TransformedGamma.powerSample,log_exp,← Finset.mul_sum]
    ring
  rw [hM,log_mul (exp_pos _).ne' hy.ne',log_exp,Gamma.jensenGap,hm]
  ring

/-- Joint scaled-gap limit for raw observations with convergent logs. -/
theorem sample_limit {α : Type*} {l : Filter α} {n : ℕ} (hn : 0 < n)
    {x : α → Fin n → ℝ} {v : Fin n → ℝ} {p : α → ℝ}
    (hx : ∀ i, Tendsto (fun a ↦ log (x a i)) l (𝓝 (v i)))
    (hp : Tendsto p l (𝓝 0)) (hp' : ∀ᶠ a in l, p a ≠ 0) :
    Tendsto (fun a ↦ Gamma.jensenGap (TransformedGamma.powerSample (x a) (p a))/(p a)^2) l
      (𝓝 (Gamma.avg (fun i ↦ (v i-Gamma.avg v)^2)/2)) := by
  have hm : Tendsto (fun a ↦ Gamma.avgLog (x a)) l (𝓝 (Gamma.avg v)) :=
    (tendsto_finsetSum Finset.univ (fun i _ ↦ hx i)).div_const (n:ℝ)
  let u (a : α) (i : Fin n) := log (x a i)-Gamma.avgLog (x a)
  have hc (a : α) : Gamma.avg (u a) = 0 := by
    have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    simp only [u,Gamma.avgLog,Gamma.avg,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    field_simp [hn']
    <;> ring
  have h := centered_limit hn (u := u) (fun i ↦ (hx i).sub hm) hp hp' (.of_forall hc)
  simpa only [cumulant_eq hn,u] using h

/-- Scaled cumulant limit with continuous weights, including weights
that vanish at the limiting sample. -/
theorem weighted_limit {α : Type*} {l : Filter α} {n : ℕ}
    {x : α → Fin n → ℝ} {w : α → Fin n → ℝ}
    {X W : Fin n → ℝ} {p : α → ℝ}
    (hx : ∀ i, Tendsto (fun a ↦ x a i) l (𝓝 (X i)))
    (hw : ∀ i, Tendsto (fun a ↦ w a i) l (𝓝 (W i)))
    (hMass : ∀ᶠ a in l, ∑ i, w a i = 1)
    (hp : Tendsto p l (𝓝 0)) (hp' : ∀ᶠ a in l, p a ≠ 0)
    (hPos : ∀ᶠ a in l, 0 < ∑ i, w a i * exp (p a*x a i)) :
    let μ := fun a ↦ ∑ i, w a i*x a i
    let μ₀ := ∑ i, W i*X i
    Tendsto (fun a ↦ (log (∑ i, w a i*exp (p a*x a i))-p a*μ a)/(p a)^2) l
      (𝓝 ((∑ i, W i*(X i-μ₀)^2)/2)) := by
  intro μ μ₀
  obtain ⟨R,hR,hExp⟩ := exp_jet
  obtain ⟨S,hS,hLog⟩ := log_jet
  let u (a : α) (i : Fin n) := x a i-μ a
  let v (i : Fin n) := X i-μ₀
  let G (a : α) (i : Fin n) := (u a i)^2/2+p a*(u a i)^3*R (p a*u a i)
  let U (a : α) := ∑ i, w a i*G a i
  let V := (∑ i, W i*(v i)^2)/2
  have hM : Tendsto μ l (𝓝 μ₀) :=
    tendsto_finsetSum Finset.univ (fun i _ ↦ (hw i).mul (hx i))
  have hu (i : Fin n) : Tendsto (fun a ↦ u a i) l (𝓝 (v i)) := (hx i).sub hM
  have hU : Tendsto U l (𝓝 V) := by
    have hg (i : Fin n) : Tendsto (fun a ↦ G a i) l (𝓝 ((v i)^2/2)) := by
      have he : Tendsto (fun a ↦ p a*u a i) l (𝓝 0) := by simpa using hp.mul (hu i)
      have hr := hR.tendsto.comp he
      simpa [G,Function.comp_def] using
        ((hu i).pow 2 |>.div_const 2).add ((hp.mul ((hu i).pow 3)).mul hr)
    have h := tendsto_finsetSum Finset.univ (fun i _ ↦ (hw i).mul (hg i))
    simpa only [U,V,Finset.sum_div,mul_div_assoc] using h
  have hE : ∀ᶠ a in l, (∑ i, w a i * exp (p a*u a i)) = 1+(p a)^2*U a := by
    filter_upwards [hMass] with a ha
    have hc : ∑ i, w a i*u a i = 0 := by
      simp only [u,mul_sub,Finset.sum_sub_distrib,← Finset.sum_mul,ha,one_mul,μ,sub_self]
    have he (i : Fin n) : w a i*exp (p a*u a i) =
        w a i+p a*(w a i*u a i)+(p a)^2*(w a i*G a i) := by
      rw [hExp]
      dsimp [G]
      ring
    simp only [he,Finset.sum_add_distrib,← Finset.mul_sum,ha,hc,mul_zero,add_zero,U]
  have hq : Tendsto (fun a ↦ p a^2*U a) l (𝓝 0) := by
    simpa using (hp.pow 2).mul hU
  have hT := hU.add (((hp.pow 2).mul (hU.pow 2)).mul (hS.tendsto.comp hq))
  simp only [zero_pow (by decide : 2 ≠ 0),zero_mul,add_zero,Function.comp_def] at hT
  apply hT.congr'
  filter_upwards [hE,hp',hPos] with a ha hpa hpos
  have he : (∑ i, w a i * exp (p a*u a i)) =
      exp (-(p a*μ a))*(∑ i, w a i*exp (p a*x a i)) := by
    simp only [u,mul_sub,exp_sub,exp_neg,div_eq_mul_inv,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    ring
  have hLogE : log (∑ i, w a i*exp (p a*x a i))-p a*μ a =
      log (∑ i, w a i*exp (p a*u a i)) := by
    rw [he,log_mul (exp_pos _).ne' hpos.ne',log_exp]
    ring
  change U a+p a^2*U a^2*S (p a^2*U a) = _
  rw [hLogE,ha,hLog]
  field_simp [hpa]
  <;> ring

end UnivariateML.CT1GapLimit

end
