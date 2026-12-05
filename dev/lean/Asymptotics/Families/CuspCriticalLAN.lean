module

public import Asymptotics.Families.CuspDeterministicUniform
public import Asymptotics.Families.CuspFamilyExperiment

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Metric
open scoped ENNReal NNReal

namespace Asymptotics.Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

local notation "K" => Metric.closedBall (0:ℝ) 1

noncomputable def centeredUnitContrast (sample : IIDSample P ν) (D : ℕ→ℝ→X→ℝ)
    (n : ℕ) (w : Ω) :=
  ∑ i ∈ Finset.range n,(D n 1 (sample.obs i w)-∫ x,D n 1 x ∂ν)

/-- Uniform scalar LAN on every bounded local index set at the critical
cusp. Hypotheses are the population two-index moment asymptotic, a
uniform local moment modulus, and density normalization. -/
theorem critical_LAN_uniform (sample : IIDSample P ν) (D : ℕ→ℝ→X→ℝ)
    (hm : ∀ n t, Measurable (D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (h0 : ∀ n x,D n 0 x=0)
    (hcont : ∀ n x,Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x,D n t x ∂ν))
    {J : ℝ} (hJ : 0<J)
    (hlim : ∀ s t : ℝ, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n s x-D n t x)^2 ∂ν)
      atTop (𝓝 (J*(s-t)^2)))
    (hnorm : ∀ n t, (∫ x,exp (D n t x) ∂ν)=1)
    (R : ℝ) (hR : 0<R) (M : ℝ≥0)
    (hmod : ∀ᶠ n : ℕ in atTop, ∀ s t : K,
      (n:ℝ)*∫ x,(D n (R*(s:ℝ)) x-D n (R*(t:ℝ)) x)^2 ∂ν ≤ (M:ℝ)*dist s t^(3/2:ℝ))
    (hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ t : K, ∀ x, |D n (R*(t:ℝ)) x|<ε)
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ t : ℝ, |t|≤R ∧ ε≤|(∑ i ∈ Finset.range n,D n t (sample.obs i w)) -
      (t*centeredUnitContrast sample D n w-J*t^2/2)|}) atTop (𝓝 0) := by
  let F (n : ℕ) (t : K) (x : X) := sqrt (n:ℝ)*D n (R*(t:ℝ)) x
  let f (n : ℕ) (t : K) (x : X) := D n (R*(t:ℝ)) x
  let g (t : K) := J*(R*(t:ℝ))^2
  have hF2 (n : ℕ) (t : K) : MemLp (F n t) 2 ν := (h2 n _).const_mul _
  have hg : Continuous g := by unfold g; fun_prop
  have hFmod : ∀ᶠ n : ℕ in atTop, ∀ s t : K,
      (∫ x,(F n s x-F n t x)^2 ∂ν)≤(M:ℝ)*dist s t^(3/2:ℝ) := by
    filter_upwards [hmod] with n h s t
    unfold F
    simp_rw [← mul_sub,mul_pow,sq_sqrt (Nat.cast_nonneg n)]
    rw [integral_const_mul]
    exact h s t
  let z : K := ⟨0,Metric.mem_closedBall_self zero_le_one⟩
  have hFbound : ∀ᶠ n in atTop, ∀ t : K,(∫ x,(F n t x)^2 ∂ν)≤(M:ℝ) := by
    filter_upwards [hFmod] with n hn t
    have h := hn t z
    have hz (x : X) : F n z x=0 := by simp [F,z,h0]
    simp only [hz,sub_zero] at h
    exact h.trans (mul_le_of_le_one_right M.coe_nonneg
      (rpow_le_one ((by positivity):0≤dist t z) (show dist t z≤1 from t.property) (by norm_num)))
  have hFpt (t : K) : Tendsto (fun n ↦ ∫ x,(F n t x)^2 ∂ν) atTop (𝓝 (g t)) := by
    have h := hlim (R*(t:ℝ)) 0
    simpa [F,g,h0,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] using h
  have hquad := uniform_sq_moment_limit F g hF2 hg (by norm_num : 0<(3/2:ℝ)) M.coe_nonneg hFmod hFbound hFpt
  have hfbound : ∀ᶠ n : ℕ in atTop, ∀ t : K,(n:ℝ)*∫ x,(f n t x)^2 ∂ν≤(M:ℝ) := by
    filter_upwards [hFbound] with n hn t
    simpa [F,f,mul_pow,sq_sqrt (Nat.cast_nonneg n),integral_const_mul] using hn t
  have hmean' := normalized_mean_uniform f (fun n t ↦ h2 n _) (fun n t ↦ hnorm n _)
    hsmall M.coe_nonneg hfbound
  have hdrift : ∀ᶠ n : ℕ in atTop, ∀ t : K,
      |(n:ℝ)*∫ x,f n t x ∂ν + g t/2|<ε/2 := by
    filter_upwards [hquad (ε/2) (half_pos hε),hmean' (ε/4) (by positivity)] with n hq hM t
    have hhq := hq t
    simp only [F,mul_pow,sq_sqrt (Nat.cast_nonneg n),integral_const_mul] at hhq
    change |(n:ℝ)*∫ x,(f n t x)^2 ∂ν-g t|<ε/2 at hhq
    have H := abs_add_le ((n:ℝ)*∫ x,f n t x ∂ν + (n:ℝ)/2*∫ x,(f n t x)^2 ∂ν)
      ((g t-(n:ℝ)*∫ x,(f n t x)^2 ∂ν)/2)
    rw [show (n:ℝ)*(∫ x,f n t x ∂ν)+(n:ℝ)/2*(∫ x,(f n t x)^2 ∂ν)+
      (g t-(n:ℝ)*(∫ x,(f n t x)^2 ∂ν))/2=(n:ℝ)*(∫ x,f n t x ∂ν)+g t/2 by ring,
      abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),abs_sub_comm] at H
    linarith [hM t,hhq]
  have hC := critical_uniform_centered sample D hm h2 h0 hcont hmean hJ hlim R hR M hmod (ε/2) (half_pos hε)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hC
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hdrift] with n hn
  apply measure_mono
  intro w hw
  obtain ⟨t,ht,hbad⟩ := hw
  let u : K := ⟨t/R,by rw [mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hR]; exact (div_le_one hR).mpr ht⟩
  have hu : R*(u:ℝ)=t := by dsimp [u]; field_simp
  refine ⟨u,?_⟩
  have hd := hn u
  rw [show (∫ x,f n u x ∂ν)=∫ x,D n t x ∂ν by simp [f,hu],show g u=J*t^2 by simp [g,hu]] at hd
  simp only [hu]
  change ε/2≤|(∑ i ∈ Finset.range n,(D n t (sample.obs i w)-∫ x,D n t x ∂ν))-t*centeredUnitContrast sample D n w|
  by_contra! hc
  have H := abs_add_le ((∑ i ∈ Finset.range n,(D n t (sample.obs i w)-∫ x,D n t x ∂ν))-
      t*centeredUnitContrast sample D n w) ((n:ℝ)*∫ x,D n t x ∂ν+J*t^2/2)
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at H hc
  have he : (∑ i ∈ Finset.range n,D n t (sample.obs i w))-
      (n:ℝ)*(∫ x,D n t x ∂ν)-t*centeredUnitContrast sample D n w+
      ((n:ℝ)*(∫ x,D n t x ∂ν)+J*t^2/2)=
      (∑ i ∈ Finset.range n,D n t (sample.obs i w))-(t*centeredUnitContrast sample D n w-J*t^2/2) := by ring
  rw [he] at H
  linarith

end Asymptotics.Cusp
end
