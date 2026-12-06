module
public import Asymptotics.Families.LeftPGWThresholdLinear
public import Asymptotics.Families.LeftInvBurrPoisson

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdLayerBound
open LeftPGWThresholdLocal PowerLayerContactClearance WeibullClan Twopiece4GedProfilePath
local notation "sp" => GB2LayerCommon.softplus

theorem softplus_reflect (x : ℝ) : sp x=x+sp (-x) := by
  have H := GB2LayerCommon.softplus_split x
  have H' := GB2LayerCommon.softplus_split (-x)
  rw [abs_neg] at H'
  have he : max x 0-max (-x) 0=x := by
    rcases le_total 0 x with h|h <;> simp [max_eq_left,max_eq_right,h,neg_nonpos.mpr,neg_nonneg.mpr]
  linarith

theorem softplus_upper (x : ℝ) : sp x≤exp x := by
  unfold GB2LayerCommon.softplus
  linarith [log_le_sub_one_of_pos (show 0<1+exp x by positivity)]

theorem hazard_remainder (t δ : ℝ) (hδ : |δ|≤1) :
    |hazardLoss (t+δ)-hazardLoss t-(1-exp t)*δ|≤exp t*δ^2 := by
  have he : hazardLoss (t+δ)-hazardLoss t-(1-exp t)*δ= -exp t*(exp δ-1-δ) := by
    unfold hazardLoss
    rw [exp_add]
    ring
  rw [he,abs_mul,abs_neg,abs_of_pos (exp_pos _)]
  exact mul_le_mul_of_nonneg_left (abs_exp_sub_one_sub_id_le hδ) (exp_pos _).le

/-- Uniform deterministic comparison with the Poisson softplus layer.
The nonlinear hazard contribution is a linear bulk drift plus a
weighted contact sum and a quadratic empirical-moment remainder. -/
theorem window_error {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {k b z S : ℝ} (hk : 0<k) (hb : 0<b) (hz : z∈Icc 0 S)
    (hsmall : k/b*(S+exp S)≤1) (hbk : 2*k≤b) :
    let M := first hn y
    let v := M+z/b
    let q : PGW.Param := (b,v,k/b)
    |F y q-sharp y k M-
      (drift hn y k*(z/b)-∑ i,sp (z-b*(y i-M)))|
      ≤ (k/b)*exp S*(∑ i,exp (-(b/2)*(y i-M)))+
        (k/b*(S+exp S))^2*(∑ i,exp (k*(y i-M))) := by
  dsimp only
  let M := first hn y
  let v := M+z/b
  let q : PGW.Param := (b,v,k/b)
  have hq : q∈chartDomain := ⟨hb,div_pos hk hb⟩
  let P (i : Fin n) := sp (z-b*(y i-M))
  let t (i : Fin n) := k*(y i-M)
  let δ (i : Fin n) := k/b*(P i-z)
  have hP (i : Fin n) : 0≤P i ∧ P i≤exp S := by
    refine ⟨(le_max_right _ _).trans (softplus_contact _).le,?_⟩
    exact (softplus_upper _).trans (exp_le_exp.mpr (by
      have H := mul_nonneg hb.le (sub_nonneg.mpr (first_le hn y i))
      change z-b*(y i-M)≤S
      linarith [hz.2]))
  have hδ (i : Fin n) : |δ i|≤k/b*(S+exp S) := by
    unfold δ
    rw [abs_mul,abs_of_nonneg (div_nonneg hk.le hb.le)]
    apply mul_le_mul_of_nonneg_left _ (div_nonneg hk.le hb.le)
    exact (abs_sub _ _).trans (by rw [abs_of_nonneg (hP i).1,abs_of_nonneg hz.1]; linarith [(hP i).2,hz.2])
  have hpoint (i : Fin n) : PGW.logChartDensity (y i) q=log k-P i+hazardLoss (t i+δ i) := by
    rw [point_split _ hq]
    dsimp [q,v]
    have he : b*(M+z/b-y i)=z-b*(y i-M) := by field_simp [hb.ne']; ring
    have h' : b*(y i-(M+z/b))=-(z-b*(y i-M)) := by field_simp [hb.ne']; ring
    rw [show b*(k/b)=k by field_simp [hb.ne'],he,h',softplus_reflect (-(z-b*(y i-M)))]
    change log k-P i+hazardLoss (k/b*(-(z-b*(y i-M))+sp (- -(z-b*(y i-M)))))=_
    rw [neg_neg]
    have H : k/b*(-(z-b*(y i-M))+sp (z-b*(y i-M)))=t i+δ i := by
      unfold t δ P
      field_simp [hb.ne']
      ring
    rw [H]
  have hErr (i : Fin n) :
      |hazardLoss (t i+δ i)-hazardLoss (t i)-k/b*z*(exp (t i)-1)|
      ≤ k/b*exp S*exp (-(b/2)*(y i-M))+(k/b*(S+exp S))^2*exp (t i) := by
    have H := hazard_remainder (t i) (δ i) ((hδ i).trans hsmall)
    let E := hazardLoss (t i+δ i)-hazardLoss (t i)-(1-exp (t i))*δ i
    have hE : hazardLoss (t i+δ i)-hazardLoss (t i)-k/b*z*(exp (t i)-1)=E-(k/b)*(exp (t i)-1)*P i := by unfold E δ; ring
    rw [hE]
    have ht0 : 0≤t i := mul_nonneg hk.le (sub_nonneg.mpr (first_le hn y i))
    have hU : 0≤(k/b)*(exp (t i)-1)*P i :=
      mul_nonneg (mul_nonneg (div_nonneg hk.le hb.le) (sub_nonneg.mpr (one_le_exp_iff.mpr ht0))) (hP i).1
    have hT : exp (t i)*P i≤exp S*exp (-(b/2)*(y i-M)) := by
      have h := mul_le_mul_of_nonneg_left (softplus_upper (z-b*(y i-M))) (exp_pos (t i)).le
      unfold P
      apply h.trans
      rw [← exp_add,← exp_add]
      apply exp_le_exp.mpr
      unfold t
      have H := mul_le_mul_of_nonneg_right (show k≤b/2 by linarith) (sub_nonneg.mpr (first_le hn y i))
      linarith [hz.2]
    have hT' : (k/b)*(exp (t i)-1)*P i≤k/b*exp S*exp (-(b/2)*(y i-M)) := by
      have h := mul_le_mul_of_nonneg_right (show exp (t i)-1≤exp (t i) by linarith) (hP i).1
      have H := mul_le_mul_of_nonneg_left (h.trans hT) (div_nonneg hk.le hb.le)
      nlinarith only [H]
    have hR : |E|≤(k/b*(S+exp S))^2*exp (t i) := by
      have h := pow_le_pow_left₀ (abs_nonneg _) (hδ i) 2
      rw [sq_abs] at h
      exact H.trans (by simpa [mul_comm] using mul_le_mul_of_nonneg_right h (exp_pos (t i)).le)
    exact (abs_sub _ _).trans (by rw [abs_of_nonneg hU]; linarith only [hT',hR])
  have heq : F y q-sharp y k M-(drift hn y k*(z/b)-∑ i,P i)=
      ∑ i,(hazardLoss (t i+δ i)-hazardLoss (t i)-k/b*z*(exp (t i)-1)) := by
    unfold F sharp UnivariateML.PGWEnvelope.thresholdProduct drift
    simp_rw [hpoint]
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum]
    change (∑ i,log k)-(∑ i,P i)+(∑ i,hazardLoss (t i+δ i))-
      ((∑ i,log k)+(∑ i,hazardLoss (t i)))-(k*((∑ i,exp (t i))-(∑ i,1))*(z/b)-(∑ i,P i))=_
    ring
  change |F y q-sharp y k M-(drift hn y k*(z/b)-∑ i,P i)|≤_
  rw [heq]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hErr i)
  simp only [Finset.sum_add_distrib,← Finset.mul_sum] at H
  exact H

#print axioms window_error
end Asymptotics.LeftPGWThresholdLayerBound
