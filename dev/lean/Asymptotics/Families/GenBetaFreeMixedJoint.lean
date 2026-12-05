module

public import Asymptotics.Families.GenBetaFreeMixedUniform
public import Asymptotics.Families.GenBetaConditionalFreeFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaFreeMixedJoint

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalFreeContrast
open GenBetaConditionalTransfer GenBetaHeldPowerMixed GenBetaFreeMixedUniform
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 3)
    (r : ℕ→ℝ) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  (∑ i : Fin n,log (density (threshold (p 0) (z.1/r n))
    (scaledNuisance p e n z.2) (s.obs i w)))-
  ∑ i : Fin n,log (density 0 p (s.obs i w))

noncomputable def endpointContrast (p : V) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (x : ℝ) :=
  let d : Fin n→ℝ := fun i ↦ transform (p 0) (s.obs i w)
  NSBetaMixedContrast.contrast d (p 2) (p 1) (x/r n) 0-
    NSBetaMixedContrast.contrast d (p 2) (p 1) 0 0

noncomputable def separated (p : V) (e : Fin k ↪ Fin 3) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  endpointContrast p r s n w z.1+GenBetaConditionalFreeFit.quadratic p e s n w z.2

theorem truth_endpoint_eq {p : V} (hp : p∈positiveDomain)
    {n : ℕ} (d : Fin n→ℝ) (u : ℝ) (hu : 0<1+u)
    (hg : ∀ i,0<transform (p 0) (d i)+u) :
    (∑ i,log (density (threshold (p 0) u) p (d i))) =
      NSBetaMixedContrast.contrast (fun i ↦ transform (p 0) (d i)) (p 2) (p 1) u 0+
      ∑ i, (log (p 0)-p 0*d i) := by
  have ht (i : Fin n) : threshold (p 0) u<d i :=
    sub_pos.mp ((div_pos (hg i) (mul_pos hp.1 hu)).trans_le
      (physical_clearance hp.1 hu (hg i)))
  have hB : WithLp.toLp 2 ![p 0,p 1,p 2]=p := by ext i; fin_cases i <;> rfl
  have he (i : Fin n) : log (density (threshold (p 0) u) p (d i)) =
      NSBeta.logDensity (-u) 1 (transform (p 0) (d i)) (betaTruth p)+log (p 0)-p 0*d i := by
    have H := logDensity_transfer hp.1 hp.2.2 hp.2.1 (ht i)
    rw [hB,threshold_transform hp.1 hu] at H
    exact H
  rw [← NSBetaMixedContrast.physical_eq _ (p 2) (p 1) u 0 (by simpa using hu)
    (fun i ↦ ⟨hg i,by unfold transform; simp; positivity⟩)]
  simp_rw [he,add_sub_assoc,Finset.sum_add_distrib]
  simp [betaTruth]

theorem contrast_factorization {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (r : ℕ→ℝ) (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F)
    (hd : ∀ i : Fin n,0<s.obs i w) (hu : 0<1+z.1/r n)
    (hg : ∀ i : Fin n,0<transform (p 0) (s.obs i w)+z.1/r n) :
    jointContrast p e r s n w z=endpointContrast p r s n w z.1+
      fixedContrast p e s n w z.2+
      mixedContrast (fun i : Fin n ↦ s.obs i w) p (scaledNuisance p e n z.2)
        (-threshold (p 0) (z.1/r n)) := by
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  let u := z.1/r n
  let t := threshold (p 0) u
  let q := scaledNuisance p e n z.2
  have ht (i : Fin n) : t<d i := sub_pos.mp ((div_pos (hg i) (mul_pos hp.1 hu)).trans_le
    (physical_clearance hp.1 hu (hg i)))
  have h0 (i : Fin n) : 0<transform (p 0) (d i) := by
    unfold transform
    exact sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hp.1 (hd i))))
  have hA := truth_endpoint_eq hp d u hu hg
  have hB := truth_endpoint_eq hp d 0 (by norm_num) (by simpa using h0)
  have ht0 : threshold (p 0) 0=0 := by simp [threshold]
  rw [ht0] at hB
  have he : (∑ i,log (density t q (d i)))-(∑ i,log (density t p (d i))) =
      ∑ i,kernel p q (d i-t) := by
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rw [density,ite_eq_left (ht i),log_exp,density,ite_eq_left (ht i),log_exp]
    unfold kernel
    ring
  change (∑ i,log (density t q (d i)))-(∑ i,log (density 0 p (d i)))=_
  unfold endpointContrast fixedContrast mixedContrast
  dsimp only
  change _ = (NSBetaMixedContrast.contrast (fun i ↦ transform (p 0) (d i)) (p 2) (p 1) u 0-
    NSBetaMixedContrast.contrast (fun i ↦ transform (p 0) (d i)) (p 2) (p 1) 0 0)+
    (∑ i,kernel p q (d i))+(∑ i,(kernel p q (d i+-t)-kernel p q (d i)))
  simp only [← sub_eq_add_neg,Finset.sum_sub_distrib]
  linarith [he,hA,hB]

/-- On a bounded powered-displacement window with positive scaled
clearance, the physical gaps remain comparable uniformly. -/
theorem clearance_ratio {c d u r M δ : ℝ} (hc : 0<c) (hd : 0<d)
    (hr : 0<r) (hδ : 0<δ) (hM : 0≤M) (hu : |u|≤1/2)
    (hU : |u|≤M/r) (hg : δ≤r*(transform c d+u)) :
    d/(1+3*M/δ)≤d-threshold c u := by
  have hw : 0<1+u := by linarith [neg_abs_le u]
  have hg' : 0<transform c d+u := by nlinarith [mul_nonneg hr.le (show 0≤δ by linarith)]
  have hgap := physical_clearance hc hw hg'
  have hδgap : δ/(r*(c*(1+u)))≤d-threshold c u := by
    apply le_trans _ hgap
    rw [← div_div]
    apply div_le_div_of_nonneg_right _ (mul_nonneg hc.le hw.le)
    exact (div_le_iff₀ hr).mpr (by linarith)
  have hpos : 0<d-threshold c u := (div_pos hδ (mul_pos hr (mul_pos hc hw))).trans_le hδgap
  have hshift := (threshold_abs_bound hc hu).trans (div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left hU (by norm_num)) hc.le)
  have H : 2*M/(r*c)≤(3*M/δ)*(d-threshold c u) := by
    have H := mul_le_mul_of_nonneg_left hδgap (show 0≤3*M/δ by positivity)
    have he : 3*M/δ*(δ/(r*(c*(1+u))))=3*M/(r*c*(1+u)) := by
      field_simp [hr.ne',hc.ne',hw.ne',hδ.ne']
    rw [he] at H
    apply le_trans _ H
    apply (div_le_div_iff₀ (mul_pos hr hc) (mul_pos (mul_pos hr hc) hw)).mpr
    have H' := mul_le_mul_of_nonneg_left (show 1+u≤3/2 by linarith [le_abs_self u])
      (show 0≤2*M*(r*c) by positivity)
    nlinarith
  have hS : |threshold c u|≤2*M/(r*c) := hshift.trans_eq (by ring)
  apply (div_le_iff₀ (show 0<1+3*M/δ by positivity)).mpr
  nlinarith [le_abs_self (threshold c u)]

end Asymptotics.GenBetaFreeMixedJoint
