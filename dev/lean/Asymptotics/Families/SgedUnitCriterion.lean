module
public import Asymptotics.Families.SgedUnitShapeDerivative
public import Asymptotics.Families.SgedFixedShapeJoint
import Mathlib.Analysis.Calculus.FDeriv.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law width logDensity)
local notation "V" => EuclideanSpace ℝ (Fin 4)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

def unitTruth (p : Parameter) : V := WithLp.toLp 2 ![p.2.1,1,1,1]
def unitOpen : Set V := {u | 0<u 1 ∧ 0<u 2 ∧ 0<u 3}
def unitDomain : Set V := {u | 0<u 1 ∧ 0<u 2 ∧ 1≤u 3}
theorem unitOpen_open : IsOpen unitOpen :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
  ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)))
theorem unitTruth_mem (p : Parameter) : unitTruth p∈unitOpen := by
  change (0:ℝ)<1 ∧ 0<1 ∧ 0<1; norm_num
noncomputable def unitChart (p : Parameter) (u : V) : Parameter :=
  (u 3,u 0,p.2.2.1*(u 1)^(-1/u 3),p.2.2.2*(u 2)^(-1/u 3))
noncomputable def unitNormalizer (p : Parameter) (u : V) :=
  -log (width (unitChart p u))-log (Gamma (1+1/u 3))
noncomputable def unitCriterion (p : Parameter) (x : ℝ) (u : V) :=
  unitNormalizer p u-u 1*(max (u 0-x) 0/p.2.2.1)^(u 3)-u 2*(max (x-u 0) 0/p.2.2.2)^(u 3)
theorem unitChart_mem {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈unitOpen) :
    unitChart p u∈domain :=
  ⟨hu.2.2,mul_pos hp.2.1 (rpow_pos_of_pos hu.1 _),mul_pos hp.2.2 (rpow_pos_of_pos hu.2.1 _)⟩
theorem unitChart_truth {p : Parameter} (hv : p.1=1) : unitChart p (unitTruth p)=p := by
  simp [unitChart,unitTruth]
  exact Prod.ext hv.symm rfl
theorem unitCriterion_eq {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈unitOpen) (x : ℝ) :
    unitCriterion p x u=logDensity x (unitChart p u) := by
  unfold unitCriterion unitNormalizer logDensity SgedKernel.loss unitChart
  change _ = -log (width (u 3,u 0,p.2.2.1*(u 1)^(-1/u 3),p.2.2.2*(u 2)^(-1/u 3)))-log (Gamma (1+1/u 3))-
    ((max (u 0-x) 0/(p.2.2.1*(u 1)^(-1/u 3)))^(u 3)+(max (x-u 0) 0/(p.2.2.2*(u 2)^(-1/u 3)))^(u 3))
  rw [relative_power hu.2.2 hp.2.1 hu.1 (le_max_right _ _),
    relative_power hu.2.2 hp.2.2 hu.2.1 (le_max_right _ _)]
  ring

theorem unitNormalizer_derivative {p : Parameter} (hp : p∈domain) :
    HasFDerivAt (unitNormalizer p)
      (leftFraction p • pr 1+rightFraction p • pr 2+deriv Gamma 2 • pr 3) (unitTruth p) := by
  let t := unitTruth p
  have hc (i : Fin 4) : HasFDerivAt (fun u : V ↦ u i) (pr i) t := (pr i).hasFDerivAt
  have hv : HasFDerivAt (fun u : V ↦ -1/u 3) (pr 3) t := by
    have h := (hasDerivAt_inv (x := (1:ℝ)) one_ne_zero).comp_hasFDerivAt t (hc 3)
    have h' := h.const_mul (-1)
    convert h' using 1 <;> simp [t,unitTruth,div_eq_mul_inv,ContinuousLinearMap.ext_iff]
  have hw (i : Fin 4) (hi : i=1 ∨ i=2) :
      HasFDerivAt (fun u : V ↦ (u i)^(-1/u 3)) (-pr i) t := by
    have h := (hc i).rpow hv (by rcases hi with rfl|rfl <;> simp [t,unitTruth]) 
    rcases hi with rfl|rfl <;> (convert h using 1 <;> simp [t,unitTruth,ContinuousLinearMap.ext_iff,Function.comp_def])
  have hW := ((hw 1 (Or.inl rfl)).const_mul p.2.2.1).add ((hw 2 (Or.inr rfl)).const_mul p.2.2.2)
  have hlogW := hW.log (by simpa [t,unitTruth,width] using (width_pos hp).ne')
  have hG0 := ((hasDerivAt_inv (x := (1:ℝ)) one_ne_zero).comp_hasFDerivAt t (hc 3)).const_add 1
  have hG : HasFDerivAt (fun u : V ↦ Gamma (1+1/u 3)) (-deriv Gamma 2 • pr 3) t := by
    have hΓ : HasDerivAt Gamma (deriv Gamma 2) (1+1/t 3) := by
      rw [show 1+1/t 3=2 by norm_num [t,unitTruth]]
      exact (hasDerivAt_Gamma_of_pos (show (0:ℝ)<2 by norm_num)).congr_deriv
        (hasDerivAt_Gamma_of_pos (show (0:ℝ)<2 by norm_num)).deriv.symm
    have h := hΓ.comp_hasFDerivAt t
      (show HasFDerivAt (fun u : V ↦ 1+1/u 3) (-pr 3) t by
        simpa [t,unitTruth,one_div,neg_one_smul] using hG0)
    convert h using 1 <;> simp [t,unitTruth,ContinuousLinearMap.ext_iff,Function.comp_def]
  have hlogG := hG.log (by norm_num [t,unitTruth,Gamma_nat_eq_factorial])
  have h := hlogW.neg.sub hlogG
  apply h.congr_fderiv
  ext u
  simp [t,unitTruth,width,leftFraction,rightFraction,Gamma_nat_eq_factorial,div_eq_mul_inv]
  rw [show (1+1:ℝ)=2 by norm_num,show Gamma (2:ℝ)=1 by simpa [Gamma_nat_eq_factorial] using Gamma_nat_eq_factorial 1]
  ring

theorem unitCriterion_deriv {p : Parameter} (hp : p∈domain) (hv : p.1=1) {x : ℝ} (hx : x≠p.2.1) :
    HasFDerivAt (unitCriterion p x) (innerSL ℝ (unitScore p x)) (unitTruth p) := by
  let t := unitTruth p
  have hc (i : Fin 4) : HasFDerivAt (fun u : V ↦ u i) (pr i) t := (pr i).hasFDerivAt
  have hn := unitNormalizer_derivative hp
  rcases lt_or_gt_of_ne hx with hx|hx
  · let z := (p.2.1-x)/p.2.2.1
    have hz : 0<z := div_pos (sub_pos.mpr hx) hp.2.1
    have hd : HasFDerivAt (fun u : V ↦ (u 0-x)/p.2.2.1) ((p.2.2.1)⁻¹ • pr 0) t := by
      simpa [div_eq_mul_inv,mul_comm] using ((hc 0).sub_const x).const_mul (p.2.2.1)⁻¹
    have hpow := hd.rpow (hc 3) (by simpa [t,unitTruth,z] using hz)
    have hloss := (hc 1).mul hpow
    have h := hn.sub hloss
    have he : (fun u : V ↦ unitNormalizer p u-u 1*((u 0-x)/p.2.2.1)^(u 3))=ᶠ[𝓝 t] unitCriterion p x := by
      have hpos : ∀ᶠ u : V in 𝓝 t, x<u 0 := (PiLp.continuous_apply 2 _ 0).continuousAt.eventually (Ioi_mem_nhds hx)
      filter_upwards [hpos,unitOpen_open.mem_nhds (unitTruth_mem p)] with u hu huD
      simp [unitCriterion,max_eq_left (sub_nonneg.mpr hu.le),max_eq_right (sub_nonpos.mpr hu.le),zero_rpow huD.2.2.ne']
    apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
    ext u
    change _=⟪unitScore p x,u⟫
    rw [unitScore_inner,fixedScore_left hp _ hx,hv,unitShapeScore,unitLogPower_integral hp hv,unitLogPower,unitLoss_left hx]
    simp [t,unitTruth,z]
    field_simp [hp.2.1.ne']
    ring
  · let z := (x-p.2.1)/p.2.2.2
    have hz : 0<z := div_pos (sub_pos.mpr hx) hp.2.2
    have hd : HasFDerivAt (fun u : V ↦ (x-u 0)/p.2.2.2) (-((p.2.2.2)⁻¹ • pr 0)) t := by
      simpa [div_eq_mul_inv,mul_comm] using ((hc 0).const_sub x).const_mul (p.2.2.2)⁻¹
    have hpow := hd.rpow (hc 3) (by simpa [t,unitTruth,z] using hz)
    have hloss := (hc 2).mul hpow
    have h := hn.sub hloss
    have he : (fun u : V ↦ unitNormalizer p u-u 2*((x-u 0)/p.2.2.2)^(u 3))=ᶠ[𝓝 t] unitCriterion p x := by
      have hpos : ∀ᶠ u : V in 𝓝 t, u 0<x := (PiLp.continuous_apply 2 _ 0).continuousAt.eventually (Iio_mem_nhds hx)
      filter_upwards [hpos,unitOpen_open.mem_nhds (unitTruth_mem p)] with u hu huD
      simp [unitCriterion,max_eq_left (sub_nonneg.mpr hu.le),max_eq_right (sub_nonpos.mpr hu.le),zero_rpow huD.2.2.ne']
    apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
    ext u
    change _=⟪unitScore p x,u⟫
    rw [unitScore_inner,fixedScore_right hp _ hx,hv,unitShapeScore,unitLogPower_integral hp hv,unitLogPower,unitLoss_right hx]
    simp [t,unitTruth,z]
    field_simp [hp.2.2.ne']
    ring
end Asymptotics.SgedSubunit
end
