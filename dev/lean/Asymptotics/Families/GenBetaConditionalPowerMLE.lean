module

public import Asymptotics.Families.GenBetaConditionalFreeFit
public import Asymptotics.Families.NSBetaConditionalJointFit
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalPowerMLE
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Sharp curvature bound for the generator. The factor two in the
usual local majorant is not enough to prove global concavity. -/
theorem curvature_le {a : ℝ} (ha : 0<a) (z : ℝ) :
    Kumar.h a z≤(a⁻¹)^2 := by
  let v := a*exp z
  have hv : 0<v := mul_pos ha (exp_pos _)
  have hs := Real.self_le_sinh_iff.mpr (show 0≤v/2 by positivity)
  have he : 1-exp (-v)=exp (-v/2)*(2*sinh (v/2)) := by
    rw [sinh_eq]
    have h1 : exp (-v/2)*exp (v/2)=1 := by rw [← exp_add,show -v/2+v/2=0 by ring,exp_zero]
    have h2 : exp (-v/2)*exp (-(v/2))=exp (-v) := by rw [← exp_add]; congr 1; ring
    calc
      _ = exp (-v/2)*exp (v/2)-exp (-v/2)*exp (-(v/2)) := by rw [h1,h2]
      _ = _ := by ring
  have hB : v*exp (-v/2)≤Kumar.base a z := by
    change v*exp (-v/2)≤1-exp (-v)
    rw [he]
    have h := mul_le_mul_of_nonneg_left (show v≤2*sinh (v/2) by linarith) (exp_pos (-v/2)).le
    simpa [mul_comm] using h
  have hSq := pow_le_pow_left₀ (mul_nonneg hv.le (exp_pos _).le) hB 2
  have hExp : exp (-v/2)^2=exp (-v) := by rw [pow_two,← exp_add]; congr 1; ring
  rw [mul_pow,hExp] at hSq
  unfold Kumar.h
  apply (div_le_iff₀ (sq_pos_of_pos (Kumar.base_pos ha z))).mpr
  have H := mul_le_mul_of_nonneg_left hSq (sq_nonneg a⁻¹)
  dsimp [v] at H
  have hEq : a⁻¹^2*((a*exp z)^2*exp (-(a*exp z)))=(exp z)^2*exp (-(a*exp z)) := by
    field_simp [ha.ne']
  rw [hEq] at H
  exact H

noncomputable def powerKernel (b c z a : ℝ) :=
  log a-UnivariateML.Beta.logBeta (b,c)-a*b*exp z+(c-1)*log (Kumar.base a z)+z

theorem powerKernel_concave {b c : ℝ} (hb : 0<b) (hc : 0<c) (hc1 : c<1) (z : ℝ) :
    ConcaveOn ℝ (Ioi 0) (powerKernel b c z) := by
  let f := powerKernel b c z
  let g := fun a : ℝ ↦ a⁻¹-b*exp z+(c-1)*Kumar.r a z
  let h := fun a : ℝ ↦ -(a⁻¹)^2-(c-1)*Kumar.h a z
  have hF (a : ℝ) (ha : 0<a) : HasDerivAt f (g a) a := by
    have H := ((((Real.hasDerivAt_log ha.ne').sub_const (UnivariateML.Beta.logBeta (b,c))).sub
      (((hasDerivAt_id a).mul_const b).mul_const (exp z))).add
      ((Kumar.hasDerivAt_log_base ha z).const_mul (c-1))).add_const z
    convert H using 1
    · rfl
    · simp [g]
  have hG (a : ℝ) (ha : 0<a) : HasDerivAt g (h a) a := by
    have H := (((hasDerivAt_id a).inv ha.ne').sub_const (b*exp z)).add
      ((Kumar.hasDerivAt_r ha z).const_mul (c-1))
    convert H using 1
    · rfl
    · dsimp [h]
      rw [inv_pow]
      ring
  apply concaveOn_of_hasDerivWithinAt2_nonpos (convex_Ioi (0:ℝ)) (f':=g) (f'':=h)
  · exact fun a ha ↦ (hF a ha).continuousAt.continuousWithinAt
  · exact fun a ha ↦ (hF a (interior_subset ha)).hasDerivWithinAt
  · exact fun a ha ↦ (hG a (interior_subset ha)).hasDerivWithinAt
  · intro a ha
    have ha' : 0<a := interior_subset ha
    have H := mul_le_mul_of_nonneg_left (curvature_le ha' z) (show 0≤1-c by linarith)
    dsimp [h]
    nlinarith [mul_nonneg hc.le (sq_nonneg a⁻¹)]

def domain (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) : Set F :=
  {v | scaledNuisance p e n v∈positiveDomain}

theorem held_eq (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (v : F) {i : Fin 3}
    (hi : i∉range e) : scaledNuisance p e n v i=p i := by
  change p i+(sqrt (n:ℝ))⁻¹*(Held.includeCoordinates e v i)=p i
  rw [Held.includeCoordinates_held e v hi,mul_zero,add_zero]

/-- Concavity in the power on the actual physical nuisance slice
with both beta shapes held at a subunit upper shape. -/
theorem physical_concave {p : V} (hp : p∈positiveDomain) (ha : p 2<1) (e : Fin k ↪ Fin 3)
    (he1 : (1:Fin 3)∉range e) (he2 : (2:Fin 3)∉range e)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) (m : ℝ) (hstrict : ∀ i,i≠j → m<d i) :
    ConcaveOn ℝ (domain p e n) (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
      log (density m (scaledNuisance p e n v) (d i))) := by
  have haff (x y : F) (a b : ℝ) (hab : a+b=1) :
      scaledNuisance p e n (a•x+b•y)=a•scaledNuisance p e n x+b•scaledNuisance p e n y := by
    unfold scaledNuisance
    rw [map_add,map_smul,map_smul]
    have h : b = 1-a := by linarith
    subst b
    module
  have hdom : Convex ℝ (domain p e n) := by
    intro x hx y hy a b ha hb hab
    have hx' : scaledNuisance p e n x∈positiveDomain := hx
    have hy' : scaledNuisance p e n y∈positiveDomain := hy
    change scaledNuisance p e n (a•x+b•y)∈positiveDomain
    rw [haff x y a b hab]
    have h (i : Fin 3) (hi : 0<scaledNuisance p e n x i) (hj : 0<scaledNuisance p e n y i) :
        0<(a•scaledNuisance p e n x+b•scaledNuisance p e n y) i := by
      change 0<a*scaledNuisance p e n x i+b*scaledNuisance p e n y i
      by_cases h : 0<a
      · exact add_pos_of_pos_of_nonneg (mul_pos h hi) (mul_nonneg hb hj.le)
      · exact add_pos_of_nonneg_of_pos (mul_nonneg ha hi.le) (mul_pos (by linarith) hj)
    exact ⟨h 0 hx'.1 hy'.1,h 1 hx'.2.1 hy'.2.1,h 2 hx'.2.2 hy'.2.2⟩
  refine ⟨hdom,?_⟩
  intro x hx y hy a b ha' hb' hab
  simp only [smul_eq_mul,Finset.mul_sum,← Finset.sum_add_distrib]
  -- Each retained observation differs from the power kernel by a
  -- parameter-independent log-Jacobian.
  apply Finset.sum_le_sum
  intro i hi
  let z := log (d i-m)
  let qx := scaledNuisance p e n x
  let qy := scaledNuisance p e n y
  let qz := scaledNuisance p e n (a•x+b•y)
  have hx' : qx∈positiveDomain := hx
  have hy' : qy∈positiveDomain := hy
  have he (v : F) : log (density m (scaledNuisance p e n v) (d i))=
      powerKernel (p 1) (p 2) z (scaledNuisance p e n v 0)-z := by
    rw [density,ite_eq_left (hstrict _ (Finset.mem_erase.mp hi).1),log_exp]
    unfold logDensity powerKernel
    rw [held_eq p e n v he1,held_eq p e n v he2]
  rw [he,he,he]
  have H := (powerKernel_concave hp.2.1 hp.2.2 ha z).2
    (x:=qx 0) (y:=qy 0) hx'.1 hy'.1 ha' hb' hab
  have hz : qz 0=a*qx 0+b*qy 0 := by
    dsimp [qz,qx,qy]
    rw [haff x y a b hab]
    rfl
  change a*powerKernel (p 1) (p 2) z (qx 0)+b*powerKernel (p 1) (p 2) z (qy 0)≤
    powerKernel (p 1) (p 2) z (a*qx 0+b*qy 0) at H
  change a*(powerKernel (p 1) (p 2) z (qx 0)-z)+b*(powerKernel (p 1) (p 2) z (qy 0)-z)≤
    powerKernel (p 1) (p 2) z (qz 0)-z
  rw [hz]
  nlinarith [congrArg (fun x : ℝ ↦ x*z) hab]



theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he1 : (1:Fin 3)∉range e) (he2 : (2:Fin 3)∉range e)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w)))
            (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax⟩ := GenBetaConditionalFreeFit.physical_fit hp ha e s
  refine ⟨m,hm,hlim,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hgood
  obtain ⟨hD,j,hj,hstrict,hM⟩ := hgood
  exact hw ⟨hD,j,hj,hstrict,NSBetaConditionalJointFit.local_max_global
    (physical_concave hp.1 ha e he1 he2 (fun i ↦ s.obs i w) j
      (Threshold.sampleMin s n w) hstrict) hD hM⟩

end Asymptotics.GenBetaConditionalPowerMLE
