module
public import Asymptotics.Families.SgedFixedShapeMean
public import Asymptotics.Families.EmpiricalLinear
public import Asymptotics.Families.TailShell
public import Asymptotics.Families.GedCuspLocationLimit
import all Asymptotics.Families.TailShell
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "K" => Metric.closedBall (0:V) 1
local notation "K₁" => Metric.closedBall (0:U) 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def projectFixed (u : K) : K₁ := ⟨Held.scalar (u.val 0),by
  rw [Metric.mem_closedBall,dist_zero_right,GedSubunit.norm_coord]
  exact (PiLp.norm_apply_le u.val 0).trans (by have h := Metric.mem_closedBall.mp u.property; rwa [dist_zero_right] at h)⟩

noncomputable def halfShell (p : Parameter) (left : Bool) (r : ℝ) (u : K₁) (x : ℝ) :=
  shellClass (fun x u ↦ halfCriterion p left x (u 0)) (fun x ↦ Held.scalar (sideScore p left x)) (Held.scalar p.2.1) r u x

theorem halfShell_value (p : Parameter) (left : Bool) (r : ℝ) (u : K) (x : ℝ) :
    halfShell p left r (projectFixed u) x =
      (halfDelta p left (r*u.val 0) x-sideScore p left x*(r*u.val 0))/r := by
  unfold halfShell shellClass shellResidual halfDelta projectFixed
  rw [GedSubunit.scalar_inner]
  rfl

theorem halfShell_integrable {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (left : Bool) (r : ℝ) (u : K) : Integrable (halfShell p left r (projectFixed u)) (law p) := by
  let := probability hp
  change Integrable (fun x ↦ halfShell p left r (projectFixed u) x) (law p)
  simp_rw [halfShell_value]
  exact ((halfDelta_integrable hp hv1 left _).sub ((sideScore_memLp hp hv left).integrable (by norm_num) |>.mul_const _)).div_const _

theorem fixed_shell_decompose {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) (r : ℝ) (hr : 0<r) (n : ℕ) (w : Ω) (u : K) :
    empiricalProcess sample (shellClass (fixedCriterion p) (fixedScore p) (fixedTruth p) r) n u w =
      (1+r*u.val 1)*empiricalProcess sample (halfShell p true r) n (projectFixed u) w+
      (1+r*u.val 2)*empiricalProcess sample (halfShell p false r) n (projectFixed u) w+
      (r*u.val 1*u.val 0)*centeredSum sample (sideScore p true) n w+
      (r*u.val 2*u.val 0)*centeredSum sample (sideScore p false) n w := by
  let := probability hp
  let A := halfShell p true r (projectFixed u)
  let B := halfShell p false r (projectFixed u)
  let a := 1+r*u.val 1
  let b := 1+r*u.val 2
  let c := r*u.val 1*u.val 0
  let d := r*u.val 2*u.val 0
  let k := normalizerResidual p (r • u.val)/r
  have he (x : ℝ) : shellClass (fixedCriterion p) (fixedScore p) (fixedTruth p) r u x =
      a*A x+b*B x+c*sideScore p true x+d*sideScore p false x+k := by
    unfold shellClass
    rw [fixed_residual_eq]
    dsimp [A,B,a,b,c,d,k]
    rw [halfShell_value,halfShell_value]
    simp only [PiLp.smul_apply]
    field_simp
    ring
  have hA := halfShell_integrable hp hv hv1 true r u
  have hB := halfShell_integrable hp hv hv1 false r u
  have hL := (sideScore_memLp hp hv true).integrable (by norm_num)
  have hR := (sideScore_memLp hp hv false).integrable (by norm_num)
  have hAB : Integrable (fun x ↦ a*A x+b*B x) (law p) := (hA.const_mul _).add (hB.const_mul _)
  have hABC : Integrable (fun x ↦ a*A x+b*B x+c*sideScore p true x) (law p) := hAB.add (hL.const_mul _)
  have hABCD : Integrable (fun x ↦ a*A x+b*B x+c*sideScore p true x+d*sideScore p false x) (law p) := hABC.add (hR.const_mul _)
  rw [← centeredSum_empirical,← centeredSum_empirical,← centeredSum_empirical]
  change centeredSum sample (fun x ↦ shellClass (fixedCriterion p) (fixedScore p) (fixedTruth p) r u x) n w=_
  simp_rw [he]
  rw [centeredSum_add sample hABCD (integrable_const _),centeredSum_add sample hABC (hR.const_mul _),
    centeredSum_add sample hAB (hL.const_mul _),centeredSum_add sample (hA.const_mul _) (hB.const_mul _),
    centeredSum_mul,centeredSum_mul,centeredSum_mul,centeredSum_mul,centeredSum_const,add_zero]

private theorem rescale_tail_eight {a : ℝ} (ha : 0<a) (C X Y : ℝ≥0∞) (hXY : X≤Y) :
    C*X^2/ENNReal.ofReal (a/8)^2≤64*C*Y^2/ENNReal.ofReal a^2 := by
  have he : ENNReal.ofReal (a/8)=ENNReal.ofReal a/8 := by rw [ENNReal.ofReal_div_of_pos (by norm_num : (0:ℝ)<8)];norm_num
  rw [he,ENNReal.div_pow,div_eq_mul_inv,ENNReal.inv_div] <;> try (left;finiteness)
  norm_num
  calc
    _ = 64*C*X^2/ENNReal.ofReal a^2 := by simp only [div_eq_mul_inv];ring
    _ ≤ _ := ENNReal.div_le_div (mul_le_mul_right (pow_le_pow_left' hXY 2) _) le_rfl

private theorem rescale_tail_four {a r : ℝ} (ha : 0<a) (hr : 0<r) (C Y : ℝ≥0∞) (hXY : ENNReal.ofReal r≤Y) :
    C/ENNReal.ofReal (a/(4*r))^2≤16*C*Y^2/ENNReal.ofReal a^2 := by
  have he : ENNReal.ofReal (a/(4*r))=ENNReal.ofReal a/(4*ENNReal.ofReal r) := by
    rw [ENNReal.ofReal_div_of_pos (by positivity : 0<4*r),ENNReal.ofReal_mul (by norm_num : (0:ℝ)≤4)]
    norm_num
  rw [he,ENNReal.div_pow,div_eq_mul_inv,ENNReal.inv_div,mul_pow] <;> try (right;simp [ha])
  norm_num
  calc
    _ = 16*C*ENNReal.ofReal r^2/ENNReal.ofReal a^2 := by simp only [div_eq_mul_inv];ring
    _ ≤ _ := ENNReal.div_le_div (mul_le_mul_right (pow_le_pow_left' hXY 2) _) le_rfl

theorem fixed_shell_tail {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) :
    ∃ ρ>0, ρ≤1/2 ∧ ∃ L : ℝ → ℝ≥0,
      (∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M) ∧ Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∃ C : ℝ≥0∞, C<∞ ∧ ∀ r, 0<r → r≤ρ → ∀ n (a : ℝ), 0<a →
        P {w | ¬ ∀ u : K, |empiricalProcess sample
          (shellClass (fixedCriterion p) (fixedScore p) (fixedTruth p) r) n u w|<a}
        ≤ C*(L r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
  let := probability hp
  obtain ⟨ρA,hρA,LA,hLA,hLAv,CA,hCA,hA⟩ := half_shell_tail hp hv hv1 true sample
  obtain ⟨ρB,hρB,LB,hLB,hLBv,CB,hCB,hB⟩ := half_shell_tail hp hv hv1 false sample
  let ρ := min (1/2) (min ρA ρB)
  have hρ : 0<ρ := lt_min (by norm_num) (lt_min hρA hρB)
  let L (r : ℝ) := LA r+LB r+Real.toNNReal r
  refine ⟨ρ,hρ,min_le_left _ _,L,?_,?_,?_⟩
  · obtain ⟨MA,hMA⟩ := hLA
    obtain ⟨MB,hMB⟩ := hLB
    refine ⟨MA+MB+1,fun r hr hrρ ↦ ?_⟩
    apply add_le_add (add_le_add (hMA r hr (hrρ.trans ((min_le_right _ _).trans (min_le_left _ _))))
      (hMB r hr (hrρ.trans ((min_le_right _ _).trans (min_le_right _ _))))) 
    exact Real.toNNReal_le_iff_le_coe.mpr (by simp;linarith [hrρ.trans (min_le_left _ _)])
  · have hr : Tendsto Real.toNNReal (𝓝[>] (0:ℝ)) (𝓝 0) := by
      simpa using (continuous_real_toNNReal.continuousAt (x := (0:ℝ))).tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
    simpa only [zero_add] using (hLAv.add hLBv).add hr
  let IA := ENNReal.ofReal (∫ x,sideScore p true x^2 ∂law p)
  let IB := ENNReal.ofReal (∫ x,sideScore p false x^2 ∂law p)
  refine ⟨64*CA+64*CB+16*IA+16*IB,by dsimp [IA,IB];finiteness,?_⟩
  intro r hr hrρ n a ha
  let A := {w | ¬∀ u : K₁, |empiricalProcess sample (halfShell p true r) n u w|<a/8}
  let B := {w | ¬∀ u : K₁, |empiricalProcess sample (halfShell p false r) n u w|<a/8}
  let C := {w | a/(4*r)≤|centeredSum sample (sideScore p true) n w|}
  let D := {w | a/(4*r)≤|centeredSum sample (sideScore p false) n w|}
  have hsub : {w | ¬∀ u : K, |empiricalProcess sample
        (shellClass (fixedCriterion p) (fixedScore p) (fixedTruth p) r) n u w|<a}⊆A∪B∪C∪D := by
    intro w hw
    by_contra hn
    apply hw
    intro u
    have hA0 : ∀ z : K₁, |empiricalProcess sample (halfShell p true r) n z w|<a/8 :=
      not_not.mp fun h ↦ hn (Or.inl (Or.inl (Or.inl h)))
    have hB0 : ∀ z : K₁, |empiricalProcess sample (halfShell p false r) n z w|<a/8 :=
      not_not.mp fun h ↦ hn (Or.inl (Or.inl (Or.inr h)))
    have hC0 : |centeredSum sample (sideScore p true) n w|<a/(4*r) :=
      lt_of_not_ge fun h ↦ hn (Or.inl (Or.inr h))
    have hD0 : |centeredSum sample (sideScore p false) n w|<a/(4*r) :=
      lt_of_not_ge fun h ↦ hn (Or.inr h)
    have hu (i : Fin 3) : |u.val i|≤1 :=
      (PiLp.norm_apply_le u.val i).trans (by have h := Metric.mem_closedBall.mp u.property; rwa [dist_zero_right] at h)
    have hc (i : Fin 3) : |1+r*u.val i|≤2 := (abs_add_le _ _).trans (by
      rw [abs_one,abs_mul,abs_of_pos hr]
      have h := mul_le_mul_of_nonneg_left (hu i) hr.le
      linarith [hrρ.trans (min_le_left _ _)])
    have hd (i : Fin 3) : |r*u.val i*u.val 0|≤r := by
      rw [abs_mul,abs_mul,abs_of_pos hr]
      calc
        _ ≤ r*1*1 := mul_le_mul (mul_le_mul_of_nonneg_left (hu i) hr.le) (hu 0) (abs_nonneg _) (by positivity)
        _ = _ := by ring
    rw [fixed_shell_decompose hp hv hv1 sample r hr]
    have h1 := (mul_le_mul_of_nonneg_right (hc 1) (abs_nonneg _)).trans_lt
      (mul_lt_mul_of_pos_left (hA0 (projectFixed u)) (by norm_num : (0:ℝ)<2))
    have h2 := (mul_le_mul_of_nonneg_right (hc 2) (abs_nonneg _)).trans_lt
      (mul_lt_mul_of_pos_left (hB0 (projectFixed u)) (by norm_num : (0:ℝ)<2))
    have h3 := (mul_le_mul_of_nonneg_right (hd 1) (abs_nonneg _)).trans_lt (mul_lt_mul_of_pos_left hC0 hr)
    have h4 := (mul_le_mul_of_nonneg_right (hd 2) (abs_nonneg _)).trans_lt (mul_lt_mul_of_pos_left hD0 hr)
    have he : r*(a/(4*r))=a/4 := by field_simp
    rw [he] at h3 h4
    have hb (a b c d : ℝ) : |a+b+c+d|≤|a|+|b|+|c|+|d| :=
      (abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)
    apply (hb _ _ _ _).trans_lt
    simp only [abs_mul] at h3 h4 ⊢
    linarith
  have hLA' : (LA r : ℝ≥0∞)≤(L r : ℝ≥0∞) := by
    exact_mod_cast (show LA r≤L r from (le_add_of_nonneg_right (by positivity : 0≤LB r)).trans (le_add_of_nonneg_right (by positivity : 0≤Real.toNNReal r)))
  have hLB' : (LB r : ℝ≥0∞)≤(L r : ℝ≥0∞) := by
    exact_mod_cast (show LB r≤L r from (le_add_of_nonneg_left (by positivity : 0≤LA r)).trans (le_add_of_nonneg_right (by positivity : 0≤Real.toNNReal r)))
  have hrL : ENNReal.ofReal r≤(L r : ℝ≥0∞) := by
    rw [ENNReal.ofReal_le_coe]
    dsimp [L]
    rw [max_eq_left hr.le]
    exact le_add_of_nonneg_left (by positivity)
  have hA' : P A≤CA*(LA r : ℝ≥0∞)^2/ENNReal.ofReal (a/8)^2 :=
    hA r hr (hrρ.trans ((min_le_right _ _).trans (min_le_left _ _))) n _ (by positivity)
  have hB' : P B≤CB*(LB r : ℝ≥0∞)^2/ENNReal.ofReal (a/8)^2 :=
    hB r hr (hrρ.trans ((min_le_right _ _).trans (min_le_right _ _))) n _ (by positivity)
  have hC' : P C≤IA/ENNReal.ofReal (a/(4*r))^2 :=
    centeredSum_tail sample (by unfold sideScore; exact (halfPower_measurable p true _).const_mul _) (sideScore_memLp hp hv true) n (by positivity)
  have hD' : P D≤IB/ENNReal.ofReal (a/(4*r))^2 :=
    centeredSum_tail sample (by unfold sideScore; exact (halfPower_measurable p false _).const_mul _) (sideScore_memLp hp hv false) n (by positivity)
  calc
    _ ≤ P (A∪B∪C∪D) := measure_mono hsub
    _ ≤ P A+P B+P C+P D := (measure_union_le _ _).trans
      (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)
    _ ≤ _ := (add_le_add (add_le_add (add_le_add (hA'.trans (rescale_tail_eight ha CA _ _ hLA'))
      (hB'.trans (rescale_tail_eight ha CB _ _ hLB'))) (hC'.trans (rescale_tail_four ha hr IA _ hrL)))
      (hD'.trans (rescale_tail_four ha hr IB _ hrL))).trans_eq (by simp only [div_eq_mul_inv];ring)
end Asymptotics.SgedSubunit
end
