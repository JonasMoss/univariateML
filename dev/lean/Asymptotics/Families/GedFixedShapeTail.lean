module
public import Asymptotics.Families.GedFixedShapeMean
public import Asymptotics.Families.GedCuspScalarTail
public import Asymptotics.Families.EmpiricalLinear
public import Asymptotics.Families.TailShell
import all Asymptotics.Families.GedCuspLocationLimit
import all Asymptotics.Families.GedCuspL2
import all Asymptotics.Families.TailShell

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "K" => Metric.closedBall (0:V) 1
local notation "K₁" => Metric.closedBall (0:U) 1
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def project (u : K) : K₁ := ⟨Held.scalar (u.val 0),by
  rw [Metric.mem_closedBall,dist_zero_right,norm_coord]
  exact (PiLp.norm_apply_le u.val 0).trans (by have h := Metric.mem_closedBall.mp u.property; rwa [dist_zero_right] at h)⟩

noncomputable def localMod (p : Parameter) (r : ℝ) : ℝ≥0 := Lmod p r + Real.toNNReal r

theorem localMod_vanish {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    Tendsto (localMod p) (𝓝[>] 0) (𝓝 0) := by
  have hr : Tendsto Real.toNNReal (𝓝[>] (0:ℝ)) (𝓝 0) := by
    simpa using (continuous_real_toNNReal.continuousAt (x := (0:ℝ))).tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
  unfold localMod
  simpa only [zero_add] using (Lmod_vanish hp hv hv1).add hr

theorem localMod_bounded {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    ∃ M : ℝ≥0, ∀ r, 0<r → r≤1/2 → localMod p r≤M := by
  obtain ⟨M,hM⟩ := Lmod_bounded hp hv hv1
  refine ⟨M+1,fun r hr hr' ↦ add_le_add (hM r hr (by linarith)) ?_⟩
  exact Real.toNNReal_le_iff_le_coe.mpr (by simp;linarith)

theorem joint_shell_decompose {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2)
    (sample : IIDSample P (law p)) (r : ℝ) (hr : 0<r) (n : ℕ) (w : Ω) (u : K) :
    empiricalProcess sample (shellClass (jointCriterion p) (jointScore p) (jointTruth p) r) n u w =
      (1+r*u.val 1)*empiricalProcess sample
        (shellClass (criterion p) (fun x ↦ scoreField p x (Held.scalar p.1)) (Held.scalar p.1) r) n (project u) w+
      (r*u.val 1*u.val 0)*centeredSum sample (locationScore p) n w := by
  let := law_isProbabilityMeasure hp
  let F := shellClass (criterion p) (fun x ↦ scoreField p x (Held.scalar p.1)) (Held.scalar p.1) r (project u)
  have hF (x : ℝ) : F x=
      (locContrast p (r*u.val 0) x-locationScore p x*(r*u.val 0))/r := by
    unfold F shellClass shellResidual criterion scoreField project
    rw [scalar_inner]
    simp only [PiLp.add_apply,PiLp.smul_apply,Held.scalar]
    rfl
  have hFint : Integrable F (law p) := by
    change Integrable (fun x ↦ F x) (law p)
    simp_rw [hF]
    exact ((locContrast_integrable hp _).sub ((location_score_memLp hp hv).integrable (by norm_num) |>.mul_const _)).div_const _
  let c := (log (1+r*u.val 1)-r*u.val 1)/p.2.2/r
  have he (x : ℝ) : shellClass (jointCriterion p) (jointScore p) (jointTruth p) r u x =
      (1+r*u.val 1)*F x+(r*u.val 1*u.val 0)*locationScore p x+c := by
    unfold shellClass
    rw [joint_residual_eq,hF]
    simp only [PiLp.smul_apply]
    dsimp [c]
    field_simp
  rw [← centeredSum_empirical,← centeredSum_empirical]
  change centeredSum sample (fun x ↦ shellClass (jointCriterion p) (jointScore p) (jointTruth p) r u x) n w = _
  simp_rw [he]
  have hL := (location_score_memLp hp hv).integrable (by norm_num)
  have hi : Integrable (fun x ↦ (1+r*u.val 1)*F x+(r*u.val 1*u.val 0)*locationScore p x) (law p) :=
    (hFint.const_mul _).add (hL.const_mul _)
  rw [centeredSum_add sample hi (integrable_const _),centeredSum_add sample (hFint.const_mul _) (hL.const_mul _),
    centeredSum_mul,centeredSum_mul,centeredSum_const,add_zero]

theorem joint_shell_tail {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) :
    ∃ C : ℝ≥0∞, C<∞ ∧ ∀ r, 0<r → r≤1/2 → ∀ n (a : ℝ), 0<a →
      P {w | ¬ ∀ u : K, |empiricalProcess sample
        (shellClass (jointCriterion p) (jointScore p) (jointTruth p) r) n u w|<a}
      ≤ C*(localMod p r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
  let := law_isProbabilityMeasure hp
  obtain ⟨C,hC,hb⟩ := location_shell_tail hp hv hv1 sample
  let I := ENNReal.ofReal (locationInformation p)
  refine ⟨16*C+4*I,ENNReal.add_lt_top.mpr ⟨ENNReal.mul_lt_top (by norm_num) hC,by dsimp [I];finiteness⟩,?_⟩
  intro r hr hr' n a ha
  let A := {w | ¬ ∀ u : K₁, |empiricalProcess sample
        (shellClass (criterion p) (fun x ↦ scoreField p x (Held.scalar p.1)) (Held.scalar p.1) r) n u w|<a/4}
  let B := {w | a/(2*r)≤|centeredSum sample (locationScore p) n w|}
  have hsub : {w | ¬ ∀ u : K, |empiricalProcess sample
        (shellClass (jointCriterion p) (jointScore p) (jointTruth p) r) n u w|<a} ⊆ A∪B := by
    intro w hw
    by_contra hn
    apply hw
    intro u
    have hA : ∀ v : K₁, |empiricalProcess sample
        (shellClass (criterion p) (fun x ↦ scoreField p x (Held.scalar p.1)) (Held.scalar p.1) r) n v w|<a/4 :=
      not_not.mp (fun h ↦ hn (Or.inl h))
    have hB : |centeredSum sample (locationScore p) n w|<a/(2*r) :=
      lt_of_not_ge (fun h ↦ hn (Or.inr h))
    have hu (i : Fin 2) : |u.val i|≤1 :=
      (PiLp.norm_apply_le u.val i).trans (by have h := Metric.mem_closedBall.mp u.property; rwa [dist_zero_right] at h)
    have hcoef : |1+r*u.val 1|≤2 := (abs_add_le _ _).trans (by
      rw [abs_one,abs_mul,abs_of_pos hr]
      have h := mul_le_mul_of_nonneg_left (hu 1) hr.le
      linarith)
    have hcross : |r*u.val 1*u.val 0|≤r := by
      rw [abs_mul,abs_mul,abs_of_pos hr]
      calc
        _ ≤ r*1*1 := mul_le_mul (mul_le_mul_of_nonneg_left (hu 1) hr.le) (hu 0) (abs_nonneg _) (by positivity)
        _ = _ := by ring
    rw [joint_shell_decompose hp hv sample r hr]
    apply (abs_add_le _ _).trans_lt
    rw [abs_mul,abs_mul]
    have h1 := (mul_le_mul_of_nonneg_right hcoef (abs_nonneg _)).trans_lt
      (mul_lt_mul_of_pos_left (hA (project u)) (by norm_num : (0:ℝ)<2))
    have h2 := (mul_le_mul_of_nonneg_right hcross (abs_nonneg _)).trans_lt (mul_lt_mul_of_pos_left hB hr)
    have he : r*(a/(2*r))=a/2 := by field_simp
    rw [he] at h2
    linarith
  have hA : P A≤ C*(Lmod p r : ℝ≥0∞)^2/ENNReal.ofReal (a/4)^2 :=
    hb r hr (by linarith) n (a/4) (by positivity)
  have hB := centeredSum_tail sample (location_score_measurable p) (location_score_memLp hp hv) n
    (show 0<a/(2*r) by positivity)
  rw [location_information hp hv] at hB
  change P B≤I/ENNReal.ofReal (a/(2*r))^2 at hB
  have hM : (Lmod p r : ℝ≥0∞)≤(localMod p r : ℝ≥0∞) := by
    exact_mod_cast (le_add_of_nonneg_right (by positivity : 0≤Real.toNNReal r) : Lmod p r≤localMod p r)
  have hrM : ENNReal.ofReal r≤(localMod p r : ℝ≥0∞) := by
    rw [ENNReal.ofReal_le_coe]
    unfold localMod
    rw [NNReal.coe_add,Real.coe_toNNReal] <;> try exact hr.le
    exact le_add_of_nonneg_left (by positivity)
  have ha4 : ENNReal.ofReal (a/4)=ENNReal.ofReal a/4 := by rw [ENNReal.ofReal_div_of_pos (by norm_num : (0:ℝ)<4)]; norm_num
  have ha2 : ENNReal.ofReal (a/(2*r))=ENNReal.ofReal a/(2*ENNReal.ofReal r) := by
    rw [ENNReal.ofReal_div_of_pos (by positivity : 0<2*r),ENNReal.ofReal_mul (by norm_num : (0:ℝ)≤2)]
    norm_num
  apply (measure_mono hsub).trans (measure_union_le A B) |>.trans
  apply (add_le_add hA hB).trans
  have hA' : C*(Lmod p r : ℝ≥0∞)^2/ENNReal.ofReal (a/4)^2 ≤
      16*C*(localMod p r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
    rw [ha4,ENNReal.div_pow,div_eq_mul_inv,ENNReal.inv_div] <;> try (left; finiteness)
    norm_num
    calc
      _ = 16*C*(Lmod p r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by simp only [div_eq_mul_inv];ring
      _ ≤ _ := ENNReal.div_le_div (mul_le_mul_right (pow_le_pow_left' hM 2) _) le_rfl
  have hB' : I/ENNReal.ofReal (a/(2*r))^2≤4*I*(localMod p r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
    rw [ha2,ENNReal.div_pow,div_eq_mul_inv,ENNReal.inv_div,mul_pow] <;> try (right; simp [ha])
    norm_num
    calc
      _ = 4*I*ENNReal.ofReal r^2/ENNReal.ofReal a^2 := by simp only [div_eq_mul_inv];ring
      _ ≤ _ := ENNReal.div_le_div (mul_le_mul_right (pow_le_pow_left' hrM 2) _) le_rfl
  calc
    _ ≤ _ := add_le_add hA' hB'
    _ = _ := by simp only [div_eq_mul_inv]; ring
end Asymptotics.GedSubunit
end
