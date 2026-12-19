module

public import Asymptotics.Families.ParetoClanUnitJointProfile
public import Asymptotics.Families.ParetoClanConditionalScore

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.ParetoClanUnitNegativeScore
local notation "V" => GB2.Parameter
local notation "ψ" => Special.psi

def BoundedLeft (K : Set V) (f : ℝ→V→ℝ) : Prop :=
  ∃ C≥0,∀ y≤(0:ℝ),∀ q∈K,|f y q|≤C

namespace BoundedLeft

theorem coeff {K : Set V} (hK : IsCompact K) {f : V→ℝ} (hc : ContinuousOn f K) :
    BoundedLeft K (fun _ q ↦ f q) := by
  obtain ⟨C,hC⟩ := hK.bddAbove_image hc.abs
  exact ⟨max C 0,le_max_right _ _,fun _ _ q hq ↦ (hC (mem_image_of_mem _ hq)).trans (le_max_left _ _)⟩

theorem add {K : Set V} {f g : ℝ→V→ℝ} (hf : BoundedLeft K f) (hg : BoundedLeft K g) :
    BoundedLeft K (fun y q ↦ f y q+g y q) := by
  obtain ⟨C,hC,H⟩ := hf
  obtain ⟨D,hD,J⟩ := hg
  exact ⟨C+D,add_nonneg hC hD,fun y hy q hq ↦ (abs_add_le _ _).trans (add_le_add (H y hy q hq) (J y hy q hq))⟩

theorem neg {K : Set V} {f : ℝ→V→ℝ} (hf : BoundedLeft K f) :
    BoundedLeft K (fun y q ↦ -f y q) := by
  obtain ⟨C,hC,H⟩ := hf
  exact ⟨C,hC,fun y hy q hq ↦ by simpa only [abs_neg] using H y hy q hq⟩

theorem sub {K : Set V} {f g : ℝ→V→ℝ} (hf : BoundedLeft K f) (hg : BoundedLeft K g) :
    BoundedLeft K (fun y q ↦ f y q-g y q) :=
  by simpa only [sub_eq_add_neg] using hf.add hg.neg

theorem mul {K : Set V} {f g : ℝ→V→ℝ} (hf : BoundedLeft K f) (hg : BoundedLeft K g) :
    BoundedLeft K (fun y q ↦ f y q*g y q) := by
  obtain ⟨C,hC,H⟩ := hf
  obtain ⟨D,hD,J⟩ := hg
  exact ⟨C*D,mul_nonneg hC hD,fun y hy q hq ↦ by
    rw [abs_mul]; exact mul_le_mul (H y hy q hq) (J y hy q hq) (abs_nonneg _) hC⟩

end BoundedLeft

noncomputable def exponentGradient (q : V) : V := WithLp.toLp 2 ![q 1,q 0,0,0]

/-- The contact score is the exponent gradient times log-clearance,
plus a uniformly bounded residual on compact positive parameter sets.
In particular no bound on the absolute contact log is needed. -/
theorem left_score_remainder {K : Set V} (hK : IsCompact K) (hKD : K⊆GB2.domain) :
    ∃ C≥0,∀ q∈K,∀ y≤(0:ℝ),‖GB2.score y q-y•exponentGradient q‖≤C := by
  have hq (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have bq (i : Fin 4) : BoundedLeft K (fun _ q ↦ q i) := BoundedLeft.coeff hK (hq i).continuousOn
  have bl : BoundedLeft K (fun _ q ↦ log (q 3)) := BoundedLeft.coeff hK
    ((hq 3).continuousOn.log (fun q hq ↦ (hKD hq).2.2.2.ne'))
  have bi0 : BoundedLeft K (fun _ q ↦ (q 0)⁻¹) := BoundedLeft.coeff hK
    ((hq 0).continuousOn.inv₀ (fun q hq ↦ (hKD hq).1.ne'))
  have bi3 : BoundedLeft K (fun _ q ↦ (q 3)⁻¹) := BoundedLeft.coeff hK
    ((hq 3).continuousOn.inv₀ (fun q hq ↦ (hKD hq).2.2.2.ne'))
  have bψ (i : Fin 4) : BoundedLeft K (fun _ q ↦ ψ (q i)) := by
    apply BoundedLeft.coeff hK
    intro q hqK
    have hp : 0<q i := by fin_cases i <;> first | exact (hKD hqK).1 | exact (hKD hqK).2.1 | exact (hKD hqK).2.2.1 | exact (hKD hqK).2.2.2
    exact ((Special.analyticAt_psi hp).continuousAt.comp (f:=fun q : V ↦ q i) (hq i).continuousAt).continuousWithinAt
  have bψs : BoundedLeft K (fun _ q ↦ ψ (q 1+q 2)) := by
    apply BoundedLeft.coeff hK
    intro q hqK
    exact ((Special.analyticAt_psi (add_pos (hKD hqK).2.1 (hKD hqK).2.2.1)).continuousAt.comp
      (f:=fun q : V ↦ q 1+q 2) ((hq 1).add (hq 2)).continuousAt).continuousWithinAt
  let z (y : ℝ) (q : V) := y-log (q 3)
  let x (y : ℝ) (q : V) := q 0*z y q
  let u (y : ℝ) (q : V) := sigmoid (x y q)
  have bu : BoundedLeft K u := ⟨1,one_pos.le,fun y hy q hq ↦ by
    change |sigmoid (x y q)|≤1
    rw [abs_of_pos (sigmoid_pos _)]
    exact (sigmoid_lt_one _).le⟩
  obtain ⟨D,hD,hD'⟩ := (bq 0).mul bl
  have hx (y : ℝ) (hy : y≤0) (q : V) (hq' : q∈K) : x y q≤D := by
    have H := hD' y hy q hq'
    have H' := mul_nonpos_of_nonneg_of_nonpos (hKD hq').1.le hy
    change q 0*(y-log (q 3))≤D
    linarith [neg_abs_le (q 0*log (q 3))]
  have bsoft : BoundedLeft K (fun y q ↦ log (1+exp (x y q))) := by
    refine ⟨log (1+exp D),log_nonneg (by linarith [exp_pos D]),?_⟩
    intro y hy q hq
    rw [abs_of_nonneg (BetaPrime.softplus_bounds _).1]
    exact log_le_log (by positivity) (add_le_add_right (exp_le_exp.mpr (hx y hy q hq)) _)
  have bxu : BoundedLeft K (fun y q ↦ x y q*u y q) := by
    refine ⟨max D 1,le_trans zero_le_one (le_max_right _ _),?_⟩
    intro y hy q hq
    by_cases h : 0≤x y q
    · rw [abs_of_nonneg (mul_nonneg h (sigmoid_pos _).le)]
      exact (mul_le_of_le_one_right h (sigmoid_lt_one _).le).trans ((hx y hy q hq).trans (le_max_left _ _))
    · rw [abs_of_nonpos (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge h) (sigmoid_pos _).le),← neg_mul]
      calc
        _ ≤ -x y q*exp (x y q) := mul_le_mul_of_nonneg_left (ParetoClanEdgeScore.sigmoid_le_exp' _) (by linarith)
        _ ≤ exp (-1) := by
          simpa only [neg_neg] using Real.mul_exp_neg_le_exp_neg_one (-x y q)
        _ ≤ 1 := exp_le_one_iff.mpr (by norm_num)
        _ ≤ _ := le_max_right _ _
  have bzu : BoundedLeft K (fun y q ↦ z y q*u y q) := by
    obtain ⟨C,hC,H⟩ := bi0.mul bxu
    refine ⟨C,hC,fun y hy q hq ↦ ?_⟩
    have he : (q 0)⁻¹*(x y q*u y q)=z y q*u y q := by
      unfold x
      field_simp [(hKD hq).1.ne']
    simpa only [he] using H y hy q hq
  have hBound (i : Fin 4) : BoundedLeft K (fun y q ↦ (GB2.score y q-y•exponentGradient q) i) := by
    fin_cases i
    · obtain ⟨C,hC,H⟩ := (bi0.sub ((bq 1).mul bl)).sub (((bq 1).add (bq 2)).mul bzu)
      refine ⟨C,hC,fun y hy q hq ↦ ?_⟩
      have he : (GB2.score y q-y•exponentGradient q) 0 =
          (q 0)⁻¹-q 1*log (q 3)-(q 1+q 2)*(z y q*u y q) := by
        unfold GB2.score exponentGradient z u x
        simp only [PiLp.sub_apply,PiLp.smul_apply,smul_eq_mul,WithLp.ofLp_toLp,Matrix.cons_val_zero]
        ring
      change |(GB2.score y q-y•exponentGradient q) 0|≤C
      rw [he]
      exact H y hy q hq
    · obtain ⟨C,hC,H⟩ := ((bψs.sub (bψ 1)).sub ((bq 0).mul bl)).sub bsoft
      refine ⟨C,hC,fun y hy q hq ↦ ?_⟩
      have he : (GB2.score y q-y•exponentGradient q) 1 =
          ψ (q 1+q 2)-ψ (q 1)-q 0*log (q 3)-log (1+exp (x y q)) := by
        unfold GB2.score exponentGradient x z
        simp [PiLp.sub_apply,PiLp.smul_apply,smul_eq_mul,BetaPrime.log_sigmoid_eq]
        ring
      change |(GB2.score y q-y•exponentGradient q) 1|≤C
      rw [he]; exact H y hy q hq
    · obtain ⟨C,hC,H⟩ := (bψs.sub (bψ 2)).sub bsoft
      refine ⟨C,hC,fun y hy q hq ↦ ?_⟩
      have he : (GB2.score y q-y•exponentGradient q) 2 =
          ψ (q 1+q 2)-ψ (q 2)-log (1+exp (x y q)) := by
        unfold GB2.score exponentGradient x z
        simp [PiLp.sub_apply,PiLp.smul_apply,smul_eq_mul,BetaPrime.log_one_sub_sigmoid_eq] <;> ring
      change |(GB2.score y q-y•exponentGradient q) 2|≤C
      rw [he]; exact H y hy q hq
    · obtain ⟨C,hC,H⟩ := ((bq 0).neg.mul ((bq 1).sub (((bq 1).add (bq 2)).mul bu))).mul bi3
      refine ⟨C,hC,fun y hy q hq ↦ ?_⟩
      have he : (GB2.score y q-y•exponentGradient q) 3 =
          -(q 0)*(q 1-(q 1+q 2)*u y q)*(q 3)⁻¹ := by
        unfold GB2.score exponentGradient u x z
        simp [PiLp.sub_apply,PiLp.smul_apply,smul_eq_mul,div_eq_mul_inv]
      change |(GB2.score y q-y•exponentGradient q) 3|≤C
      rw [he]; exact H y hy q hq
  classical
  choose C hC H using hBound
  refine ⟨∑ i,C i,Finset.sum_nonneg fun i _ ↦ hC i,fun q hq y hy ↦ ?_⟩
  have H' (i : Fin 4) : ‖(GB2.score y q-y•exponentGradient q) i‖≤C i := by
    simpa [Real.norm_eq_abs] using H i y hy q hq
  rw [PiLp.norm_eq_of_L2]
  apply (Real.sqrt_le_iff).mpr
  refine ⟨Finset.sum_nonneg fun i _ ↦ hC i,?_⟩
  have hsum := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    pow_le_pow_left₀ (norm_nonneg _) (H' i) 2)
  apply hsum.trans
  rw [Fin.sum_univ_four,Fin.sum_univ_four]
  nlinarith [mul_nonneg (hC 0) (hC 1),mul_nonneg (hC 0) (hC 2),
    mul_nonneg (hC 0) (hC 3),mul_nonneg (hC 1) (hC 2),mul_nonneg (hC 1) (hC 3),mul_nonneg (hC 2) (hC 3)]

end Asymptotics.ParetoClanUnitNegativeScore
