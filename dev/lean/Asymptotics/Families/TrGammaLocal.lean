module

public import Asymptotics.Families.TrGammaSmallPower
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

/-! # Local score and Hessian of transformed gamma -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.TrGamma

noncomputable section

def psi (k : ℝ) : ℝ := deriv Real.Gamma k / Real.Gamma k

private theorem analyticAt_Gamma {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ Real.Gamma k := by
  have h : AnalyticAt ℂ Complex.Gamma (k : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (k : ℂ).re from hk))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    have hz' : 0 < z.re := hz
    linarith [Nat.cast_nonneg (α := ℝ) i]
  exact h.re_ofReal

theorem analyticAt_psi {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ psi k := by
  exact (analyticAt_Gamma hk).deriv.div (analyticAt_Gamma hk)
    (Real.Gamma_pos_of_pos hk).ne'

def hessianMatrix (y : ℝ) (q : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  let z := y-Real.log (q 2)
  let e := Real.exp (q 1*z)
  let k := q 0
  let b := q 1
  let a := q 2
  !![-deriv psi k,z,-b/a;
     z,-1/b^2-e*z^2,(e-k+b*e*z)/a;
     -b/a,(e-k+b*e*z)/a,-b*(e-k+b*e)/a^2]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

def hessian (y : ℝ) (q : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix y q)

theorem hasFDerivAt_score {q : Parameter} (hq : q ∈ domain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y q) q := by
  have hk : 0 < q 0 := hq.1
  have hb : 0 < q 1 := hq.2.1
  have ha : 0 < q 2 := hq.2.2
  have h0 := (pr 0).hasFDerivAt (x := q)
  have h1 := (pr 1).hasFDerivAt (x := q)
  have h2 := (pr 2).hasFDerivAt (x := q)
  have hz := (h2.log ha.ne').const_sub y
  have hw := h1.mul hz
  have he := hw.exp
  have hpsi := ((analyticAt_psi hk).differentiableAt.hasDerivAt).comp_hasFDerivAt q h0
  have hbi := (hasDerivAt_inv hb.ne').comp_hasFDerivAt q h1
  have hai := (hasDerivAt_inv ha.ne').comp_hasFDerivAt q h2
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun r : Parameter ↦ r 1*(y-Real.log (r 2))-psi (r 0)) _ q
    refine (hw.sub hpsi).congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    rw [ContinuousLinearMap.comp_apply]
    change _ = (hessian y q v) 0
    rw [show (hessian y q v) 0 = (hessianMatrix y q *ᵥ v.ofLp) 0 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt
      (fun r : Parameter ↦ 1/r 1+(r 0-Real.exp (r 1*(y-Real.log (r 2))))*(y-Real.log (r 2))) _ q
    simp only [one_div]
    refine (hbi.add ((h0.sub he).mul hz)).congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    rw [ContinuousLinearMap.comp_apply]
    change _ = (hessian y q v) 1
    rw [show (hessian y q v) 1 = (hessianMatrix y q *ᵥ v.ofLp) 1 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    field_simp
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt
      (fun r : Parameter ↦ r 1*(Real.exp (r 1*(y-Real.log (r 2)))-r 0)/r 2) _ q
    simp only [div_eq_mul_inv]
    refine ((h1.mul (he.sub h0)).mul hai).congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    rw [ContinuousLinearMap.comp_apply]
    change _ = (hessian y q v) 2
    rw [show (hessian y q v) 2 = (hessianMatrix y q *ᵥ v.ofLp) 2 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_three,sub_apply,smul_apply]
    field_simp
    ring

theorem hessian_continuousOn (y : ℝ) : ContinuousOn (hessian y) domain := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hk := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousOn (s := domain)
  have hb := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn (s := domain)
  have ha := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn (s := domain)
  have hn (q : Parameter) (hq : q ∈ domain) : q 2 ≠ 0 := hq.2.2.ne'
  have hbn (q : Parameter) (hq : q ∈ domain) : q 1 ≠ 0 := hq.2.1.ne'
  have hz := (continuousOn_const (c := y)).sub (ha.log hn)
  have he := Real.continuous_exp.comp_continuousOn (hb.mul hz)
  have hψ : ContinuousOn (fun q : Parameter ↦ deriv psi (q 0)) domain := by
    intro q hq
    exact ((analyticAt_psi hq.1).deriv.continuousAt.comp
      (f := fun q : Parameter ↦ q 0)
      (PiLp.continuous_apply 2 _ 0).continuousAt).continuousWithinAt
  have h01 := hb.neg.div ha hn
  have h11 := (continuousOn_const (c := (-1:ℝ))).div (hb.pow 2)
    (fun q hq ↦ pow_ne_zero _ (hbn q hq)) |>.sub (he.mul (hz.pow 2))
  have h12 := ((he.sub hk).add ((hb.mul he).mul hz)).div ha hn
  have h22 := (hb.neg.mul ((he.sub hk).add (hb.mul he))).div (ha.pow 2)
    (fun q hq ↦ pow_ne_zero _ (hn q hq))
  fin_cases i <;> fin_cases j
  · exact hψ.neg
  · exact hz
  · exact h01
  · exact hz
  · exact h11
  · exact h12
  · exact h01
  · exact h12
  · exact h22

theorem hessian_continuous (q : Parameter) : Continuous (fun y ↦ hessian y q) := by
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  fin_cases i <;> fin_cases j <;> unfold hessianMatrix <;> fun_prop

theorem norm_hessian_le_entry {y : ℝ} {q : Parameter} {B : ℝ} (hB : 0 ≤ B)
    (h : ∀ i j, ‖hessianMatrix y q i j‖ ≤ B) : ‖hessian y q‖ ≤ 9*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖hessian y q v i‖ ≤ 3*B*‖v‖ := by
    rw [show (hessian y q v) i = (hessianMatrix y q *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    rw [Matrix.mulVec,dotProduct,Fin.sum_univ_three]
    have hh (j : Fin 3) : ‖hessianMatrix y q i j * v j‖ ≤ B*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (h i j) (PiLp.norm_apply_le v j) (norm_nonneg _) hB
    calc
      _ ≤ ‖hessianMatrix y q i 0 * v 0+hessianMatrix y q i 1*v 1‖+
          ‖hessianMatrix y q i 2*v 2‖ := norm_add_le _ _
      _ ≤ _ := by
        have hs := norm_add_le (hessianMatrix y q i 0*v 0) (hessianMatrix y q i 1*v 1)
        linarith [hs,hh 0,hh 1,hh 2]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  have hh (i : Fin 3) : ‖hessian y q v i‖^2 ≤ (3*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith only [hh 0,hh 1,hh 2,sq_nonneg (B*‖v‖)]


def growthProfile (B y : ℝ) : ℝ := 1+|y|+Real.exp (B*y)

theorem growthProfile_one_le (B y : ℝ) : 1 ≤ growthProfile B y := by
  unfold growthProfile
  linarith [abs_nonneg y,Real.exp_pos (B*y)]

def Growth (S : Set Parameter) (B : ℝ) (f : ℝ → Parameter → ℝ) : Prop :=
  ∃ C ≥ 0, ∃ n : ℕ, ∀ y q, q ∈ S → |f y q| ≤ C*(growthProfile B y)^n

namespace Growth

variable {S : Set Parameter} {B : ℝ} {f g : ℝ → Parameter → ℝ}

theorem const (c : ℝ) : Growth S B (fun _ _ ↦ c) :=
  ⟨|c|,abs_nonneg _,0,fun y q hq ↦ by simp⟩

theorem coeff {f : Parameter → ℝ} (hS : IsCompact S) (hf : ContinuousOn f S) :
    Growth S B (fun _ q ↦ f q) := by
  obtain ⟨C,hC⟩ := hS.bddAbove_image hf.abs
  exact ⟨max 0 C,le_max_left _ _,0,fun y q hq ↦ by
    simp only [pow_zero,mul_one]
    exact (hC (mem_image_of_mem _ hq)).trans (le_max_right _ _)⟩

theorem obs : Growth S B (fun y _ ↦ y) :=
  ⟨1,one_pos.le,1,fun y q hq ↦ by
    simp only [pow_one,one_mul,growthProfile]
    linarith [Real.exp_pos (B*y)]⟩

theorem add (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q+g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C+D,add_nonneg hC hD,n+m,?_⟩
  intro y q hq
  have h := growthProfile_one_le B y
  have h1 := pow_le_pow_right₀ h (Nat.le_add_right n m)
  have h2 := pow_le_pow_right₀ h (Nat.le_add_left m n)
  calc
    _ ≤ |f y q|+|g y q| := abs_add_le _ _
    _ ≤ C*(growthProfile B y)^n+D*(growthProfile B y)^m :=
      add_le_add (hn _ _ hq) (hm _ _ hq)
    _ ≤ _ := by
      rw [add_mul]
      exact add_le_add (mul_le_mul_of_nonneg_left h1 hC)
        (mul_le_mul_of_nonneg_left h2 hD)

theorem neg (hf : Growth S B f) : Growth S B (fun y q ↦ -f y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  exact ⟨C,hC,n,fun y q hq ↦ by simpa using hn y q hq⟩

theorem sub (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q-g y q) := by simpa [sub_eq_add_neg] using hf.add hg.neg

theorem mul (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q*g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C*D,mul_nonneg hC hD,n+m,?_⟩
  intro y q hq
  rw [abs_mul,pow_add]
  calc
    _ ≤ (C*(growthProfile B y)^n)*(D*(growthProfile B y)^m) :=
      mul_le_mul (hn _ _ hq) (hm _ _ hq) (abs_nonneg _) (by
        positivity [le_trans zero_le_one (growthProfile_one_le B y)])
    _ = _ := by ring

theorem pow (hf : Growth S B f) (n : ℕ) : Growth S B (fun y q ↦ (f y q)^n) := by
  induction n with
  | zero => simpa using (const (S := S) (B := B) 1)
  | succ n ih => simpa [pow_succ] using ih.mul hf

theorem exp_argument {C : ℝ} (hC : 0 ≤ C)
    (hS : S ⊆ domain) (hb : ∀ q ∈ S, q 1 ≤ B)
    (hlog : ∀ q ∈ S, |Real.log (q 2)| ≤ C) (_hB : 0 < B) :
    Growth S B (fun y q ↦ Real.exp (q 1*(y-Real.log (q 2)))) := by
  refine ⟨Real.exp (B*C), (Real.exp_pos _).le,1,?_⟩
  intro y q hq
  have hbq : 0 < q 1 := (hS hq).2.1
  have hw : -(q 1*Real.log (q 2)) ≤ B*C := by
    have h1 := mul_le_mul_of_nonneg_left (abs_le.mp (hlog q hq)).1 hbq.le
    have h2 := mul_le_mul_of_nonneg_right (hb q hq) hC
    linarith
  rw [abs_of_pos (Real.exp_pos _),pow_one,
    show q 1*(y-Real.log (q 2)) = -(q 1*Real.log (q 2))+q 1*y by ring,
    Real.exp_add]
  apply mul_le_mul (Real.exp_le_exp.mpr hw) _ (Real.exp_pos _).le (Real.exp_pos _).le
  by_cases hy : 0 ≤ y
  · have h := Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_right (hb q hq) hy)
    unfold growthProfile
    linarith [abs_nonneg y]
  · have h := Real.exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos hbq.le (le_of_not_ge hy))
    exact h.trans (growthProfile_one_le B y)

end Growth

theorem growthProfile_pow_integrable {p : Parameter} (hp : p ∈ domain)
    {B : ℝ} (hB : 0 < B) (n : ℕ) : Integrable (fun y ↦ (growthProfile B y)^n) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : MemLp (fun y : ℝ ↦ y) (n:ℝ≥0) (law p) :=
    memLp_of_mem_interior_integrableExpSet
      (expSet_interior hp (by simpa using hp.1 : 0 < p 0+0/p 1)) _
  have he : MemLp (fun y : ℝ ↦ Real.exp (B*y)) (n:ℝ≥0) (law p) := by
    by_cases hn : n = 0
    · subst n
      simpa using (by fun_prop : AEStronglyMeasurable (fun y : ℝ ↦ Real.exp (B*y)) (law p))
    · have h := integrable_norm_rpow_iff
        (p := (n:ℝ≥0∞)) (by fun_prop : AEStronglyMeasurable
          (fun y : ℝ ↦ Real.exp (B*y)) (law p)) (by exact_mod_cast hn) (by simp)
      have hi : Integrable (fun y ↦ ‖Real.exp (B*y)‖ ^ (n:ℝ)) (law p) := by
        simp_rw [Real.norm_eq_abs,abs_of_pos (Real.exp_pos _),Real.rpow_natCast,← Real.exp_nat_mul]
        simpa only [mul_assoc] using integrable_exp hp (t := n*B) (by positivity [hp.1,hp.2.1])
      apply h.mp
      simpa using hi
  have h : MemLp (growthProfile B) (n:ℝ≥0) (law p) :=
    (memLp_const 1 |>.add hy.abs).add he
  have hh := h.integrable_norm_pow'
  refine hh.congr (ae_of_all _ fun y ↦ ?_)
  change ‖growthProfile B y‖^n = _
  rw [Real.norm_eq_abs,abs_of_nonneg (le_trans zero_le_one (growthProfile_one_le B y))]


theorem growth_uniform_fin {ι : Type*} [Fintype ι] {S : Set Parameter} {B : ℝ}
    {f : ι → ℝ → Parameter → ℝ} (h : ∀ i, Growth S B (f i)) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ i y q, q ∈ S → |f i y q| ≤ C*(growthProfile B y)^N := by
  classical
  choose C hC N hN using h
  refine ⟨∑ i,C i,Finset.sum_nonneg fun i _ ↦ hC i,∑ i,N i,?_⟩
  intro i y q hq
  have hci := Finset.single_le_sum (fun j _ ↦ hC j) (Finset.mem_univ i)
  have hni := Finset.single_le_sum (fun j _ ↦ Nat.zero_le (N j)) (Finset.mem_univ i)
  exact (hN i y q hq).trans (mul_le_mul hci
    (pow_le_pow_right₀ (growthProfile_one_le B y) hni)
    (by positivity [le_trans zero_le_one (growthProfile_one_le B y)])
    (Finset.sum_nonneg fun i _ ↦ hC i))

theorem score_hessian_growth {S : Set Parameter} (hS : IsCompact S) (hSD : S ⊆ domain) :
    ∃ B > 0, ∃ C ≥ 0, ∃ N : ℕ, ∀ y q, q ∈ S →
      ‖score y q‖ ≤ C*(growthProfile B y)^N ∧
      ‖hessian y q‖ ≤ C*(growthProfile B y)^N := by
  have hc (i : Fin 3) : Continuous (fun q : Parameter ↦ q i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  have ha : ContinuousOn (fun q : Parameter ↦ Real.log (q 2)) domain :=
    (hc 2).continuousOn.log (fun q hq ↦ hq.2.2.ne')
  obtain ⟨D,hD⟩ := hS.bddAbove_image (hc 1).continuousOn
  obtain ⟨E,hE⟩ := hS.bddAbove_image (ha.mono hSD).abs
  let B := max 1 D
  let A := max 0 E
  have hB : 0 < B := lt_of_lt_of_le one_pos (le_max_left _ _)
  refine ⟨B,hB,?_⟩
  have hb (q : Parameter) (hq : q ∈ S) : q 1 ≤ B :=
    (hD (mem_image_of_mem _ hq)).trans (le_max_right _ _)
  have hln (q : Parameter) (hq : q ∈ S) : |Real.log (q 2)| ≤ A :=
    (hE (mem_image_of_mem _ hq)).trans (le_max_right _ _)
  have gk : Growth S B (fun _ q ↦ q 0) := Growth.coeff hS (hc 0).continuousOn
  have gb : Growth S B (fun _ q ↦ q 1) := Growth.coeff hS (hc 1).continuousOn
  have ga : Growth S B (fun _ q ↦ Real.log (q 2)) := Growth.coeff hS (ha.mono hSD)
  have gbi : Growth S B (fun _ q ↦ (q 1)⁻¹) :=
    Growth.coeff hS ((hc 1).continuousOn.inv₀ (fun q hq ↦ (hSD hq).2.1.ne'))
  have gai : Growth S B (fun _ q ↦ (q 2)⁻¹) :=
    Growth.coeff hS ((hc 2).continuousOn.inv₀ (fun q hq ↦ (hSD hq).2.2.ne'))
  have gpsi : Growth S B (fun _ q ↦ psi (q 0)) := by
    apply Growth.coeff hS
    intro q hq
    exact ((analyticAt_psi (hSD hq).1).continuousAt.comp
      (f := fun r : Parameter ↦ r 0) (hc 0).continuousAt).continuousWithinAt
  have gdpsi : Growth S B (fun _ q ↦ deriv psi (q 0)) := by
    apply Growth.coeff hS
    intro q hq
    exact ((analyticAt_psi (hSD hq).1).deriv.continuousAt.comp
      (f := fun r : Parameter ↦ r 0) (hc 0).continuousAt).continuousWithinAt
  have gz := (Growth.obs (S := S) (B := B)).sub ga
  have ge := Growth.exp_argument (S := S) (B := B) (le_max_left 0 E) hSD hb hln hB
  have gs (i : Fin 3) : Growth S B (fun y q ↦ score y q i) := by
    fin_cases i
    · exact (gb.mul gz).sub gpsi
    · simpa [score,one_div] using gbi.add ((gk.sub ge).mul gz)
    · simpa [score,div_eq_mul_inv] using (gb.mul (ge.sub gk)).mul gai
  have gh (i : Fin 3 × Fin 3) :
      Growth S B (fun y q ↦ hessianMatrix y q i.1 i.2) := by
    rcases i with ⟨i,j⟩
    fin_cases i <;> fin_cases j
    · exact gdpsi.neg
    · exact gz
    · simpa [hessianMatrix,div_eq_mul_inv] using gb.neg.mul gai
    · exact gz
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow] using (gbi.pow 2).neg.sub (ge.mul (gz.pow 2))
    · simpa [hessianMatrix,div_eq_mul_inv] using ((ge.sub gk).add ((gb.mul ge).mul gz)).mul gai
    · simpa [hessianMatrix,div_eq_mul_inv] using gb.neg.mul gai
    · simpa [hessianMatrix,div_eq_mul_inv] using ((ge.sub gk).add ((gb.mul ge).mul gz)).mul gai
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow] using
        (gb.neg.mul ((ge.sub gk).add (gb.mul ge))).mul (gai.pow 2)
  obtain ⟨Cs,hCs,Ns,hs⟩ := growth_uniform_fin gs
  obtain ⟨Ch,hCh,Nh,hh⟩ := growth_uniform_fin gh
  refine ⟨3*Cs+9*Ch,by positivity,Ns+Nh,?_⟩
  intro y q hq
  let Z := growthProfile B y
  have hZ : 1 ≤ Z := growthProfile_one_le B y
  have hZ0 : 0 ≤ Z := zero_le_one.trans hZ
  have hs' : ‖score y q‖ ≤ 3*Cs*Z^Ns := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖score y q i‖^2 ≤ (Cs*Z^Ns)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      simpa [Real.norm_eq_abs] using hs i y q hq
    nlinarith only [h 0,h 1,h 2,sq_nonneg (Cs*Z^Ns)]
  have hh' : ‖hessian y q‖ ≤ 9*(Ch*Z^Nh) :=
    norm_hessian_le_entry (by positivity) (fun i j ↦ by
      simpa [Real.norm_eq_abs] using hh (i,j) y q hq)
  constructor
  · calc
      _ ≤ _ := hs'
      _ ≤ (3*Cs+9*Ch)*Z^(Ns+Nh) :=
        mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_right _ _))
          (by positivity) (by positivity)
  · calc
      _ ≤ _ := hh'
      _ = 9*Ch*Z^Nh := by ring
      _ ≤ (3*Cs+9*Ch)*Z^(Ns+Nh) :=
        mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_left _ _))
          (by positivity) (by positivity)


def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,isOpen_domain,p,hp⟩

theorem exists_local_ball {p : Parameter} (hp : p ∈ domain) :
    ∃ r > 0, Metric.closedBall p r ⊆ domain := by
  obtain ⟨r,hr,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
  exact ⟨r/2,half_pos hr,(Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub⟩

/-- The C² local likelihood assumptions, including an integrable uniform
Hessian envelope, all hold at each strictly positive truth. -/
def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian := by
  classical
  let r := Classical.choose (exists_local_ball hp)
  have hr := Classical.choose_spec (exists_local_ball hp)
  let S := Metric.closedBall p r
  have hS : S ⊆ domain := hr.2
  let G := score_hessian_growth (isCompact_closedBall p r) hS
  let B := Classical.choose G
  have hB := Classical.choose_spec G
  let C := Classical.choose hB.2
  have hC := Classical.choose_spec hB.2
  let N := Classical.choose hC.2
  have hN := Classical.choose_spec hC.2
  refine ⟨r,hr.1,hS,fun y q hq ↦ hasFDerivAt_logDensity (hS hq) y,
    fun y q hq ↦ hasFDerivAt_score (hS hq) y,
    fun y ↦ (hessian_continuousOn y).mono hS,
    fun q _ ↦ (hessian_continuous q).measurable,
    fun y ↦ C*(growthProfile B y)^N,
    (growthProfile_pow_integrable hp hB.1 N).const_mul C,
    fun y q hq ↦ (hN y q hq).2⟩

theorem hessian_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ hessian y p) (law p) := by
  let h := localLikelihood hp
  exact h.integrable_envelope.mono' (hessian_continuous p).aestronglyMeasurable
    (ae_of_all _ fun y ↦ h.bound y p (Metric.mem_closedBall_self h.radius_pos.le))


def intercept (q : Parameter) : ℝ :=
  Real.log (q 1)-Real.log (Real.Gamma (q 0))-q 0*q 1*Real.log (q 2)

theorem logDensity_eq_intercept (y : ℝ) (q : Parameter) :
    logDensity y q = intercept q+q 0*q 1*y-Real.exp (q 1*(y-Real.log (q 2))) := by
  unfold logDensity UnivariateML.TransformedGamma.loss intercept
  ring

theorem intercept_continuousOn : ContinuousOn intercept domain := by
  have hc (i : Fin 3) : Continuous (fun q : Parameter ↦ q i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  have hγ : ContinuousOn (fun q : Parameter ↦ Real.Gamma (q 0)) domain := by
    intro q hq
    exact ((analyticAt_Gamma hq.1).continuousAt.comp
      (f := fun r : Parameter ↦ r 0) (hc 0).continuousAt).continuousWithinAt
  exact ((((hc 1).continuousOn (s := domain)).log (fun q hq ↦ hq.2.1.ne')).sub
    (hγ.log (fun q hq ↦ (Real.Gamma_pos_of_pos hq.1).ne'))).sub
    (((hc 0).continuousOn.mul (hc 1).continuousOn).mul
      (((hc 2).continuousOn (s := domain)).log (fun q hq ↦ hq.2.2.ne')))

def ratio (r q : Parameter) (y : ℝ) : ℝ := Real.exp (logDensity y q-logDensity y r)

/-- A heavier-tailed member of the same family dominates all densities on
any nonempty compact positive parameter set. This avoids a separate
Lebesgue-integrability calculation for differentiation under the integral. -/
theorem ratio_bounded {S : Set Parameter} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ r ∈ domain, ∃ C > 0, ∀ q ∈ S, ∀ y, ratio r q y ≤ C := by
  have hc (i : Fin 3) : Continuous (fun q : Parameter ↦ q i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  obtain ⟨u,hu,humin⟩ := hS.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨v,hv,hvmin⟩ := hS.exists_isMinOn hne (hc 1).continuousOn
  let m := min (u 0) (v 1)
  have hm : 0 < m := lt_min (hSD hu).1 (hSD hv).2.1
  obtain ⟨K,hK⟩ := hS.bddAbove_image (hc 0).continuousOn
  obtain ⟨B,hB⟩ := hS.bddAbove_image (hc 1).continuousOn
  obtain ⟨A,hA⟩ := hS.bddAbove_image
    (((hc 2).continuousOn.log (fun q hq ↦ (hSD hq).2.2.ne')).abs)
  obtain ⟨D,hD⟩ := hS.bddAbove_image (intercept_continuousOn.mono hSD)
  let M := max 1 (max K (max B A))
  have hM : 0 < M := lt_of_lt_of_le one_pos (le_max_left _ _)
  let r : Parameter := WithLp.toLp 2 ![m/2,m/2,1]
  have hr : r ∈ domain := ⟨half_pos hm,half_pos hm,one_pos⟩
  let c := Real.exp (-M^2)
  have hcp : 0 < c := Real.exp_pos _
  let L := M^2*(2/m)+1
  let C := D-intercept r+1+L^2/(4*c)
  refine ⟨r,hr,Real.exp C,Real.exp_pos _,?_⟩
  intro q hq y
  have hk : 0 < q 0 := (hSD hq).1
  have hb : 0 < q 1 := (hSD hq).2.1
  have hkm : m ≤ q 0 := (min_le_left _ _).trans (humin hq)
  have hbm : m ≤ q 1 := (min_le_right _ _).trans (hvmin hq)
  have hkM : q 0 ≤ M := (hK (mem_image_of_mem _ hq)).trans
    ((le_max_left _ _).trans (le_max_right _ _))
  have hbM : q 1 ≤ M := (hB (mem_image_of_mem _ hq)).trans
    ((le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  have haM : |Real.log (q 2)| ≤ M := (hA (mem_image_of_mem _ hq)).trans
    ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  have hT : intercept q ≤ D := hD (mem_image_of_mem _ hq)
  unfold ratio
  apply Real.exp_le_exp.mpr
  rw [logDensity_eq_intercept,logDensity_eq_intercept]
  have he : r 0 = m/2 ∧ r 1 = m/2 ∧ r 2 = 1 := ⟨rfl,rfl,rfl⟩
  rw [he.1,he.2.1,he.2.2,Real.log_one,sub_zero]
  by_cases hy : y ≤ 0
  · have hkb : (m/2)*(m/2) ≤ q 0*q 1 := mul_le_mul
      (by linarith : m/2 ≤ q 0) (by linarith : m/2 ≤ q 1) (half_pos hm).le hk.le
    have hlin := mul_le_mul_of_nonpos_right hkb hy
    have hE := Real.exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos (half_pos hm).le hy)
    have hE' := Real.exp_pos (q 1*(y-Real.log (q 2)))
    have hC : 0 ≤ L^2/(4*c) := by positivity
    dsimp [C]
    linarith
  · have hy' : 0 ≤ y := le_of_not_ge hy
    let z := Real.exp (m/2*y)
    have hz : 0 < z := Real.exp_pos _
    have hkb : q 0*q 1 ≤ M^2 := by
      simpa [pow_two] using mul_le_mul hkM hbM hb.le hM.le
    have hlin := mul_le_mul_of_nonneg_right hkb hy'
    have hlog : q 1*Real.log (q 2) ≤ M^2 := by
      have h1 := mul_le_mul_of_nonneg_left (abs_le.mp haM).2 hb.le
      have h2 := mul_le_mul_of_nonneg_right hbM hM.le
      nlinarith
    have hE : c*z^2 ≤ Real.exp (q 1*(y-Real.log (q 2))) := by
      dsimp [c,z]
      rw [← Real.exp_nat_mul]
      norm_num
      rw [← Real.exp_add]
      apply Real.exp_le_exp.mpr
      have hh := mul_le_mul_of_nonneg_right hbm hy'
      linarith
    have hyz : y ≤ (2/m)*z := by
      have h := Real.add_one_le_exp (m/2*y)
      have h' : m*y ≤ 2*z := by dsimp [z]; linarith
      calc
        y ≤ (2*z)/m := (le_div_iff₀ hm).mpr (by linarith only [h'])
        _ = (2/m)*z := by ring
    have hlin' := mul_le_mul_of_nonneg_left hyz (sq_nonneg M)
    have hneg : 0 ≤ (m/2)*(m/2)*y := by positivity
    have hquad : L*z-c*z^2 ≤ L^2/(4*c) := by
      apply (le_div_iff₀ (by positivity : 0 < 4*c)).mpr
      nlinarith only [sq_nonneg (2*c*z-L)]
    dsimp [L] at hquad
    change _ ≤ D-intercept r+1+L^2/(4*c)
    dsimp [L]
    dsimp [z] at hE hlin' hquad
    nlinarith only [hT,hlin,hlin',hE,hneg,hquad]


theorem continuous_ratio (r q : Parameter) : Continuous (ratio r q) :=
  Real.continuous_exp.comp ((continuous_logDensity q).sub (continuous_logDensity r))

theorem ratio_pos (r q : Parameter) (y : ℝ) : 0 < ratio r q y := Real.exp_pos _

theorem law_ratio {r q : Parameter} (hr : r ∈ domain) (hq : q ∈ domain) :
    law q = (law r).withDensity (fun y ↦ ENNReal.ofReal (ratio r q y)) := by
  rw [law_eq_withDensity hr, ← withDensity_mul volume
    ((measurable_logDensity r).exp.ennreal_ofReal)
    ((continuous_ratio r q).measurable.ennreal_ofReal),law_eq_withDensity hq]
  congr 1
  funext y
  change _ = ENNReal.ofReal (Real.exp (logDensity y r))*ENNReal.ofReal (ratio r q y)
  rw [← ENNReal.ofReal_mul (Real.exp_pos _).le]
  unfold ratio
  rw [← Real.exp_add]
  congr 2
  ring

theorem integral_ratio {r q : Parameter} (hr : r ∈ domain) (hq : q ∈ domain)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E] (f : ℝ → E) :
    (∫ y, f y ∂law q) = ∫ y, ratio r q y • f y ∂law r := by
  rw [law_ratio hr hq,integral_withDensity_eq_integral_toReal_smul
    ((continuous_ratio r q).measurable.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext y
  rw [ENNReal.toReal_ofReal (ratio_pos r q y).le]

theorem score_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ score y p) (law p) := by
  obtain ⟨B,hB,C,hC,N,h⟩ := score_hessian_growth (isCompact_singleton (x := p))
    (singleton_subset_iff.mpr hp)
  exact ((growthProfile_pow_integrable hp hB N).const_mul C).mono'
    (continuous_score p).aestronglyMeasurable (ae_of_all _ fun y ↦ (h y p (mem_singleton p)).1)

theorem score_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ y, score y p ∂law p) = 0 := by
  let v := ∫ y, score y p ∂law p
  have h := score_mean hp v
  simp_rw [show ∀ y : ℝ, ⟪score y p,v⟫_ℝ = ⟪v,score y p⟫_ℝ from fun y ↦ real_inner_comm _ _] at h
  change (∫ y, (innerSL ℝ v) (score y p) ∂law p) = 0 at h
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable hp)] at h
  exact inner_self_eq_zero.mp h

def outerScore (y : ℝ) (q : Parameter) : Parameter →L[ℝ] Parameter :=
  InnerProductSpace.rankOne ℝ (score y q) (score y q)

theorem norm_outerScore (y : ℝ) (q : Parameter) : ‖outerScore y q‖ = ‖score y q‖^2 := by
  simp [outerScore,pow_two]

theorem continuous_outerScore (q : Parameter) : Continuous (fun y ↦ outerScore y q) := by
  unfold outerScore
  exact ((InnerProductSpace.rankOne ℝ).continuous.comp (continuous_score q)).clm_apply
    (continuous_score q)

theorem outerScore_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ outerScore y p) (law p) := by
  obtain ⟨B,hB,C,hC,N,h⟩ := score_hessian_growth (isCompact_singleton (x := p))
    (singleton_subset_iff.mpr hp)
  refine ((growthProfile_pow_integrable hp hB (N*2)).const_mul (C^2)).mono'
    (continuous_outerScore p).aestronglyMeasurable (ae_of_all _ fun y ↦ ?_)
  rw [norm_outerScore]
  have hh := pow_le_pow_left₀ (norm_nonneg _) (h y p (mem_singleton p)).1 2
  simpa [mul_pow,pow_mul] using hh

def weightedDerivative (r q : Parameter) (y : ℝ) : Parameter →L[ℝ] Parameter :=
  ratio r q y • (hessian y q + outerScore y q)

theorem hasFDerivAt_weightedScore (r : Parameter) {q : Parameter} (hq : q ∈ domain)
    (y : ℝ) :
    HasFDerivAt (fun w ↦ ratio r w y • score y w) (weightedDerivative r q y) q := by
  have hd := ((hasFDerivAt_logDensity hq y).sub_const (logDensity y r)).exp
  have h := hd.smul (hasFDerivAt_score hq y)
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [weightedDerivative,outerScore,InnerProductSpace.rankOne_def,ratio,
    ContinuousLinearMap.smulRight_apply, smul_smul,smul_add]

theorem continuous_weightedDerivative (r q : Parameter) :
    Continuous (weightedDerivative r q) :=
  (continuous_ratio r q).smul ((hessian_continuous q).add (continuous_outerScore q))


/-- Differentiating the identically zero mean score against the fixed
heavier-tailed reference law gives the information identity. -/
theorem integral_hessian_add_outer_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p+outerScore y p ∂law p) = 0 := by
  obtain ⟨ρ,hρ,hS⟩ := exists_local_ball hp
  let S := Metric.closedBall p ρ
  have hSp : p ∈ S := Metric.mem_closedBall_self hρ.le
  obtain ⟨r,hr,D,hD,hRatio⟩ := ratio_bounded (isCompact_closedBall p ρ)
    ⟨p,hSp⟩ hS
  obtain ⟨B,hB,C,hC,N,hGrowth⟩ := score_hessian_growth
    (isCompact_closedBall p ρ) hS
  let E (y : ℝ) := C*(growthProfile B y)^N
  have hEi : Integrable E (law r) := (growthProfile_pow_integrable hr hB N).const_mul C
  have hE2i : Integrable (fun y ↦ E y^2) (law r) := by
    simpa [E,mul_pow,pow_mul] using
      (growthProfile_pow_integrable hr hB (N*2)).const_mul (C^2)
  have hFmeas (q : Parameter) : AEStronglyMeasurable
      (fun y ↦ ratio r q y • score y q) (law r) :=
    ((continuous_ratio r q).smul (continuous_score q)).aestronglyMeasurable
  have hFi : Integrable (fun y ↦ ratio r p y • score y p) (law r) := by
    refine (hEi.const_mul D).mono' (hFmeas p) (ae_of_all _ fun y ↦ ?_)
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (ratio_pos r p y)]
    exact mul_le_mul (hRatio p hSp y) (hGrowth y p hSp).1 (norm_nonneg _) hD.le
  have hbound : ∀ y q, q ∈ S →
      ‖weightedDerivative r q y‖ ≤ D*(E y+E y^2) := by
    intro y q hq
    rw [weightedDerivative,norm_smul,Real.norm_eq_abs,abs_of_pos (ratio_pos r q y)]
    apply mul_le_mul (hRatio q hq y) _ (norm_nonneg _) hD.le
    refine (norm_add_le _ _).trans ?_
    rw [norm_outerScore]
    exact add_le_add (hGrowth y q hq).2
      (pow_le_pow_left₀ (norm_nonneg _) (hGrowth y q hq).1 2)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law r) (F := fun q y ↦ ratio r q y • score y q)
    (F' := fun q y ↦ weightedDerivative r q y) (s := S)
    (bound := fun y ↦ D*(E y+E y^2))
    (Metric.closedBall_mem_nhds _ hρ) (Eventually.of_forall hFmeas) hFi
    (continuous_weightedDerivative r p).aestronglyMeasurable
    (ae_of_all _ hbound) ((hEi.add hE2i).const_mul D)
    (ae_of_all _ fun y q hq ↦ hasFDerivAt_weightedScore r (hS hq) y)
  have he : (fun q ↦ ∫ y, ratio r q y • score y q ∂law r) =ᶠ[𝓝 p] fun _ ↦ 0 := by
    filter_upwards [isOpen_domain.mem_nhds hp] with q hq
    rw [← integral_ratio hr hq,score_integral_zero hq]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:Parameter) p)
  rw [integral_ratio hr hp]
  exact hz


theorem score_coord_mean {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    (∫ y, score y p i ∂law p) = 0 := by
  have h := congrArg (fun v : Parameter ↦ v i) (score_integral_zero hp)
  change (pr i) (∫ y, score y p ∂law p) = 0 at h
  rw [← (pr i).integral_comp_comm (score_integrable hp)] at h
  exact h

theorem information_eq_outer_integral {p : Parameter} (hp : p ∈ domain) :
    (∫ y, outerScore y p ∂law p) = op (information p) := by
  let := law_isProbabilityMeasure hp
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ y, outerScore y p ∂law p) = (op (information p) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable hp)]
  change (∫ y, outerScore y p v i ∂law p) = _
  have he (y : ℝ) : outerScore y p v i = ∑ j, (score y p i * score y p j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,
      Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin 3) : Integrable (fun y ↦ score y p i*score y p j) (law p) :=
    (score_memLp hp i).integrable_mul (score_memLp hp j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin 3) : (∫ y, score y p i*score y p j ∂law p) = information p i j := by
    rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_mean hp i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information p) v) i = (information p *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p ∂law p) = -op (information p) := by
  have h := integral_hessian_add_outer_zero hp
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp),
    information_eq_outer_integral hp] at h
  exact eq_neg_of_add_eq_zero_left h

/-- Unconditional regular MLE limit in the reported shape, power and
scale coordinates, over the whole all-free fit domain. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let := law_isProbabilityMeasure hp
  let I := information p
  have hI := information_posDef hp
  have hu := (Matrix.isUnit_iff_isUnit_det I).mp hI.isUnit
  have hright (v : Parameter) : op I (op I⁻¹ v) = v := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hu,map_one]
    rfl
  have hleft (v : Parameter) : op I⁻¹ (op I v) = v := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul I hu,map_one]
    rfl
  let J : Parameter ≃L[ℝ] Parameter :=
    ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hright
  let H : WaldLocalLikelihood (Q := multivariateGaussian 0 I⁻¹)
      sample (interior p hp) logDensity (fun y ↦ score y p) J id :=
    { consistent := fun m hm ↦ consistent hp sample m hm
      gradient := score
      hessian := hessian
      score_eq := rfl
      localLikelihood := localLikelihood hp
      mean_hessian := mean_hessian hp
      score_limit := inverse_information_score_clt hp sample }
  obtain ⟨_,hcons,hlim⟩ := H.mle_limit m hmax
  exact ⟨hcons,hI,hlim⟩


end

end Asymptotics.TrGamma
