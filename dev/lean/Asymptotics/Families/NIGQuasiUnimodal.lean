module

public import Asymptotics.Families.NIGBlockBound
public import Asymptotics.Families.GenGammaBlockWald
import Mathlib.Probability.Independence.Basic
public import UnivariateML.Family.NIG2Mixture
import Mathlib.Probability.Distributions.Gaussian.Real
import all UnivariateML.Family.NIGExponent
import all UnivariateML.Family.NIGFaces
import all UnivariateML.Family.NIG2Contact
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Topology.Order.IntermediateValue

set_option linter.style.header false

@[expose] public section

open Set Real Filter Topology
open UnivariateML.NIGExponent UnivariateML.NIGCollapse UnivariateML.NIGBessel

namespace Asymptotics.NIGDistinctEscape

noncomputable def surrogate (α β δ y : ℝ) : ℝ :=
  (1+(π/2)*α*q δ y)/(q δ y)^4 * exp (-2*exponent α β δ y)

noncomputable def signFunction (α β δ y : ℝ) : ℝ :=
  2*β*(q δ y)^2-2*α*y*q δ y-3*y-y/(1+(π/2)*α*q δ y)

theorem surrogate_pos {α δ : ℝ} (ha : 0 < α) (hd : 0 < δ) (β y : ℝ) :
    0 < surrogate α β δ y := by
  have hq := qpos hd y
  unfold surrogate
  positivity

theorem surrogate_deriv {α δ : ℝ} (ha : 0 < α) (hd : 0 < δ) (β y : ℝ) :
    HasDerivAt (surrogate α β δ)
      (surrogate α β δ y*signFunction α β δ y/(q δ y)^2) y := by
  have hq := qpos hd y
  let a := π/2*α
  have ha' : 0 < a := by dsimp [a]; positivity
  have hp : 0 < 1+a*q δ y := by positivity
  have hq' := q_deriv hd y
  have hnum := (hq'.const_mul a).const_add 1
  have hE : HasDerivAt (exponent α β δ) (α*(y/q δ y)-β) y := by
    unfold exponent
    convert ((hq'.const_mul α).sub ((hasDerivAt_id y).const_mul β)).sub_const
      (δ*sqrt (α^2-β^2)) using 1 <;> simp
  have h := (hnum.div (hq'.pow 4) (pow_ne_zero 4 hq.ne')).mul ((hE.const_mul (-2)).exp)
  convert h using 1
  · rfl
  · change surrogate α β δ y*signFunction α β δ y/(q δ y)^2 = _
    simp only [surrogate,signFunction,Pi.div_apply,Pi.add_apply,Pi.pow_apply,Function.comp_apply]
    dsimp [a]
    field_simp [hq.ne',hp.ne']
    ring

/-- The sign of the derivative in the favored half-line is controlled by
a strictly decreasing scalar function. Subtracting the linear -3*y
term leaves a nonincreasing function. -/
theorem signFunction_deriv {α δ : ℝ} (ha : 0 < α) (hd : 0 < δ) (β y : ℝ) :
    HasDerivAt (fun y ↦ signFunction α β δ y+3*y)
      (4*β*y-2*α*(q δ y+y^2/q δ y)-
        (1+(π/2)*α*δ^2/q δ y)/(1+(π/2)*α*q δ y)^2) y := by
  let a := π/2*α
  have ha' : 0 < a := by dsimp [a]; positivity
  have hq := qpos hd y
  have hp : 0 < 1+a*q δ y := by positivity
  have hv := q_deriv hd y
  have h1 := (hv.pow 2).const_mul (2*β)
  have h2 := (((hasDerivAt_id y).mul hv).const_mul (2*α))
  have h3 := (hasDerivAt_id y).div ((hv.const_mul a).const_add 1) hp.ne'
  have hs := h1.sub h2 |>.sub h3
  have hq2 : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)
  convert hs using 1
  · funext z
    unfold signFunction
    dsimp [a]
    ring
  · simp only [id_eq,Pi.mul_apply,Pi.pow_apply,Pi.add_apply,Function.comp_apply,one_mul]
    dsimp [a]
    field_simp [hq.ne',hp.ne']
    ring_nf at hq2 ⊢
    linear_combination (α * π * 2) * hq2

theorem signFunction_anti {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    AntitoneOn (fun y ↦ signFunction α β δ y+3*y) (Ici 0) := by
  have ha := (abs_nonneg _).trans_lt hb
  have hβ : β ≤ α := (le_abs_self β).trans hb.le
  have hder (y : ℝ) := signFunction_deriv ha hd β y
  apply antitoneOn_of_deriv_nonpos (convex_Ici _)
    (fun y _ ↦ (hder y).continuousAt.continuousWithinAt)
    (fun y _ ↦ (hder y).differentiableAt.differentiableWithinAt)
  intro y hy
  rw [(hder y).deriv]
  have hy0 : 0 ≤ y := interior_subset hy
  have hq := qpos hd y
  have hq' : 2*y ≤ q δ y+y^2/q δ y := by
    apply (le_of_mul_le_mul_right _ hq)
    field_simp [hq.ne']
    nlinarith [sq_nonneg (q δ y-y)]
  have h1 := mul_le_mul_of_nonneg_right hβ hy0
  have h2 := mul_le_mul_of_nonneg_left hq' ha.le
  have h3 : 0 ≤ (1+π/2*α*δ^2/q δ y)/(1+π/2*α*q δ y)^2 := by positivity
  linarith

theorem signFunction_strictAnti {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    StrictAntiOn (signFunction α β δ) (Ici 0) := by
  intro x hx y hy hxy
  have h := signFunction_anti hd hb hx hy hxy.le
  linarith

theorem surrogate_mode_nonneg {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) (hb0 : 0 ≤ β) :
    ∃ c : ℝ, 0 ≤ c ∧ MonotoneOn (surrogate α β δ) (Iic c) ∧
      AntitoneOn (surrogate α β δ) (Ici c) := by
  have ha := (abs_nonneg _).trans_lt hb
  let D := signFunction α β δ
  have hD : Continuous D := by
    unfold D signFunction
    have hq : Continuous (q δ) := continuous_iff_continuousAt.mpr fun y ↦ (q_deriv hd y).continuousAt
    have ha' : 0 < π/2*α := by positivity
    exact (((((continuous_const.mul (hq.pow 2)).sub
      ((continuous_const.mul continuous_id).mul hq)).sub (continuous_const.mul continuous_id))).sub
      (continuous_id.div (continuous_const.add (continuous_const.mul hq))
        (fun y ↦ by have h := qpos hd y; positivity)))
  have hD0 : 0 ≤ D 0 := by
    unfold D signFunction
    simp [mul_nonneg hb0 (sq_nonneg (q δ 0))]
    positivity
  let M := 1+D 0
  have hM : 0 < M := by dsimp [M]; linarith
  have hDM : D M ≤ 0 := by
    have hh := signFunction_anti hd hb (show (0:ℝ) ∈ Ici 0 from le_rfl)
      (show M ∈ Ici 0 from hM.le) hM.le
    change D M+3*M ≤ D 0+3*0 at hh
    dsimp [M] at *
    linarith
  obtain ⟨c,hc,hcz⟩ := intermediate_value_Icc' hM.le hD.continuousOn
    (show (0:ℝ) ∈ Icc (D M) (D 0) from ⟨hDM,hD0⟩)
  have hcz : D c=0 := hcz
  have hder (y : ℝ) := surrogate_deriv ha hd β y
  refine ⟨c,hc.1,?_,?_⟩
  · apply monotoneOn_of_deriv_nonneg (convex_Iic _)
      (fun y _ ↦ (hder y).continuousAt.continuousWithinAt)
      (fun y _ ↦ (hder y).differentiableAt.differentiableWithinAt)
    intro y hy
    rw [(hder y).deriv]
    have hyc : y ≤ c := interior_subset hy
    have hDy : 0 ≤ D y := by
      by_cases hy0 : 0 ≤ y
      · have hh := (signFunction_strictAnti hd hb).antitoneOn hy0 hc.1 hyc
        exact hcz ▸ hh
      · have hy' : y ≤ 0 := le_of_not_ge hy0
        have hq := qpos hd y
        have hh : 0 < 1+π/2*α*q δ y := by positivity
        unfold D signFunction
        have h₁ : 0 ≤ 2*β*(q δ y)^2 := by positivity
        have h₂ : 2*α*y*q δ y ≤ 0 := mul_nonpos_of_nonpos_of_nonneg
          (mul_nonpos_of_nonneg_of_nonpos (by positivity) hy') hq.le
        have h₃ : y/(1+π/2*α*q δ y) ≤ 0 := div_nonpos_of_nonpos_of_nonneg hy' hh.le
        linarith
    exact div_nonneg (mul_nonneg (surrogate_pos ha hd β y).le hDy) (sq_nonneg _)
  · apply antitoneOn_of_deriv_nonpos (convex_Ici _)
      (fun y _ ↦ (hder y).continuousAt.continuousWithinAt)
      (fun y _ ↦ (hder y).differentiableAt.differentiableWithinAt)
    intro y hy
    rw [(hder y).deriv]
    have hcy : c ≤ y := interior_subset hy
    have hy0 : 0 ≤ y := hc.1.trans hcy
    have hDy : D y ≤ 0 := hcz ▸ (signFunction_strictAnti hd hb).antitoneOn hc.1 hy0 hcy
    exact div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos
      (surrogate_pos ha hd β y).le hDy) (sq_nonneg _)

theorem surrogate_reflect (α β δ y : ℝ) : surrogate α (-β) δ (-y) = surrogate α β δ y := by
  unfold surrogate exponent q
  simp [neg_sq]

theorem surrogate_mode {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    ∃ c : ℝ, MonotoneOn (surrogate α β δ) (Iic c) ∧
      AntitoneOn (surrogate α β δ) (Ici c) := by
  by_cases h : 0 ≤ β
  · obtain ⟨c,_,hm,ha⟩ := surrogate_mode_nonneg hd hb h
    exact ⟨c,hm,ha⟩
  · have hb' : |-β| < α := by simpa using hb
    obtain ⟨c,_,hm,ha⟩ := surrogate_mode_nonneg hd hb' (neg_nonneg.mpr (le_of_not_ge h))
    refine ⟨-c,?_,?_⟩
    · intro x hx y hy hxy
      have hx' : -x ∈ Ici c := by have h : x ≤ -c := hx; change c ≤ -_ ; linarith
      have hy' : -y ∈ Ici c := by have h : y ≤ -c := hy; change c ≤ -_ ; linarith
      simpa only [surrogate_reflect] using ha hy' hx' (neg_le_neg hxy)
    · intro x hx y hy hxy
      have hx' : -x ∈ Iic c := by have h : -c ≤ x := hx; exact neg_le.mp h
      have hy' : -y ∈ Iic c := by have h : -c ≤ y := hy; exact neg_le.mp h
      simpa only [surrogate_reflect] using hm hy' hx' (neg_le_neg hxy)

/-- The squared density is comparable, uniformly over all parameters, to
the explicit unimodal surrogate. -/
theorem density_square_bounds {α β δ : ℝ} (ha : 0 < α) (hd : 0 < δ) (y : ℝ) :
    (δ^2/π^2)*surrogate α β δ y/4 ≤ density α β δ y ^ 2 ∧
    density α β δ y ^ 2 ≤ 2*(δ^2/π^2)*surrogate α β δ y := by
  let Q := q δ y
  let D := δ/(π*Q^2)
  let H := √(α*δ^2/(2*π*Q^3))
  let P := prefactor α δ Q
  let e := exp (-exponent α β δ y)
  have hQ : 0 < Q := qpos hd y
  have hD : 0 < D := by dsimp [D]; positivity
  have hH : 0 ≤ H := sqrt_nonneg _
  have he : 0 < e := exp_pos _
  obtain ⟨hl,_,hu⟩ := prefactor_bounds ha hd hQ
  change (D+H)/2 ≤ P at hl
  change P ≤ D+H at hu
  have hp : 0 ≤ P := le_trans (by positivity) hl
  have hs : H^2 = α*δ^2/(2*π*Q^3) := sq_sqrt (by positivity)
  have hcommon : (D^2+H^2)*e^2 = (δ^2/π^2)*surrogate α β δ y := by
    rw [hs]
    unfold surrogate
    change (D^2+α*δ^2/(2*π*Q^3))*e^2 =
      δ^2/π^2*((1+π/2*α*Q)/Q^4*exp (-2*exponent α β δ y))
    have ee : e^2 = exp (-2*exponent α β δ y) := by
      dsimp [e]
      rw [pow_two, ← exp_add]
      congr 1 <;> ring
    rw [← ee]
    dsimp [D]
    field_simp [hQ.ne', pi_ne_zero]
    <;> ring
  have hlow : (D^2+H^2)/4 ≤ P^2 := by
    have h := pow_le_pow_left₀ (show 0 ≤ (D+H)/2 by positivity) hl 2
    nlinarith [mul_nonneg hD.le hH]
  have hupp : P^2 ≤ 2*(D^2+H^2) := by
    have h := pow_le_pow_left₀ hp hu 2
    nlinarith [sq_nonneg (D-H)]
  change _ ≤ (P*e)^2 ∧ (P*e)^2 ≤ _
  rw [← hcommon]
  rw [mul_pow]
  constructor
  · convert mul_le_mul_of_nonneg_right hlow (sq_nonneg e) using 1 <;> ring
  · calc
      P^2*e^2 ≤ (2*(D^2+H^2))*e^2 := mul_le_mul_of_nonneg_right hupp (sq_nonneg e)
      _ = 2*(δ^2/π^2)*surrogate α β δ y := by rw [mul_assoc, hcommon]; ring

theorem density_mode_comparison {α β δ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    ∃ c : ℝ, ∀ x y : ℝ, (x ≤ y ∧ y ≤ c) ∨ (c ≤ y ∧ y ≤ x) →
      density α β δ x ≤ 3*density α β δ y := by
  have ha := (abs_nonneg _).trans_lt hb
  obtain ⟨c,hm,hanti⟩ := surrogate_mode hd hb
  refine ⟨c,fun x y h ↦ ?_⟩
  have hh : surrogate α β δ x ≤ surrogate α β δ y := by
    rcases h with ⟨hxy,hy⟩|⟨hy,hyx⟩
    · exact hm (hxy.trans hy) hy hxy
    · exact hanti hy (hy.trans hyx) hyx
  have h1 := (density_square_bounds (β := β) ha hd x).2
  have h2 := (density_square_bounds (β := β) ha hd y).1
  have h3 := mul_le_mul_of_nonneg_left hh (show 0 ≤ 2*(δ^2/π^2) by positivity)
  have h4 : 0 ≤ density α β δ y := by
    unfold density
    exact mul_nonneg (le_trans (by positivity) (prefactor_bounds ha hd (qpos hd y)).1)
      (exp_nonneg _)
  by_contra! hbad
  nlinarith [sq_nonneg (density α β δ y),
    mul_pos (sub_pos.mpr hbad) (show 0 < density α β δ x+3*density α β δ y by linarith)]

theorem density_scale {g α β δ y : ℝ} (hg : 0 < g) :
    density α β δ (g*y) = density (g*α) (g*β) (δ/g) y / g := by
  have hq : q δ (g*y) = g*q (δ/g) y := by
    unfold q
    conv_rhs => rw [← sqrt_sq hg.le, ← sqrt_mul (sq_nonneg g)]
    congr 1
    field_simp; rw [sqrt_sq hg.le]; ring
  have he : exponent α β δ (g*y) = exponent (g*α) (g*β) (δ/g) y := by
    unfold exponent
    rw [hq, show (g*α)^2-(g*β)^2 = g^2*(α^2-β^2) by ring,
      sqrt_mul (sq_nonneg g), sqrt_sq hg.le]
    field_simp
  unfold density prefactor
  rw [hq, he, show α*(g*q (δ/g) y) = g*α*q (δ/g) y by ring]
  by_cases h : q (δ/g) y = 0
  · simp [h]
  · field_simp
    <;> ring

open UnivariateML.NIG2Escape

private noncomputable def reference (a : Fin 4 → Fin 3) (i : Fin 4) : ℝ :=
  if a i = 0 then -((i.val : ℝ)+1)/10 else
    if a i = 1 then 0 else ((i.val : ℝ)+1)/10

private theorem reference_bound :
    ∃ K : ℝ, 0 < K ∧ ∀ a : Fin 4 → Fin 3, Function.Injective (reference a) →
      ∀ p ∈ feasible, joint (reference a) p ≤ K := by
  classical
  let good := {a : Fin 4 → Fin 3 // Function.Injective (reference a)}
  have h (a : good) : ∃ M : ℝ, ∀ p ∈ feasible, joint (reference a.val) p ≤ M := by
    obtain ⟨M,hM⟩ := distinct_block_bounded (by decide : 4 ≤ 4) a.property
    exact ⟨M,fun p hp ↦ hM ⟨p,hp,rfl⟩⟩
  choose M hM using h
  let K := 1+∑ a : good, max 0 (M a)
  refine ⟨K,by dsimp [K]; positivity,fun a ha p hp ↦ ?_⟩
  have hm := hM ⟨a,ha⟩ p hp
  have hs := Finset.single_le_sum (f := fun a : good ↦ max 0 (M a))
      (fun i _ ↦ le_max_left _ _) (Finset.mem_univ (⟨a,ha⟩ : good))
  dsimp [K]
  linarith [le_max_right 0 (M ⟨a,ha⟩)]

/-- A scale-covariant uniform ceiling: no dependence on the location, height
or tail parameters of the fitted NIG law. -/
theorem uniform_block_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ (x : Fin 4 → ℝ) (g : ℝ), 0 < g →
      (∀ i j, i ≠ j → g ≤ |x i-x j|) →
      ∀ p ∈ feasible, joint x p ≤ C/g^4 := by
  obtain ⟨K,hK,hbound⟩ := reference_bound
  refine ⟨3^4*K,by positivity,fun x g hg hsep p hp ↦ ?_⟩
  rcases p with ⟨α,β,δ,μ⟩
  have hd : 0 < δ := hp.1
  have hb : |β| < α := hp.2
  obtain ⟨c,hc⟩ := density_mode_comparison hd hb
  let u (i : Fin 4) := (x i-μ-c)/g
  let a (i : Fin 4) : Fin 3 := if u i ≤ -1/2 then 0 else if 1/2 ≤ u i then 2 else 1
  have hr (i : Fin 4) : |reference a i| ≤ 1/2 := by
    have hi : (i.val : ℝ) < 4 := by exact_mod_cast i.isLt
    have hi0 : 0 ≤ (i.val : ℝ) := by positivity
    unfold reference
    split_ifs <;> rw [abs_le] <;> constructor <;> linarith
  have href (i : Fin 4) :
      (u i ≤ reference a i ∧ reference a i ≤ 0) ∨
      (0 ≤ reference a i ∧ reference a i ≤ u i) := by
    have hi0 : 0 ≤ (i.val : ℝ) := by positivity
    have hi := hr i
    rw [abs_le] at hi
    by_cases h : u i ≤ -1/2
    · left
      constructor
      · linarith [hi.1]
      · simp only [reference,a,if_pos h,if_true]; linarith
    · by_cases h' : 1/2 ≤ u i
      · right
        constructor
        · simp only [reference,a,if_neg h,if_pos h']; norm_num; positivity
        · linarith [hi.2]
      · have hz : reference a i = 0 := by simp only [reference,a,if_neg h,if_neg h']; norm_num
        rw [hz]
        by_cases hu : u i ≤ 0
        · exact Or.inl ⟨hu,le_rfl⟩
        · exact Or.inr ⟨le_rfl,le_of_not_ge hu⟩
  have hinj : Function.Injective (reference a) := by
    intro i j hij
    have hi0 : 0 ≤ (i.val : ℝ) := by positivity
    have hj0 : 0 ≤ (j.val : ℝ) := by positivity
    by_cases h : i=j
    · exact h
    have hgap := hsep i j h
    have hg' : 1 ≤ |u i-u j| := by
      rw [show u i-u j = (x i-x j)/g by dsimp [u]; ring, abs_div, abs_of_pos hg]
      exact (le_div_iff₀ hg).2 (by simpa using hgap)
    have hleft (k : Fin 4) (hk : u k ≤ -1/2) :
        reference a k = -((k.val : ℝ)+1)/10 := by simp [reference,a,hk]
    have hright (k : Fin 4) (hk : ¬u k ≤ -1/2) (hk' : 1/2 ≤ u k) :
        reference a k = ((k.val : ℝ)+1)/10 := by
      simp only [reference,a,if_neg hk,if_pos hk']; norm_num
    have hmid (k : Fin 4) (hk : ¬u k ≤ -1/2) (hk' : ¬1/2 ≤ u k) :
        reference a k = 0 := by simp only [reference,a,if_neg hk,if_neg hk']; norm_num
    by_cases hi : u i ≤ -1/2 <;> by_cases hj : u j ≤ -1/2
    · rw [hleft i hi,hleft j hj] at hij
      exact Fin.ext (by exact_mod_cast (show (i.val : ℝ) = j.val by linarith))
    · rw [hleft i hi] at hij
      by_cases hj' : 1/2 ≤ u j
      · rw [hright j hj hj'] at hij; linarith
      · rw [hmid j hj hj'] at hij; linarith
    · rw [hleft j hj] at hij
      by_cases hi' : 1/2 ≤ u i
      · rw [hright i hi hi'] at hij; linarith
      · rw [hmid i hi hi'] at hij; linarith
    · by_cases hi' : 1/2 ≤ u i <;> by_cases hj' : 1/2 ≤ u j
      · rw [hright i hi hi',hright j hj hj'] at hij
        exact Fin.ext (by exact_mod_cast (show (i.val : ℝ) = j.val by linarith))
      · rw [hright i hi hi',hmid j hj hj'] at hij; linarith
      · rw [hmid i hi hi',hright j hj hj'] at hij; linarith
      · have hh : |u i-u j| < 1 := abs_lt.mpr ⟨by linarith,by linarith⟩
        linarith
  let p' : Param := (g*α,g*β,δ/g,-c/g)
  have hp' : p' ∈ feasible := by
    constructor
    · exact div_pos hd hg
    · change |g*β| < g*α
      rw [abs_mul,abs_of_pos hg]
      exact mul_lt_mul_of_pos_left hb hg
  have hcomp (i : Fin 4) :
      density α β δ (x i-μ) ≤ (3/g)*density (g*α) (g*β) (δ/g) (reference a i-(-c/g)) := by
    have hh : (x i-μ ≤ g*reference a i+c ∧ g*reference a i+c ≤ c) ∨
        (c ≤ g*reference a i+c ∧ g*reference a i+c ≤ x i-μ) := by
      have he : g*u i = x i-μ-c := by dsimp [u]; field_simp
      rcases href i with ⟨h1,h2⟩|⟨h1,h2⟩
      · left
        constructor <;> nlinarith [mul_le_mul_of_nonneg_left h1 hg.le,mul_le_mul_of_nonneg_left h2 hg.le]
      · right
        constructor <;> nlinarith [mul_le_mul_of_nonneg_left h1 hg.le,mul_le_mul_of_nonneg_left h2 hg.le]
    have h := hc _ _ hh
    rw [show g*reference a i+c = g*(reference a i-(-c/g)) by field_simp; ring,
      density_scale hg] at h
    convert h using 1 <;> ring
  have hprod : joint x (α,β,δ,μ) ≤ (3/g)^4*joint (reference a) p' := by
    unfold joint likelihood
    change (∏ i, density α β δ (x i-μ)) ≤
      (3/g)^4 * ∏ i, density (g*α) (g*β) (δ/g) (reference a i-(-c/g))
    rw [show (3/g)^4 = ∏ _i : Fin 4, (3/g) by simp [div_pow], ← Finset.prod_mul_distrib]
    apply Finset.prod_le_prod₀
    · intro i _
      unfold density
      have ha := (abs_nonneg _).trans_lt hb
      exact mul_nonneg (le_trans (by have hq := qpos hd (x i-μ); positivity)
        (prefactor_bounds ha hd (qpos hd (x i-μ))).1) (exp_nonneg _)
    · intro i _
      exact hcomp i
  calc
    joint x (α,β,δ,μ) ≤ (3/g)^4*joint (reference a) p' := hprod
    _ ≤ (3/g)^4*K := mul_le_mul_of_nonneg_left (hbound a hinj p' hp') (by positivity)
    _ = 3^4*K/g^4 := by ring

open MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.GenGamma (spike spike_measurable spike_integrable)

/-- The logarithmic pair singularity is integrable under any bounded probability density. -/
theorem pair_spike_integrable {f : ℝ → ℝ} (hf : Measurable f) (hn : ∀ x, 0 ≤ f x)
    {K : ℝ} (hK : ∀ x, f x ≤ K)
    {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hν : ν = volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) :
    Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν) := by
  have htranslate (x : ℝ) : Integrable (fun y ↦ K * spike (y-x)) :=
    (spike_integrable.comp_sub_right x).const_mul K
  have hsp (t : ℝ) : 0 ≤ spike t := le_max_left _ _
  have hdom (x y : ℝ) : ‖f y * spike (y-x)‖ ≤ K * spike (y-x) := by
    rw [Real.norm_of_nonneg (mul_nonneg (hn _) (hsp _))]
    exact mul_le_mul_of_nonneg_right (hK _) (hsp _)
  have hwi (x : ℝ) : Integrable (fun y ↦ f y * spike (y-x)) :=
    (htranslate x).mono' (hf.mul
      (spike_measurable.comp (measurable_id.sub_const x))).aestronglyMeasurable
      (ae_of_all _ (hdom x))
  have hfi (x : ℝ) : Integrable (fun y ↦ spike (y-x)) ν := by
    rw [hν,integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [ENNReal.toReal_ofReal (hn _),smul_eq_mul] using hwi x
  have hm : Measurable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) :=
    spike_measurable.comp (measurable_snd.sub measurable_fst)
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨ae_of_all _ hfi,?_⟩
  refine (integrable_const (K*∫ y,spike y)).mono'
    hm.aestronglyMeasurable.norm.integral_prod_right' (ae_of_all _ fun x ↦ ?_)
  have he (y : ℝ) : ‖spike (y-x)‖ = spike (y-x) := Real.norm_of_nonneg (hsp _)
  simp_rw [he]
  rw [Real.norm_of_nonneg (integral_nonneg fun y ↦ hsp (y-x)), hν, integral_withDensity_eq_integral_toReal_smul
    hf.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (hn _),smul_eq_mul]
  calc
    _ ≤ ∫ y, K*spike (y-x) := integral_mono (hwi x) (htranslate x) fun y ↦
      mul_le_mul_of_nonneg_right (hK y) (hsp _)
    _ = _ := by rw [integral_const_mul,integral_sub_right_eq_self]

private theorem pair_map {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {i j : Fin 4} (hij : i ≠ j) :
    MeasurePreserving (fun x : Fin 4 → ℝ ↦ (x i,x j))
      (Measure.pi fun _ : Fin 4 ↦ ν) (ν.prod ν) := by
  let μ := Measure.pi fun _ : Fin 4 ↦ ν
  have h : iIndepFun (fun i (x : Fin 4 → ℝ) ↦ x i) μ :=
    iIndepFun_pi (X := fun _ ↦ id) fun _ ↦ aemeasurable_id
  refine ⟨(measurable_pi_apply i).prodMk (measurable_pi_apply j),?_⟩
  rw [(h.indepFun hij).map_prod_eq_prod_map_map (measurable_pi_apply i).aemeasurable
    (measurable_pi_apply j).aemeasurable,
    (measurePreserving_eval (fun _ : Fin 4 ↦ ν) i).map_eq,
    (measurePreserving_eval (fun _ : Fin 4 ↦ ν) j).map_eq]

noncomputable def totalSpike (x : Fin 4 → ℝ) : ℝ :=
  ∑ i : Fin 4, ∑ j : Fin 4, if i=j then 0 else spike (x j-x i)

theorem totalSpike_measurable : Measurable totalSpike := by
  unfold totalSpike
  apply Finset.measurable_fun_sum
  intro i _
  apply Finset.measurable_fun_sum
  intro j _
  split_ifs
  · exact measurable_const
  · exact spike_measurable.comp ((measurable_pi_apply j).sub (measurable_pi_apply i))

theorem totalSpike_integrable {f : ℝ → ℝ} (hf : Measurable f) (hn : ∀ x, 0 ≤ f x)
    {K : ℝ} (hK : ∀ x, f x ≤ K)
    {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hν : ν = volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) :
    Integrable totalSpike (Measure.pi fun _ : Fin 4 ↦ ν) := by
  unfold totalSpike
  apply integrable_finsetSum Finset.univ
  intro i _
  apply integrable_finsetSum Finset.univ
  intro j _
  split_ifs with hij
  · exact integrable_zero _ _ _
  · exact (pair_map hij).integrable_comp_of_integrable (pair_spike_integrable hf hn hK hν)

private theorem totalSpike_ge (x : Fin 4 → ℝ) {i j : Fin 4} (hij : i ≠ j) :
    spike (x j-x i) ≤ totalSpike x := by
  have hn (i j : Fin 4) : 0 ≤ (if i=j then 0 else spike (x j-x i)) := by
    split_ifs
    · rfl
    · exact le_max_left _ _
  have h1 := Finset.single_le_sum (fun k _ ↦ hn i k) (Finset.mem_univ j)
  have h2 := Finset.single_le_sum (f := fun k : Fin 4 ↦ ∑ l : Fin 4, if k=l then 0 else spike (x l-x k))
    (fun k _ ↦ Finset.sum_nonneg (fun l _ ↦ hn k l)) (Finset.mem_univ i)
  exact le_trans (by simpa only [if_neg hij] using h1) h2

theorem block_log_bound :
    ∃ A : ℝ, ∀ (x : Fin 4 → ℝ), Function.Injective x →
      ∀ p ∈ feasible, finLogLikelihood
        (fun y p ↦ log (density p.1 p.2.1 p.2.2.1 (y-p.2.2.2))) x p ≤
        A+4*totalSpike x := by
  obtain ⟨C,hC,hbound⟩ := uniform_block_bound
  refine ⟨log C,fun x hx p hp ↦ ?_⟩
  let g := exp (-totalSpike x)
  have hg : 0 < g := exp_pos _
  have hsep (i j : Fin 4) (hij : i ≠ j) : g ≤ |x i-x j| := by
    have h := totalSpike_ge x (i := j) (j := i) hij.symm
    have h' : -totalSpike x ≤ log (x i-x j) :=
      by unfold spike at h; linarith [le_max_right 0 (-log (x i-x j))]
    exact (exp_le_exp.mpr h').trans_eq (exp_log_eq_abs (sub_ne_zero.mpr (fun e ↦ hij (hx e))))
  have hh := hbound x g hg hsep p hp
  have hd : 0 < p.2.2.1 := hp.1
  have hb : |p.2.1| < p.1 := hp.2
  have ha := (abs_nonneg _).trans_lt hb
  have hpos (y : ℝ) : 0 < density p.1 p.2.1 p.2.2.1 y := by
    unfold density
    exact mul_pos (lt_of_lt_of_le (by have hq := qpos hd y; positivity)
      (prefactor_bounds ha hd (qpos hd y)).1) (exp_pos _)
  have hj : 0 < joint x p := by
    unfold joint likelihood
    exact Finset.prod_pos fun i _ ↦ hpos _
  have hl := log_le_log hj hh
  rw [log_div hC.ne' (pow_ne_zero _ hg.ne'),log_pow] at hl
  change log (joint x p) ≤ log C-4*log g at hl
  rw [show log g = -totalSpike x from log_exp _] at hl
  unfold joint likelihood at hl
  rw [log_prod (fun i _ ↦ (hpos _).ne')] at hl
  unfold finLogLikelihood
  linarith

/-- Actual random-block envelope once the observation law is a bounded
probability density. Every NIG density has such a finite height. -/
theorem integrable_block_envelope {f : ℝ → ℝ} (hf : Measurable f) (hn : ∀ x, 0 ≤ f x)
    {K : ℝ} (hK : ∀ x, f x ≤ K)
    {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hν : ν = volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) :
    ∃ G : (Fin 4 → ℝ) → ℝ, Measurable G ∧
      Integrable G (Measure.pi fun _ : Fin 4 ↦ ν) ∧
      ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), ∀ p ∈ feasible,
        finLogLikelihood (fun y p ↦ log (density p.1 p.2.1 p.2.2.1 (y-p.2.2.2))) x p ≤ G x := by
  obtain ⟨A,hA⟩ := block_log_bound
  refine ⟨fun x ↦ A+4*totalSpike x, measurable_const.add
    (measurable_const.mul totalSpike_measurable), (integrable_const A).add
    ((totalSpike_integrable hf hn hK hν).const_mul 4),?_⟩
  have hsingle (y : ℝ) : ν {y} = 0 := by
    rw [hν]
    exact measure_singleton y
  have hpair : ∀ᵐ z ∂ν.prod ν, z.1 ≠ z.2 := by
    apply (Measure.ae_prod_iff_ae_ae ((measurableSet_eq_fun measurable_fst measurable_snd).compl)).mpr
    exact ae_of_all _ fun y ↦ by
      rw [ae_iff]
      change ν {z | ¬ y ≠ z} = 0
      rw [show {z | ¬ y ≠ z} = {y} from by ext z; simp [eq_comm]]
      exact hsingle y
  have hne (i j : Fin 4) : ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), i ≠ j → x i ≠ x j := by
    by_cases hij : i=j
    · exact ae_of_all _ fun _ h ↦ (h hij).elim
    · filter_upwards [(pair_map hij).quasiMeasurePreserving.ae hpair] with x hx _
      exact hx
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hne i)] with x hx p hp
  exact hA x (fun i j he ↦ by by_contra hij; exact hx i j hij he) p hp

open UnivariateML.NIG2Mixture

noncomputable def observationDensity (p : Param) (x : ℝ) : ℝ :=
  density p.1 p.2.1 p.2.2.1 (x-p.2.2.2)

noncomputable def observationLaw (p : Param) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (observationDensity p x))

theorem observationDensity_pos {p : Param} (hp : p ∈ feasible) (x : ℝ) :
    0 < observationDensity p x := by
  have hd : 0 < p.2.2.1 := hp.1
  have hb : |p.2.1| < p.1 := hp.2
  have ha := (abs_nonneg _).trans_lt hb
  unfold observationDensity density
  have hq := qpos hd (x-p.2.2.2)
  exact mul_pos (lt_of_lt_of_le (by positivity) (prefactor_bounds ha hd hq).1) (exp_pos _)

private theorem tilted_kernel_eq (β y w : ℝ) :
    exp (β*y)*UnivariateML.NIGNormal.kernel |y| β w =
      gaussianPDFReal (β*w) w.toNNReal y := by
  by_cases hw : 0 < w
  · rw [UnivariateML.NIGNormal.kernel, if_pos hw,gaussianPDFReal,Real.coe_toNNReal _ hw.le]
    have hp : 0 < 2*π*w := by positivity
    have hs : (√(2*π*w))⁻¹ = exp (-log (2*π*w)/2) := by
      rw [← exp_log (sqrt_pos.2 hp), ← exp_neg, log_sqrt hp.le]
      congr 1 <;> ring
    rw [hs,← exp_add,← exp_add,sq_abs]
    congr 1
    field_simp
    ring
  · simp [UnivariateML.NIGNormal.kernel, hw, Real.toNNReal_eq_zero.mpr (le_of_not_gt hw)]

theorem observationLaw_probability {p : Param} (hp : p ∈ feasible) :
    IsProbabilityMeasure (observationLaw p) := by
  rcases p with ⟨α,β,δ,μ⟩
  have hd : 0 < δ := hp.1
  have hb : |β| < α := hp.2
  have hγ : 0 < √(α^2-β^2) := sqrt_pos.2 (by
    have hh := pow_lt_pow_left₀ hb (abs_nonneg _) (by decide : 2 ≠ 0)
    rw [sq_abs] at hh
    linarith)
  let ν := mixingLaw δ (√(α^2-β^2))
  letI := mixingLaw_probability hd hγ
  have hwpos : ∀ᵐ w ∂ν, 0 < w := by
    exact (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  let F (x w : ℝ) := gaussianPDFReal (β*w+μ) w.toNNReal x
  have hF : Measurable (fun z : ℝ × ℝ ↦ F z.1 z.2) := by
    unfold F gaussianPDFReal
    fun_prop
  have hFn (x w : ℝ) : 0 ≤ F x w := gaussianPDFReal_nonneg _ _ _
  have hmix (x : ℝ) : ∫ w, F x w ∂ν = observationDensity (α,β,δ,μ) x := by
    rw [observationDensity,← gaussianMixture_eq_density hd hb]
    unfold UnivariateML.NIGNormal.gaussianMixture
    apply integral_congr_ae
    exact ae_of_all _ fun w ↦ by
      change F x w = exp (β*(x-μ))*UnivariateML.NIGNormal.kernel |x-μ| β w
      rw [tilted_kernel_eq,gaussianPDFReal_sub]
  have hint (x : ℝ) : Integrable (F x) ν := by
    by_contra h
    have hh := hmix x
    rw [integral_undef h] at hh
    exact (observationDensity_pos hp x).ne' hh.symm
  have hlin (x : ℝ) : ENNReal.ofReal (observationDensity (α,β,δ,μ) x) =
      ∫⁻ w, ENNReal.ofReal (F x w) ∂ν := by
    rw [← hmix,ofReal_integral_eq_lintegral_ofReal (hint x) (ae_of_all _ (hFn x))]
  constructor
  rw [observationLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ]
  simp_rw [hlin]
  rw [lintegral_lintegral_swap hF.ennreal_ofReal.aemeasurable]
  calc
    _ = ∫⁻ _w : ℝ, (1:ℝ≥0∞) ∂ν := by
      apply lintegral_congr_ae
      filter_upwards [hwpos] with w hw
      exact lintegral_gaussianPDFReal_eq_one _ (by
        have hh : 0 < w.toNNReal := Real.toNNReal_pos.mpr hw
        exact hh.ne')
    _ = 1 := by simp

theorem observationDensity_measurable (p : Param) (hp : p ∈ feasible) :
    Measurable (observationDensity p) := by
  have hd : 0 < p.2.2.1 := hp.1
  have ha := (abs_nonneg _).trans_lt (show |p.2.1| < p.1 from hp.2)
  have hq : Continuous (q p.2.2.1) := by unfold q; fun_prop
  have hq' : Continuous (fun x : ℝ ↦ q p.2.2.1 (x-p.2.2.2)) :=
    hq.comp (continuous_id.sub continuous_const)
  have hsc : Continuous (fun x : ℝ ↦ scaled (p.1*q p.2.2.1 (x-p.2.2.2))) :=
    scaled_continuousOn.comp_continuous (continuous_const.mul hq') (fun x ↦
      mul_nonneg ha.le (qpos hd _).le)
  unfold observationDensity density prefactor exponent
  exact (((continuous_const.mul hsc).div (continuous_const.mul (hq'.pow 2)) (fun x ↦
    by exact mul_ne_zero pi_ne_zero (pow_ne_zero _ (qpos hd (x-p.2.2.2)).ne'))).mul
      (continuous_exp.comp (by fun_prop))).measurable

theorem nig_integrable_block_envelope {truth : Param} (ht : truth ∈ feasible) :
    ∃ G : (Fin 4 → ℝ) → ℝ, Measurable G ∧
      Integrable G (Measure.pi fun _ : Fin 4 ↦ observationLaw truth) ∧
      ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ observationLaw truth), ∀ p ∈ feasible,
        finLogLikelihood (fun y p ↦ log (observationDensity p y)) x p ≤ G x := by
  letI := observationLaw_probability ht
  apply integrable_block_envelope (observationDensity_measurable truth ht)
    (fun y ↦ (observationDensity_pos ht y).le)
    (K := (128*max (π⁻¹) (√(2*π))⁻¹)*
      (1+√(2*(truth.1*truth.2.2.1^2)*(truth.1-|truth.2.1|)))^2/(truth.1*truth.2.2.1^2))
  · exact fun y ↦ UnivariateML.NIG2Contact.density_uniform_height ht.1 ht.2 _
  · rfl

end Asymptotics.NIGDistinctEscape
