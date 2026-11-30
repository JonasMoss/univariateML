module

public import UnivariateML.Family.AE10ShiftedGompertz
public import UnivariateML.Family.W1ShiftedGompertz
public import UnivariateML.Generic.CX1Analytic
public import UnivariateML.Generic.CX1Intervals
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

/-!
# Finite stationary comparison for shifted Gompertz

The conditional shape equation has a unique signed root on the interval
where all its denominators are positive. Its analytic continuation on
the full positive-rate domain includes the zero-shape seam. Only
stationary fits reaching the feasible exponential height need to be kept.

The narrow nine-ones crossing uses interval comparisons in rate and in
shape times exp of minus rate. This bounds the shape coordinate uniformly
on the competitive stationary set. Strict concavity in the inner box
determines the positive-shape winner count.
-/

@[expose] public section

namespace UnivariateML.CX1ShiftedGompertz

open Set Filter Real
open scoped Topology
open ShapeFacesShiftedGompertz

noncomputable section

variable {n : ℕ}

private def complement (x : Fin n → ℝ) (b : ℝ) (i : Fin n) : ℝ :=
  1 - exp (-b*x i)

private def denom (x : Fin n → ℝ) (b η : ℝ) (i : Fin n) : ℝ :=
  1 + η * complement x b i

private def signedDomain (x : Fin n → ℝ) (b : ℝ) : Set ℝ :=
  {η | ∀ i, 0 < denom x b η i}

private def shapeScore (x : Fin n → ℝ) (b η : ℝ) : ℝ :=
  (∑ i, complement x b i / denom x b η i) - survivalSum x b

private theorem comp_nonneg {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) {b : ℝ}
    (hb : 0 < b) (i : Fin n) : 0 ≤ complement x b i :=
  sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) (hx i)))

private theorem comp_pos {x : Fin n → ℝ} {b : ℝ} (hb : 0 < b) {i : Fin n} (hi : 0 < x i) :
    0 < complement x b i :=
  sub_pos.mpr (exp_lt_one_iff.mpr (mul_neg_of_neg_of_pos (neg_neg_of_pos hb) hi))

private theorem signed_nonneg {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) {b η : ℝ}
    (hb : 0 < b) (hη : 0 ≤ η) : η ∈ signedDomain x b :=
  fun i ↦ add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg hη (comp_nonneg hx hb i))

private theorem score_anti {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hp : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    StrictAntiOn (shapeScore x b) (signedDomain x b) := by
  intro a ha c hc hac
  unfold shapeScore
  apply sub_lt_sub_right
  obtain ⟨j,hj⟩ := hp
  apply Finset.sum_lt_sum
  · intro i _
    exact div_le_div_of_nonneg_left (comp_nonneg hx hb i) (ha i)
      (add_le_add_right (mul_le_mul_of_nonneg_right hac.le (comp_nonneg hx hb i)) 1)
  · refine ⟨j,Finset.mem_univ _,?_⟩
    exact div_lt_div_of_pos_left (comp_pos hb hj) (ha j)
      (add_lt_add_right (mul_lt_mul_of_pos_right hac (comp_pos hb hj)) 1)

private theorem signed_root {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hp : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    ∃! η, η ∈ signedDomain x b ∧ shapeScore x b η = 0 := by
  obtain ⟨i,hi_pos⟩ := hp
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ (complement x b)
    ⟨i,Finset.mem_univ _⟩
  let A := complement x b j
  have hA : 0 < A := (comp_pos hb hi_pos).trans_le (hj i (Finset.mem_univ _))
  let V := survivalSum x b
  have hV : 0 < V := Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨i,Finset.mem_univ _⟩
  let ε : ℝ := min (1/(V+1)) (1/(2*A))
  have he : 0 < ε := lt_min (by positivity) (by positivity)
  let lo := -1/A + ε
  let hi := ((n : ℝ)+1)/V
  have hlo : lo < 0 := by
    have h := min_le_right (1/(V+1)) (1/(2*A))
    have h' := div_lt_div_of_pos_left (show (0 : ℝ) < 1 by norm_num) hA
      (show A < 2*A by linarith)
    have hε : ε < 1/A := h.trans_lt h'
    dsimp only [lo]
    rw [neg_div]
    linarith
  have hhi : 0 < hi := by dsimp [hi]; positivity
  have hden : denom x b lo j = ε*A := by
    change 1 + (-1/A+ε)*A = ε*A
    field_simp
    ring
  have hD (u : ℝ) (hu : lo ≤ u) : u ∈ signedDomain x b := by
    intro k
    have hG := mul_le_mul_of_nonneg_right hu (comp_nonneg hx hb k)
    have hH := mul_le_mul_of_nonpos_left (hj k (Finset.mem_univ _)) hlo.le
    have hh := mul_pos he hA
    change 0 < 1 + u*complement x b k
    change 1 + lo*A = ε*A at hden
    linarith
  have hleft : 0 < shapeScore x b lo := by
    have hterm : complement x b j / denom x b lo j = 1/ε := by
      rw [hden]
      change A/(ε*A) = 1/ε
      field_simp
    have hsum := Finset.single_le_sum
      (f := fun k ↦ complement x b k / denom x b lo k)
      (fun k _ ↦ div_nonneg (comp_nonneg hx hb k) (hD lo le_rfl k).le)
      (Finset.mem_univ j)
    rw [hterm] at hsum
    have he' : ε ≤ 1/(V+1) := min_le_left _ _
    have hh : V+1 ≤ 1/ε := (le_div_iff₀ he).2
      (by have h := (le_div_iff₀ (show 0 < V+1 by positivity)).1 he'; nlinarith)
    unfold shapeScore
    change 0 < _ - V
    linarith
  have hright : shapeScore x b hi < 0 := by
    have hterm (k : Fin n) : complement x b k / denom x b hi k ≤ 1/hi := by
      apply (div_le_div_iff₀ (hD hi (hlo.le.trans hhi.le) k) hhi).mpr
      unfold denom
      linarith
    have hsum : ∑ k, complement x b k / denom x b hi k ≤ (n : ℝ)/hi := by
      simpa [div_eq_mul_inv, nsmul_eq_mul] using Finset.sum_le_sum (s := Finset.univ) (fun k _ ↦ hterm k)
    have hh : (n : ℝ)/hi < V := (div_lt_iff₀ hhi).2 (by dsimp [hi]; field_simp; linarith)
    unfold shapeScore
    change _ - V < 0
    linarith
  have hC : ContinuousOn (shapeScore x b) (Icc lo hi) := by
    unfold shapeScore
    refine (continuousOn_finsetSum Finset.univ (fun k _ ↦ ?_)).sub continuousOn_const
    exact continuousOn_const.div (by unfold denom; fun_prop)
      (fun t ht ↦ (hD t ht.1 k).ne')
  obtain ⟨η,hη,hzero⟩ := intermediate_value_Icc' (hlo.le.trans hhi.le) hC
    (show (0 : ℝ) ∈ Icc (shapeScore x b hi) (shapeScore x b lo) from ⟨hright.le,hleft.le⟩)
  refine ⟨η,⟨hD η hη.1,hzero⟩,fun u hu ↦ ?_⟩
  exact (score_anti hx ⟨i,hi_pos⟩ hb).injOn hu.1 (hD η hη.1) (hu.2.trans hzero.symm)

private def root {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) (hp : ∃ i, 0 < x i) (b : ℝ) : ℝ :=
  if hb : 0 < b then (signed_root hx hp hb).exists.choose else 0

private theorem root_spec {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) (hp : ∃ i, 0 < x i)
    {b : ℝ} (hb : 0 < b) : root hx hp b ∈ signedDomain x b ∧ shapeScore x b (root hx hp b) = 0 := by
  simpa only [root, dif_pos hb] using (signed_root hx hp hb).exists.choose_spec

private theorem comp_analytic (x : Fin n → ℝ) (i : Fin n) (p : ℝ × ℝ) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ complement x q.1 i) p := by
  unfold complement
  exact analyticAt_const.sub ((analyticAt_fst.neg.mul analyticAt_const).rexp)

private theorem denom_analytic (x : Fin n → ℝ) (i : Fin n) (p : ℝ × ℝ) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ denom x q.1 q.2 i) p :=
  analyticAt_const.add (analyticAt_snd.mul (comp_analytic x i p))

private theorem surv_analytic (x : Fin n → ℝ) (p : ℝ × ℝ) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ survivalSum x q.1) p :=
  Finset.analyticAt_fun_sum Finset.univ (fun i _ ↦
    ((analyticAt_fst (p := p)).neg.mul (analyticAt_const (v := x i))).rexp)

private theorem score_analytic {x : Fin n → ℝ} {b η : ℝ} (hη : η ∈ signedDomain x b) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ shapeScore x q.1 q.2) (b,η) :=
  (Finset.analyticAt_fun_sum Finset.univ (fun i _ ↦
    (comp_analytic x i (b,η)).div (denom_analytic x i (b,η)) (hη i).ne')).sub (surv_analytic x _)

private theorem score_deriv {x : Fin n → ℝ} {b η : ℝ} (hη : η ∈ signedDomain x b) :
    HasDerivAt (shapeScore x b) (∑ i, -(complement x b i / denom x b η i)^2) η := by
  have hterm (i : Fin n) :
      HasDerivAt (fun r ↦ complement x b i / denom x b r i)
        (-(complement x b i / denom x b η i)^2) η := by
    have h := ((hasDerivAt_id η).mul_const (complement x b i)).const_add 1
    convert (hasDerivAt_const η (complement x b i)).div h (hη i).ne' using 1
    · rfl
    · simp only [denom, id_eq, one_mul, zero_mul, zero_sub, div_pow, neg_div]
      ring
  convert (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hterm i)).sub_const
    (survivalSum x b) using 1
  funext u
  rfl

private theorem root_analytic {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hp : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    AnalyticAt ℝ (root hx hp) b := by
  let a := root hx hp b
  have hR := root_spec hx hp hb
  have ht : (∑ i, -(complement x b i / denom x b a i)^2) < 0 := by
    obtain ⟨j,hj⟩ := hp
    exact Finset.sum_neg' (fun i _ ↦ neg_nonpos.mpr (sq_nonneg _))
      ⟨j,Finset.mem_univ _,neg_lt_zero.mpr (sq_pos_of_pos (div_pos (comp_pos hb hj) (hR.1 j)))⟩
  obtain ⟨g,hg,hgb,hnear⟩ := CX1Analytic.implicit_second (score_analytic hR.1)
    (score_deriv hR.1) ht.ne
  have hD : ∀ᶠ t in 𝓝 b, g t ∈ signedDomain x t := by
    apply Filter.eventually_all.mpr
    intro i
    have hC : ContinuousAt (fun t ↦ denom x t (g t) i) b := by
      have hG : ContinuousAt (fun t : ℝ ↦ (t,g t)) b := continuousAt_id.prodMk hg.continuousAt
      exact ContinuousAt.comp (g := fun q : ℝ × ℝ ↦ denom x q.1 q.2 i)
        (by simpa only [hgb] using (denom_analytic x i (b,a)).continuousAt) hG
    exact hC.eventually (Ioi_mem_nhds (show 0 < denom x b (g b) i from hgb.symm ▸ hR.1 i))
  apply hg.congr
  filter_upwards [Ioi_mem_nhds hb,hnear,hD] with t ht' htS htD
  have hT := root_spec hx hp ht'
  exact (score_anti hx hp ht').injOn htD hT.1 (htS.trans (hR.2.trans hT.2.symm))

private theorem loglik_analytic {x : Fin n → ℝ} {b η : ℝ} (hb : 0 < b)
    (hη : η ∈ signedDomain x b) :
    AnalyticAt ℝ (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) (b,η) := by
  have hlog : AnalyticAt ℝ (fun q : ℝ × ℝ ↦ log q.1) (b,η) :=
    AnalyticAt.comp (g := Real.log) (f := fun q : ℝ × ℝ ↦ q.1) (x := (b,η))
      (analyticAt_log hb) analyticAt_fst
  have hsum : AnalyticAt ℝ (fun q : ℝ × ℝ ↦ ∑ i, log (denom x q.1 q.2 i)) (b,η) :=
    Finset.analyticAt_fun_sum Finset.univ (fun i _ ↦
      AnalyticAt.comp (g := Real.log) (f := fun q : ℝ × ℝ ↦ denom x q.1 q.2 i)
        (x := (b,η)) (analyticAt_log (hη i)) (denom_analytic x i (b,η)))
  exact (((analyticAt_const.mul hlog).sub (analyticAt_fst.mul analyticAt_const)).sub
    (analyticAt_snd.mul (surv_analytic x _))).add hsum

private theorem shape_deriv {x : Fin n → ℝ} {b η : ℝ} (hη : η ∈ signedDomain x b) :
    HasDerivAt (logLik x b) (shapeScore x b η) η := by
  have hterm (i : Fin n) :
      HasDerivAt (fun r ↦ log (denom x b r i)) (complement x b i / denom x b η i) η := by
    simpa only [one_mul, id_eq, denom] using
      ((((hasDerivAt_id η).mul_const (complement x b i)).const_add 1).log (hη i).ne')
  convert ((hasDerivAt_const η ((n : ℝ)*log b - b*∑ i, x i)).sub
    ((hasDerivAt_id η).mul_const (survivalSum x b))).add
    (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hterm i)) using 1
  · rfl
  · unfold shapeScore
    ring

private theorem score_zero_of_joint {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hb : 0 < p.1) (hη : p.2 ∈ signedDomain x p.1)
    (h : fderiv ℝ (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) p = 0) :
    shapeScore x p.1 p.2 = 0 := by
  have hd := (loglik_analytic (x := x) hb hη).differentiableAt.hasFDerivAt
  rw [h] at hd
  have hp : HasDerivAt (fun r : ℝ ↦ (p.1,r)) (0,1) p.2 :=
    (hasDerivAt_const p.2 p.1).prodMk (hasDerivAt_id p.2)
  exact (shape_deriv hη).unique (hd.comp_hasDerivAt p.2 hp)

private theorem positive_root_tail {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) (hp : ∃ i, 0 < x i)
    {b c : ℝ} (hb : 0 < b) (hbc : b ≤ c) (ha : 0 < root hx hp b) :
    0 < root hx hp c := by
  have hc := hb.trans_le hbc
  have hsb := root_spec hx hp hb
  have hsc := root_spec hx hp hc
  have h₀ : 0 < shapeScore x b 0 := hsb.2 ▸
    score_anti hx hp hb (signed_nonneg hx hb le_rfl) hsb.1 ha
  have hV : survivalSum x c ≤ survivalSum x b :=
    Finset.sum_le_sum (fun i _ ↦ exp_le_exp.mpr (by
      have h := mul_le_mul_of_nonneg_right hbc (hx i)
      nlinarith))
  have hform (r : ℝ) : shapeScore x r 0 = (n : ℝ)-2*survivalSum x r := by
    simp [shapeScore, denom, complement, Finset.sum_sub_distrib, survivalSum, nsmul_eq_mul]
    ring
  have hs : 0 < shapeScore x c 0 := by rw [hform] at h₀ ⊢; linarith
  by_contra! ha'
  have hz : shapeScore x c 0 ≤ shapeScore x c (root hx hp c) :=
    (score_anti hx hp hc).antitoneOn hsc.1 (signed_nonneg hx hc le_rfl) ha'
  exact hs.not_ge (hz.trans_eq hsc.2)

private theorem rate_bound {x : Fin n → ℝ} (hn : 0 < n) (hx : ∀ i, 0 ≤ x i)
    (j : Fin n) {b η : ℝ} (hb : 0 < b) (hη : 0 ≤ η) :
    logLik x b η ≤ (n : ℝ)*log b - b*((∑ i, x i)-(n : ℝ)*x j) + (n : ℝ)*log n := by
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  let V := survivalSum x b
  have hVj : exp (-b*x j) ≤ V :=
    Finset.single_le_sum (f := fun i ↦ exp (-b*x i)) (fun i _ ↦ (exp_pos _).le) (Finset.mem_univ _)
  have hV : 0 < V := (exp_pos _).trans_le hVj
  have hVN : V ≤ n := by
    unfold V survivalSum
    simpa [nsmul_eq_mul] using (Finset.sum_le_sum (s := Finset.univ)
      (fun i _ ↦ exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) (hx i))))
  have hSum : (∑ i, log (denom x b η i)) ≤ (n : ℝ)*log (1+η) := by
    have h (i : Fin n) : log (denom x b η i) ≤ log (1+η) := by
      apply log_le_log (signed_nonneg hx hb hη i)
      unfold denom complement
      linarith [mul_nonneg hη (exp_pos (-b*x i)).le,
        show η*(1-exp (-b*x i)) = η-η*exp (-b*x i) by ring]
    simpa [nsmul_eq_mul] using (Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i))
  have h := log_le_sub_one_of_pos (show 0 < (1+η)*(V/n) by positivity)
  rw [log_mul (by positivity) (div_pos hV hN).ne', log_div hV.ne' hN.ne'] at h
  have hh := mul_le_mul_of_nonneg_left h hN.le
  have he : (n : ℝ)*((1+η)*(V/n)-1) = (1+η)*V-n := by
    field_simp
  rw [he] at hh
  have hlogV : -b*x j ≤ log V := by
    rw [← log_exp (-b*x j)]
    exact log_le_log (exp_pos _) hVj
  change (n : ℝ)*log b - b*(∑ i, x i)-η*V + (∑ i, log (denom x b η i)) ≤ _
  nlinarith only [hSum, hh, hVN, mul_le_mul_of_nonneg_left hlogV hN.le]

private theorem compact_rates {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hne : ∃ i j, x i ≠ x j) (M : ℝ) :
    ∃ A > (0 : ℝ), ∃ B : ℝ, ∀ b η, (b,η) ∈ jointDomain →
      M ≤ logLik x b η → b ∈ Icc A B := by
  obtain ⟨i,k,hik⟩ := hne
  have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ x ⟨i,Finset.mem_univ _⟩
  have hm (l : Fin n) : x j ≤ x l := hj l (Finset.mem_univ _)
  let G := (∑ l, x l)-(n : ℝ)*x j
  have hG : 0 < G := by
    obtain ⟨l,hl⟩ : ∃ l, x j < x l := by
      by_contra! H
      exact hik ((le_antisymm (H i) (hm i)).trans (le_antisymm (H k) (hm k)).symm)
    have h := Finset.sum_lt_sum (fun l (_ : l ∈ Finset.univ) ↦ hm l)
      ⟨l,Finset.mem_univ _,hl⟩
    simpa [G,sub_pos,nsmul_eq_mul] using h
  let d := G/(2*n)
  have hd : 0 < d := div_pos hG (by positivity)
  let A := exp ((M-(n : ℝ)*log n)/n)
  let B := ((n : ℝ)*(log n-log d-1)-M)/((n : ℝ)*d)
  refine ⟨A,exp_pos _,B,fun b η hdom hM ↦ ⟨?_,?_⟩⟩
  · have hb : 0 < b := hdom.1
    have hU := rate_bound hn hx j hb hdom.2
    change logLik x b η ≤ (n : ℝ)*log b-b*G+(n : ℝ)*log n at hU
    unfold A
    rw [← exp_log hb]
    exact exp_le_exp.mpr ((div_le_iff₀ hN).2 (by linarith [mul_nonneg hb.le hG.le]))
  · have hb : 0 < b := hdom.1
    have hU := rate_bound hn hx j hb hdom.2
    change logLik x b η ≤ (n : ℝ)*log b-b*G+(n : ℝ)*log n at hU
    have hlog := log_le_sub_one_of_pos (mul_pos hd hb)
    rw [log_mul hd.ne' hb.ne'] at hlog
    have hd' : 2*(n : ℝ)*d = G := by dsimp [d]; field_simp
    apply (le_div_iff₀ (mul_pos hN hd)).2
    nlinarith only [hM,hU,mul_le_mul_of_nonneg_left hlog hN.le,
      congrArg (fun t ↦ b*t) hd']

/-- The candidates of height at least the optimized exponential height form
a finite set. Comparing their heights recovers all global maximizers on every
nonconstant nonnegative sample. The exponential candidate is eligible
exactly when its one-sided shape score is nonpositive. -/
theorem finite_stationary_comparison (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (hne : ∃ i j, x i ≠ x j) :
    let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
    let e := (exponentialRate x,0)
    let C : Set (ℝ × ℝ) :=
      {q | q = e ∧ (n : ℝ) ≤ 2*survivalSum x e.1} ∪
      {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0 ∧ L e ≤ L q}
    C.Finite ∧ ∀ p, (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔
      p ∈ C ∧ IsMaxOn L C p := by
  intro L e C
  obtain ⟨i,j,hij⟩ := hne
  have hne : ∃ i j, x i ≠ x j := ⟨i,j,hij⟩
  have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
  have hp : ∃ i, 0 < x i := by
    by_contra! H
    exact hij ((le_antisymm (H i) (hx i)).trans (le_antisymm (H j) (hx j)).symm)
  have he : e ∈ jointDomain := by
    obtain ⟨k,hk⟩ := hp
    exact ⟨div_pos (by exact_mod_cast hn)
      (Finset.sum_pos' (fun i _ ↦ hx i) ⟨k,Finset.mem_univ _,hk⟩), le_rfl⟩
  let E : Set (ℝ × ℝ) := {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0 ∧ L e ≤ L q}
  have hE : E.Finite := by
    by_cases hempty : E = ∅
    · rw [hempty]
      exact finite_empty
    let R := root hx hp
    let H : ℝ → ℝ := fun b ↦ logLik x b (R b)
    have hA : AnalyticOnNhd ℝ H (Ioi 0) := by
      intro b hb
      exact (loglik_analytic hb (root_spec hx hp hb).1).comp
        (f := fun t ↦ (t,R t)) (analyticAt_id.prod (root_analytic hx hp hb))
    have hroot (p : ℝ × ℝ) (hp' : p ∈ E) : p.2 = R p.1 := by
      have hD := signed_nonneg hx hp'.1 hp'.2.1.le
      have hR := root_spec hx hp hp'.1
      exact (score_anti hx hp hp'.1).injOn hD hR.1
        ((score_zero_of_joint hp'.1 hD hp'.2.2.1).trans hR.2.symm)
    obtain ⟨a,ha,B,hbounds⟩ := compact_rates hx hne (L e)
    obtain ⟨p,hpE⟩ := Set.nonempty_iff_ne_empty.mpr hempty
    have hpos : 0 < R p.1 := (hroot p hpE) ▸ hpE.2.1
    have hdom : p ∈ jointDomain := ⟨hpE.1,hpE.2.1.le⟩
    have hbound : p.1 ∈ Icc a B := hbounds p.1 p.2 hdom hpE.2.2.2
    let B' := B+1
    have hgt : p.1 < B' := lt_of_le_of_lt hbound.2 (lt_add_one B)
    have hB' : 0 < B' := hpE.1.trans hgt
    have hBdom : (B',R B') ∈ jointDomain :=
      ⟨hB',(positive_root_tail hx hp hpE.1 hgt.le hpos).le⟩
    have hHt : H B' < L e := by
      by_contra! h
      exact (lt_add_one B).not_ge (hbounds B' (R B') hBdom h).2
    have hHp : L e ≤ H p.1 := by
      change L e ≤ logLik x p.1 (R p.1)
      rw [← hroot p hpE]
      exact hpE.2.2.2
    have hNonconst : ∃ b ∈ Ioi (0 : ℝ), deriv H b ≠ 0 := by
      by_contra! hc
      have heq := IsOpen.is_const_of_deriv_eq_zero isOpen_Ioi (convex_Ioi (0 : ℝ)).isPreconnected
        (fun b hb ↦ (hA b hb).differentiableAt.differentiableWithinAt) hc hpE.1 hB'
      exact (hHt.trans_le hHp).ne' heq
    have hfin := CX1Analytic.finite_zeros (convex_Ioi (0 : ℝ)).isPreconnected isCompact_Icc
      (show Icc a B ⊆ Ioi 0 from fun _ hb ↦ ha.trans_le hb.1)
      (fun b hb ↦ (hA b hb).deriv) hNonconst
    apply (hfin.image (fun b ↦ (b,R b))).subset
    intro q hq
    have hval : q = (q.1,R q.1) := Prod.ext rfl (hroot q hq)
    have hd : deriv H q.1 = 0 := by
      have hL := (loglik_analytic (x := x) hq.1
        (signed_nonneg hx hq.1 hq.2.1.le)).differentiableAt.hasFDerivAt
      change HasFDerivAt L (fderiv ℝ L q) q at hL
      rw [hq.2.2.1, hval] at hL
      have hP : HasDerivAt (fun b ↦ (b,R b)) (1,deriv R q.1) q.1 :=
        (hasDerivAt_id q.1).prodMk (root_analytic hx hp hq.1).differentiableAt.hasDerivAt
      exact (hL.comp_hasDerivAt q.1 hP).deriv
    exact ⟨q.1,⟨hbounds q.1 q.2 ⟨hq.1,hq.2.1.le⟩ hq.2.2.2,hd⟩,hval.symm⟩
  have hface : ({q | q = e ∧ (n : ℝ) ≤ 2*survivalSum x e.1} : Set (ℝ × ℝ)).Finite :=
    (finite_singleton e).subset (fun _ h ↦ h.1)
  refine ⟨hface.union hE,fun p ↦ ?_⟩
  let C₀ : Set (ℝ × ℝ) := {q | q = e ∧ (n : ℝ) ≤ 2*survivalSum x e.1} ∪
    {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0}
  have hwin (q : ℝ × ℝ) (hq : q ∈ jointDomain) (hm : IsMaxOn L jointDomain q) : q ∈ C := by
    have hh := (AE10ShiftedGompertz.stationary_comparison x hx hne q).mp ⟨hq,hm⟩
    rcases (show q ∈ C₀ from hh.1) with h | h
    · exact Or.inl h
    · exact Or.inr ⟨h.1,h.2.1,h.2.2,hm he⟩
  have hCd : C ⊆ jointDomain := by
    rintro q (hq | hq)
    · exact hq.1.symm ▸ he
    · exact ⟨hq.1,hq.2.1.le⟩
  constructor
  · rintro ⟨hpD,hpM⟩
    exact ⟨hwin p hpD hpM,fun q hq ↦ hpM (hCd hq)⟩
  · rintro ⟨hpC,hpM⟩
    obtain ⟨q,hqD,hqM⟩ := joint_attains hn hx hne
    exact ⟨hCd hpC,fun t ht ↦ (hqM ht).trans (hpM (hwin q hqD hqM))⟩

private def path (M : ℝ) (i : Fin 10) : ℝ := if i = 0 then M else 1
private def pathI : Set ℝ := Icc (43/5) (431/50)
private def pathRate (M : ℝ) : ℝ := 10/(9+M)
private def pathFace (M : ℝ) : ℝ := 10*(log 10-log (9+M))-10

private theorem path_nonneg {M : ℝ} (hM : 0 ≤ M) (i : Fin 10) :
    0 ≤ path M i := by unfold path; split <;> positivity

private theorem path_total (M : ℝ) : ∑ i, path M i = 9+M := by
  norm_num [path, Fin.sum_univ_succ]
  ring

private theorem path_surv (M b : ℝ) :
    survivalSum (path M) b = 9*exp (-b)+exp (-b*M) := by
  norm_num [survivalSum, path,Fin.sum_univ_succ]
  ring

private theorem path_rate_eq (M : ℝ) : exponentialRate (path M) = pathRate M := by
  simp [exponentialRate,path_total,pathRate]

private theorem path_face_eq {M : ℝ} (hM : 0 ≤ M) :
    logLik (path M) (pathRate M) 0 = pathFace M := by
  have hs : 0 < 9+M := by positivity
  have hlog : log (pathRate M) = log 10 - log (9+M) :=
    log_div (by norm_num : (10 : ℝ) ≠ 0) hs.ne'
  have hprod : pathRate M*(9+M) = 10 := by
    unfold pathRate
    exact div_mul_cancel₀ _ hs.ne'
  rw [logLik,path_total,hprod,hlog]
  simp [pathFace]


private def rateFloor : ℝ := 117/200
private def pathBox : Set (ℝ × ℝ) := Icc rateFloor 10 ×ˢ Icc 0 (10/9)

private theorem path_rate_le {M : ℝ} (hM : M ∈ pathI) : pathRate M ≤ 25/44 := by
  have hr : (43/5 : ℝ) ≤ M := hM.1
  have hp : 0 < 9+M := by linarith
  unfold pathRate
  apply (div_le_iff₀ hp).2
  linarith

private theorem exp_floor :
    (5/9 : ℝ) < exp (-rateFloor) := by
  have h := W1Bounds.exp_mem_Icc
    (show -(117/200 : ℝ) ∈ Icc (-(117/200)) (-(117/200)) from ⟨le_rfl,le_rfl⟩)
    (by norm_num) (by norm_num) (n := 10) (by decide)
  have hh := h.1
  norm_num [Finset.sum_range_succ,Nat.factorial] at hh
  unfold rateFloor
  linarith

private theorem below_floor_loses {M b η : ℝ} (hM : M ∈ pathI)
    (hb : 0 < b) (hbs : b ≤ rateFloor) (hη : 0 < η) :
    logLik (path M) b η < logLik (path M) b 0 := by
  have hM₀ : 0 ≤ M := (by norm_num : (0 : ℝ) ≤ 43/5).trans hM.1
  have hE := exp_floor.trans_le (exp_le_exp.mpr (neg_le_neg hbs))
  have hz := exp_pos (-b*M)
  have hv : (10 : ℝ) ≤ 2 * survivalSum (path M) b := by
    rw [path_surv]
    linarith
  exact held_rate_zero_strict (path_nonneg hM₀) hb hv hη (by decide)

private theorem log_two_upper : log (2 : ℝ) ≤ 7/10 := by
  have h := (W1Bounds.log_mem_Icc (by norm_num : (1 : ℝ) ≤ 2) 4).2
  norm_num [Finset.sum_range_succ] at h
  linarith

private theorem path_large_rate_loses {M b η : ℝ} (hM : M ∈ pathI)
    (hb : 10 ≤ b) (hη : 0 ≤ η) :
    logLik (path M) b η < pathFace M := by
  have hM₀ : 0 ≤ M := (by norm_num : (0 : ℝ) ≤ 43/5).trans hM.1
  have hb' : 0 < b := (by norm_num : (0 : ℝ) < 10).trans_le hb
  have hU := rate_bound (by decide) (path_nonneg hM₀) (1 : Fin 10) hb' hη
  norm_num [path,path_total] at hU
  have h₄ := log_le_sub_one_of_pos (show 0 < b/4 by positivity)
  rw [log_div hb'.ne' (by norm_num), show (4 : ℝ) = 2^2 by norm_num,log_pow] at h₄
  have h₁₀ : log (10 : ℝ) < 3 := by
    apply (log_lt_iff_lt_exp (by norm_num)).2
    exact lt_of_lt_of_le (by norm_num [Finset.sum_range_succ,Nat.factorial])
      (sum_le_exp_of_nonneg (by norm_num : (0 : ℝ) ≤ 3) 4)
  have hre : 1/2 ≤ pathRate M := by
    unfold pathRate
    have hr : M ≤ (431/50 : ℝ) := hM.2
    exact (le_div_iff₀ (by positivity : 0 < 9+M)).2 (by linarith)
  have hR : -17 ≤ pathFace M := by
    have h := log_le_log (by norm_num : (0 : ℝ) < 1/2) hre
    rw [show (1/2 : ℝ) = (2 : ℝ)⁻¹ by norm_num, log_inv] at h
    unfold pathRate at h
    rw [log_div (by norm_num) (by positivity : (9+M : ℝ) ≠ 0)] at h
    unfold pathFace
    linarith [log_two_upper]
  have hprod := mul_le_mul_of_nonneg_left
    (show (38/5 : ℝ) ≤ M-1 by linarith [hM.1]) hb'.le
  have hsum : (∑ i : Fin 10, if i = 0 then M else 1) = 9+M := path_total M
  rw [hsum] at hU
  norm_num at h₄ hU
  linarith [log_two_upper]

private def vb (b : ℝ) : ℝ := exp (-b)
private def wb (M b : ℝ) : ℝ := exp (-b*M)
private def jb (M b : ℝ) : ℝ := exp (-b*(M-1))
private def da (b h : ℝ) : ℝ := vb b+h*(1-vb b)
private def dc (M b h : ℝ) : ℝ := vb b+h*(1-wb M b)
private def transformed (M b h : ℝ) : ℝ :=
  10*log b-b*(M-1)-h*(9+jb M b)+(9*log (da b h)+log (dc M b h))

private theorem dapos {b h : ℝ} (hb : 0 < b) (hh : 0 ≤ h) : 0 < da b h :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hh
    (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr hb.le))))

private theorem dcpos {M b h : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hh : 0 ≤ h) :
    0 < dc M b h :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hh
    (sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) hM))))

private theorem transformed_eq {M b h : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hh : 0 ≤ h) :
    transformed M b h = logLik (path M) b (h*exp b) := by
  have hV : exp b * vb b = 1 := by rw [vb,← exp_add,add_neg_cancel,exp_zero]
  have hW : exp b * wb M b = jb M b := by
    rw [wb,jb,← exp_add]
    congr 1
    ring
  have ha : 1+h*exp b*(1-vb b) = exp b*da b h := by unfold da; nlinarith
  have hc : 1+h*exp b*(1-wb M b) = exp b*dc M b h := by unfold dc; nlinarith
  have hv : (h*exp b)*(9*vb b+wb M b) = h*(9+jb M b) := by
    calc
      _ = h*(9*(exp b*vb b)+exp b*wb M b) := by ring
      _ = _ := by rw [hV,hW,mul_one]
  unfold transformed
  rw [logLik,path_total,path_surv]
  norm_num [path,Fin.sum_univ_succ]
  have he : exp (-(b*M)) = wb M b := by unfold wb; rw [neg_mul]
  rw [he, ← show vb b = exp (-b) by rfl, ha,hc,hv,log_mul (exp_pos _).ne' (dapos hb hh).ne',
    log_mul (exp_pos _).ne' (dcpos hM hb hh).ne',log_exp]
  ring

private def numRate (M b h : ℝ) : ℝ :=
  (10-b*(M-1)+b*h*(M-1)*jb M b)*da b h*dc M b h+
    9*b*(h-1)*vb b*dc M b h+b*(-vb b+h*M*wb M b)*da b h

private def numShape (M b h : ℝ) : ℝ :=
  -(9+jb M b)*da b h*dc M b h+
    9*(1-vb b)*dc M b h+(1-wb M b)*da b h

private theorem transformed_deriv_rate {M b h : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hh : 0 ≤ h) :
    HasDerivAt (fun t ↦ transformed M t h) (numRate M b h/(b*da b h*dc M b h)) b := by
  have hk : HasDerivAt vb (-vb b) b := by
    convert (hasDerivAt_id b).neg.exp using 1
    · rfl
    · change -exp (-b) = exp (-b)*(-1)
      ring
  have hw : HasDerivAt (wb M) (-M*wb M b) b := by
    convert ((hasDerivAt_id b).neg.mul_const M).exp using 1
    · rfl
    · change -M*wb M b = wb M b*(-1*M)
      ring
  have hj : HasDerivAt (jb M) (-(M-1)*jb M b) b := by
    convert ((hasDerivAt_id b).neg.mul_const (M-1)).exp using 1
    · rfl
    · change -(M-1)*jb M b = jb M b*(-1*(M-1))
      ring
  have ha : HasDerivAt (fun t ↦ da t h) ((h-1)*vb b) b := by
    convert hk.add (((hasDerivAt_const b (1 : ℝ)).sub hk).const_mul h) using 1
    · funext t
      rfl
    · ring
  have hc : HasDerivAt (fun t ↦ dc M t h) (-vb b+h*M*wb M b) b := by
    convert hk.add (((hasDerivAt_const b (1 : ℝ)).sub hw).const_mul h) using 1
    · funext t
      rfl
    · ring
  have ha' := dapos hb hh
  have hc' := dcpos hM hb hh
  convert (((((hasDerivAt_id b).log hb.ne').const_mul 10).sub
    ((hasDerivAt_id b).mul_const (M-1))).sub ((hj.const_add 9).const_mul h)).add
      ((((ha.log ha'.ne').const_mul 9)).add (hc.log hc'.ne')) using 1
  · funext t
    simp only [transformed, Pi.add_apply, Pi.sub_apply, id_eq]
  · simp only [numRate, id_eq]
    field_simp [hb.ne',ha'.ne',hc'.ne']
    ring

private theorem transformed_deriv_shape {M b h : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hh : 0 ≤ h) :
    HasDerivAt (transformed M b) (numShape M b h/(da b h*dc M b h)) h := by
  have ha : HasDerivAt (da b) (1-vb b) h := by
    change HasDerivAt (fun t : ℝ ↦ vb b+t*(1-vb b)) (1-vb b) h
    simpa only [one_mul, id_eq] using ((hasDerivAt_id h).mul_const (1-vb b)).const_add (vb b)
  have hc : HasDerivAt (dc M b) (1-wb M b) h := by
    change HasDerivAt (fun t : ℝ ↦ vb b+t*(1-wb M b)) (1-wb M b) h
    simpa only [one_mul, id_eq] using ((hasDerivAt_id h).mul_const (1-wb M b)).const_add (vb b)
  have ha' := dapos hb hh
  have hc' := dcpos hM hb hh
  convert (((hasDerivAt_const h (10*log b-b*(M-1))).sub
    ((hasDerivAt_id h).mul_const (9+jb M b))).add
      ((((ha.log ha'.ne').const_mul 9)).add (hc.log hc'.ne'))) using 1
  · funext t
    simp only [transformed, Pi.add_apply, Pi.sub_apply, id_eq]
  · unfold numShape
    field_simp [ha'.ne',hc'.ne']
    ring

private theorem transformed_stationary {M b h : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hh : 0 < h)
    (H : fderiv ℝ (fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2) (b,h*exp b) = 0) :
    numRate M b h = 0 ∧ numShape M b h = 0 := by
  let L := fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2
  have hη : 0 < h*exp b := by positivity
  have hF : HasFDerivAt L (0 : (ℝ × ℝ) →L[ℝ] ℝ) (b,h*exp b) := by
    rw [← H]
    exact (loglik_analytic hb (signed_nonneg (path_nonneg hM) hb hη.le)).differentiableAt.hasFDerivAt
  have ht : HasDerivAt (fun t : ℝ ↦ (t,h*exp t)) (1,h*exp b) b :=
    (hasDerivAt_id b).prodMk ((hasDerivAt_exp b).const_mul h)
  have hS : HasDerivAt (fun u : ℝ ↦ (b,u*exp b)) (0,exp b) h := by
    have hu : HasDerivAt (fun u : ℝ ↦ u*exp b) (exp b) h := by
      simpa only [one_mul,id_eq] using (hasDerivAt_id h).mul_const (exp b)
    exact (hasDerivAt_const h b).prodMk hu
  have hB₀ := hF.comp_hasDerivAt b ht
  have hH₀ := hF.comp_hasDerivAt h hS
  have hB₁ := hB₀.congr_of_eventuallyEq (show (fun t ↦ transformed M t h) =ᶠ[𝓝 b] _ from by
    filter_upwards [Ioi_mem_nhds hb] with t ht
    exact transformed_eq hM ht hh.le)
  have hH₁ := hH₀.congr_of_eventuallyEq (show transformed M b =ᶠ[𝓝 h] _ from by
    filter_upwards [Ioi_mem_nhds hh] with t ht
    exact transformed_eq hM hb ht.le)
  have h₁ : numRate M b h/(b*da b h*dc M b h) = 0 := by
    simpa only [zero_apply] using (transformed_deriv_rate hM hb hh.le).unique hB₁
  have h₂ : numShape M b h/(da b h*dc M b h) = 0 := by
    simpa only [zero_apply] using (transformed_deriv_shape hM hb hh.le).unique hH₁
  exact ⟨(div_eq_zero_iff.mp h₁).resolve_right (by positivity [dapos hb hh.le,dcpos hM hb hh.le]),
    (div_eq_zero_iff.mp h₂).resolve_right (by positivity [dapos hb hh.le,dcpos hM hb hh.le])⟩

open Inclusion Inclusion.IntervalDyadicReal
open CX1Intervals (Box verify verify_sound width lt_of_isTrue)

private def cp (q : ℚ) : Interval Dyadic := rat q 40
private theorem cp_mem (q : ℚ) : (q : ℝ) ∈ cp q := ratCast_mem q 40
private def ee (I : Interval Dyadic) : Interval Dyadic := CX1Intervals.quickExp I 40
private def ll (I : Interval Dyadic) : Interval Dyadic := CX1Intervals.log I 40

private def rateMain (D B H J : Interval Dyadic) : Interval Dyadic :=
  ((cp 10).sub (B.mul D)).add (((B.mul H).mul D).mul J)

private def covers (B H M : Interval Dyadic) :
    Interval Dyadic × Interval Dyadic × Interval Dyadic := 
  let D := M.sub (cp 1)
  let v := ee B.neg
  let w := ee (B.neg.mul M)
  let j := ee (B.neg.mul D)
  let U := (cp 1).sub v
  let V := (cp 1).sub w
  let A := v.add (H.mul U)
  let C := v.add (H.mul V)
  let invA := CX1Intervals.invPos A 40
  let invC := CX1Intervals.invPos C 40
  let J := (cp 9).add j
  let F := ((cp 10).mul ((ll (cp 10)).sub (ll ((cp 9).add M)))).sub (cp 10)
  ((((((cp 10).mul (ll B)).sub (B.mul D)).sub (H.mul J)).add
    (((cp 9).mul (ll A)).add (ll C))).sub F,
   ((rateMain D B H j).add
      (((((cp 9).mul B).mul (H.sub (cp 1))).mul v).mul invA)).add
      ((B.mul (v.neg.add ((H.mul M).mul w))).mul invC),
   (J.neg.add (((cp 9).mul U).mul invA)).add (V.mul invC))

set_option maxHeartbeats 1000000 in
-- Elaborate the interval membership of all three expressions.
private theorem covers_sound {B H M : Interval Dyadic} {b h m : ℝ}
    (hb : b ∈ B) (hh : h ∈ H) (hm : m ∈ M) (hb' : 0 < b) (hh' : 0 ≤ h) (hm' : 0 ≤ m) :
    transformed m b h-pathFace m ∈ (covers B H M).1 ∧
      numRate m b h / (da b h*dc m b h) ∈ (covers B H M).2.1 ∧
      numShape m b h / (da b h*dc m b h) ∈ (covers B H M).2.2 := by
  have h1 : (1 : ℝ) ∈ cp 1 := by simpa using cp_mem 1
  have h9 : (9 : ℝ) ∈ cp 9 := by simpa using cp_mem 9
  have h10 : (10 : ℝ) ∈ cp 10 := by simpa using cp_mem 10
  have hd := sub_mem hm h1
  have hv : vb b ∈ ee B.neg := CX1Intervals.quickExp_mem (neg_mem hb) 40
  have hw : wb m b ∈ ee (B.neg.mul M) := CX1Intervals.quickExp_mem (mul_mem (neg_mem hb) hm) 40
  have hj : jb m b ∈ ee (B.neg.mul (M.sub (cp 1))) := CX1Intervals.quickExp_mem (mul_mem (neg_mem hb) hd) 40
  have hu := sub_mem h1 hv
  have hV := sub_mem h1 hw
  have ha := add_mem hv (mul_mem hh hu)
  have hc := add_mem hv (mul_mem hh hV)
  have hJ := add_mem h9 hj
  have hF := sub_mem (mul_mem h10 (sub_mem (CX1Intervals.log_mem h10 (by norm_num) 40)
    (CX1Intervals.log_mem (add_mem h9 hm) (by positivity) 40))) h10
  have hB := CX1Intervals.log_mem hb hb' 40
  have hA' := CX1Intervals.log_mem ha (dapos hb' hh') 40
  have hC' := CX1Intervals.log_mem hc (dcpos hm' hb' hh') 40
  have hApos : 0 < da b h := dapos hb' hh'
  have hCpos : 0 < dc m b h := dcpos hm' hb' hh'
  have hAi := CX1Intervals.invPos_mem ha hApos 40
  have hCi := CX1Intervals.invPos_mem hc hCpos 40
  have hr : numRate m b h / (da b h*dc m b h) =
      (10-b*(m-1)+b*h*(m-1)*jb m b) +
      (9*b*(h-1)*vb b)*(da b h)⁻¹ +
      (b*(-vb b+h*m*wb m b))*(dc m b h)⁻¹ := by
    unfold numRate
    field_simp [hApos.ne',hCpos.ne']
  have hs : numShape m b h / (da b h*dc m b h) =
      -(9+jb m b) + (9*(1-vb b))*(da b h)⁻¹ + (1-wb m b)*(dc m b h)⁻¹ := by
    unfold numShape
    field_simp [hApos.ne',hCpos.ne']
  refine ⟨sub_mem (add_mem (sub_mem (sub_mem (mul_mem h10 hB) (mul_mem hb hd))
      (mul_mem hh hJ)) (add_mem (mul_mem h9 hA') hC')) hF, ?_, ?_⟩
  · rw [hr]
    exact add_mem (add_mem
      (add_mem (sub_mem h10 (mul_mem hb hd)) (mul_mem (mul_mem (mul_mem hb hh) hd) hj))
      (mul_mem (mul_mem (mul_mem (mul_mem h9 hb) (sub_mem hh h1)) hv) hAi))
      (mul_mem (mul_mem hb (add_mem (neg_mem hv) (mul_mem (mul_mem hh hm) hw))) hCi)
  · rw [hs]
    exact add_mem (add_mem (neg_mem hJ) (mul_mem (mul_mem h9 hu) hAi)) (mul_mem hV hCi)

private def upperBox : Box :=
  ![⟨(cp (117/200)).lb,10⟩,⟨0,(cp (10/9)).ub⟩,cp (431/50)]

private def chooseSplit (B : Box) : Fin 3 :=
  if width (B 0) ≤ width (B 1) then 1 else 0

private def loses (B : Box) : Bool :=
  let I := covers (B 0) (B 1) (B 2)
  let Z := cp 0
  (((I.2.1.lt Z).isTrue || (Z.lt I.2.1).isTrue) ||
    ((I.2.2.lt Z).isTrue || (Z.lt I.2.2).isTrue)) || (I.1.lt Z).isTrue

private theorem loses_sound (B : Box) (hB : loses B = true)
    (x : Fin 3 → ℝ) (hx : ∀ i, x i ∈ B i) (h₀ : 0 < x 0) (h₁ : 0 ≤ x 1) (h₂ : 0 ≤ x 2)
    (hs : numRate (x 2) (x 0) (x 1) = 0 ∧ numShape (x 2) (x 0) (x 1) = 0) :
    transformed (x 2) (x 0) (x 1) < pathFace (x 2) := by
  have hz : (0 : ℝ) ∈ cp 0 := by simpa using cp_mem 0
  have ⟨hL,hR,hS⟩ := covers_sound (hx 0) (hx 1) (hx 2) h₀ h₁ h₂
  rw [hs.1, zero_div] at hR
  rw [hs.2, zero_div] at hS
  simp only [loses,Bool.or_eq_true] at hB
  rcases hB with ((h|h)|(h|h))|h
  · exact ((lt_of_isTrue hR hz h).false).elim
  · exact ((lt_of_isTrue hz hR h).false).elim
  · exact ((lt_of_isTrue hS hz h).false).elim
  · exact ((lt_of_isTrue hz hS h).false).elim
  · exact sub_neg.mp (lt_of_isTrue hL hz h)

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1200000 in
-- Replay the exact subdivision certificate in the kernel.
private theorem upper_checked : verify chooseSplit loses 48 upperBox = true := by
  decide +kernel

private theorem upper_stationary_loses {b h : ℝ}
    (hp : (b,h) ∈ pathBox)
    (hs : numRate (431/50) b h = 0 ∧ numShape (431/50) b h = 0) :
    transformed (431/50) b h < pathFace (431/50) := by
  have hb : 0 < b := (by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.1.1
  have h₁ : (117/200 : ℝ) ∈ cp (117/200) := by simpa using cp_mem (117/200)
  have h₂ : (10/9 : ℝ) ∈ cp (10/9) := by simpa using cp_mem (10/9)
  have hR : (431/50 : ℝ) ∈ cp (431/50) := by simpa using cp_mem (431/50)
  have hm i : (![b,h,431/50] : Fin 3 → ℝ) i ∈ upperBox i := by
    fin_cases i
    · change b ∈ (⟨(cp (117/200)).lb,10⟩ : Interval Dyadic)
      rw [mem_iff_mem_map,Interval.mem_map_iff] at h₁ ⊢
      refine ⟨fun l hl ↦ (h₁.1 l hl).trans hp.1.1,?_⟩
      intro u hu
      have hu' : u = 10 := by simpa using hu.symm
      subst u
      simpa using hp.1.2
    · change h ∈ (⟨0,(cp (10/9)).ub⟩ : Interval Dyadic)
      rw [mem_iff_mem_map,Interval.mem_map_iff] at h₂ ⊢
      refine ⟨?_,fun u hu ↦ hp.2.2.trans (h₂.2 u hu)⟩
      intro l hl
      have hl' : l = 0 := by simpa using hl.symm
      subst l
      simpa [Dyadic.toReal] using hp.2.1
    · exact hR
  let P := fun x : Fin 3 → ℝ ↦
    0 < x 0 → 0 ≤ x 1 → 0 ≤ x 2 →
    (numRate (x 2) (x 0) (x 1) = 0 ∧ numShape (x 2) (x 0) (x 1) = 0) →
    transformed (x 2) (x 0) (x 1) < pathFace (x 2)
  exact (verify_sound chooseSplit loses (P := P) loses_sound upper_checked hm)
    hb hp.2.1 (by norm_num) hs

private theorem stationary_shape_bound {M b η : ℝ} (hM : 0 ≤ M) (hb : 0 < b) (hη : 0 < η)
    (h : shapeScore (path M) b η = 0) : η*exp (-b) ≤ 10/9 := by
  let a := fun i ↦ complement (path M) b i
  have hterm (i : Fin 10) : η*(a i/(1+η*a i)) ≤ 1 := by
    rw [← mul_div_assoc]
    exact (div_le_one (by unfold a; positivity [comp_nonneg (path_nonneg hM) hb i])).2 (by linarith)
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hterm i)
  have he := sub_eq_zero.mp h
  change (∑ i, a i/(1+η*a i)) = survivalSum (path M) b at he
  rw [← Finset.mul_sum,he,path_surv] at hsum
  norm_num [nsmul_eq_mul] at hsum
  nlinarith only [hsum,mul_nonneg hη.le (exp_pos (-(b*M))).le]

private theorem path_competitive {M : ℝ} (hM : M ∈ pathI) {p : ℝ × ℝ}
    (hp : p ∈ jointDomain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLik (path M) q.1 q.2) jointDomain p)
    (hη : 0 < p.2) :
    let h := p.2*exp (-p.1)
    (p.1,h) ∈ pathBox ∧ numRate M p.1 h = 0 ∧ numShape M p.1 h = 0 := by
  intro h
  have hM₀ : 0 ≤ M := (by norm_num : (0 : ℝ) ≤ 43/5).trans hM.1
  have hb : 0 < p.1 := hp.1
  have hLt : rateFloor < p.1 := by
    by_contra! H
    exact (below_floor_loses hM hb H hη).not_ge (hm (show (p.1,0) ∈ jointDomain from ⟨hb,le_rfl⟩))
  have hRate : 0 < pathRate M := by unfold pathRate; positivity
  have hHi : p.1 < 10 := by
    by_contra! H
    have ht := hm (show (pathRate M,0) ∈ jointDomain from ⟨hRate,le_rfl⟩)
    exact (path_large_rate_loses hM H hp.2).not_ge ((path_face_eq hM₀) ▸ ht)
  have hderiv : fderiv ℝ (fun q : ℝ × ℝ ↦ logLik (path M) q.1 q.2) p = 0 :=
    (hm.isLocalMax (mem_of_superset ((isOpen_Ioi.prod isOpen_Ioi).mem_nhds ⟨hb,hη⟩)
      (fun _ q ↦ ⟨q.1,q.2.le⟩))).fderiv_eq_zero
  have hh : 0 < h := mul_pos hη (exp_pos _)
  have he : h*exp p.1 = p.2 := by unfold h; rw [mul_assoc,← exp_add]; simp
  have hc := transformed_stationary (M := M) (b := p.1) (h := h) hM₀ hb hh (by simpa [he] using hderiv)
  have hηroot := score_zero_of_joint hb (signed_nonneg (path_nonneg hM₀) hb hp.2) hderiv
  exact ⟨⟨⟨hLt.le,hHi.le⟩,⟨hh.le,stationary_shape_bound hM₀ hb hη hηroot⟩⟩,hc⟩

private theorem path_box_compact : IsCompact pathBox := isCompact_Icc.prod isCompact_Icc
private theorem path_box_ne : pathBox.Nonempty := ⟨(1,0),by norm_num [pathBox,rateFloor]⟩
private def pathHeight (M : ℝ) : ℝ :=
  sSup ((fun p : ℝ × ℝ ↦ transformed M p.1 p.2) '' pathBox)

private theorem path_pos {M : ℝ} (hM : M ∈ pathI) : 0 ≤ M :=
  (by norm_num : (0 : ℝ) ≤ 43/5).trans hM.1

private theorem path_ne {M : ℝ} (hM : M ∈ pathI) : ∃ i j, path M i ≠ path M j := by
  have h := hM.1
  refine ⟨0,1,?_⟩
  norm_num [path]
  linarith

private theorem path_joint_cont :
    ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ transformed p.1 p.2.1 p.2.2) (pathI ×ˢ pathBox) := by
  let T := pathI ×ˢ pathBox
  have hpos (p : ℝ × ℝ × ℝ) (hp : p ∈ T) : 0 < p.2.1 :=
    (by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.2.1.1
  have hcontA : Continuous (fun p : ℝ × ℝ × ℝ ↦ da p.2.1 p.2.2) := by unfold da vb; fun_prop
  have hcontC : Continuous (fun p : ℝ × ℝ × ℝ ↦ dc p.1 p.2.1 p.2.2) := by unfold dc vb wb; fun_prop
  have hj : Continuous (fun p : ℝ × ℝ × ℝ ↦ p.2.1*(p.1-1)+p.2.2*(9+jb p.1 p.2.1)) := by
    unfold jb
    fun_prop
  unfold transformed
  have hlogB : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ log p.2.1) T :=
    (continuous_fst.comp continuous_snd).continuousOn.log (fun p hp ↦ (hpos p hp).ne')
  have hlogA : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ log (da p.2.1 p.2.2)) T :=
    hcontA.continuousOn.log (fun p hp ↦ (dapos (hpos p hp) hp.2.2.1).ne')
  have hlogC : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ log (dc p.1 p.2.1 p.2.2)) T :=
    hcontC.continuousOn.log (fun p hp ↦ (dcpos (path_pos hp.1) (hpos p hp) hp.2.2.1).ne')
  convert (((hlogB.const_mul 10).sub hj.continuousOn).add (hlogA.const_mul 9)).add hlogC using 1
  funext p
  simp only [Pi.add_apply,Pi.sub_apply, Function.comp_apply]
  ring

private theorem path_max {M : ℝ} (hM : M ∈ pathI) :
    ∃ p ∈ pathBox, transformed M p.1 p.2 = pathHeight M ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ transformed M q.1 q.2) pathBox p := by
  have hc := path_joint_cont.comp (continuous_const.prodMk continuous_id).continuousOn
    (show MapsTo (fun q : ℝ × ℝ ↦ (M,q)) pathBox (pathI ×ˢ pathBox) from fun _ hq ↦ ⟨hM,hq⟩)
  obtain ⟨p,hp,hm⟩ := path_box_compact.exists_isMaxOn path_box_ne hc
  exact ⟨p,hp,((hm.isLUB hp).csSup_eq (path_box_ne.image _)).symm,hm⟩

private theorem path_height_cont : ContinuousOn pathHeight pathI := by
  rw [continuousOn_iff_continuous_domRestrict]
  let : CompactSpace pathBox := isCompact_iff_compactSpace.mp path_box_compact
  let f := fun (m : pathI) (p : pathBox) ↦ transformed m.1 p.1.1 p.1.2
  have hC : Continuous (fun z : pathI × pathBox ↦ f z.1 z.2) :=
    path_joint_cont.comp_continuous
      ((continuous_subtype_val.comp continuous_fst).prodMk
        (continuous_subtype_val.comp continuous_snd))
      (fun z ↦ ⟨z.1.property,z.2.property⟩)
  convert (isCompact_univ (X := pathBox)).continuous_sSup (f := f) hC using 1
  ext m
  apply congrArg sSup
  ext r
  constructor
  · rintro ⟨p,hp,rfl⟩
    exact ⟨⟨p,hp⟩,mem_univ _,rfl⟩
  · rintro ⟨p,_,rfl⟩
    exact ⟨p,p.2,rfl⟩

private theorem path_face_cont : ContinuousOn pathFace pathI := by
  unfold pathFace
  have h : ContinuousOn (fun m : ℝ ↦ log (9+m)) pathI :=
    ((continuous_const.add continuous_id).continuousOn.log (fun m hm ↦
      (show 0 < (9 : ℝ)+m by positivity [path_pos hm]).ne'))
  exact ((continuousOn_const.sub h).const_mul 10).sub continuousOn_const

private theorem path_value_le {M : ℝ} (hM : M ∈ pathI) {p : ℝ × ℝ}
    (hp : p ∈ jointDomain) : logLik (path M) p.1 p.2 ≤ max (pathFace M) (pathHeight M) := by
  obtain ⟨q,hq,hqm⟩ := joint_attains (by decide) (path_nonneg (path_pos hM)) (path_ne hM)
  refine (hqm hp).trans ?_
  rcases (show 0 ≤ q.2 from hq.2).eq_or_lt with he | hη
  · change logLik (path M) q.1 q.2 ≤ _
    rw [← he,← path_face_eq (path_pos hM)]
    by_cases h : q.1 = pathRate M
    · rw [h]
      exact le_max_left _ _
    · have hE := exponential_strict (x := path M) (by decide)
        (by rw [path_total]; positivity [path_pos hM]) hq.1 (by simpa [path_rate_eq] using h)
      rw [path_rate_eq] at hE
      exact hE.le.trans (le_max_left _ _)
  · have hC := (path_competitive hM hq hqm hη).1
    obtain ⟨a,ha,haV,haM⟩ := path_max hM
    have h := haM hC
    have hb : 0 < q.1 := hq.1
    have hη' : 0 ≤ q.2*exp (-q.1) := by positivity
    change transformed M q.1 (q.2*exp (-q.1)) ≤ transformed M a.1 a.2 at h
    rw [transformed_eq (path_pos hM) hb hη',mul_assoc,← exp_add,
      show -q.1+q.1=0 by ring,exp_zero,mul_one,haV] at h
    exact h.trans (le_max_right _ _)

private theorem right_face_wins {p : ℝ × ℝ}
    (hp : p ∈ jointDomain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLik (path (431/50)) q.1 q.2) jointDomain p) :
    p = (pathRate (431/50),0) := by
  have hI : (431/50 : ℝ) ∈ pathI := by norm_num [pathI]
  have hpos : 0 < pathRate (431/50) := by norm_num [pathRate]
  have h₀ := hm (show (pathRate (431/50),0) ∈ jointDomain from ⟨hpos,le_rfl⟩)
  change logLik (path (431/50)) (pathRate (431/50)) 0 ≤ logLik (path (431/50)) p.1 p.2 at h₀
  rw [path_face_eq (path_pos hI)] at h₀
  have hz : p.2 = 0 := by
    by_contra he
    have hη : 0 < p.2 := lt_of_le_of_ne hp.2 (Ne.symm he)
    obtain ⟨hR,hS⟩ := path_competitive hI hp hm hη
    have hl := upper_stationary_loses hR hS
    have hb : 0 < p.1 := hp.1
    have hh : 0 ≤ p.2*exp (-p.1) := by positivity
    rw [transformed_eq (path_pos hI) hb hh,mul_assoc,← exp_add,
      show -p.1+p.1=0 by ring,exp_zero,mul_one] at hl
    exact hl.not_ge h₀
  refine Prod.ext ?_ hz
  by_contra he
  have hn := exponential_strict (by decide) (by rw [path_total]; norm_num) hp.1
    (show p.1 ≠ exponentialRate (path (431/50)) by rwa [path_rate_eq])
  rw [path_rate_eq, path_face_eq (path_pos hI)] at hn
  exact hn.not_ge (hz ▸ h₀)

private theorem path_left : pathFace (43/5) < pathHeight (43/5) := by
  have hI : (43/5 : ℝ) ∈ pathI := by norm_num [pathI]
  have hRate : 0 < pathRate (43/5) := by norm_num [pathRate]
  have hw := W1ShiftedGompertz.lower_endpoint (pathRate (43/5)) hRate
  change logLik (path (43/5)) (pathRate (43/5)) 0 < logLik (path (43/5)) (39/40) (7/5) at hw
  rw [path_face_eq (path_pos hI)] at hw
  have hV := path_value_le hI
    (show ((39/40 : ℝ),(7/5 : ℝ)) ∈ jointDomain from ⟨by norm_num,by norm_num⟩)
  exact (lt_max_iff.mp (hw.trans_le hV)).resolve_left (lt_irrefl _)

private theorem path_right : pathHeight (431/50) < pathFace (431/50) := by
  have hI : (431/50 : ℝ) ∈ pathI := by norm_num [pathI]
  obtain ⟨u,hu,hU,huM⟩ := path_max hI
  have hb : 0 < u.1 := (by norm_num [rateFloor] : 0 < rateFloor).trans_le hu.1.1
  have hh : 0 ≤ u.2 := hu.2.1
  let p := (u.1,u.2*exp u.1)
  have hP : p ∈ jointDomain := ⟨hb,mul_nonneg hh (exp_pos _).le⟩
  have hV : logLik (path (431/50)) p.1 p.2 = pathHeight (431/50) :=
    (transformed_eq (path_pos hI) hb hh).symm.trans hU
  by_contra! h
  have hM : IsMaxOn (fun q : ℝ × ℝ ↦ logLik (path (431/50)) q.1 q.2) jointDomain p := by
    intro q hq
    change _ ≤ logLik (path (431/50)) p.1 p.2
    rw [hV]
    exact (path_value_le hI hq).trans_eq (max_eq_right h)
  have he := congrArg Prod.fst (right_face_wins hP hM)
  change u.1 = pathRate (431/50) at he
  have ht := path_rate_le hI
  have hlu := hu.1.1
  unfold rateFloor at hlu
  linarith

private theorem path_gain_deriv {M b h : ℝ} (hM : M ∈ pathI) (hp : (b,h) ∈ pathBox) :
    HasDerivAt (fun t ↦ transformed t b h-pathFace t)
      (pathRate M-b+h*b*jb M b+h*b*wb M b/dc M b h) M := by
  have hb : 0 < b := (by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.1.1
  have hMp : 0 < 9+M := by positivity [path_pos hM]
  have hw : HasDerivAt (fun t ↦ wb t b) (-b*wb M b) M := by
    convert ((hasDerivAt_id M).const_mul (-b)).exp using 1 <;> simp [wb] <;> ring
  have hj : HasDerivAt (fun t ↦ jb t b) (-b*jb M b) M := by
    convert (((hasDerivAt_id M).sub_const 1).const_mul (-b)).exp using 1 <;> simp [jb] <;> ring
  have hc : HasDerivAt (fun t ↦ dc t b h) (h*b*wb M b) M := by
    convert (((hasDerivAt_const M (1 : ℝ)).sub hw).const_mul h).const_add (vb b) using 1 <;>
      simp [dc] <;> ring
  have hd : HasDerivAt (fun t : ℝ ↦ log (9+t)) (1/(9+M)) M := by
    simpa using ((hasDerivAt_id M).const_add 9).log hMp.ne'
  have hf := (((hasDerivAt_const M (log 10)).sub hd).const_mul 10).sub_const 10
  convert (((((hasDerivAt_const M (10*log b)).sub
    (((hasDerivAt_id M).sub_const 1).const_mul b)).sub ((hj.const_add 9).const_mul h)).add
    (hasDerivAt_const M (9*log (da b h)))).add (hc.log (dcpos (path_pos hM) hb hp.2.1).ne')).sub hf using 1
  · funext t
    simp only [transformed, pathFace, Pi.add_apply, Pi.sub_apply, id_eq] <;> ring
  · unfold pathRate
    ring

private theorem path_gain_neg {M b h : ℝ} (hM : M ∈ pathI) (hp : (b,h) ∈ pathBox) :
    pathRate M-b+h*b*jb M b+h*b*wb M b/dc M b h < 0 := by
  have hb : 0 < b := (by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.1.1
  have hM₀ := path_pos hM
  have hh := hp.2.1
  have hjp : 0 < jb M b := exp_pos _
  have hj : jb M b ≤ 1/80 := by
    have hB := hp.1.1
    unfold rateFloor at hB
    have hE : (80 : ℝ) ≤ Real.exp (2223/500) := by
      exact le_trans (by norm_num [Finset.sum_range_succ,Nat.factorial])
        (sum_le_exp_of_nonneg (by norm_num : (0 : ℝ) ≤ 2223/500) 11)
    have hbM : (2223/500 : ℝ) ≤ b*(M-1) := by
      have hm : (38/5 : ℝ) ≤ M-1 := by linarith [hM.1]
      nlinarith [mul_le_mul hB hm (by norm_num : (0 : ℝ) ≤ 38/5) hb.le]
    unfold jb
    rw [show -b*(M-1) = -(b*(M-1)) by ring,exp_neg,← one_div]
    exact (div_le_iff₀ (exp_pos _)).2 (by
      have h := hE.trans (exp_le_exp.mpr hbM)
      linarith)
  have hC : vb b ≤ dc M b h := by
    have hw : wb M b ≤ 1 := exp_le_one_iff.mpr (by nlinarith [mul_nonneg hb.le hM₀])
    unfold dc
    linarith [mul_nonneg hh (sub_nonneg.mpr hw)]
  have hW : wb M b = vb b*jb M b := by
    unfold wb vb jb
    rw [← exp_add]
    congr 1
    ring
  have hq : h*b*wb M b/dc M b h ≤ h*b*jb M b := by
    apply (div_le_iff₀ (dcpos hM₀ hb hh)).2
    rw [hW]
    have h := mul_le_mul_of_nonneg_left hC (show 0 ≤ h*b*jb M b by positivity)
    nlinarith
  have hηJ : 2*h*jb M b ≤ (1/36 : ℝ) := by
    nlinarith [mul_le_mul hp.2.2 hj hjp.le (by norm_num : (0 : ℝ) ≤ 10/9)]
  have hdiff := mul_le_mul_of_nonneg_right hηJ hb.le
  have hp' := hp.1.1
  unfold rateFloor at hp'
  linarith [path_rate_le hM,show 2*h*jb M b*b=2*(h*b*jb M b) by ring]

private theorem path_diff_anti : StrictAntiOn (fun M ↦ pathHeight M-pathFace M) pathI := by
  intro r hr t ht hrt
  obtain ⟨q,hq,hQ,_⟩ := path_max ht
  have hA : StrictAntiOn (fun M ↦ transformed M q.1 q.2-pathFace M) pathI := by
    apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
    · intro M hM
      exact (path_gain_deriv hM hq).continuousAt.continuousWithinAt
    · intro M hM
      have hM' := interior_subset hM
      rw [(path_gain_deriv hM' hq).deriv]
      exact path_gain_neg hM' hq
  obtain ⟨r',hr',hrv,hrm⟩ := path_max hr
  have hlt := hA hr ht hrt
  have hle := hrm hq
  change transformed r q.1 q.2 ≤ transformed r r'.1 r'.2 at hle
  rw [hrv] at hle
  linarith

/-- On the nine-ones path there is a unique outlier in the written narrow
bracket where an optimized exponential and a positive-shape fit both
globally maximize. The positive-shape cardinality is unspecified. -/
private theorem narrow_crossing_exists :
    ∃! M : ℝ, M ∈ Icc (43/5 : ℝ) (431/50) ∧
      let x : Fin 10 → ℝ := fun i ↦ if i = 0 then M else 1
      let L := fun p : ℝ × ℝ ↦ logLik x p.1 p.2
      let e := (10/(9+M),0)
      e ∈ jointDomain ∧ IsMaxOn L jointDomain e ∧
        ∃ p ∈ jointDomain, 0 < p.2 ∧ IsMaxOn L jointDomain p := by
  let D := fun M ↦ pathHeight M-pathFace M
  have hC : ContinuousOn D pathI := path_height_cont.sub path_face_cont
  have hlo : 0 < D (43/5) := sub_pos.mpr path_left
  have hhi : D (431/50) < 0 := sub_neg.mpr path_right
  have hi : (43/5 : ℝ) ≤ 431/50 := by norm_num
  obtain ⟨M,hM,hE⟩ := intermediate_value_Icc' hi hC ⟨hhi.le,hlo.le⟩
  have heq : pathHeight M = pathFace M := sub_eq_zero.mp hE
  have hRate : 0 < pathRate M := by unfold pathRate; positivity [path_pos hM]
  have hface : IsMaxOn (fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2)
      jointDomain (pathRate M,0) := by
    intro p hp
    change logLik (path M) p.1 p.2 ≤ logLik (path M) (pathRate M) 0
    rw [path_face_eq (path_pos hM)]
    simpa only [heq,max_self] using path_value_le hM hp
  obtain ⟨p,hp,he,hopt⟩ := path_max hM
  have hb : 0 < p.1 := (by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.1.1
  have hpos : 0 < p.2 := by
    by_contra! H
    have hzero := le_antisymm H hp.2.1
    have hbp := hp.1.1
    unfold rateFloor at hbp
    have hne : p.1 ≠ exponentialRate (path M) := by
      rw [path_rate_eq]
      linarith [path_rate_le hM]
    rw [transformed_eq (path_pos hM) hb hp.2.1,hzero,zero_mul,heq] at he
    have hlt := exponential_strict (by decide) (by rw [path_total]; positivity [path_pos hM]) hb hne
    rw [path_rate_eq,path_face_eq (path_pos hM),he] at hlt
    exact (lt_irrefl _ hlt).elim
  let q := (p.1,p.2*exp p.1)
  have hq : q ∈ jointDomain := ⟨hb,(mul_pos hpos (exp_pos _)).le⟩
  have hqV : logLik (path M) q.1 q.2 = pathFace M :=
    (transformed_eq (path_pos hM) hb hp.2.1).symm.trans (he.trans heq)
  refine ⟨M,⟨hM,⟨hRate,le_rfl⟩,hface,q,hq,mul_pos hpos (exp_pos _),?_⟩,?_⟩
  · intro a ha
    change _ ≤ logLik (path M) q.1 q.2
    rw [hqV]
    change logLik (path M) a.1 a.2 ≤ pathFace M
    simpa only [heq,max_self] using path_value_le hM ha
  · intro t ht
    obtain ⟨htu,hed,hem,y,hyd,hypos,hym⟩ := ht
    have ht' : t ∈ pathI := htu
    have H₀ := path_face_eq (path_pos ht')
    have H₁ : logLik (path t) y.1 y.2 = pathFace t := by
      have h₁ := hem hyd
      have h₂ := hym hed
      exact (le_antisymm h₁ h₂).trans H₀
    obtain ⟨a,ha,haE,haM⟩ := path_max ht'
    have hb' : 0 < a.1 := (by norm_num [rateFloor] : 0 < rateFloor).trans_le ha.1.1
    have hle : pathHeight t ≤ pathFace t := by
      have h := hem (show (a.1,a.2*exp a.1) ∈ jointDomain from ⟨hb',mul_nonneg ha.2.1 (exp_pos _).le⟩)
      change logLik (path t) a.1 (a.2*exp a.1) ≤ logLik (path t) (pathRate t) 0 at h
      rwa [← transformed_eq (path_pos ht') hb' ha.2.1,haE,H₀] at h
    have hge : pathFace t ≤ pathHeight t := by
      have hr := (path_competitive ht' hyd hym hypos).1
      have h := haM hr
      change transformed t y.1 (y.2*exp (-y.1)) ≤ transformed t a.1 a.2 at h
      rw [transformed_eq (path_pos ht') hyd.1 (by positivity [hyd.2]),mul_assoc,← exp_add,
        show -y.1+y.1=0 by ring,exp_zero,mul_one,H₁,haE] at h
      exact h
    have ht0 : D t = 0 := sub_eq_zero.mpr (le_antisymm hle hge)
    exact path_diff_anti.injOn ht' hM (ht0.trans hE.symm)

private def innerBox : Set (ℝ × ℝ) := Icc (19/20) 1 ×ˢ Icc (1/2) (57/100)

private def entireBox : Box :=
  ![⟨(cp (117/200)).lb,10⟩,⟨0,(cp (10/9)).ub⟩,
    ⟨(cp (43/5)).lb,(cp (431/50)).ub⟩]

private def split3 (B : Box) : Fin 3 :=
  let X := width (B 0)
  let Y := width (B 1)
  let Z := width (B 2) * Dyadic.ofIntWithPrec 1 3
  if Y ≤ X ∧ Z ≤ X then 0 else if Z ≤ Y then 1 else 2

private def inside (B : Box) : Bool :=
  (((cp (19/20)).lt (B 0)).isTrue && ((B 0).lt (cp 1)).isTrue) &&
  (((cp (1/2)).lt (B 1)).isTrue && ((B 1).lt (cp (57/100))).isTrue)

private theorem inside_sound {B : Box} {x : Fin 3 → ℝ} (hx : ∀ i, x i ∈ B i)
    (h : inside B = true) : (x 0,x 1) ∈ innerBox := by
  simp only [inside,Bool.and_eq_true_iff] at h
  have h1 : (19/20 : ℝ) ∈ cp (19/20) := by simpa using cp_mem (19/20)
  have h2 : (1 : ℝ) ∈ cp 1 := by simpa using cp_mem 1
  have h3 : (1/2 : ℝ) ∈ cp (1/2) := by simpa using cp_mem (1/2)
  have h4 : (57/100 : ℝ) ∈ cp (57/100) := by simpa using cp_mem (57/100)
  exact ⟨⟨(lt_of_isTrue h1 (hx 0) h.1.1).le,(lt_of_isTrue (hx 0) h2 h.1.2).le⟩,
    ⟨(lt_of_isTrue h3 (hx 1) h.2.1).le,(lt_of_isTrue (hx 1) h4 h.2.2).le⟩⟩

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1200000 in
-- Replay the exact subdivision certificate in the kernel.
private theorem outside_checked : verify split3 (fun B ↦ inside B || loses B) 52 entireBox = true := by
  decide +kernel

private theorem entire_mem {b h M : ℝ} (hI : M ∈ pathI) (hp : (b,h) ∈ pathBox) :
    ∀ i : Fin 3, (![b,h,M] : Fin 3 → ℝ) i ∈ entireBox i := by
  intro i
  have h1 : (117/200 : ℝ) ∈ cp (117/200) := by simpa using cp_mem (117/200)
  have h2 : (10/9 : ℝ) ∈ cp (10/9) := by simpa using cp_mem (10/9)
  have h3 : (43/5 : ℝ) ∈ cp (43/5) := by simpa using cp_mem (43/5)
  have h4 : (431/50 : ℝ) ∈ cp (431/50) := by simpa using cp_mem (431/50)
  rw [mem_iff_mem_map,Interval.mem_map_iff] at h1 h2 h3 h4
  fin_cases i
  · change b ∈ (⟨(cp (117/200)).lb,10⟩ : Interval Dyadic)
    rw [mem_iff_mem_map,Interval.mem_map_iff]
    refine ⟨fun l hl ↦ (h1.1 l hl).trans hp.1.1,?_⟩
    intro u hu
    have hu' : u = 10 := by simpa using hu.symm
    subst u
    simpa using hp.1.2
  · change h ∈ (⟨0,(cp (10/9)).ub⟩ : Interval Dyadic)
    rw [mem_iff_mem_map,Interval.mem_map_iff]
    refine ⟨?_,fun u hu ↦ hp.2.2.trans (h2.2 u hu)⟩
    intro l hl
    have hl' : l = 0 := by simpa using hl.symm
    subst l
    simpa [Dyadic.toReal] using hp.2.1
  · change M ∈ (⟨(cp (43/5)).lb,(cp (431/50)).ub⟩ : Interval Dyadic)
    rw [mem_iff_mem_map,Interval.mem_map_iff]
    exact ⟨fun l hl ↦ (h3.1 l hl).trans hI.1,fun u hu ↦ hI.2.trans (h4.2 u hu)⟩

private theorem stationary_inside {M b h : ℝ} (hM : M ∈ pathI) (hp : (b,h) ∈ pathBox)
    (hs : numRate M b h = 0 ∧ numShape M b h = 0) (hL : pathFace M ≤ transformed M b h) :
    (b,h) ∈ innerBox := by
  let P := fun x : Fin 3 → ℝ ↦
    0 < x 0 → 0 ≤ x 1 → 0 ≤ x 2 →
    (numRate (x 2) (x 0) (x 1) = 0 ∧ numShape (x 2) (x 0) (x 1) = 0) →
    pathFace (x 2) ≤ transformed (x 2) (x 0) (x 1) → (x 0,x 1) ∈ innerBox
  refine (verify_sound split3 (fun B ↦ inside B || loses B) (P := P) ?_
    outside_checked (entire_mem hM hp))
    ((by norm_num [rateFloor] : 0 < rateFloor).trans_le hp.1.1) hp.2.1 (path_pos hM) hs hL
  intro B hB x hx hb hh hm hS hV
  simp only [Bool.or_eq_true] at hB
  rcases hB with h | h
  · exact inside_sound hx h
  · exact ((loses_sound B h x hx hb hh hm hS).not_ge hV).elim

private def hessianBB (M b h : ℝ) : ℝ :=
  let A := da b h
  let C := dc M b h
  let a := (h-1)*vb b
  let c := -vb b+h*M*wb M b
  let Q := b^2*A^2*C^2
  (-10)*A^2*C^2-h*(M-1)^2*jb M b*Q+
    (9*b^2*C^2*((-a)*A-a^2)+b^2*A^2*((vb b-h*M^2*wb M b)*C-c^2))

private def hessianBH (M b h : ℝ) : ℝ :=
  let A := da b h
  let C := dc M b h
  let a := (h-1)*vb b
  let c := -vb b+h*M*wb M b
  let Q := b^2*A^2*C^2
  (M-1)*jb M b*Q+9*b^2*C^2*(vb b*A-a*(1-vb b))+
    b^2*A^2*(M*wb M b*C-c*(1-wb M b))

private def hessianHH (M b h : ℝ) : ℝ :=
  (-(9*b^2*(dc M b h)^2))*(1-vb b)^2-b^2*(da b h)^2*(1-wb M b)^2

private def hessianBounds (B H M : Interval Dyadic) :
    Interval Dyadic × Interval Dyadic × Interval Dyadic :=
  let D := M.sub (cp 1)
  let v := ee B.neg
  let w := ee (B.neg.mul M)
  let j := ee (B.neg.mul D)
  let U := (cp 1).sub v
  let V := (cp 1).sub w
  let A := v.add (H.mul U)
  let C := v.add (H.mul V)
  let a := (H.sub (cp 1)).mul v
  let c := v.neg.add ((H.mul M).mul w)
  let AA := A.pow 2
  let CC := C.pow 2
  let BB := B.pow 2
  let Q := (BB.mul AA).mul CC
  let k := ((cp 9).mul BB).mul CC
  let l := BB.mul AA
  ( ((((cp (-10)).mul AA).mul CC).sub (((H.mul (D.pow 2)).mul j).mul Q)).add
      ((k.mul ((a.neg.mul A).sub (a.pow 2))).add
        (l.mul (((v.sub ((H.mul (M.pow 2)).mul w)).mul C).sub (c.pow 2)))),
    (((D.mul j).mul Q).add (k.mul ((v.mul A).sub (a.mul U)))).add
      (l.mul ((((M.mul w).mul C)).sub (c.mul V))),
    ((k.neg.mul (U.pow 2))).sub (l.mul (V.pow 2)) )

set_option maxHeartbeats 1200000 in
-- Elaborate the membership proofs for the three Hessian entries.
private theorem hessian_bounds_sound {B H M : Interval Dyadic} {b h m : ℝ}
    (hb : b ∈ B) (hh : h ∈ H) (hm : m ∈ M) :
    hessianBB m b h ∈ (hessianBounds B H M).1 ∧
      hessianBH m b h ∈ (hessianBounds B H M).2.1 ∧
      hessianHH m b h ∈ (hessianBounds B H M).2.2 := by
  have h1 : (1 : ℝ) ∈ cp 1 := by simpa using cp_mem 1
  have h9 : (9 : ℝ) ∈ cp 9 := by simpa using cp_mem 9
  have hm10 : (-10 : ℝ) ∈ cp (-10) := by simpa using cp_mem (-10)
  have hD := sub_mem hm h1
  have hV : vb b ∈ ee B.neg := CX1Intervals.quickExp_mem (neg_mem hb) 40
  have hW : wb m b ∈ ee (B.neg.mul M) := CX1Intervals.quickExp_mem (mul_mem (neg_mem hb) hm) 40
  have hJ : jb m b ∈ ee (B.neg.mul (M.sub (cp 1))) := CX1Intervals.quickExp_mem (mul_mem (neg_mem hb) hD) 40
  have hU := sub_mem h1 hV
  have hY := sub_mem h1 hW
  have ha := add_mem hV (mul_mem hh hU)
  have hc := add_mem hV (mul_mem hh hY)
  have hp := mul_mem (sub_mem hh h1) hV
  have hq := add_mem (neg_mem hV) (mul_mem (mul_mem hh hm) hW)
  have hAA := pow_mem 2 ha
  have hCC := pow_mem 2 hc
  have hBB := pow_mem 2 hb
  have hQ := mul_mem (mul_mem hBB hAA) hCC
  have hk := mul_mem (mul_mem h9 hBB) hCC
  have hl := mul_mem hBB hAA
  constructor
  · exact add_mem (sub_mem (mul_mem (mul_mem hm10 hAA) hCC)
      (mul_mem (mul_mem (mul_mem hh (pow_mem 2 hD)) hJ) hQ))
      (add_mem (mul_mem hk (sub_mem (mul_mem (neg_mem hp) ha) (pow_mem 2 hp)))
        (mul_mem hl (sub_mem (mul_mem
          (sub_mem hV (mul_mem (mul_mem hh (pow_mem 2 hm)) hW)) hc) (pow_mem 2 hq))))
  · refine ⟨?_,?_⟩
    · exact add_mem (add_mem (mul_mem (mul_mem hD hJ) hQ)
        (mul_mem hk (sub_mem (mul_mem hV ha) (mul_mem hp hU))))
        (mul_mem hl (sub_mem (mul_mem (mul_mem hm hW) hc) (mul_mem hq hY)))
    · exact sub_mem (mul_mem (neg_mem hk) (pow_mem 2 hU)) (mul_mem hl (pow_mem 2 hY))

private def hessianCheck (B : Box) : Bool :=
  let H := hessianBounds (B 0) (B 1) (B 2)
  let A := H.2.1.abs
  (((H.1.add A).lt (cp 0)).isTrue && ((H.2.2.add A).lt (cp 0)).isTrue)

private theorem hessian_check_sound {B : Box} {x : Fin 3 → ℝ} (hx : ∀ i, x i ∈ B i)
    (h : hessianCheck B = true) :
    hessianBB (x 2) (x 0) (x 1)+|hessianBH (x 2) (x 0) (x 1)| < 0 ∧
      hessianHH (x 2) (x 0) (x 1)+|hessianBH (x 2) (x 0) (x 1)| < 0 := by
  have ⟨h₁,h₂,h₃⟩ := hessian_bounds_sound (hx 0) (hx 1) (hx 2)
  have h0 : (0 : ℝ) ∈ cp 0 := by simpa using cp_mem 0
  have ha := abs_mem h₂
  simp only [hessianCheck,Bool.and_eq_true_iff] at h
  exact ⟨lt_of_isTrue (add_mem h₁ ha) h0 h.1, lt_of_isTrue (add_mem h₃ ha) h0 h.2⟩

private def curvatureBox : Box :=
  ![⟨(cp (19/20)).lb,1⟩,⟨(cp (1/2)).lb,(cp (57/100)).ub⟩,
    ⟨(cp (43/5)).lb,(cp (431/50)).ub⟩]

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1200000 in
-- Replay the exact subdivision certificate in the kernel.
private theorem hessian_checked : verify split3 hessianCheck 32 curvatureBox = true := by
  decide +kernel

set_option maxHeartbeats 700000 in
-- Instantiate interval projection membership on the inner rectangle.
private theorem hessian_signs {M b h : ℝ} (hM : M ∈ pathI) (hp : (b,h) ∈ innerBox) :
    hessianBB M b h+|hessianBH M b h| < 0 ∧ hessianHH M b h+|hessianBH M b h| < 0 := by
  have hx i : (![b,h,M] : Fin 3 → ℝ) i ∈ curvatureBox i := by
    fin_cases i
    · change b ∈ (⟨(cp (19/20)).lb,1⟩ : Interval Dyadic)
      have h1 : (1 : ℝ) ∈ (⟨1,1⟩ : Interval Dyadic) := by
        have ht : (1 : Dyadic).toReal = 1 := by
          simp only [Dyadic.toReal, show (1 : Dyadic).toRat = 1 by decide, Rat.cast_one]
        rw [mem_iff_mem_map, Interval.mem_map_iff]
        simp [ht]
      exact CX1Intervals.segment_mem (by simpa using cp_mem (19/20)) h1 hp.1
    · exact CX1Intervals.segment_mem (by simpa using cp_mem (1/2))
        (by simpa using cp_mem (57/100)) hp.2
    · exact CX1Intervals.segment_mem (by simpa using cp_mem (43/5))
        (by simpa using cp_mem (431/50)) hM
  exact verify_sound split3 hessianCheck
    (fun _ h _ hx ↦ hessian_check_sound hx h) hessian_checked hx

private def lineDeriv (M b h u v : ℝ) : ℝ :=
  let d := M-1
  let a := (h-1)*vb b
  let c := -vb b+h*M*wb M b
  10*u/b-u*d-v*(9+jb M b)+h*u*d*jb M b+
    9*(u*a+v*(1-vb b))/da b h+(u*c+v*(1-wb M b))/dc M b h

private theorem line_derivatives {M b h u v t : ℝ} (hM : 0 ≤ M)
    (hb : 0 < b+t*u) (hh : 0 ≤ h+t*v) :
    let B := fun z : ℝ ↦ b+z*u
    let H := fun z : ℝ ↦ h+z*v
    HasDerivAt (fun z ↦ transformed M (B z) (H z)) (lineDeriv M (B t) (H t) u v) t ∧
    HasDerivAt (fun z ↦ lineDeriv M (B z) (H z) u v)
      ((u^2*hessianBB M (B t) (H t)+2*u*v*hessianBH M (B t) (H t)+
        v^2*hessianHH M (B t) (H t))/((B t)^2*(da (B t) (H t))^2*(dc M (B t) (H t))^2)) t := by
  intro B H
  let d := M-1
  let K := fun z ↦ vb (B z)
  let W := fun z ↦ wb M (B z)
  let J := fun z ↦ jb M (B z)
  let a := fun z ↦ (H z-1)*K z
  let c := fun z ↦ -K z+H z*M*W z
  let A := fun z ↦ da (B z) (H z)
  let C := fun z ↦ dc M (B z) (H z)
  let A₁ := fun z ↦ u*a z+v*(1-K z)
  let C₁ := fun z ↦ u*c z+v*(1-W z)
  have hB : HasDerivAt B u t := by
    change HasDerivAt (fun z ↦ b+z*u) u t
    simpa only [one_mul,id_eq] using ((hasDerivAt_id t).mul_const u).const_add b
  have hH : HasDerivAt H v t := by
    change HasDerivAt (fun z ↦ h+z*v) v t
    simpa only [one_mul,id_eq] using ((hasDerivAt_id t).mul_const v).const_add h
  have hK : HasDerivAt K (-u*K t) t := by
    convert hB.neg.exp using 1
    · rfl
    · change -u*K t = K t*(-u)
      ring
  have hW : HasDerivAt W (-u*M*W t) t := by
    convert (hB.neg.mul_const M).exp using 1
    · rfl
    · change -u*M*W t = W t*(-u*M)
      ring
  have hJ : HasDerivAt J (-u*d*J t) t := by
    convert (hB.neg.mul_const d).exp using 1
    · rfl
    · change -u*d*J t = J t*(-u*d)
      ring
  have hA : HasDerivAt A (A₁ t) t := by
    convert hK.add (hH.mul ((hasDerivAt_const t (1 : ℝ)).sub hK)) using 1
    · rfl
    · simp only [A₁,a,Pi.sub_apply]
      ring
  have hC : HasDerivAt C (C₁ t) t := by
    convert hK.add (hH.mul ((hasDerivAt_const t (1 : ℝ)).sub hW)) using 1
    · rfl
    · simp only [C₁,c,Pi.sub_apply]
      ring
  have hApos : 0 < A t := dapos hb hh
  have hCpos : 0 < C t := dcpos hM hb hh
  constructor
  · have hD := (((hB.log hb.ne').const_mul 10).sub (hB.mul_const d)).sub
      (hH.mul (hJ.const_add 9))
    convert (hD.add ((hA.log hApos.ne').const_mul 9)).add (hC.log hCpos.ne') using 1
    · funext z
      simp only [transformed, Pi.add_apply, Pi.sub_apply, Pi.mul_apply, id_eq, d, J, A, C] <;> ring
    · simp only [lineDeriv, A, C, J, A₁, C₁, a, c, K, W, d, Pi.add_apply, Pi.sub_apply,
        Pi.mul_apply, id_eq]
      ring
  · have ha : HasDerivAt a (v*K t-u*a t) t := by
      convert (hH.sub_const 1).mul hK using 1
      try simp only [a, Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      ring
    have hc : HasDerivAt c (u*K t+v*M*W t-u*H t*M^2*W t) t := by
      convert hK.neg.add ((hH.mul_const M).mul hW) using 1
      try simp only [c, Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      ring
    have ha₁ : HasDerivAt A₁ (2*u*v*K t-u^2*a t) t := by
      convert (ha.const_mul u).add (((hasDerivAt_const t (1 : ℝ)).sub hK).const_mul v) using 1
      try simp only [A₁, Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      ring
    have hc₁ : HasDerivAt C₁ (u^2*(K t-H t*M^2*W t)+2*u*v*M*W t) t := by
      convert (hc.const_mul u).add (((hasDerivAt_const t (1 : ℝ)).sub hW).const_mul v) using 1
      try simp only [C₁, Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      ring
    have hmain := (((hasDerivAt_const t (10*u)).div hB hb.ne').sub_const (u*d)).sub
      ((hJ.const_add 9).const_mul v)
    have hterm := ((hH.mul_const (u*d)).mul hJ)
    have hh₁ := (ha₁.div hA hApos.ne').const_mul 9
    have hh₂ := hc₁.div hC hCpos.ne'
    convert ((hmain.add hterm).add hh₁).add hh₂ using 1
    · funext z
      simp only [lineDeriv, A, C, J, A₁, C₁, a, c, K, W, d, Pi.add_apply, Pi.sub_apply,
        Pi.mul_apply,Pi.div_apply,id_eq]
      ring
    · simp only [hessianBB, hessianBH, hessianHH, A, C, J, A₁, C₁, a, c, K, W, d,
        Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      have hbn : B t ≠ 0 := hb.ne'
      have han : da (B t) (H t) ≠ 0 := hApos.ne'
      have hcn : dc M (B t) (H t) ≠ 0 := hCpos.ne'
      field_simp [hbn,han,hcn]
      ring

private theorem negative_quadratic {A B C u v : ℝ}
    (hA : A+|B| < 0) (hC : C+|B| < 0) (hne : u ≠ 0 ∨ v ≠ 0) :
    u^2*A+2*u*v*B+v^2*C < 0 := by
  have hB : 2*u*v*B ≤ |B| * (u^2+v^2) := by
    rcases le_total 0 B with h | h
    · rw [abs_of_nonneg h]
      have ht := mul_le_mul_of_nonneg_right (show 2*u*v ≤ u^2+v^2 by nlinarith [sq_nonneg (u-v)]) h
      linarith
    · rw [abs_of_nonpos h]
      have ht := mul_le_mul_of_nonneg_right (show -(2*u*v) ≤ u^2+v^2 by nlinarith [sq_nonneg (u+v)])
        (neg_nonneg.mpr h)
      linarith
  rcases hne with h | h
  · nlinarith [mul_neg_of_pos_of_neg (sq_pos_of_ne_zero h) hA,
      mul_nonpos_of_nonneg_of_nonpos (sq_nonneg v) hC.le]
  · nlinarith [mul_nonpos_of_nonneg_of_nonpos (sq_nonneg u) hA.le,
      mul_neg_of_pos_of_neg (sq_pos_of_ne_zero h) hC]

private theorem transformed_concave {M : ℝ} (hM : M ∈ pathI) :
    StrictConcaveOn ℝ innerBox (fun p : ℝ × ℝ ↦ transformed M p.1 p.2) := by
  have hbox : Convex ℝ innerBox := (convex_Icc _ _).prod (convex_Icc _ _)
  refine ⟨hbox,?_⟩
  intro p hp q hq hpq a b ha hb hab
  let u := q.1-p.1
  let v := q.2-p.2
  let B := fun t : ℝ ↦ p.1+t*u
  let H := fun t : ℝ ↦ p.2+t*v
  let F := fun t : ℝ ↦ transformed M (B t) (H t)
  have hboxT (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : (B t,H t) ∈ innerBox := by
    have he : (B t,H t) = (1-t) • p+t • q := by
      apply Prod.ext <;> simp [B,H,u,v] <;> ring
    rw [he]
    exact hbox hp hq (sub_nonneg.mpr ht.2) ht.1 (by ring)
  have hbT (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : 0 < B t :=
    (by norm_num : (0 : ℝ) < 19/20).trans_le (hboxT t ht).1.1
  have hhT (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : 0 ≤ H t :=
    (by norm_num : (0 : ℝ) ≤ 1/2).trans (hboxT t ht).2.1
  have hne : u ≠ 0 ∨ v ≠ 0 := by
    by_contra! h
    exact hpq (Prod.ext (sub_eq_zero.mp h.1).symm (sub_eq_zero.mp h.2).symm)
  have hD (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      HasDerivAt F (lineDeriv M (B t) (H t) u v) t :=
    (line_derivatives (u := u) (v := v) (path_pos hM) (hbT t ht) (hhT t ht)).1
  have hF : StrictConcaveOn ℝ (Icc (0 : ℝ) 1) F := by
    apply strictConcaveOn_of_deriv2_neg (convex_Icc _ _)
    · intro t ht
      exact (hD t ht).continuousAt.continuousWithinAt
    · intro t ht
      rw [interior_Icc] at ht
      have ht' : t ∈ Icc (0 : ℝ) 1 := ⟨ht.1.le,ht.2.le⟩
      have hdd := (line_derivatives (u := u) (v := v)
        (path_pos hM) (hbT t ht') (hhT t ht')).2
      have he : deriv F =ᶠ[𝓝 t] (fun r ↦ lineDeriv M (B r) (H r) u v) := by
        filter_upwards [Ioo_mem_nhds ht.1 ht.2] with r hr
        exact (hD r ⟨hr.1.le,hr.2.le⟩).deriv
      change deriv (deriv F) t < 0
      rw [(hdd.congr_of_eventuallyEq he).deriv]
      obtain ⟨ha,hc⟩ := hessian_signs hM (hboxT t ht')
      exact div_neg_of_neg_of_pos (negative_quadratic ha hc hne)
        (by positivity [hbT t ht', dapos (hbT t ht') (hhT t ht'),
          dcpos (path_pos hM) (hbT t ht') (hhT t ht')])
  have h := hF.2 (show (0 : ℝ) ∈ Icc 0 1 by norm_num) (show (1 : ℝ) ∈ Icc 0 1 by norm_num)
    zero_ne_one ha hb hab
  have h₀ : F 0 = transformed M p.1 p.2 := by simp [F,B,H]
  have h₁ : F 1 = transformed M q.1 q.2 := by
    have hB : B 1 = q.1 := by unfold B u; ring
    have hH : H 1 = q.2 := by unfold H v; ring
    exact congrArg₂ (transformed M) hB hH
  have he : (B b,H b) = a • p+b • q := by
    have ha' : a = 1-b := by linarith
    apply Prod.ext <;> simp [B,H,u,v,ha'] <;> ring
  simp only [smul_eq_mul,mul_zero,mul_one,zero_add,h₀,h₁] at h
  simpa only [← he,smul_eq_mul] using h

private theorem positive_maximum_unique {M : ℝ} (hM : M ∈ pathI) {p q : ℝ × ℝ}
    (hp : p ∈ jointDomain) (hq : q ∈ jointDomain) (hpη : 0 < p.2) (hqη : 0 < q.2)
    (hpm : IsMaxOn (fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2) jointDomain p)
    (hqm : IsMaxOn (fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2) jointDomain q) : p = q := by
  let T (p : ℝ × ℝ) := (p.1,p.2*exp (-p.1))
  let U (p : ℝ × ℝ) := (p.1,p.2*exp p.1)
  have hU (p : ℝ × ℝ) : U (T p) = p := by
    refine Prod.ext rfl ?_
    dsimp [U,T]
    rw [mul_assoc,← exp_add,show -p.1+p.1=0 by ring,exp_zero,mul_one]
  have hD (p : ℝ × ℝ) (hp : p ∈ innerBox) : U p ∈ jointDomain :=
    ⟨(by norm_num : (0 : ℝ) < 19/20).trans_le hp.1.1,
      mul_nonneg ((by norm_num : (0 : ℝ) ≤ 1/2).trans hp.2.1) (exp_pos _).le⟩
  have hR (r : ℝ × ℝ) (hr : r ∈ jointDomain) (hη : 0 < r.2)
      (hrm : IsMaxOn (fun p : ℝ × ℝ ↦ logLik (path M) p.1 p.2) jointDomain r) :
      T r ∈ innerBox ∧ transformed M (T r).1 (T r).2 = logLik (path M) r.1 r.2 := by
    have h := path_competitive hM hr hrm hη
    have hb : 0 < r.1 := hr.1
    have hη' : 0 ≤ r.2*exp (-r.1) := by positivity
    have hEq := transformed_eq (path_pos hM) hb hη'
    change transformed M (T r).1 (T r).2 = logLik (path M) (U (T r)).1 (U (T r)).2 at hEq
    rw [hU] at hEq
    have hrRate : 0 < pathRate M := by unfold pathRate; positivity [path_pos hM]
    have hv := hrm (show (pathRate M,0) ∈ jointDomain from ⟨hrRate,le_rfl⟩)
    change logLik (path M) (pathRate M) 0 ≤ logLik (path M) r.1 r.2 at hv
    rw [path_face_eq (path_pos hM), ← hEq] at hv
    exact ⟨stationary_inside hM h.1 h.2 hv,hEq⟩
  obtain ⟨hpB,hpv⟩ := hR p hp hpη hpm
  obtain ⟨hqB,hqv⟩ := hR q hq hqη hqm
  by_contra hne
  have hT : T p ≠ T q := fun h ↦ hne ((hU p).symm.trans ((congrArg U h).trans (hU q)))
  have hC := transformed_concave hM
  let z := (1/2 : ℝ) • T p+(1/2 : ℝ) • T q
  have hz : z ∈ innerBox :=
    hC.1 hpB hqB (by norm_num) (by norm_num) (by norm_num)
  have hlt := hC.2 hpB hqB hT (show (0 : ℝ) < 1/2 by norm_num)
    (show (0 : ℝ) < 1/2 by norm_num) (by norm_num)
  have hEq : logLik (path M) p.1 p.2 = logLik (path M) q.1 q.2 :=
    le_antisymm (hqm hp) (hpm hq)
  have hZ := hpm (hD z hz)
  change logLik (path M) (U z).1 (U z).2 ≤ logLik (path M) p.1 p.2 at hZ
  have hF : transformed M z.1 z.2 = logLik (path M) (U z).1 (U z).2 :=
    transformed_eq (path_pos hM) (hD z hz).1 ((by norm_num : (0 : ℝ) ≤ 1/2).trans hz.2.1)
  change (1/2 : ℝ) • transformed M (T p).1 (T p).2 +
    (1/2 : ℝ) • transformed M (T q).1 (T q).2 < transformed M z.1 z.2 at hlt
  rw [hpv, hqv, ← hEq,hF] at hlt
  simp only [smul_eq_mul] at hlt
  linarith

/-- In the written narrow bracket, exactly one outlier has both an
exponential and a positive-shape global winner. At that outlier the
maximizing set consists of those two points. -/
theorem narrow_crossing :
    ∃ M ∈ Icc (43/5 : ℝ) (431/50),
      let L := fun t (p : ℝ × ℝ) ↦ logLik (fun i : Fin 10 ↦ if i = 0 then t else 1) p.1 p.2
      let W := fun t ↦ {q ∈ jointDomain | IsMaxOn (L t) jointDomain q}
      let e := fun t : ℝ ↦ (10/(9+t),0)
      ∃ p : ℝ × ℝ, 0 < p.2 ∧ W M = {e M,p} ∧
        ∀ t ∈ Icc (43/5 : ℝ) (431/50), e t ∈ W t →
          (∃ q ∈ W t, 0 < q.2) → t = M := by
  obtain ⟨M,hM,huniq⟩ := narrow_crossing_exists
  obtain ⟨hMI,hE,hEM,p,hP,hη,hPM⟩ := hM
  refine ⟨M,hMI,p,hη,?_,?_⟩
  · ext q
    change (q ∈ jointDomain ∧ IsMaxOn _ jointDomain q) ↔ q ∈ {(pathRate M,0),p}
    rw [mem_insert_iff,mem_singleton_iff]
    constructor
    · rintro ⟨hq,hqm⟩
      rcases (show 0 ≤ q.2 from hq.2).eq_or_lt with he | hηq
      · apply Or.inl
        refine Prod.ext ?_ he.symm
        by_contra hne
        have hr : 0 ≤ M := path_pos hMI
        have hs : 0 < ∑ i, path M i := by rw [path_total]; positivity
        have hh := exponential_strict (by decide) hs hq.1
          (show q.1 ≠ exponentialRate (path M) by rwa [path_rate_eq])
        rw [path_rate_eq] at hh
        have h := hqm hE
        change logLik (path M) (pathRate M) 0 ≤ logLik (path M) q.1 q.2 at h
        exact hh.not_ge (he.symm ▸ h)
      · exact Or.inr (positive_maximum_unique hMI hq hP hηq hη hqm hPM)
    · rintro (rfl|rfl)
      · exact ⟨hE,hEM⟩
      · exact ⟨hP,hPM⟩
  · intro t ht h₀ h₁
    obtain ⟨q,hq,hηq⟩ := h₁
    exact huniq t ⟨ht,h₀.1,h₀.2,q,hq.1,hηq,hq.2⟩

open MeasureTheory

/-- Five positive occupied levels with any fixed zero count give an a.e.
singleton, and all nonconstant nonnegative samples have a finite exact
stationary-height comparison. The named exception has exactly two winners. -/
theorem all_free (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (Function.Injective x) →
      ∃! p, p ∈ jointDomain ∧ IsMaxOn (fun q : ℝ × ℝ ↦
        logLik (AE10ShiftedGompertz.sample w x k) q.1 q.2) jointDomain p) ∧
    (∀ x : Fin n → ℝ, (∀ i, 0 ≤ x i) →
      let y := AE10ShiftedGompertz.sample w x k
      ((∃ p ∈ jointDomain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik y q.1 q.2) jointDomain p) ↔
        ∃ i j, y i ≠ y j)) ∧
    (∀ {m : ℕ} (x : Fin m → ℝ), (∀ i, 0 ≤ x i) → (∃ i j, x i ≠ x j) →
      let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
      let e := (exponentialRate x,0)
      let C : Set (ℝ × ℝ) :=
        {q | q = e ∧ (m : ℝ) ≤ 2*survivalSum x e.1} ∪
        {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0 ∧ L e ≤ L q}
      C.Finite ∧ ∀ p, (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔
        p ∈ C ∧ IsMaxOn L C p) ∧
    (∃ M ∈ Icc (43/5 : ℝ) (431/50),
      let L := fun t (p : ℝ × ℝ) ↦ logLik (fun i : Fin 10 ↦ if i = 0 then t else 1) p.1 p.2
      let W := fun t ↦ {q ∈ jointDomain | IsMaxOn (L t) jointDomain q}
      let e := fun t : ℝ ↦ (10/(9+t),0)
      ∃ p : ℝ × ℝ, 0 < p.2 ∧ W M = {e M,p} ∧
        ∀ t ∈ Icc (43/5 : ℝ) (431/50), e t ∈ W t →
          (∃ q ∈ W t, 0 < q.2) → t = M) :=
  ⟨(AE10ShiftedGompertz.all_free hn w hw k).1,(AE10ShiftedGompertz.all_free hn w hw k).2.1,
    finite_stationary_comparison, narrow_crossing⟩

end

end UnivariateML.CX1ShiftedGompertz

end
