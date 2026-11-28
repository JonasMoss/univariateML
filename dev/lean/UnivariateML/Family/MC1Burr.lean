module

public import UnivariateML.Family.JoinsBurr
public import UnivariateML.Family.BPInverseBurr

import Mathlib.Tactic.Convert
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Real Filter
open scoped Topology

namespace UnivariateML.MC1Burr

noncomputable section

variable {n : ℕ}

local notation "avg" => BurrHeld.avg
local notation "sp" => BurrHeld.softplus
local notation "L" => BurrFree.likelihood
local notation "W" => BurrFree.weibullLik
local notation "P" => BurrFree.paretoValue

private theorem avg_pos (hn : 0 < n) {v : Fin n → ℝ} (hv : ∀ i, 0 < v i) :
    0 < avg v := by
  let : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  exact div_pos (Finset.sum_pos (fun i _ ↦ hv i) Finset.univ_nonempty) (by exact_mod_cast hn)

private theorem avg_add (f g : Fin n → ℝ) :
    avg (fun i ↦ f i + g i) = avg f + avg g := by
  simp [BurrHeld.avg, Finset.sum_add_distrib, add_div]

private theorem avg_sub (f g : Fin n → ℝ) :
    avg (fun i ↦ f i - g i) = avg f - avg g := by
  simp [BurrHeld.avg, Finset.sum_sub_distrib, sub_div]

private theorem avg_mul (a : ℝ) (f : Fin n → ℝ) :
    avg (fun i ↦ a * f i) = a * avg f := by
  simp [BurrHeld.avg, ← Finset.mul_sum, mul_div_assoc]

private theorem avg_div (f : Fin n → ℝ) (a : ℝ) :
    avg (fun i ↦ f i / a) = avg f / a := by
  simp only [div_eq_inv_mul, avg_mul]

private theorem avg_const (hn : 0 < n) (a : ℝ) : avg (fun _ : Fin n ↦ a) = a := by
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp [BurrHeld.avg, nsmul_eq_mul, hN]

private theorem avg_mono {f g : Fin n → ℝ} (h : ∀ i, f i ≤ g i) : avg f ≤ avg g :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ h i) (Nat.cast_nonneg n)

private theorem softplus_shift (t : ℝ) : sp (-t) = sp t - t := by
  unfold BurrHeld.softplus
  rw [exp_neg, show 1 + (exp t)⁻¹ = (1 + exp t) / exp t by
    field_simp; ring, log_div (by positivity) (exp_ne_zero t), log_exp]

private theorem log_cubic_upper {t : ℝ} (ht : 0 ≤ t) :
    log (1 + t) ≤ t - t^2 / 2 + t^3 / 3 := by
  let f := fun s : ℝ ↦ s - s^2 / 2 + s^3 / 3 - log (1 + s)
  have hd (s : ℝ) (hs : 0 ≤ s) : HasDerivAt f (s^3 / (1+s)) s := by
    have h := (((hasDerivAt_id s).sub (((hasDerivAt_id s).pow 2).div_const 2)).add
      (((hasDerivAt_id s).pow 3).div_const 3)).sub
      (((hasDerivAt_id s).const_add 1).log (show 1+s ≠ 0 by positivity))
    convert h using 1
    · rfl
    · norm_num [id]
      field_simp; ring
  have hc : ContinuousOn f (Ici 0) := fun s hs ↦ (hd s hs).continuousAt.continuousWithinAt
  have hm := monotoneOn_of_deriv_nonneg (convex_Ici (0 : ℝ)) hc (fun s hs ↦
    (hd s (interior_subset hs)).differentiableAt.differentiableWithinAt) (fun s hs ↦ by
      rw [(hd s (interior_subset hs)).deriv]
      have : 0 ≤ s := interior_subset hs
      positivity)
  have h := hm (show (0 : ℝ) ∈ Ici 0 from le_rfl) ht ht
  have h0 : f 0 = 0 := by norm_num [f]
  rw [h0] at h
  exact sub_nonneg.mp h

private theorem kernel_upper {k v : ℝ} (hk : 1 ≤ k) (hv : 0 ≤ v) :
    (k + 1) * log (1 + v/k) ≤ v + (v - v^2/2)/k + (v^3)/k^2 := by
  have hk' : 0 < k := zero_lt_one.trans_le hk
  refine (mul_le_mul_of_nonneg_left (log_cubic_upper (div_nonneg hv hk'.le))
    (by positivity : 0 ≤ k+1)).trans ?_
  field_simp
  nlinarith [mul_nonneg (sq_nonneg v) hk'.le,
    mul_nonneg (pow_nonneg hv 3) (sub_nonneg.mpr hk), pow_nonneg hv 3]

private theorem shifted_likelihood (hn : 0 < n) (y : Fin n → ℝ) {k : ℝ}
    (hk : 0 < k) (c b : ℝ) :
    L y (k,c,b - log k) = log c + avg (fun i ↦ c*y i+b -
      (k+1)*log (1 + exp (c*y i+b)/k)) := by
  have h (i : Fin n) :
      sp (-(c*y i+(b-log k))) + k*sp (c*y i+(b-log k)) =
        log k - (c*y i+b - (k+1)*log (1 + exp (c*y i+b)/k)) := by
    rw [softplus_shift]
    unfold BurrHeld.softplus
    rw [show c*y i+(b-log k) = c*y i+b-log k by ring, exp_sub, exp_log hk]
    ring
  unfold BurrFree.likelihood BurrHeld.firstLik
  dsimp only
  simp_rw [h]
  rw [avg_sub, avg_const hn]
  ring

private theorem slope_witness (hn : 0 < n) (y : Fin n → ℝ) {c b : ℝ} (hc : 0 < c)
    (hB : P y ≤ W y c b)
    (hW : ∀ t, W y c t ≤ W y c b)
    (hs : 2 < avg (fun i ↦ (exp (c*y i) / avg (fun j ↦ exp (c*y j)))^2)) :
    ∃ p ∈ BurrFree.domain, max (P y) (W y c b) ≤ L y p := by
  let A := avg (fun i ↦ exp (c*y i))
  let a := -log A
  let v : Fin n → ℝ := fun i ↦ exp (c*y i+a)
  have hA : 0 < A := avg_pos hn (fun _ ↦ exp_pos _)
  have hv (i : Fin n) : v i = exp (c*y i) / A := by
    simp [v, a, exp_add, exp_neg, exp_log hA, div_eq_mul_inv]
  have hmean : avg v = 1 := by
    have he : v = fun i ↦ A⁻¹ * exp (c*y i) := funext fun i ↦ by
      rw [hv, div_eq_inv_mul]
    rw [he, avg_mul]
    exact inv_mul_cancel₀ hA.ne'
  have he : W y c a = W y c b := le_antisymm (hW a) ((BurrFree.weibull_profile_value hn y c).2 b)
  let δ := avg (fun i ↦ v i ^ 2) / 2 - 1
  have hδ : 0 < δ := by
    change 0 < _ / 2 - 1
    simp_rw [hv]
    linarith
  let M := avg (fun i ↦ v i ^ 3)
  let k := max 1 (M / δ)
  have hk : 0 < k := zero_lt_one.trans_le (le_max_left _ _)
  have hMk : M ≤ k*δ := (div_le_iff₀ hδ).mp (le_max_right _ _)
  let K : Fin n → ℝ := fun i ↦ (k+1)*log (1+v i/k)
  have hupper : avg K ≤ avg v := by
    calc
      avg K ≤ avg (fun i ↦ v i + (v i - v i^2/2)/k + v i^3/k^2) :=
        avg_mono fun i ↦ kernel_upper (le_max_left _ _) (exp_pos _).le
      _ = avg v - δ/k + M/k^2 := by
        rw [avg_add, avg_add, avg_div, avg_sub, avg_div, avg_div, hmean]
        dsimp [δ, M]
        ring
      _ ≤ avg v := by
        have hm : M/k ≤ δ := (div_le_iff₀ hk).mpr (by simpa [mul_comm] using hMk)
        have hd : M/k^2 ≤ δ/k := by
          rw [pow_two, ← div_div]
          exact div_le_div_of_nonneg_right hm hk.le
        linarith
  refine ⟨(k,c,a-log k), ⟨hk,hc,mem_univ _⟩, ?_⟩
  rw [max_eq_right hB, ← he, shifted_likelihood hn y hk, BurrFree.weibullLik,
    avg_sub, avg_sub]
  exact add_le_add_right (sub_le_sub_left hupper _) _

private theorem proposal_witness (hn : 0 < n) (y : Fin n → ℝ) (B : ℝ)
    (h : ∃ c > 0, ∃ b,
      B < log (c / avg (fun i ↦ sp (c*y i+b))) - 1 - avg (fun i ↦ sp (-(c*y i+b)))) :
    ∃ p ∈ BurrFree.domain, B ≤ L y p := by
  obtain ⟨c,hc,b,hb⟩ := h
  let S := avg (fun i ↦ sp (c*y i+b))
  let U := avg (fun i ↦ sp (-(c*y i+b)))
  have hS : 0 < S := avg_pos hn fun _ ↦ log_pos (lt_add_of_pos_right _ (exp_pos _))
  refine ⟨(S⁻¹,c,b), ⟨inv_pos.mpr hS,hc,mem_univ _⟩, ?_⟩
  change B < log (c/S) - 1 - U at hb
  unfold BurrFree.likelihood BurrHeld.firstLik
  dsimp only
  rw [avg_add, avg_mul]
  change B ≤ log S⁻¹ + log c - (U + S⁻¹*S)
  rw [inv_mul_cancel₀ hS.ne', log_inv]
  rw [log_div hc.ne' hS.ne'] at hb
  linarith

private theorem physical_chart (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (j : Fin n) {k c : ℝ} (b : ℝ) (hc : 0 < c) :
    BurrHeld.logLik x k c (exp (log (x j) - b/c)) =
      L (BurrFree.logExcess x j) (k,c,b) - avg (fun i ↦ log (x i)) := by
  rw [BurrHeld.logLik_eq_first hn hx (exp_pos _)]
  unfold BurrFree.likelihood BurrHeld.firstLik
  dsimp only
  have he (i : Fin n) : c * log (x i) + -(c * log (exp (log (x j) - b/c))) =
      c * BurrFree.logExcess x j i + b := by
    unfold BurrFree.logExcess
    rw [log_exp]
    field_simp; ring
  simp_rw [he]

private theorem total_mean (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (k c : ℝ) {s : ℝ} (hs : 0 < s) :
    Transfer.Burr.logLik x c k s = n * BurrHeld.logLik x k c s := by
  have h (i : Fin n) :
      Transfer.Burr.logDensity c k s (x i) = BurrHeld.logDensity k c s (x i) := by
    unfold Transfer.Burr.logDensity BurrHeld.logDensity BurrHeld.softplus
    rw [rpow_def_of_pos (div_pos (hx i) hs), log_div (hx i).ne' hs.ne',
      log_div hs.ne' (hx i).ne']
    ring_nf
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  unfold Transfer.Burr.logLik BurrHeld.logLik BurrHeld.avg
  simp_rw [h]
  field_simp

private theorem inverse_scale_value (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ BurrFree.physicalDomain) :
    ShapeFacesInverseBurr.logLik (Transfer.reciprocal x) p.1 p.2.1 p.2.2⁻¹ =
      n * BurrHeld.logLik x p.1 p.2.1 p.2.2 + 2 * ∑ i, log (x i) := by
  have he : Transfer.reciprocal (Transfer.reciprocal x) = x := by
    funext i
    simp [Transfer.reciprocal]
  rw [ShapeFacesInverseBurr.logLik_reciprocal (x := Transfer.reciprocal x)
    (fun i ↦ inv_pos.mpr (hx i)) _ _
    (inv_pos.mpr hp.2.2), he, inv_inv, total_mean hn hx _ _ hp.2.2]
  simp only [Transfer.reciprocalJac, Transfer.reciprocal, log_inv]
  rw [Finset.mul_sum]
  congr 1
  exact Finset.sum_congr rfl (fun i _ ↦ by ring)

local notation "dom" => BurrFree.physicalDomain
local notation "chartDom" => BurrFree.domain
local notation "excess" => BurrFree.logExcess

/-- All-free Burr attainment compares finite points with both optimized
faces. The inward Weibull and profiled finite proposal tests each imply
attainment on nonconstant positive data. -/
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2
    let Attains := ∃ p ∈ dom, IsMaxOn F dom p
    ((∀ i j, x i = x j) → ¬ Attains) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x j ≤ x i) ∧
      let y := excess x j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        (Attains ↔ ∃ p ∈ dom, B - avg (fun i ↦ log (x i)) ≤ F p) ∧
        (P y ≤ W y cW bW →
          2 < avg (fun i ↦ (exp (cW*y i) / avg (fun j ↦ exp (cW*y j)))^2) → Attains) ∧
        ((∃ c > 0, ∃ b, B < log (c / avg (fun i ↦ sp (c*y i+b))) -
          1 - avg (fun i ↦ sp (-(c*y i+b)))) → Attains)) := by
  intro F Attains
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0,hn⟩, Finset.mem_univ _⟩
  have hj' i : x j ≤ x i := hj i (Finset.mem_univ _)
  refine ⟨?_, fun hne ↦ ?_⟩
  · intro h hA
    obtain ⟨⟨i,k,hik⟩, _⟩ := (JoinsBurr.all_free_criterion hx j hj').mp hA
    exact hik (h i k)
  · obtain ⟨c,hc,b,hW,hiff,_⟩ := BurrFree.physical_criterion_and_escape hn hx hne hj'
    have lift : (∃ p ∈ chartDom, max (P (excess x j)) (W (excess x j) c b) ≤
        L (excess x j) p) → Attains := by
      rintro ⟨⟨k,d,t⟩,⟨hk,hd,_⟩,h⟩
      apply hiff.mpr
      refine ⟨(k,d,exp (log (x j)-t/d)), ⟨hk,hd,exp_pos _⟩, ?_⟩
      change _ ≤ BurrHeld.logLik x k d (exp (log (x j)-t/d))
      rw [physical_chart hn hx j t hd]
      exact sub_le_sub_right h _
    refine ⟨j,hj',c,hc,b,hW,hiff, ?_, ?_⟩
    · exact fun hB hs ↦ lift (slope_witness hn _ hc hB (hW c hc) hs)
    · exact fun h ↦ lift (proposal_witness hn _ _ h)

/-- The same attainment comparison and two sufficient tests for inverse
Burr, evaluated in the reciprocal log-data chart. -/
theorem inverse_all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x p.1 p.2.1 p.2.2
    let Attains := ∃ p ∈ dom, IsMaxOn F dom p
    ((∀ i j, x i = x j) → ¬ Attains) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x i ≤ x j) ∧
      let y := excess (Transfer.reciprocal x) j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        (Attains ↔ ∃ p ∈ dom, n * B - ∑ i, log (x i) ≤ F p) ∧
        (P y ≤ W y cW bW →
          2 < avg (fun i ↦ (exp (cW*y i) / avg (fun j ↦ exp (cW*y j)))^2) → Attains) ∧
        ((∃ c > 0, ∃ b, B < log (c / avg (fun i ↦ sp (c*y i+b))) -
          1 - avg (fun i ↦ sp (-(c*y i+b)))) → Attains)) := by
  intro F Attains
  obtain ⟨hconst,hvar⟩ := BPInverseBurr.inverse_all_free_failure hn hx
  refine ⟨fun he ⟨_,_,hm⟩ ↦ hconst he hm.bddAbove, fun hne ↦ ?_⟩
  obtain ⟨j,hj,c,hc,b,hW,hiff,_⟩ := hvar hne
  let z := Transfer.reciprocal x
  have hz i : 0 < z i := inv_pos.mpr (hx i)
  have hz' : Transfer.reciprocal z = x := by funext i; simp [z, Transfer.reciprocal]
  have hJ : (n : ℝ) * avg (fun i ↦ log (z i)) = -(∑ i, log (x i)) := by
    rw [BurrHeld.avg, mul_div_cancel₀ _ (by exact_mod_cast hn.ne')]
    simp [z, Transfer.reciprocal, Finset.sum_neg_distrib]
  have hsum : ∑ i, log (z i) = -(∑ i, log (x i)) := by
    simp [z, Transfer.reciprocal, Finset.sum_neg_distrib]
  have lift : (∃ p ∈ chartDom, max (P (excess z j)) (W (excess z j) c b) ≤
      L (excess z j) p) → Attains := by
    rintro ⟨⟨k,d,t⟩,⟨hk,hd,_⟩,h⟩
    apply hiff.mpr
    let s := exp (log (z j)-t/d)
    have hs : (k,d,s) ∈ dom := ⟨hk,hd,exp_pos _⟩
    refine ⟨(k,d,s⁻¹), ⟨hk,hd,inv_pos.mpr (exp_pos _)⟩, ?_⟩
    have he := inverse_scale_value hn hz hs
    rw [hz', hsum] at he
    change F (k,d,s⁻¹) = _ at he
    change n * max (P (excess z j)) (W (excess z j) c b) - ∑ i, log (x i) ≤ F (k,d,s⁻¹)
    rw [he]
    change _ ≤ n * BurrHeld.logLik z k d (exp (log (z j)-t/d)) + _
    rw [physical_chart hn hz j t hd, mul_sub, hJ]
    have hh := mul_le_mul_of_nonneg_left h (Nat.cast_nonneg (α := ℝ) n)
    linarith
  refine ⟨j,hj,c,hc,b,hW,hiff, ?_, ?_⟩
  · exact fun hB hs ↦ lift (slope_witness hn _ hc hB (hW c hc) hs)
  · exact fun h ↦ lift (proposal_witness hn _ _ h)

private theorem transfer_strict_face (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (V : ℝ) :
    let F := fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2
    let G := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik (Transfer.reciprocal x)
      p.1 p.2.1 p.2.2
    let J := ∑ i, log (x i)
    (IsLUB (G '' dom) (n * V + J) ∧ ∀ p ∈ dom, G p < n * V + J) →
      IsLUB (F '' dom) (V - avg (fun i ↦ log (x i))) ∧
      ∀ p ∈ dom, F p < V - avg (fun i ↦ log (x i)) := by
  intro F G J hs
  let invScale := ShapeFacesInverseBurr.reciprocateScale
  have hmem {p : ℝ × ℝ × ℝ} (hp : p ∈ dom) : invScale p ∈ dom :=
    ⟨hp.1, hp.2.1, inv_pos.mpr hp.2.2⟩
  have hinv (p : ℝ × ℝ × ℝ) : invScale (invScale p) = p := by
    rcases p with ⟨k,c,s⟩
    simp [invScale, ShapeFacesInverseBurr.reciprocateScale]
  have hG (p : ℝ × ℝ × ℝ) (hp : p ∈ dom) : G (invScale p) = n * F p + 2 * J :=
    inverse_scale_value hn hx hp
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hJ : (n : ℝ) * avg (fun i ↦ log (x i)) = J := mul_div_cancel₀ _ hN.ne'
  have hlt (p : ℝ × ℝ × ℝ) (hp : p ∈ dom) : F p < V - avg (fun i ↦ log (x i)) := by
    have h := hs.2 _ (hmem hp)
    rw [hG _ hp] at h
    apply lt_of_mul_lt_mul_left _ hN.le
    rw [mul_sub,hJ]
    linarith
  refine ⟨⟨?_, ?_⟩, hlt⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hlt p hp).le
  · intro M hM
    have hu : n * M + 2 * J ∈ upperBounds (G '' dom) := by
      rintro _ ⟨p,hp,rfl⟩
      have hh := hG (invScale p) (hmem hp)
      rw [hinv] at hh
      rw [hh]
      exact add_le_add_left (mul_le_mul_of_nonneg_left
        (hM (mem_image_of_mem F (hmem hp))) hN.le) _
    have hh := hs.1.2 hu
    apply le_of_mul_le_mul_left _ hN
    rw [mul_sub,hJ]
    linarith

/-- Constant Burr data have unbounded likelihood. Nonattainment on
nonconstant data occurs at the larger optimized face. The finite
convex-order test and the entropy cutoff with signed seam and dual cover
each certify a strictly dominant face. -/
theorem all_free_failure (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2
    let J := avg (fun i ↦ log (x i))
    let StrictFace := fun V ↦ IsLUB (F '' dom) (V-J) ∧ ∀ p ∈ dom, F p < V-J
    ((∀ i j, x i = x j) → ¬ BddAbove (F '' dom)) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x j ≤ x i) ∧
      let y := excess x j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        ((¬ ∃ p ∈ dom, IsMaxOn F dom p) ↔ (∀ p ∈ dom, F p < B-J)) ∧
        ((¬ ∃ p ∈ dom, IsMaxOn F dom p) → StrictFace B) ∧
        (BPInverseBurr.FiniteNormalizedOrder y BPInverseBurr.powerReference →
          W y cW bW < P y ∧ StrictFace (P y)) ∧
        (∀ h > 0, P y < W y cW bW → BPInverseBurr.SourceSignedSeam y cW bW h →
          BPInverseBurr.DualCover y (BPInverseBurr.zeroCutoff y) (1/h) (W y cW bW) →
          StrictFace (W y cW bW))) := by
  intro F J StrictFace
  refine ⟨?_, ?_⟩
  · intro he
    let j : Fin n := ⟨0,hn⟩
    change ¬ BddAbove ((fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2) '' dom)
    rw [show x = fun _ ↦ x j from funext fun i ↦ he i j]
    exact BurrFree.constant_unbounded hn (hx j)
  · intro hne
    let z := Transfer.reciprocal x
    have hz i : 0 < z i := inv_pos.mpr (hx i)
    have hzz : Transfer.reciprocal z = x := by funext i; simp [z,Transfer.reciprocal]
    have hzsum : ∑ i, log (z i) = -(∑ i, log (x i)) := by
      simp [z, Transfer.reciprocal, Finset.sum_neg_distrib]
    have hzne : ∃ i j, z i ≠ z j := by
      obtain ⟨i,j,h⟩ := hne
      exact ⟨i,j,fun he ↦ h (inv_injective he)⟩
    have h := (BPInverseBurr.inverse_all_free_failure hn hz).2 hzne
    dsimp only at h
    rw [hzz, hzsum] at h
    obtain ⟨j,hj,c,hc,b,hW,_,_,hP,hS,_⟩ := h
    have hmin i : x j ≤ x i := (inv_le_inv₀ (hx i) (hx j)).mp (hj i)
    obtain ⟨d,hd,a,hWa,hiff,_⟩ := BurrFree.physical_criterion_and_escape hn hx hne hmin
    have hEq : W (excess x j) d a = W (excess x j) c b :=
      le_antisymm (hW d hd a) (hWa c hc b)
    rw [hEq] at hiff
    refine ⟨j,hmin,c,hc,b,hW, ?_, ?_, ?_, ?_⟩
    · rw [hiff]
      push Not
      rfl
    · intro hno
      obtain ⟨e,he,t,hWt,hfail⟩ := (JoinsBurr.all_free_failure hx j hmin).2 hne
      have hV : W (excess x j) e t = W (excess x j) c b :=
        le_antisymm (hW e he t) (hWt c hc b)
      simpa only [StrictFace, J, F, hV] using hfail hno
    · intro ho
      obtain ⟨hw,hp⟩ := hP ho
      rw [sub_neg_eq_add] at hp
      exact ⟨hw,transfer_strict_face hn hx _ hp⟩
    · intro h hh hw hs hd
      have hp := hS h hh hw hs hd
      rw [sub_neg_eq_add] at hp
      exact transfer_strict_face hn hx _ hp

end

end UnivariateML.MC1Burr

end
