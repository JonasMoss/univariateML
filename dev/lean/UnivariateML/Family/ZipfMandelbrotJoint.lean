module

public import UnivariateML.Family.ZipfMandelbrotCompact
import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact attainment test for the two free Zipf–Mandelbrot shapes

Normalize at the first rank for nonnegative powers and at the last rank for
nonpositive powers. An admissible pair dominating all limiting likelihoods
exists exactly when a finite maximum exists.

## Deviations

Apply `profile_iff` at the sample maximum for a free endpoint.
The test over real numbers does not assert uniqueness or certify a solver.
-/

@[expose] public section

open Real Set Filter Topology

namespace UnivariateML.ZipfMandelbrot.Compact

noncomputable section

variable {n r : ℕ}

theorem increasing {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) {i j : ℕ} (h : i < j) :
    slopeLog i t < slopeLog j t := by
  rcases ht.1.eq_or_lt with h₀ | h₀
  · subst t
    simp only [slope_zero]
    exact_mod_cast h
  rw [slope_eq h₀.ne',slope_eq h₀.ne']
  exact div_lt_div_of_pos_right (log_lt_log (by positivity) (by gcongr)) h₀

def ratio (i j : ℕ) (p : Box) := p.2.2 ^ (slopeLog j p.1 - slopeLog i p.1)

theorem ratio_cont {i j : ℕ} (h : i ≤ j) : ContinuousOn (ratio i j) cube := by
  rcases h.eq_or_lt with h | h
  · subst j
    unfold ratio
    simp only [sub_self, Real.rpow_zero]
    exact continuousOn_const
  intro p hp
  have ht : 0 ≤ p.1 := hp.1.1
  have hc (l : ℕ) : ContinuousAt (fun q : Box ↦ slopeLog l q.1) p :=
    (slope_cont (t := p.1) (a := l) (by positivity)).comp
      (f := Prod.fst) continuousAt_fst
  have hu : ContinuousAt (fun q : Box ↦ q.2.2) p := by fun_prop
  exact (hu.rpow
    ((hc j).sub (hc i)) (Or.inr (sub_pos.mpr (increasing hp.1 h)))).continuousWithinAt

def scaled (b : Bool) (r : ℕ) (p : Box) : ℕ → ℝ
  | 0 => if b then 1 else p.2.1 * ratio 0 (r - 1) p
  | i + 1 => if b then p.2.1 * ratio 0 i p else ratio i (r - 1) p

def total (b : Bool) (r : ℕ) (p : Box) := ∑ i ∈ Finset.range (r + 1), scaled b r p i

def extended (b : Bool) (x : Fin n → Fin (r + 1)) (p : Box) : ℝ :=
  ∏ i, scaled b r p (x i).val / total b r p

theorem scaled_cont (b : Bool) {k : ℕ} (hk : k ≤ r) :
    ContinuousOn (fun p ↦ scaled b r p k) cube := by
  have hw : ContinuousOn (fun p : Box ↦ p.2.1) cube := by fun_prop
  cases k with
  | zero =>
    cases b
    · exact hw.mul (ratio_cont (Nat.zero_le _))
    · exact continuousOn_const
  | succ i =>
    cases b
    · exact ratio_cont (by omega : i ≤ r - 1)
    · exact hw.mul (ratio_cont (Nat.zero_le _))

theorem total_pos (hr : 0 < r) (b : Bool) {p : Box} (hp : p ∈ cube) :
    0 < total b r p := by
  have hw : 0 ≤ p.2.1 := hp.2.1.1
  have hu : 0 ≤ p.2.2 := hp.2.2.1
  refine Finset.sum_pos' (fun k _ ↦ ?_) ?_
  · cases k <;> cases b <;> simp only [scaled,ratio,ite_true,Bool.false_eq_true,ite_false]
      <;> positivity
  · cases b
    · refine ⟨r,Finset.mem_range.mpr (Nat.lt_succ_self _),?_⟩
      cases r with
      | zero => omega
      | succ r => simp [scaled,ratio]
    · exact ⟨0,Finset.mem_range.mpr (Nat.succ_pos _),zero_lt_one⟩

theorem extended_cont (hr : 0 < r) (b : Bool) (x : Fin n → Fin (r + 1)) :
    ContinuousOn (extended b x) cube := by
  have hc : ContinuousOn (total b r) cube :=
    continuousOn_finsetSum _ fun i hi ↦ scaled_cont b (Nat.le_of_lt_succ (Finset.mem_range.mp hi))
  exact continuousOn_finsetProd _ fun i _ ↦
    (scaled_cont b (Nat.le_of_lt_succ (x i).isLt)).div hc (fun _ h ↦ (total_pos hr b h).ne')

def power (b : Bool) (s : ℝ) := if b then s else -s

def anchor (b : Bool) (r : ℕ) := if b then 1 else (r - 1) + 1 + 1

variable {t v : ℝ}

private theorem logs (ht : t ∈ Ioo (0 : ℝ) 1) (hv : v + 2 = t⁻¹) (i : ℕ) :
    log (((i + 1 + 1 : ℕ) : ℝ) + v) = log (v + 2) + t * slopeLog i t := by
  have ht' := ht.1
  rw [slope_eq ht'.ne',mul_div_cancel₀ _ ht'.ne',hv,← log_mul (by positivity) (by positivity)]
  congr 1
  push_cast
  rw [← hv]
  have hm : (v + 2)*t = 1 := by rw [hv,inv_mul_cancel₀ ht'.ne']
  linear_combination - (i : ℝ) * hm

private theorem first (ht : t ∈ Ioo (0 : ℝ) 1) (hv : v + 2 = t⁻¹) :
    log (((1 : ℕ) : ℝ) + v) = log (v + 2) + log (1-t) := by
  have ht' := ht.1
  rw [hv,← log_mul (by positivity) (sub_pos.mpr ht.2).ne']
  congr 1
  push_cast
  rw [← hv]
  have hm : (v + 2)*t = 1 := by rw [hv,inv_mul_cancel₀ ht'.ne']
  linear_combination hm

private theorem scaled_eq (ht : t ∈ Ioo (0 : ℝ) 1) (hv : v + 2 = t⁻¹) (b : Bool)
    (s : ℝ) (k : ℕ) :
    scaled b r (triple t s) k = weight (power b s) v (k + 1) /
      weight (power b s) v (anchor b r) := by
  have hn : slopeLog ((0 : ℕ) : ℝ) t = 0 := by simp [slope_eq ht.1.ne']
  cases k <;> cases b <;>
    simp only [weight,scaled,power,anchor,ite_true,Bool.false_eq_true,ite_false,ratio,triple,
      Real.rpow_def_of_pos (sub_pos.mpr ht.2),Real.rpow_def_of_pos (exp_pos _),
      log_exp,← exp_add,← exp_sub,logs ht hv,first ht hv,hn]
  all_goals try rw [← exp_zero]
  all_goals congr 1
  all_goals ring

theorem extended_eq (ht : t ∈ Ioo (0 : ℝ) 1) (hv : v + 2 = t⁻¹) (b : Bool)
    (s : ℝ) (x : Fin n → Fin (r + 1)) :
    extended b x (triple t s) = likelihood (power b s) v (ranks x) (r + 1) := by
  have h : total b r (triple t s) =
      partition (power b s) v (r + 1) / weight (power b s) v (anchor b r) := by
    simp only [total,partition,scaled_eq ht hv,Finset.sum_div]
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  rw [h,scaled_eq ht hv,mass,ranks,ite_eq_left ⟨Nat.succ_pos _,(x i).isLt⟩,
    div_div_div_cancel_right₀ (show weight (power b s) v (anchor b r) ≠ 0 from (exp_pos _).ne')]

def domain := {q : ℝ × ℝ | -1 < q.2}

private theorem represent (x : Fin n → Fin (r + 1)) (b : Bool)
    {p : Box} (hp : p ∈ core) :
    ∃ q ∈ domain, extended b x p = likelihood q.1 q.2 (ranks x) (r + 1) := by
  obtain ⟨t,ht,s,_,rfl⟩ := hp
  refine ⟨(power b s,t⁻¹ - 2),?_,extended_eq ht (sub_add_cancel _ _) b s x⟩
  change -1 < t⁻¹ - 2
  linarith [one_lt_inv₀ ht.1 |>.mpr ht.2]

private theorem cover (x : Fin n → Fin (r + 1)) {q : ℝ × ℝ} (hq : q ∈ domain) :
    ∃ b, ∃ p ∈ core, extended b x p = likelihood q.1 q.2 (ranks x) (r + 1) := by
  change -1 < q.2 at hq
  let t := (q.2 + 2)⁻¹
  have ht : t ∈ Ioo (0 : ℝ) 1 :=
    ⟨inv_pos.mpr (by linarith), inv_lt_one_of_one_lt₀ (by linarith)⟩
  have hv : q.2 + 2 = t⁻¹ := (inv_inv _).symm
  rcases le_total 0 q.1 with h | h
  · exact ⟨true,_,⟨t,ht,q.1,h,rfl⟩,extended_eq ht hv true q.1 x⟩
  · refine ⟨false,_,⟨t,ht,-q.1,neg_nonneg.mpr h,rfl⟩,?_⟩
    simpa [power] using extended_eq ht hv false (-q.1) x

/-- Compare a finite witness with four one-dimensional boundary families
for each of the two signs of the power. -/
theorem attained_iff (hr : 0 < r) (x : Fin n → Fin (r + 1)) :
    (∃ q, FixedEndpointFit domain (ranks x) (r + 1) q) ↔
      ∃ q ∈ domain, ∀ b, ∀ p ∈ faces, extended b x p ≤ likelihood q.1 q.2 (ranks x) (r + 1) := by
  let L (q : ℝ × ℝ) := likelihood q.1 q.2 (ranks x) (r + 1)
  constructor
  · rintro ⟨q,hq,hm⟩
    refine ⟨q,hq,fun b p hp ↦ ?_⟩
    have hcl : p ∈ closure core := by rw [closure_eq]; exact Or.inr hp
    have := mem_closure_iff_nhdsWithin_neBot.mp hcl
    apply le_of_tendsto ((extended_cont hr b x p hp.1).mono (subset_closure.trans core_sub))
    filter_upwards [self_mem_nhdsWithin] with w hw
    obtain ⟨u,hu,he⟩ := represent x b hw
    exact he.le.trans (hm u hu)
  · rintro ⟨q,hq,hb⟩
    have hc : (closure core).Nonempty := by
      obtain ⟨b,p,hp,_⟩ := cover x hq
      exact ⟨p,subset_closure hp⟩
    have best (b : Bool) : ∃ w ∈ domain, ∀ p ∈ core, extended b x p ≤ L w := by
      obtain ⟨p,hp,hm⟩ := compact.exists_isMaxOn hc ((extended_cont hr b x).mono core_sub)
      rw [closure_eq] at hp
      rcases hp with hp | hp
      · obtain ⟨w,hw,he⟩ := represent x b hp
        exact ⟨w,hw,fun _ hy ↦ (hm (subset_closure hy)).trans he.le⟩
      · exact ⟨q,hq,fun _ hy ↦ (hm (subset_closure hy)).trans (hb b p hp)⟩
    obtain ⟨a,ha,ma⟩ := best true
    obtain ⟨c,hc,mc⟩ := best false
    obtain ⟨d,hd,ha',hc'⟩ : ∃ d ∈ domain, L a ≤ L d ∧ L c ≤ L d := by
      rcases le_total (L a) (L c) with h | h
      · exact ⟨c,hc,h,le_rfl⟩
      · exact ⟨a,ha,le_rfl,h⟩
    refine ⟨d,hd,fun u hu ↦ ?_⟩
    obtain ⟨b,p,hp,he⟩ := cover x hu
    rw [← he]
    cases b
    · exact (mc p hp).trans hc'
    · exact (ma p hp).trans ha'

end
end UnivariateML.ZipfMandelbrot.Compact
end
