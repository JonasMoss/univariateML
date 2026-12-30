module

public import UnivariateML.Family.ZipfMandelbrot
public import UnivariateML.Generic.ExpFamily
import Mathlib.Analysis.Normed.Affine.AddTorsorBases
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite Zipf–Mandelbrot with a known shift

Rank `i.val + 1` is represented by `i : Fin (r + 1)`. A finite exponent
maximizes the actual product likelihood precisely when there is at least
one observation above the first rank and at least one below the last rank.
Those observations may coincide. When the criterion fails no finite exponent
attains the supremum.

## Deviations

The criterion requires at least two available ranks. With only one rank
all exponents and shifts have the same probability one.
-/

@[expose] public section

open Set Real RealInnerProductSpace

namespace UnivariateML.ZipfMandelbrot

noncomputable section

variable {r n : ℕ} {v : ℝ}

def score (v : ℝ) (k : Fin (r + 1)) : ℝ :=
  -log (((k.val + 1 : ℕ) : ℝ) + v)

def ranks (x : Fin n → Fin (r + 1)) (i : Fin n) : ℕ := (x i).val + 1

def average (v : ℝ) (x : Fin n → Fin (r + 1)) : ℝ :=
  (∑ i, score v (x i)) / n

def exponentObjective (v : ℝ) (x : Fin n → Fin (r + 1)) : ℝ → ℝ :=
  ExpFamily.logLik (score (r := r) v) (fun _ ↦ 1) (average v x)

def exponentFit (v : ℝ) (x : Fin n → Fin (r + 1)) (s : ℝ) : Prop :=
  IsMaxOn (fun t ↦ likelihood t v (ranks x) (r + 1)) univ s

theorem score_strictAnti (hv : -1 < v) : StrictAnti (score (r := r) v) := by
  intro a b hab
  have ha : (1 : ℝ) ≤ ((a.val + 1 : ℕ) : ℝ) := by exact_mod_cast Nat.succ_pos _
  have hab' : ((a.val + 1 : ℕ) : ℝ) < ((b.val + 1 : ℕ) : ℝ) := by
    exact_mod_cast Nat.succ_lt_succ hab
  exact neg_lt_neg (Real.log_lt_log (by linarith) (add_lt_add_left hab' v))

theorem weight_score (s v : ℝ) (k : Fin (r + 1)) :
    weight s v (k.val + 1) = exp (s * score v k) := by
  rw [weight, score, mul_neg, neg_mul]

theorem sum_weight (s v : ℝ) (r : ℕ) :
    (∑ k : Fin (r + 1), weight s v (k.val + 1)) = partition s v (r + 1) :=
  (Fin.sum_univ_eq_sum_range (fun k ↦ weight s v (k + 1)) (r + 1))

theorem mass_pos (s v : ℝ) (k : Fin (r + 1)) :
    0 < mass s v (r + 1) (k.val + 1) := by
  rw [mass, ite_eq_left ⟨Nat.succ_pos _, k.isLt⟩]
  exact div_pos (exp_pos _) (partition_pos s v (Nat.succ_pos _))

theorem exponent_logLikelihood (hn : 0 < n) (s v : ℝ) (x : Fin n → Fin (r + 1)) :
    log (likelihood s v (ranks x) (r + 1)) = n * exponentObjective v x s := by
  have hw (k : Fin (r + 1)) :
      log (mass s v (r + 1) (k.val + 1)) =
        s * score v k - log (partition s v (r + 1)) := by
    rw [mass, ite_eq_left ⟨Nat.succ_pos _, k.isLt⟩, weight_score,
      log_div (exp_pos _).ne' (partition_pos s v (Nat.succ_pos _)).ne', log_exp]
  have hp : ExpFamily.logPartition (score (r := r) v) (fun _ ↦ 1) s =
      log (partition s v (r + 1)) := by
    rw [ExpFamily.logPartition, ← sum_weight]
    congr 1
    refine Finset.sum_congr rfl (fun k _ ↦ ?_)
    rw [one_mul, weight_score, RCLike.inner_apply, conj_trivial, mul_comm]
  unfold likelihood ranks
  rw [log_prod (fun i _ ↦ (mass_pos s v (x i)).ne'),
    exponentObjective, ExpFamily.logLik, hp]
  simp only [hw, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, RCLike.inner_apply, conj_trivial, average]
  have hn' : (n : ℝ) ≠ 0 := by positivity
  field_simp

theorem exponentFit_iff (hn : 0 < n) (v : ℝ) (x : Fin n → Fin (r + 1)) (s : ℝ) :
    exponentFit v x s ↔ IsMaxOn (exponentObjective v x) univ s := by
  have hp (t : ℝ) : 0 < likelihood t v (ranks x) (r + 1) :=
    Finset.prod_pos fun i _ ↦ mass_pos t v (x i)
  have he (t : ℝ) : likelihood t v (ranks x) (r + 1) ≤ likelihood s v (ranks x) (r + 1) ↔
      exponentObjective v x t ≤ exponentObjective v x s := by
    rw [← Real.log_le_log_iff (hp t) (hp s), exponent_logLikelihood hn,
      exponent_logLikelihood hn, mul_le_mul_iff_right₀ (by positivity : (0 : ℝ) < n)]
  exact ⟨fun h t ht ↦ (he t).mp (h ht), fun h t ht ↦ (he t).mpr (h ht)⟩

private theorem hull (hv : -1 < v) :
    convexHull ℝ (range (score (r := r) v)) =
      Icc (score v (Fin.last r)) (score v (0 : Fin (r + 1))) := by
  have h := (score_strictAnti (r := r) hv).antitone
  apply Subset.antisymm
  · apply convexHull_min _ (convex_Icc _ _)
    rintro _ ⟨k, rfl⟩
    exact ⟨h (Fin.le_last k), h (Fin.zero_le k)⟩
  · apply Icc_subset_segment.trans
    rw [← convexHull_pair]
    apply convexHull_mono
    exact insert_subset (mem_range_self _) (singleton_subset_iff.mpr (mem_range_self _))

private theorem span_top (hr : 0 < r) (hv : -1 < v) :
    affineSpan ℝ (range (score (r := r) v)) = ⊤ := by
  apply affineSpan_eq_top_of_nonempty_interior
  rw [hull hv, interior_Icc]
  exact nonempty_Ioo.mpr (score_strictAnti hv (show (0 : Fin (r + 1)) < Fin.last r from hr))

private theorem interior_eq (hr : 0 < r) (hv : -1 < v) :
    intrinsicInterior ℝ (convexHull ℝ (range (score (r := r) v))) =
      Ioo (score v (Fin.last r)) (score v (0 : Fin (r + 1))) := by
  let S := convexHull ℝ (range (score (r := r) v))
  have hopen : IsOpen (↑(affineSpan ℝ S) : Set ℝ) := by
    rw [show affineSpan ℝ S = ⊤ from (affineSpan_convexHull _).trans (span_top hr hv)]
    exact isOpen_univ
  have he : intrinsicInterior ℝ S = interior S := by
    refine Subset.antisymm (interior_maximal intrinsicInterior_subset ?_)
      interior_subset_intrinsicInterior
    exact hopen.isOpenMap_subtype_val _ isOpen_interior
  rw [he, show S = _ from hull (r := r) hv, interior_Icc]

def mixed (x : Fin n → Fin (r + 1)) : Prop :=
  (∃ i, x i < Fin.last r) ∧ (∃ i, 0 < x i)

private theorem average_mem (hn : 0 < n) (hv : -1 < v) (x : Fin n → Fin (r + 1)) :
    average v x ∈ Ioo (score v (Fin.last r)) (score v (0 : Fin (r + 1))) ↔ mixed x := by
  have h := score_strictAnti (r := r) hv
  have hn' : 0 < (n : ℝ) := by positivity
  rw [average, mem_Ioo, lt_div_iff₀ hn', div_lt_iff₀ hn']
  have hs (k : Fin (r + 1)) : score v k * n = ∑ _ : Fin n, score v k := by
    simp [mul_comm]
  rw [hs, hs]
  constructor
  · rintro ⟨hlo, hhi⟩
    constructor
    · by_contra! he
      exact hlo.not_ge (Finset.sum_le_sum fun i _ ↦ h.antitone (he i))
    · by_contra! he
      exact hhi.not_ge (Finset.sum_le_sum fun i _ ↦ h.antitone (he i))
  · rintro ⟨⟨i, hi⟩, ⟨j, hj⟩⟩
    exact ⟨Finset.sum_lt_sum (fun k _ ↦ h.antitone (Fin.le_last (x k)))
      ⟨i, Finset.mem_univ i, h hi⟩,
      Finset.sum_lt_sum (fun k _ ↦ h.antitone (Fin.zero_le (x k)))
        ⟨j, Finset.mem_univ j, h hj⟩⟩

/-- No finite maximum at either extreme sample. -/
theorem exponent_exists_iff (hr : 0 < r) (hn : 0 < n) (hv : -1 < v)
    (x : Fin n → Fin (r + 1)) : (∃ s, exponentFit v x s) ↔ mixed x := by
  simp_rw [exponentFit_iff hn, exponentObjective]
  rw [ExpFamily.mle_exists_iff _ (fun _ ↦ zero_lt_one), interior_eq hr hv,
    average_mem hn hv]

/-- A finite maximum is always unique when two ranks are available. -/
theorem exponent_existsUnique_iff (hr : 0 < r) (hn : 0 < n) (hv : -1 < v)
    (x : Fin n → Fin (r + 1)) : (∃! s, exponentFit v x s) ↔ mixed x := by
  have he : exponentFit v x = fun s ↦ IsMaxOn (exponentObjective v x) univ s :=
    funext fun s ↦ propext (exponentFit_iff hn v x s)
  rw [he, exponentObjective, ExpFamily.mle_existsUnique_iff _ (fun _ ↦ zero_lt_one)
    (span_top hr hv), interior_eq hr hv, average_mem hn hv]

theorem singleton_flat (s v : ℝ) (x : Fin n → Fin 1) :
    likelihood s v (ranks (r := 0) x) 1 = 1 := by
  have h : mass s v 1 1 = 1 := by
    simpa using normalized s v (m := 1) (by decide)
  apply Finset.prod_eq_one
  intro i _
  have he : (x i).val = 0 := by omega
  simpa [ranks, he] using h

end

end UnivariateML.ZipfMandelbrot
