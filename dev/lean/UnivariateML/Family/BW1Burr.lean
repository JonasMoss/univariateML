module

public import UnivariateML.Family.BurrFree
public import Mathlib.Analysis.SpecialFunctions.BinaryEntropy
public import UnivariateML.Generic.BW1Crossing
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false
set_option linter.style.longLine false

@[expose] public section

open Real Set

namespace UnivariateML.BW1Burr

noncomputable section

/-- Multiplicity of each bulk observation. -/
def replication : ℕ := 2 ^ 90

/-- The seven bulk log observations, with the duplicated levels retained. -/
def bulk (u : ℝ) : Fin 7 → ℝ :=
  ![0, (23826 / 100000) * u, 7 * u / 15, 8 * u / 15, 8 * u / 15, 1, 1]

/-- The outlier and the bulk, stored without expanding multiplicities. -/
def logs (u : ℝ) : Fin 8 → ℝ := Fin.cons (-1) (bulk u)

/-- The exact positive observations at any deformation parameter. -/
def sample (u : ℝ) (i : Fin 8) : ℝ := exp (logs u i)

/-- Exact counts attached to the stored observations. -/
def counts : Fin 8 → ℕ := Fin.cons 1 (fun _ ↦ replication)

def mean (f : Fin 8 → ℝ) : ℝ :=
  (∑ i, (counts i : ℝ) * f i) / (7 * (replication : ℝ) + 1)

private theorem mean_mono {f g : Fin 8 → ℝ} (h : ∀ i, f i ≤ g i) :
    mean f ≤ mean g := by
  unfold mean
  exact div_le_div_of_nonneg_right
    (Finset.sum_le_sum fun i _ ↦ mul_le_mul_of_nonneg_left (h i) (by positivity))
    (by positivity)

private theorem mean_add (f g : Fin 8 → ℝ) :
    mean (fun i ↦ f i + g i) = mean f + mean g := by
  simp only [mean, mul_add, Finset.sum_add_distrib, add_div]

private theorem mean_mul (a : ℝ) (f : Fin 8 → ℝ) :
    mean (fun i ↦ a * f i) = a * mean f := by
  unfold mean
  rw [← mul_div_assoc, Finset.mul_sum]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  ring

private theorem mean_const (a : ℝ) : mean (fun _ ↦ a) = a := by
  simp [mean, Fin.sum_univ_succ, counts, replication]
  <;> ring

local notation "sp" => BurrHeld.softplus

private theorem softplus_pos (z : ℝ) : 0 < sp z :=
  log_pos (lt_add_of_pos_right 1 (exp_pos z))

private theorem softplus_shift (z : ℝ) : sp z = z + sp (-z) := by
  unfold BurrHeld.softplus
  have H : 1 + exp z = exp z * (1 + exp (-z)) := by
    rw [mul_add, mul_one, ← exp_add, add_neg_cancel, exp_zero, add_comm]
  rw [H, log_mul (exp_pos _).ne' (by positivity), log_exp]

/-- Weighted Burr log likelihood on the log-data scale. -/
def objective (u : ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  log p.1 + log p.2.1 -
    mean (fun i ↦ sp (-(p.2.1 * logs u i + p.2.2)) +
      p.1 * sp (p.2.1 * logs u i + p.2.2))


/-- Summing a log-scale kernel with exact replication counts is equivalent
to multiplying its weighted mean by the sample size. -/
theorem objective_sum (u k c b : ℝ) :
    (7 * (replication : ℝ) + 1) * objective u (k,c,b) =
      ∑ i, (counts i : ℝ) * (log k + log c + (c*logs u i+b) -
        (1+k)*sp (c*logs u i+b)) := by
  symm
  have h (i : Fin 8) : log k + log c + (c*logs u i+b) - (1+k)*sp (c*logs u i+b) =
      log k + log c - (sp (-(c*logs u i+b))+k*sp (c*logs u i+b)) := by
    linarith only [softplus_shift (c*logs u i+b)]
  simp_rw [h, mul_sub, Finset.sum_sub_distrib]
  have hcounts : ∑ i : Fin 8, (counts i : ℝ) = 7*(replication : ℝ)+1 := by
    norm_num [counts, Fin.sum_univ_succ]
    ring
  rw [← Finset.sum_mul, hcounts]
  unfold objective mean
  dsimp only
  rw [mul_sub, mul_div_cancel₀ _ (by positivity : 7*(replication : ℝ)+1 ≠ 0)]

/-- The optimized Pareto height on the log-data scale, with endpoint at
the outlier. -/
def paretoHeight (u : ℝ) : ℝ := -log (mean (fun i ↦ logs u i + 1)) - 1

private theorem mean_sub (f g : Fin 8 → ℝ) :
    mean (fun i ↦ f i - g i) = mean f - mean g := by
  simp only [mean, mul_sub, Finset.sum_sub_distrib, sub_div]

private theorem aff_objective (u k c b : ℝ) :
    objective u (k,c,b) = log k + log c + c * mean (logs u) + b -
      (1+k) * mean (fun i ↦ sp (c * logs u i + b)) := by
  unfold objective
  simp only [mean_add, mean_mul]
  have he (i : Fin 8) : sp (-(c*logs u i+b)) = sp (c*logs u i+b) - (c*logs u i+b) := by
    linarith only [softplus_shift (c*logs u i+b)]
  simp_rw [he, mean_sub, mean_add, mean_mul, mean_const]
  ring

private theorem dual_upper {u k c b : ℝ} (hk : 0 < k) (hc : 0 < c)
    (w : Fin 8 → ℝ) (hw : ∀ i, w i ∈ Icc (0 : ℝ) 1)
    (hm : mean w = 1 / (1+k))
    {A : ℝ} (hA : A = mean (fun i ↦ ((1+k)*w i-1)*logs u i)) (hA₀ : 0 < A) :
    objective u (k,c,b) ≤ log (k/A) - 1 - (1+k)*mean (fun i ↦ binEntropy (w i)) := by
  have h : mean (fun i ↦ w i*(c*logs u i+b)+binEntropy (w i)) ≤
      mean (fun i ↦ sp (c*logs u i+b)) :=
    mean_mono (fun i ↦ BW1Bounds.softplus_entropy (hw i) (c*logs u i+b))
  have he (i : Fin 8) : w i * (c*logs u i+b) = c*(w i*logs u i)+b*w i := by ring
  simp_rw [he, mean_add, mean_mul, hm] at h
  have hh := mul_le_mul_of_nonneg_left h (show 0 ≤ 1+k by positivity)
  have hnorm : (1+k)*(b*(1/(1+k))) = b := by field_simp
  rw [mul_add, mul_add, hnorm] at hh
  have hR : A = (1+k)*mean (fun i ↦ w i*logs u i) - mean (logs u) := by
    rw [hA]
    simp_rw [sub_mul, one_mul, mul_assoc, mean_sub, mean_mul]
  have hlog := log_le_sub_one_of_pos (mul_pos hc hA₀)
  rw [log_mul hc.ne' hA₀.ne'] at hlog
  rw [aff_objective, log_div hk.ne' hA₀.ne']
  nlinarith only [hh, hlog, congrArg (fun s : ℝ ↦ c*s) hR]

private theorem positive_excess_mean {u : ℝ} (hu : 0 ≤ u) :
    0 < mean (fun i ↦ logs u i + 1) := by
  apply div_pos _ (by positivity)
  apply Finset.sum_pos'
  · intro i _
    apply mul_nonneg (by positivity)
    refine Fin.cases ?_ (fun j ↦ ?_) i
    · norm_num [logs]
    · change 0 ≤ bulk u j + 1
      fin_cases j <;> simp [bulk] <;> linarith
  · refine ⟨7, Finset.mem_univ _, ?_⟩
    change 0 < (replication : ℝ) * (1+1)
    norm_num [replication]

/-- Every first shape at or below the report's lower cutoff loses to the
optimized Pareto height. This is a weighted comparison on eight entries. -/
theorem small_shape_loses {u k c b : ℝ} (hu : 0 ≤ u) (hk : 0 < k) (hc : 0 < c)
    (hcut : k ≤ (7 * (replication : ℝ))⁻¹) :
    objective u (k, c, b) < paretoHeight u := by
  let D := mean (fun i ↦ logs u i + 1)
  let t := b - c
  let H := mean (fun i ↦ sp (-(c * logs u i + b)))
  have hD : 0 < D := positive_excess_mean hu
  have hH : sp (-t) / (7 * (replication : ℝ) + 1) ≤ H := by
    unfold H mean
    apply div_le_div_of_nonneg_right _ (by positivity)
    calc
      sp (-t) = (counts 0 : ℝ) * sp (-(c * logs u 0 + b)) := by
        simp [counts, logs, t]
        ring
      _ ≤ ∑ i, (counts i : ℝ) * sp (-(c * logs u i + b)) :=
        Finset.single_le_sum (f := fun i : Fin 8 ↦
          (counts i : ℝ) * sp (-(c * logs u i + b)))
          (fun i _ ↦ mul_nonneg (Nat.cast_nonneg _) (softplus_pos _).le)
          (Finset.mem_univ (0 : Fin 8))
  have hN : 0 < 7 * (replication : ℝ) + 1 := by positivity
  have hmass : k * (7 * (replication : ℝ) + 1) ≤ k + 1 := by
    have h := (le_div_iff₀ (show 0 < 7 * (replication : ℝ) by norm_num [replication])).mp
      (show k ≤ 1 / (7 * (replication : ℝ)) by rw [one_div]; exact hcut)
    linarith
  have hpen : k * sp (-t) ≤ (1 + k) * H := by
    calc
      k * sp (-t) = (k * (7 * (replication : ℝ) + 1)) *
          (sp (-t) / (7 * (replication : ℝ) + 1)) := by field_simp
      _ ≤ (1 + k) * (sp (-t) / (7 * (replication : ℝ) + 1)) :=
        mul_le_mul_of_nonneg_right (by linarith) (div_nonneg (softplus_pos _).le hN.le)
      _ ≤ (1 + k) * H := mul_le_mul_of_nonneg_left hH (by positivity)
  have hm : mean (fun i ↦ sp (c * logs u i + b)) = c * D + t + H := by
    simp_rw [softplus_shift (c * logs u _ + b)]
    rw [mean_add]
    congr 1
    have he (i : Fin 8) : c * logs u i + b = c * (logs u i + 1) + t := by
      dsimp [t]
      ring
    simp_rw [he, mean_add, mean_mul, mean_const]
    rfl
  have hs : 0 < k * (t + sp (-t)) := by
    rw [← softplus_shift]
    exact mul_pos hk (softplus_pos _)
  have hp := log_le_sub_one_of_pos (mul_pos (mul_pos hk hc) hD)
  rw [log_mul (mul_pos hk hc).ne' hD.ne', log_mul hk.ne' hc.ne'] at hp
  change log k + log c - _ < -log D - 1
  rw [mean_add, mean_mul, hm]
  change log k + log c - (H + k * (c * D + t + H)) < -log D - 1
  nlinarith only [hp, hpen, hs]

/-- Weibull log likelihood for the same exact weighted sample. -/
def weibullObjective (u c b : ℝ) : ℝ :=
  log c + mean (fun i ↦ c * logs u i + b - exp (c * logs u i + b))

/-- The larger of the optimized Pareto and Weibull heights. -/
def faceHeight (u : ℝ) : ℝ :=
  max (paretoHeight u) (sSup {v | ∃ c > 0, ∃ b, v = weibullObjective u c b})

def band (a b : ℝ) : Set (ℝ × ℝ × ℝ) :=
  {p ∈ BurrFree.domain | p.1 ∈ Icc a b}

def cutoff : ℝ := (7 * (replication : ℝ))⁻¹
def separator : ℝ := 1/8
def cap : ℝ := 2^24

/-- Maximum height on the closed lower first-shape band. -/
def leftHeight (u : ℝ) : ℝ := sSup (objective u '' band cutoff separator)

/-- Maximum height on the closed upper first-shape band. -/
def rightHeight (u : ℝ) : ℝ := sSup (objective u '' band separator cap)


def total : ℝ := 7 * (replication : ℝ) + 1

private theorem total_pos : 0 < total := by unfold total; positivity


private theorem mean_cons (f : Fin 8 → ℝ) :
    mean f = (f 0 + (replication : ℝ) * ∑ j : Fin 7, f j.succ) / total := by
  unfold mean total
  rw [Fin.sum_univ_succ]
  simp [counts, Finset.mul_sum]


def bulkFraction : ℝ := 7 * (replication : ℝ) / total

private theorem bulkFraction_bounds :
    (9999999999/10000000000 : ℝ) < bulkFraction ∧ bulkFraction < 1 := by
  norm_num [bulkFraction, total, replication]

private theorem mean_split (f : Fin 8 → ℝ) :
    mean f = f 0 / total + bulkFraction * BurrHeld.avg (fun i ↦ f i.succ) := by
  rw [mean_cons]
  unfold bulkFraction BurrHeld.avg
  norm_num
  ring

/-- The exact mixture admits the bulk dual weights, with the outlier
given neutral weight. This transforms a bulk bound into a full-sample
bound without a density envelope or a power cutoff. -/
private theorem bulk_dual_upper {u k c b : ℝ} (hk : 0 < k) (hc : 0 < c)
    (w : Fin 7 → ℝ) (hw : ∀ i, w i ∈ Icc (0 : ℝ) 1)
    (hm : BurrHeld.avg w = 1/(1+k))
    {A : ℝ} (hA : A = BurrHeld.avg (fun i ↦ ((1+k)*w i-1)*bulk u i)) (hA₀ : 0 < A) :
    objective u (k,c,b) ≤ log (k/A) - 1 - log bulkFraction -
      bulkFraction*((1+k)*BurrHeld.avg (fun i ↦ binEntropy (w i))) := by
  let v : Fin 8 → ℝ := Fin.cons (1/(1+k)) w
  have hk₁ : 0 < 1+k := by positivity
  have hB := bulkFraction_bounds
  have hB₀ : 0 < bulkFraction := (by norm_num : (0 : ℝ) < 9999999999/10000000000).trans hB.1
  have hv₀ : 1/(1+k) ∈ Icc (0 : ℝ) 1 :=
    ⟨one_div_nonneg.mpr hk₁.le, (div_le_one hk₁).mpr (by linarith)⟩
  have hv (i : Fin 8) : v i ∈ Icc (0 : ℝ) 1 := Fin.cases hv₀ hw i
  have hweights : 1 / total + bulkFraction = 1 := by
    norm_num [bulkFraction,total,replication]
  have hvm : mean v = 1/(1+k) := by
    rw [mean_split]
    simp only [v, Fin.cons_zero, Fin.cons_succ, hm]
    linear_combination (1/(1+k))*hweights
  have hrate : bulkFraction*A = mean (fun i ↦ ((1+k)*v i-1)*logs u i) := by
    rw [mean_split]
    simp only [v, logs, Fin.cons_zero, Fin.cons_succ, ← hA]
    have H : (1+k)*(1/(1+k))-1 = 0 := by field_simp; ring
    rw [H, zero_mul, zero_div, zero_add]
  have hub := dual_upper hk hc v hv hvm hrate (mul_pos hB₀ hA₀) (b := b)
  rw [show k/(bulkFraction*A) = (k/A)/bulkFraction by
    field_simp, log_div (div_pos hk hA₀).ne' hB₀.ne', mean_split] at hub
  simp only [v, Fin.cons_zero, Fin.cons_succ] at hub
  have hn : 0 ≤ (1+k)*(binEntropy (1/(1+k))/total) :=
    mul_nonneg hk₁.le (div_nonneg (binEntropy_nonneg hv₀.1 hv₀.2) total_pos.le)
  nlinarith only [hub, hn]


private theorem bulkFraction_log_bound : -log bulkFraction ≤ 2/10000000000 := by
  have hB := bulkFraction_bounds
  have hB₀ : 0 < bulkFraction := (by norm_num : (0 : ℝ) < 9999999999/10000000000).trans hB.1
  have H := log_le_sub_one_of_pos (inv_pos.mpr hB₀)
  rw [log_inv] at H
  have h : bulkFraction⁻¹ ≤ 1 + 2/10000000000 := by
    apply (inv_le_comm₀ hB₀ (by norm_num)).mpr
    norm_num
    linarith
  linarith

/-- On the first-shape interval up to 64, the dual bound for the full
sample exceeds the corresponding bulk dual bound by at most (10^{-8}). -/
theorem bulk_dual_uniform {u k c b : ℝ} (hk : 0 < k) (hK : k ≤ 64) (hc : 0 < c)
    (w : Fin 7 → ℝ) (hw : ∀ i, w i ∈ Icc (0 : ℝ) 1)
    (hm : BurrHeld.avg w = 1/(1+k))
    {A : ℝ} (hA : A = BurrHeld.avg (fun i ↦ ((1+k)*w i-1)*bulk u i)) (hA₀ : 0 < A) :
    objective u (k,c,b) ≤ log (k/A) - 1 -
      (1+k)*BurrHeld.avg (fun i ↦ binEntropy (w i)) + 1/100000000 := by
  have H := bulk_dual_upper hk hc w hw hm hA hA₀ (u := u) (b := b)
  have hE : BurrHeld.avg (fun i ↦ binEntropy (w i)) ≤ 1 := by
    unfold BurrHeld.avg
    apply (div_le_iff₀ (by norm_num : (0:ℝ) < (7:ℕ))).mpr
    have hlog := log_le_sub_one_of_pos (x := 2) (by norm_num)
    have hb (i : Fin 7) : binEntropy (w i) ≤ 1 := by
      linarith [binEntropy_le_log_two (p := w i)]
    simpa using (Finset.sum_le_sum fun i (_ : i ∈ (Finset.univ : Finset (Fin 7))) ↦ hb i)
  have hB := bulkFraction_bounds
  let E := (1+k)*BurrHeld.avg (fun i ↦ binEntropy (w i))
  have hE' : E ≤ 65 := by
    unfold E
    linarith [mul_le_mul_of_nonneg_left hE (show 0 ≤ 1+k by positivity)]
  have herr : (1-bulkFraction)*E ≤ 65/10000000000 := by
    have h₁ := mul_le_mul_of_nonneg_left hE' (sub_nonneg.mpr hB.2.le)
    linarith
  change objective u (k,c,b) ≤ log (k/A) - 1 - log bulkFraction - bulkFraction*E at H
  change objective u (k,c,b) ≤ log (k/A) - 1 - E + _
  nlinarith only [H, bulkFraction_log_bound, herr]


/-- Positive normalized exponential dual weights give a common upper
bound for the Weibull face and the large-shape tail. The outlier extends
the weights with value one, preserving their exact mean. -/
theorem bulk_exponential_dual {u : ℝ} (v : Fin 7 → ℝ)
    (hv : ∀ i, 0 < v i) (hV : ∀ i, v i ≤ 7) (hm : BurrHeld.avg v = 1)
    {A : ℝ} (hA : A = BurrHeld.avg (fun i ↦ (v i - 1) * bulk u i)) (hA₀ : 0 < A) :
    let U := -log A - 2 + BurrHeld.avg (fun i ↦ v i * log (v i)) + 2/10000000000
    (∀ c > 0, ∀ b, weibullObjective u c b ≤ U) ∧
    (∀ k ≥ 64, ∀ c > 0, ∀ b, objective u (k,c,b) ≤ U + 7/(1+k)) := by
  intro U
  let w : Fin 8 → ℝ := Fin.cons 1 v
  let R := bulkFraction*A
  let E := mean (fun i ↦ w i*log (w i))
  let E₀ := BurrHeld.avg (fun i ↦ v i*log (v i))
  have hB := bulkFraction_bounds
  have hB₀ : 0 < bulkFraction := (by norm_num : (0 : ℝ) < 9999999999/10000000000).trans hB.1
  have hR₀ : 0 < R := mul_pos hB₀ hA₀
  have hw (i : Fin 8) : 0 < w i := Fin.cases zero_lt_one hv i
  have hw₇ (i : Fin 8) : w i ≤ 7 := Fin.cases (by change (1 : ℝ) ≤ 7; norm_num) hV i
  have htotal : 1 / total + bulkFraction = 1 := by norm_num [total, bulkFraction, replication]
  have hwmean : mean w = 1 := by
    rw [mean_split]
    simpa only [w, Fin.cons_zero, Fin.cons_succ, hm, mul_one] using htotal
  have hrate : R = mean (fun i ↦ (w i-1)*logs u i) := by
    rw [mean_split]
    simp [R,w,logs,← hA]
  have hErel : E = bulkFraction*E₀ := by
    rw [show E = mean (fun i ↦ w i*log (w i)) by rfl, mean_split]
    simp [w,E₀]
  have hEpos : 0 ≤ E := by
    have H (i : Fin 8) : w i - 1 ≤ w i * log (w i) := by
      have h := log_le_sub_one_of_pos (inv_pos.mpr (hw i))
      rw [log_inv] at h
      have h' := mul_le_mul_of_nonneg_left h (hw i).le
      rw [mul_sub, mul_inv_cancel₀ (hw i).ne', mul_one] at h'
      linarith
    have h := mean_mono H
    simpa only [mean_sub, mean_const, hwmean, sub_self] using h
  have hE₀ : 0 ≤ E₀ := by
    rw [hErel] at hEpos
    exact nonneg_of_mul_nonneg_right hEpos hB₀
  have hE : E ≤ E₀ := by
    rw [hErel]
    exact mul_le_of_le_one_left hE₀ hB.2.le
  have hlogR : -log R - 2 + E ≤ U := by
    dsimp [U,R]
    rw [log_mul hB₀.ne' hA₀.ne']
    linarith only [hE, bulkFraction_log_bound]
  have hrate' : R = mean (fun i ↦ w i*logs u i) - mean (logs u) := by
    rw [hrate]
    simp_rw [sub_mul, one_mul, mean_sub]
  constructor
  · intro c hc b
    let z (i : Fin 8) := c * logs u i + b
    have H (i : Fin 8) : w i*z i - w i*log (w i) + w i ≤ exp (z i) := by
      have h := log_le_sub_one_of_pos (div_pos (exp_pos (z i)) (hw i))
      rw [log_div (exp_pos _).ne' (hw i).ne', log_exp] at h
      have h' := mul_le_mul_of_nonneg_left h (hw i).le
      have he : w i * (exp (z i) / w i - 1) = exp (z i) - w i := by
        rw [mul_sub, mul_div_cancel₀ _ (hw i).ne', mul_one]
      rw [he] at h'
      linarith
    have h := mean_mono H
    have he (i : Fin 8) : w i*z i = c*(w i*logs u i)+b*w i := by dsimp [z]; ring
    change mean (fun i ↦ w i*z i - w i*log (w i) + w i) ≤ mean (fun i ↦ exp (z i)) at h
    simp_rw [he] at h
    simp only [mean_add,mean_sub,mean_mul,hwmean,mul_one] at h
    have hlog := log_le_sub_one_of_pos (mul_pos hc hR₀)
    rw [log_mul hc.ne' hR₀.ne'] at hlog
    unfold weibullObjective
    simp only [mean_sub,mean_add,mean_mul,mean_const]
    change log c + (c*mean (logs u)+b-mean (fun i ↦ exp (z i))) ≤ U
    change c*mean (fun i ↦ w i*logs u i)+b-E+1 ≤ mean (fun i ↦ exp (z i)) at h
    nlinarith only [h,hlog,hlogR,congrArg (fun x ↦ c*x) hrate']
  · intro k hk c hc b
    have hk₀ : 0 < k := (by norm_num : (0:ℝ) < 64).trans_le hk
    have h₁ : 0 < 1+k := by positivity
    let p (i : Fin 8) := w i/(1+k)
    have hp₀ (i : Fin 8) : 0 < p i := div_pos (hw i) h₁
    have hp₁ (i : Fin 8) : p i < 1 := (div_lt_one h₁).mpr
      ((hw₇ i).trans_lt (by linarith))
    have hp (i : Fin 8) : (1+k)*p i = w i := by
      dsimp [p]
      field_simp
    have hm' : mean p = 1/(1+k) := by
      have he (i : Fin 8) : p i = (1+k)⁻¹ * w i := by
        dsimp [p]; rw [div_eq_mul_inv, mul_comm]
      rw [funext he, mean_mul, hwmean, mul_one, one_div]
    have hR : R = mean (fun i ↦ ((1+k)*p i-1)*logs u i) := by simpa only [hp] using hrate
    have H := dual_upper hk₀ hc p (fun i ↦ ⟨(hp₀ i).le,(hp₁ i).le⟩) hm' hR hR₀ (b := b)
    have hineq (i : Fin 8) :
        log (1+k)*w i - w i*log (w i) + w i - (7/(1+k))*w i ≤
          (1+k)*binEntropy (p i) := by
      have h := log_le_sub_one_of_pos (sub_pos.mpr (hp₁ i))
      have h' := mul_le_mul_of_nonneg_left h (sub_nonneg.mpr (hp₁ i).le)
      rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
      unfold negMulLog
      have hl : log (p i) = log (w i) - log (1+k) := log_div (hw i).ne' h₁.ne'
      rw [hl]
      have ph := hp i
      have htw := mul_le_mul_of_nonneg_left (hw₇ i) (hp₀ i).le
      have h7 : p i*7 = (7/(1+k))*w i := by dsimp [p]; ring
      have H₁ := mul_le_mul_of_nonneg_left h' h₁.le
      nlinarith only [H₁,congrArg (fun a : ℝ ↦ a*log (w i)) ph,
        congrArg (fun a : ℝ ↦ a*log (1+k)) ph,congrArg (fun a : ℝ ↦ a*p i) ph,
        ph,htw,h7]
    have hE' := mean_mono hineq
    simp only [mean_add,mean_sub,mean_mul,hwmean,mul_one] at hE'
    change log (1+k)-E+1-7/(1+k) ≤ (1+k)*mean (fun i ↦ binEntropy (p i)) at hE'
    rw [log_div hk₀.ne' hR₀.ne'] at H
    linarith only [H,hE',hlogR,log_le_log hk₀ (by linarith : k ≤ 1+k)]

/-- Interpolation between first shapes (l) and (2l) increases their
common endpoint upper bound by at most (1/12). -/
theorem dyadic_chord {u l k c b U : ℝ} (hl : 0 < l) (hk : k ∈ Icc l (2*l))
    (h₁ : objective u (l,c,b) ≤ U) (h₂ : objective u (2*l,c,b) ≤ U)
    (hlog : log (3/2 : ℝ) ≤ 5/12) :
    objective u (k,c,b) ≤ U + 1/12 := by
  let t := (k-l)/l
  have ht : t ∈ Icc (0 : ℝ) 1 :=
    ⟨div_nonneg (sub_nonneg.mpr hk.1) hl.le, (div_le_one hl).mpr (by linarith [hk.2])⟩
  have hkt : k = l*(1+t) := by dsimp [t]; field_simp; ring
  have htpos : 0 < 1+t := by linarith [ht.1]
  have hlog₂ : (2/3 : ℝ) ≤ log 2 := by
    have h := le_log_one_add_of_nonneg (x := 1) (by norm_num)
    norm_num at h ⊢
    exact h
  have T := log_le_sub_one_of_pos (div_pos htpos (by norm_num : (0 : ℝ) < 3/2))
  rw [log_div htpos.ne' (by norm_num : (3/2 : ℝ) ≠ 0)] at T
  have hgap : log (1+t) - t*log 2 ≤ 1/12 := by
    have h := mul_le_mul_of_nonneg_left hlog₂ ht.1
    linarith only [T,h,hlog]
  have he : objective u (k,c,b) =
      (1-t)*objective u (l,c,b) + t*objective u (2*l,c,b) + (log (1+t) - t*log 2) := by
    simp only [aff_objective, log_mul (by norm_num : (2 : ℝ) ≠ 0) hl.ne']
    rw [show log k = log l + log (1+t) by rw [hkt, log_mul hl.ne' htpos.ne']]
    linear_combination -(mean (fun i ↦ sp (c * logs u i + b))) * hkt
  rw [he]
  linarith only [hgap, mul_le_mul_of_nonneg_left h₁ (sub_nonneg.mpr ht.2),
    mul_le_mul_of_nonneg_left h₂ ht.1]

private theorem bulk_mean_lower {u : ℝ} (hu : 0 ≤ u) :
    (2 : ℝ)/7 ≤ BurrHeld.avg (bulk u) := by
  norm_num [BurrHeld.avg, bulk, Fin.sum_univ_succ]
  linarith

/-- The lower band has a uniformly competitive feasible point. Using
intercept 26 gives the same stated margin as the source witness, with
elementary rational enclosures for the losses. -/
theorem lower_witness {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    ∃ p ∈ band cutoff ((2 : ℝ)^20)⁻¹,
      BurrFree.paretoValue (bulk u) - 1/100000000 < objective u p := by
  let k : ℝ := ((2 : ℝ)^40)⁻¹
  let D := BurrHeld.avg (bulk u)
  let c := (k*D)⁻¹
  have hD := bulk_mean_lower hu.1
  have hD₀ : 0 < D := (by norm_num : (0 : ℝ) < 2/7).trans_le hD
  have hk : 0 < k := by norm_num [k]
  have hc : 0 < c := inv_pos.mpr (mul_pos hk hD₀)
  have hkD : k*c*D = 1 := by
    rw [mul_comm k c, mul_assoc]
    exact inv_mul_cancel₀ (mul_pos hk hD₀).ne'
  have hcmax : c ≤ 4 * 2^40 := by
    dsimp [c, k]
    apply (inv_le_comm₀ (by positivity) (by positivity)).mpr
    norm_num
    dsimp [D] at hD ⊢
    linarith
  refine ⟨(k,c,26), ⟨⟨hk,hc,mem_univ _⟩,
    by norm_num [cutoff, replication, k], by norm_num [k]⟩, ?_⟩
  have hm : mean (logs u) ≤ D := by
    rw [mean_cons, show logs u 0 = -1 by simp [logs]]
    apply (div_le_iff₀ total_pos).mpr
    simp only [logs, Fin.cons_succ]
    have he : (∑ j, bulk u j) = 7 * D := by
      dsimp [D, BurrHeld.avg]
      norm_num
      ring
    rw [he]
    unfold total
    nlinarith only [hD₀.le]
  let H := mean (fun i ↦ sp (-(c * logs u i + 26)))
  have hshift : mean (fun i ↦ sp (c * logs u i + 26)) =
      c * mean (logs u) + 26 + H := by
    simp_rw [softplus_shift (c * logs u _ + 26), mean_add, mean_mul, mean_const]
    rfl
  have hsp (z : ℝ) : sp z ≤ exp z := by
    unfold BurrHeld.softplus
    linarith [log_le_sub_one_of_pos (x := 1 + exp z) (by positivity)]
  have htail : sp (c - 26) ≤ c+1 := by
    have hmono : sp (c-26) ≤ sp c :=
      log_le_log (by positivity) (add_le_add_right (exp_le_exp.mpr (show c-26 ≤ c by linarith)) 1)
    rw [softplus_shift c] at hmono
    linarith [hsp (-c), exp_le_one_iff.mpr (neg_nonpos.mpr hc.le)]
  have hb (j : Fin 7) : sp (-(c * bulk u j + 26)) ≤ exp (-26) := by
    have hu₀ := hu.1
    have hz : 0 ≤ bulk u j := by fin_cases j <;> norm_num [bulk] <;> linarith
    exact (hsp _).trans (exp_le_exp.mpr (by linarith [mul_nonneg hc.le hz]))
  have hH : H ≤ exp (-26) + (c+1)/total := by
    dsimp [H]
    rw [mean_cons]
    have ho : sp (-(c * logs u 0 + 26)) ≤ c+1 := by
      rw [show logs u 0 = -1 by simp [logs], show -(c * (-1) + 26) = c-26 by ring]
      exact htail
    have hs : (∑ j : Fin 7, sp (-(c * logs u j.succ + 26))) ≤ 7 * exp (-26) := by
      simpa [logs, nsmul_eq_mul] using (Finset.sum_le_sum
        (fun j (_ : j ∈ (Finset.univ : Finset (Fin 7))) ↦ hb j))
    apply (div_le_iff₀ total_pos).mpr
    have HE : (exp (-26) + (c+1)/total)*total =
        (7 * (replication : ℝ) + 1) * exp (-26) + (c+1) := by
      rw [add_mul, div_mul_cancel₀ _ total_pos.ne']
      unfold total
      ring
    rw [HE]
    nlinarith only [ho, mul_le_mul_of_nonneg_left hs (Nat.cast_nonneg replication), exp_pos (-26)]
  have he26 : exp (-26) < 1/10000000000 := by
    rw [exp_neg, one_div]
    apply (inv_lt_inv₀ (exp_pos _) (by norm_num)).2
    rw [show (26 : ℝ) = (26 : ℕ) * 1 by norm_num, exp_nat_mul]
    exact (by norm_num : (10000000000 : ℝ) < (5/2 : ℝ)^26).trans
      (pow_lt_pow_left₀ ((by norm_num : (5/2 : ℝ) < 2.7182818283).trans exp_one_gt_d9)
        (by norm_num) (by decide : 26 ≠ 0))
  have hsmall : (c+1)/total < 1/10000000000 := by
    apply (div_lt_iff₀ total_pos).mpr
    norm_num [total, replication] at hcmax ⊢
    linarith
  have hE : (1+k)*H + 26*k < 1/100000000 := by
    have hH' : H ≤ 2/10000000000 := by linarith
    have h := mul_le_mul_of_nonneg_left hH' (show 0 ≤ 1+k by positivity)
    norm_num [k] at h ⊢
    linarith
  have hP : log k + log c = -log D := by
    rw [← log_mul hk.ne' hc.ne']
    have he : k*c = D⁻¹ := (mul_eq_one_iff_eq_inv₀ hD₀.ne').1 hkD
    rw [he, log_inv]
  have hmul := mul_le_mul_of_nonneg_left hm (mul_pos hk hc).le
  change -log D - 1 - 1/100000000 <
    log k + log c - mean (fun i ↦ sp (-(c*logs u i+26)) + k*sp (c*logs u i+26))
  rw [mean_add, mean_mul, hshift]
  change -log D - 1 - 1/100000000 <
    log k + log c - (H + k*(c*mean (logs u) + 26 + H))
  rw [hP, show H + k*(c*mean (logs u) + 26 + H) =
    k*c*mean (logs u) + ((1+k)*H+26*k) by ring]
  rw [hkD] at hmul
  have hh := sub_lt_sub_left (add_lt_add_of_le_of_lt hmul hE) (-log D)
  rwa [sub_add_eq_sub_sub] at hh


/-- The added outlier lowers the optimized Pareto face by at least one
quarter below the bulk Pareto height. -/
theorem pareto_face_below_bulk {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    paretoHeight u ≤ BurrFree.paretoValue (bulk u) - 1/4 := by
  let D := BurrHeld.avg (bulk u)
  have hDlo := bulk_mean_lower hu.1
  have hD₀ : 0 < D := (by norm_num : (0 : ℝ) < 2/7).trans_le hDlo
  have hD₁ : D ≤ 1 := by
    have hu₁ := hu.2
    dsimp [D]
    norm_num [BurrHeld.avg, bulk, Fin.sum_univ_succ]
    linarith
  have hX : mean (fun i ↦ logs u i + 1) = bulkFraction * (D+1) := by
    rw [mean_split]
    simp only [logs, Fin.cons_zero, Fin.cons_succ, neg_add_cancel, zero_div, zero_add]
    congr 1
    dsimp [D, BurrHeld.avg]
    rw [Finset.sum_add_distrib]
    norm_num
    ring
  have hB := bulkFraction_bounds.1
  have hbound : (3/2)*D ≤ bulkFraction*(D+1) := by
    have h := mul_le_mul_of_nonneg_right hB.le (by positivity : 0 ≤ D+1)
    linarith only [h,hD₁]
  have hlog := log_le_log (mul_pos (by norm_num : (0:ℝ) < 3/2) hD₀) hbound
  rw [log_mul (by norm_num : (3/2 : ℝ) ≠ 0) hD₀.ne'] at hlog
  have h := le_log_one_add_of_nonneg (x := 1/2) (by norm_num)
  norm_num at h
  change -log (mean (fun i ↦ logs u i+1)) - 1 ≤ -log D - 1 - _
  rw [hX]
  linarith only [hlog,h]

/-- At the reported right-endpoint parameters, upper bounds on the six
distinct softplus evaluations suffice for the strict bulk comparison. -/
theorem right_witness_of_cells
    (hc : 1595742/1000000 ≤ log (4932/1000 : ℝ))
    (hd : -(618415/1000000) ≤ log (565739/1050000 : ℝ))
    (h₀ : sp (-7556/1000) ≤ 525/1000000)
    (h₁ : sp (-2624/1000) ≤ 70007/1000000)
    (h₂ : sp (-144890168/100000000) ≤ 210935/1000000)
    (h₃ : sp (-3224/10000) ≤ 544887/1000000)
    (h₄ : sp (64/10000) ≤ 696355/1000000)
    (h₅ : sp (2308/1000) ≤ 2402822/1000000) :
    BurrFree.paretoValue (bulk 1) + 3/1000 <
      objective 1 (1,4932/1000,-2624/1000) := by
  rw [aff_objective, log_one]
  have hy : mean (logs 1) = (-1 + (replication : ℝ) * (565739/150000)) / total := by
    rw [mean_cons]
    norm_num [logs, bulk, Fin.sum_univ_succ]
  have hl (i : Fin 8) : logs 1 i =
      (![-1,0,11913/50000,7/15,8/15,8/15,1,1] : Fin 8 → ℝ) i := by
    refine Fin.cases ?_ (fun j ↦ ?_) i
    · rfl
    · change bulk 1 j = (![0,11913/50000,7/15,8/15,8/15,1,1] : Fin 7 → ℝ) j
      fin_cases j <;> norm_num [bulk]
  have hz (i : Fin 8) : sp ((4932/1000)*logs 1 i + -2624/1000) ≤
      (![525/1000000,70007/1000000,210935/1000000,544887/1000000,
        696355/1000000,696355/1000000,2402822/1000000,2402822/1000000] : Fin 8 → ℝ) i := by
    rw [hl]
    fin_cases i <;> norm_num at * <;> assumption
  have H := mean_mono hz
  have H' := H.trans (show mean (![525/1000000,70007/1000000,210935/1000000,
    544887/1000000,696355/1000000,696355/1000000,2402822/1000000,2402822/1000000] :
      Fin 8 → ℝ) ≤ 1003455/1000000 by norm_num [mean_cons, Fin.sum_univ_succ, total, replication])
  unfold BurrFree.paretoValue
  norm_num [hy, BurrHeld.avg, bulk, Fin.sum_univ_succ, total, replication]
  norm_num at hc hd H'
  linarith only [hc,hd,H']

private theorem counts_at_least_one (i : Fin 8) : 1 ≤ (counts i : ℝ) := by
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · norm_num [counts]
  · norm_num [counts, replication]

private theorem mean_single_le (i : Fin 8) {f : Fin 8 → ℝ} (hf : ∀ j, 0 ≤ f j) :
    f i / total ≤ mean f := by
  apply div_le_div_of_nonneg_right _ total_pos.le
  calc
    f i = 1 * f i := (one_mul _).symm
    _ ≤ (counts i : ℝ) * f i := mul_le_mul_of_nonneg_right (counts_at_least_one i) (hf i)
    _ ≤ ∑ j, (counts j : ℝ) * f j :=
      Finset.single_le_sum (f := fun j ↦ (counts j : ℝ) * f j)
        (fun j _ ↦ mul_nonneg (Nat.cast_nonneg _) (hf j)) (Finset.mem_univ i)

private theorem logs_mem {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) (i : Fin 8) :
    logs u i ∈ Icc (-1 : ℝ) 1 := by
  have hlo := hu.1
  have hhi := hu.2
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · norm_num [logs]
  · change bulk u j ∈ _
    fin_cases j <;> norm_num [bulk, mem_Icc] <;> constructor <;> linarith

private theorem objective_continuous :
    ContinuousOn (fun q : ℝ × (ℝ × ℝ × ℝ) ↦ objective q.1 q.2)
      (univ ×ˢ BurrFree.domain) := by
  have hlogs (i : Fin 8) : Continuous (fun u ↦ logs u i) := by
    refine Fin.cases ?_ (fun j ↦ ?_) i
    · simpa only [logs, Fin.cons_zero] using (continuous_const : Continuous fun _ : ℝ ↦ (-1 : ℝ))
    · change Continuous (fun u ↦ bulk u j)
      fin_cases j <;> simp [bulk] <;> fun_prop
  have hsp : Continuous BurrHeld.softplus := by
    exact ((continuous_const (y := (1 : ℝ))).add continuous_exp).log
      (fun z ↦ (add_pos one_pos (exp_pos z)).ne')
  have hz (i : Fin 8) :
      Continuous (fun q : ℝ × (ℝ × ℝ × ℝ) ↦ q.2.2.1 * logs q.1 i + q.2.2.2) :=
    (continuous_snd.snd.fst.mul ((hlogs i).comp continuous_fst)).add continuous_snd.snd.snd
  have hsum : Continuous (fun q : ℝ × (ℝ × ℝ × ℝ) ↦
      mean (fun i ↦ sp (-(q.2.2.1 * logs q.1 i + q.2.2.2)) +
        q.2.1 * sp (q.2.2.1 * logs q.1 i + q.2.2.2))) := by
    unfold mean
    apply Continuous.div_const
    apply continuous_finsetSum
    intro i _
    exact continuous_const.mul ((hsp.comp (hz i).neg).add
      (continuous_snd.fst.mul (hsp.comp (hz i))))
  have hk : ContinuousOn (fun q : ℝ × (ℝ × ℝ × ℝ) ↦ q.2.1)
      (univ ×ˢ BurrFree.domain) := continuous_snd.fst.continuousOn
  have hc : ContinuousOn (fun q : ℝ × (ℝ × ℝ × ℝ) ↦ q.2.2.1)
      (univ ×ˢ BurrFree.domain) := continuous_snd.snd.fst.continuousOn
  exact ((hk.log (fun p hp ↦ (show 0 < p.2.1 from hp.2.1).ne')).add
    (hc.log (fun p hp ↦ (show 0 < p.2.2.1 from hp.2.2.1).ne'))).sub hsum.continuousOn

private theorem fixed_shape_compact {a d : ℝ} (ha : 0 < a) (had : a ≤ d) :
    ∃ K ⊆ band a d, IsCompact K ∧ K.Nonempty ∧
      ∀ u ∈ Icc (0 : ℝ) 1, ∀ p ∈ band a d, ∃ q ∈ K, objective u p ≤ objective u q := by
  let M := log a - (1+a)*exp 1
  let m := min 1 a
  let δ := m / total
  have hm : 0 < m := lt_min zero_lt_one ha
  have hδ : 0 < δ := div_pos hm total_pos
  let A := exp (M - log d)
  let C := max 1 (2 * (log d - log (δ/2) - 1 - M) / δ)
  let B := (log d + log C - M) / δ + C
  let K := Icc a d ×ˢ (Icc A C ×ˢ Icc (-B) B)
  have hC : 0 < C := zero_lt_one.trans_le (le_max_left _ _)
  have hKD : K ⊆ band a d := by
    rintro ⟨k,c,b⟩ ⟨hk,hc,_⟩
    exact ⟨⟨ha.trans_le hk.1, (exp_pos _).trans_le hc.1, mem_univ _⟩, hk⟩
  have bound (u : ℝ) (p : ℝ × ℝ × ℝ) (hp : p ∈ band a d)
      (hM : M ≤ objective u p) : p ∈ K := by
    rcases p with ⟨k,c,b⟩
    have hk : 0 < k := hp.1.1
    have hc : 0 < c := hp.1.2.1
    have hka : a ≤ k := hp.2.1
    have hkd : k ≤ d := hp.2.2
    let z (i : Fin 8) := c * logs u i + b
    let P (i : Fin 8) := sp (-(z i)) + k * sp (z i)
    have hpen (i : Fin 8) : m * |z i| ≤ P i := by
      have hz₁ : z i ≤ sp (z i) := by
        rw [softplus_shift (z i)]
        linarith [softplus_pos (-(z i))]
      have hz₂ : -(z i) ≤ sp (-z i) := by
        rw [softplus_shift (-(z i))]
        linarith [softplus_pos (- -z i)]
      by_cases hz : 0 ≤ z i
      · rw [abs_of_nonneg hz]
        have h := mul_le_mul_of_nonneg_left hz₁ hk.le
        have h' := mul_le_mul_of_nonneg_right ((min_le_right (1 : ℝ) a).trans hka) hz
        linarith [softplus_pos (-z i)]
      · rw [abs_of_neg (lt_of_not_ge hz)]
        have h := mul_le_mul_of_nonneg_right (min_le_left 1 a) (by linarith : 0 ≤ -z i)
        have h' := mul_nonneg hk.le (softplus_pos (z i)).le
        linarith
    have hnon (i : Fin 8) : 0 ≤ P i :=
      add_nonneg (softplus_pos _).le (mul_nonneg hk.le (softplus_pos _).le)
    have hsingle (i : Fin 8) : δ * |z i| ≤ mean P := by
      dsimp [δ]
      rw [div_mul_eq_mul_div]
      exact (div_le_div_of_nonneg_right (hpen i) total_pos.le).trans (mean_single_le i hnon)
    have hlog := log_le_log hk hkd
    change M ≤ log k + log c - mean P at hM
    have hmain (i : Fin 8) : δ * |z i| ≤ log d + log c - M :=
      (hsingle i).trans (by linarith)
    have hA : A ≤ c := by
      dsimp [A]
      rw [← exp_log hc, exp_le_exp]
      linarith [hmain 0, mul_nonneg hδ.le (abs_nonneg (z 0))]
    have hz0 : z 0 = -c + b := by simp [z, logs]
    have hz7 : z 7 = c + b := by change c * 1 + b = _; ring
    have hspread : δ * c ≤ log d + log c - M := by
      have h := abs_sub (z 7) (z 0)
      rw [hz7, hz0, show c + b - (-c + b) = 2*c by ring,
        abs_of_nonneg (by positivity : 0 ≤ 2*c)] at h
      have hh : δ * (2*c) ≤ δ * (|z 7| + |z 0|) := by
        rw [hz7,hz0]
        exact mul_le_mul_of_nonneg_left h hδ.le
      nlinarith only [hmain 0, hmain 7, hh]
    have hd2 : 0 < δ/2 := by positivity
    have hlin := log_le_sub_one_of_pos (mul_pos hd2 hc)
    rw [log_mul hd2.ne' hc.ne'] at hlin
    have hCb : c ≤ C := by
      apply le_trans _ (le_max_right _ _)
      apply (le_div_iff₀ hδ).mpr
      linarith
    have hlogC := log_le_log hc hCb
    have hzi : |z 0| ≤ (log d + log C - M) / δ := by
      apply (le_div_iff₀ hδ).mpr
      linarith only [hmain 0, hlogC]
    have hb : |b| ≤ B := by
      have h := abs_add_le (z 0) c
      rw [hz0, show -c + b + c = b by ring, abs_of_pos hc] at h
      dsimp [B]
      rw [← hz0] at h
      linarith only [h,hzi,hCb]
    exact ⟨hp.2, ⟨hA,hCb⟩, abs_le.mp hb⟩
  let p₀ : ℝ × ℝ × ℝ := (a,1,0)
  have hp₀ : p₀ ∈ band a d :=
    ⟨⟨ha,zero_lt_one,mem_univ _⟩,le_rfl,had⟩
  have hfloor (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) : M ≤ objective u p₀ := by
    have hs (v : ℝ) (hv : v ≤ 1) : sp v ≤ exp 1 := by
      have h := log_le_sub_one_of_pos (x := 1 + exp v) (by positivity)
      unfold BurrHeld.softplus
      linarith [exp_le_exp.mpr hv]
    have hmean := mean_mono (f := fun i ↦ sp (-logs u i) + a * sp (logs u i))
      (g := fun _ ↦ (1+a)*exp 1) (fun i ↦ by
        have hi := logs_mem hu i
        have h₁ := hs (-logs u i) (by linarith [hi.1])
        have h₂ := mul_le_mul_of_nonneg_left (hs _ hi.2) ha.le
        linarith)
    rw [mean_const] at hmean
    simp only [M, objective, p₀, log_one, add_zero, one_mul]
    linarith only [hmean]
  refine ⟨K, hKD, isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),
    ⟨p₀, bound 0 p₀ hp₀ (hfloor 0 (by norm_num))⟩, ?_⟩
  intro u hu p hp
  by_cases h : M ≤ objective u p
  · exact ⟨p, bound u p hp h, le_rfl⟩
  · exact ⟨p₀, bound u p₀ hp₀ (hfloor u hu), (le_of_not_ge h).trans (hfloor u hu)⟩

/-- Every fixed positive compact band has attained continuous regional heights
throughout the exact Burr sample deformation. -/
theorem band_profile {a d : ℝ} (ha : 0 < a) (had : a ≤ d) :
    (ContinuousOn (fun u ↦ sSup (objective u '' band a d)) (Icc 0 1)) ∧
    (∀ u ∈ Icc (0 : ℝ) 1, ∃ p ∈ band a d, objective u p = sSup (objective u '' band a d) ∧
      IsMaxOn (objective u) (band a d) p) := by
  obtain ⟨K,hKD,hK,hn,hdom⟩ := fixed_shape_compact ha had
  have hc : ContinuousOn (fun q : ℝ × (ℝ × ℝ × ℝ) ↦ objective q.1 q.2) (Icc 0 1 ×ˢ K) :=
    objective_continuous.mono (fun _ h ↦ ⟨mem_univ _, (hKD h.2).1⟩)
  have hmax (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
      ∃ p ∈ K, IsMaxOn (objective u) (band a d) p ∧ IsMaxOn (objective u) K p := by
    obtain ⟨p,hp,hm⟩ := hK.exists_isMaxOn hn
      (hc.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ h ↦ ⟨hu,h⟩))
    refine ⟨p,hp,fun q hq ↦ ?_,hm⟩
    obtain ⟨v,hv,h⟩ := hdom u hu q hq
    exact h.trans (hm hv)
  have hsup (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
      sSup (objective u '' K) = sSup (objective u '' band a d) := by
    obtain ⟨p,hp,hm,hmp⟩ := hmax u hu
    exact ((hmp.isLUB hp).csSup_eq (hn.image _)).trans
      ((hm.isLUB (hKD hp)).csSup_eq ⟨_, p, hKD hp, rfl⟩).symm
  constructor
  · refine ContinuousOn.congr (f := fun u ↦ sSup (objective u '' K)) ?_ (fun u hu ↦ (hsup u hu).symm)
    rw [continuousOn_iff_continuous_domRestrict]
    let I := Icc (0 : ℝ) 1
    let : CompactSpace K := isCompact_iff_compactSpace.mp hK
    have hC : Continuous (fun p : I × K ↦ objective p.1 p.2) :=
      hc.comp_continuous
        ((continuous_subtype_val.comp continuous_fst).prodMk
          (continuous_subtype_val.comp continuous_snd))
        (fun p ↦ ⟨p.1.property,p.2.property⟩)
    convert (isCompact_univ (X := K)).continuous_sSup
      (f := fun (u : I) (p : K) ↦ objective u p) hC using 1
    ext u
    apply congrArg sSup
    ext v
    constructor
    · rintro ⟨p,hp,rfl⟩
      exact ⟨⟨p,hp⟩,mem_univ _,rfl⟩
    · rintro ⟨p,_,rfl⟩
      exact ⟨p,p.property,rfl⟩
  · intro u hu
    obtain ⟨p,hp,hm,_⟩ := hmax u hu
    exact ⟨p,hKD hp,((hm.isLUB (hKD hp)).csSup_eq ⟨_,p,hKD hp,rfl⟩).symm,hm⟩

/-- Deviations: the numerical premises here are the remaining
certificate obligations. The small-shape tail is discharged independently
using the exact replication count. With these premises the output is the
least crossing on the full reported first-shape bands. -/
theorem crossing_of_comparisons
    (hzero : rightHeight 0 < leftHeight 0)
    (hone : leftHeight 1 < rightHeight 1)
    (hfaces : ∀ u ∈ Icc (0 : ℝ) 1, faceHeight u < leftHeight u)
    (hsep : ∀ u ∈ Icc (0 : ℝ) 1, ∀ p ∈ BurrFree.domain,
      p.1 ∈ Icc ((2 : ℝ)^20)⁻¹ separator → objective u p < leftHeight u)
    (htail : ∀ u ∈ Icc (0 : ℝ) 1, ∀ p ∈ BurrFree.domain,
      cap ≤ p.1 → objective u p < leftHeight u) :
    ∃ u ∈ Ioo (0 : ℝ) 1,
      IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
      ∃ p ∈ BurrFree.domain, ∃ q ∈ BurrFree.domain,
        p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
        IsMaxOn (objective u) BurrFree.domain p ∧
        IsMaxOn (objective u) BurrFree.domain q ∧ faceHeight u < objective u p := by
  obtain ⟨hL,hLmax⟩ := band_profile (a := cutoff) (d := separator)
    (by norm_num [cutoff, replication]) (by norm_num [cutoff, separator, replication])
  obtain ⟨hR,hRmax⟩ := band_profile (a := separator) (d := cap)
    (by norm_num [separator]) (by norm_num [separator, cap])
  have hfirst (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1)
      (p : ℝ × ℝ × ℝ) (hp : p ∈ BurrFree.domain) (hk : p.1 ≤ cutoff) :
      objective u p < leftHeight u := by
    exact (small_shape_loses hu.1 hp.1 hp.2.1 hk).trans_le
      ((le_max_left _ _).trans (hfaces u hu).le)
  have hmiddle : ((2 : ℝ)^20)⁻¹ ≤ separator := by norm_num [separator]
  have hs (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1)
      (p : ℝ × ℝ × ℝ) (hp : p ∈ band cutoff separator ∩ band separator cap) :
      objective u p < leftHeight u :=
    hsep u hu p hp.1.1 ⟨hmiddle.trans hp.2.2.1, hp.1.2.2⟩
  have he (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1)
      (p : ℝ × ℝ × ℝ)
      (hp : p ∈ BurrFree.domain \ (band cutoff separator ∪ band separator cap)) :
      objective u p < leftHeight u := by
    by_cases hc : p.1 ≤ cutoff
    · exact hfirst u hu p hp.1 hc
    by_cases hh : cap ≤ p.1
    · exact htail u hu p hp.1 hh
    exact (hp.2 (if hl : p.1 ≤ separator then
      Or.inl ⟨hp.1, le_of_not_ge hc, hl⟩
      else Or.inr ⟨hp.1, le_of_not_ge hl, le_of_not_ge hh⟩)).elim
  obtain ⟨u, hu, hv, hleast, p, hp, q, hq, hpm, hqm, hf, hpq⟩ :=
    BW1Crossing.global_winners (by norm_num) hL hR hzero hone hLmax hRmax hs he hfaces
  have hu' := Ioo_subset_Icc_self hu
  have hpL : leftHeight u ≤ objective u p := by
    obtain ⟨v, hv, hval, _⟩ := hLmax u hu'
    exact hval.symm.trans_le (hpm hv.1)
  have hqL := hpL.trans_eq hpq
  refine ⟨u, hu, ⟨⟨hu', hv⟩, fun v h ↦ hleast v h.1 h.2⟩,
    p, hp.1.1, q, hq.1.1, ⟨?_, ?_⟩, ⟨?_, ?_⟩, hpm, hqm, hf⟩
  · exact lt_of_not_ge fun h ↦ (hfirst u hu' p hp.1.1 h).not_ge hpL
  · exact lt_of_not_ge fun h ↦ (hsep u hu' p hp.1.1 ⟨h,hp.1.2.2⟩).not_ge hpL
  · exact lt_of_not_ge fun h ↦ (hsep u hu' q hq.1.1
      ⟨hmiddle.trans hq.1.2.1,h⟩).not_ge hqL
  · exact lt_of_not_ge fun h ↦ (htail u hu' q hq.1.1 h).not_ge hqL

end

end UnivariateML.BW1Burr

end
