module

public import Asymptotics.Families.GandhZeroScore

/-!
# Observation-wise comparison in free parameters

A common positive factor bounds the relative changes of scale and distance
to the endpoint. Its cube is absorbed into the integrable cost. A bound on
the sample sum of this same cost will guarantee feasible trial points.

## Deviations

The upper expansion applies throughout the feasible neighborhood. Its
reverse is used only where the relative changes are at most one half.
-/

@[expose] public section

open Set Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GandhZeroModel Asymptotics.GandhZeroScore
open Asymptotics.GandhZeroMoments Asymptotics.GandhZeroExpansion

namespace Asymptotics.GandhZeroDisplacement

noncomputable section

variable {d : ℕ} {g : ℝ} {p : V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def K (g : ℝ) (p : V) (e : E →L[ℝ] V) := 1 + ‖U g p e‖ + ‖V₁ p e‖
def rad (g K z : ℝ) := K * (1 + W g z)
def raw (g : ℝ) (p : V) (x : ℝ) := 1 + g * ((x - p 0) / p 1)

variable {e : EuclideanSpace ℝ (Fin d) →L[ℝ] V} {a : EuclideanSpace ℝ (Fin d)} {x : ℝ}

theorem K_pos (g : ℝ) (p : V) (e : E →L[ℝ] V) : 0 < K g p e := by
  unfold K
  positivity

theorem rad_pos (g z : ℝ) (p : V) (e : E →L[ℝ] V) : 0 < rad g (K g p e) z :=
  mul_pos (K_pos _ _ _) (add_pos zero_lt_one (exp_pos _))

private theorem raw_pos (hg : g ≠ 0) (hp : p ∈ D) (hx : 0 < pdf g x p) :
    0 < raw g p x := by
  have hs : 0 < p 1 := hp
  apply pos_of_mul_pos_left _ hs.le
  rw [raw,add_mul,mul_assoc,div_mul_cancel₀ _ hs.ne',one_mul]
  linarith [(positive_iff hg hp x).mp hx]

theorem directions (g z : ℝ) (p : V) (e : E →L[ℝ] V) (a : E) :
    |W g z * ⟪U g p e, a⟫| ≤ rad g (K g p e) z * ‖a‖ ∧
    |⟪V₁ p e, a⟫| ≤ rad g (K g p e) z * ‖a‖ ∧ |⟪V₁ p e, a⟫| ≤ K g p e * ‖a‖ := by
  have h0 : 0 < W g z := exp_pos _
  have hu : ‖U g p e‖ ≤ K g p e := by unfold K; linarith [norm_nonneg (V₁ p e)]
  have hv : ‖V₁ p e‖ ≤ K g p e := by unfold K; linarith [norm_nonneg (U g p e)]
  have hr : K g p e ≤ rad g (K g p e) z :=
    le_mul_of_one_le_right (K_pos _ _ _).le (by linarith)
  have hb := (abs_real_inner_le_norm (V₁ p e) a).trans
    (mul_le_mul_of_nonneg_right hv (norm_nonneg _))
  refine ⟨?_,hb.trans (mul_le_mul_of_nonneg_right hr (norm_nonneg _)),hb⟩
  rw [abs_mul,abs_of_pos h0]
  refine (mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) h0.le).trans ?_
  rw [← mul_assoc,mul_comm (W g z)]
  exact mul_le_mul_of_nonneg_right (mul_le_mul hu (by linarith) h0.le
    (K_pos _ _ _).le) (norm_nonneg _)

private theorem raw_eq (hg : g ≠ 0) (hp : p ∈ D) (hx : 0 < pdf g x p)
    (hq : p + e a ∈ D) :
    raw g (p + e a) x =
      raw g p x * (1 + W g (Z g p x) * ⟪U g p e, a⟫) / (1 + ⟪V₁ p e, a⟫) := by
  have hs : 0 < p 1 := hp
  have hs' : 0 < p 1 + e a 1 := hq
  have ht := raw_pos hg hp hx
  have hw : W g (Z g p x) = (raw g p x)⁻¹ := by
    unfold raw at ht ⊢
    rw [W,Z,neg_mul,mul_div_cancel₀ _ hg,exp_neg,exp_log ht]
  rw [hw,dir₁,dir₂]
  have hv : 0 < 1 + e a 1 / p 1 := by
    field_simp
    linarith
  have he : raw g p x * (1 + (raw g p x)⁻¹ * ((e a 1 - g * e a 0) / p 1)) =
      raw g p x + (e a 1 - g * e a 0)/p 1 := by field_simp
  rw [he]
  change 1 + g * ((x - (p 0 + e a 0))/(p 1 + e a 1)) = _
  unfold raw
  field_simp
  ring

private theorem scale_eq (p : V) (hp : p ∈ D) (e : E →L[ℝ] V) (a : E) :
    (p + e a) 1 = p 1 * (1 + ⟪V₁ p e, a⟫) := by
  rw [dir₂,mul_add,mul_one,mul_div_cancel₀ _ (show 0 < p 1 from hp).ne']
  rfl

theorem feasible (hg : g ≠ 0) (hp : p ∈ D) (hx : 0 < pdf g x p)
    (ht : rad g (K g p e) (Z g p x) * ‖a‖ ≤ 1 / 2) :
    p + e a ∈ D ∧ 0 < pdf g x (p + e a) := by
  obtain ⟨hu,hv,_⟩ := directions g (Z g p x) p e a
  have hs : 0 < p 1 := hp
  have hv' : 0 < 1 + ⟪V₁ p e, a⟫ := by linarith [(abs_le.mp (hv.trans ht)).1]
  have hu' : 0 < 1 + W g (Z g p x)*⟪U g p e, a⟫ :=
    by linarith [(abs_le.mp (hu.trans ht)).1]
  have hq : 0 < (p + e a) 1 := (scale_eq p hp e a).symm ▸ mul_pos hs hv'
  have hh : 0 < raw g (p + e a) x := by
    rw [raw_eq hg hp hx hq]
    exact div_pos (mul_pos (raw_pos hg hp hx) hu') hv'
  unfold raw at hh
  rw [GandhZeroModel.pdf,core,ite_eq_left hh]
  exact ⟨hq,div_pos (exp_pos _) hq⟩

private theorem log_pdf (hg : g ≠ 0) (hp : p ∈ D) (hx : 0 < pdf g x p) :
    log (pdf g x p) = -((log (raw g p x)/g)^2)/2 - log (raw g p x) - log (p 1) := by
  have ht := raw_pos hg hp hx
  unfold raw at ht ⊢
  rw [GandhZeroModel.pdf,core,ite_eq_left ht,
    log_div (exp_pos _).ne' (show 0 < p 1 from hp).ne',log_exp]

theorem difference (hg : g ≠ 0) (hp : p ∈ D) (hx : 0 < pdf g x p)
    (hq : p + e a ∈ D) (hy : 0 < pdf g x (p + e a)) :
    log (pdf g x (p + e a)) - log (pdf g x p) =
    gain g (Z g p x) (W g (Z g p x) * ⟪U g p e, a⟫) ⟪V₁ p e, a⟫ := by
  have hs : 0 < p 1 := hp
  have hs' : 0 < (p + e a) 1 := hq
  rw [scale_eq p hp e a] at hs'
  have hv := pos_of_mul_pos_right hs' hs.le
  have ht := raw_pos hg hp hx
  have ht' := raw_pos hg hq hy
  rw [raw_eq hg hp hx hq] at ht'
  have hu : 0 < 1 + W g (Z g p x) * ⟪U g p e, a⟫ :=
    pos_of_mul_pos_right (by simpa using (lt_div_iff₀ hv).mp ht') ht.le
  rw [log_pdf hg hq hy,log_pdf hg hp hx,raw_eq hg hp hx hq,
    log_div (mul_pos ht hu).ne' hv.ne',log_mul ht.ne' hu.ne',
    scale_eq p hp e a,log_mul hs.ne' hv.ne']
  unfold gain
  change _ = -(1 + (log (raw g p x)/g)/g) * _ + (log (raw g p x)/g)/g * _ - _
  ring

end
end Asymptotics.GandhZeroDisplacement
end
