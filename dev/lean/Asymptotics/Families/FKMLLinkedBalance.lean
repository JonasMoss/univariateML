module

public import Asymptotics.Families.FKMLLinkedCompare
public import Asymptotics.Families.FKMLLinkedPaths
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Cancellation of the two canonical scores at equal shapes

The scores at the fit need not vanish separately. Monotonicity bounds
each by the scores at zero on every slightly slower normalization.
The quantitative comparison then recovers cancellation on the exact scale.

## Deviations
The two shapes are fixed at a common strictly fractional truth.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional
open Asymptotics.FKMLJoint Asymptotics.FKMLGlobal Asymptotics.FKMLHeld
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t c : ℝ}

private theorem order_bound {x y a b d : ℝ} (hd : 0 ≤ d) (he : x + y = 0)
    (h1 : |x - a| ≤ |a| / 2 + d) (h2 : |y - b| ≤ |b| / 2 + d)
    (h : (a ≤ d ∧ b ≤ d) ∨ (-d ≤ a ∧ -d ≤ b)) : |a| ≤ 7*d ∧ |b| ≤ 7*d := by
  have hx := abs_le.mp h1
  have hy := abs_le.mp h2
  rw [abs_le,abs_le]
  rw [abs_eq_max_neg] at hx hy
  grind

def total (s : IIDSample P unitLaw) (t : ℝ) (H : ℕ → Ω → ℝ) (n : ℕ) (w : Ω) :=
  pole t t (fun j ↦ s.obs j w) n (H n w)

def Mild (s : IIDSample P unitLaw) (t : ℝ) (H : ℕ → Ω → ℝ) :=
  ∀ δ : ℝ, 0 < δ → Tendsto (fun i ↦ total s t H i.1 i.2 / (i.1:ℝ)^(t+δ))
    (highProbability P) (𝓝 0)

variable [IsProbabilityMeasure P] {s u : IIDSample P unitLaw} {H K X Y : ℕ → Ω → ℝ}

private theorem small_base (s : IIDSample P unitLaw) (ht : t ∈ Frac) {δ ε : ℝ}
    (hd : 0 < δ) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |pole t t (fun j ↦ s.obs j i.2) i.1 0| ≤ ε * (i.1:ℝ)^(t+δ) := by
  have hb := (basePole_moment ht ht hd).small s
  filter_upwards [hb.abs.eventually (gt_mem_nhds (show |(0:ℝ)| < ε by simpa using he)),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  have hn' : 0 < (i.1:ℝ) := Nat.cast_pos.mpr hn
  simp only [scaledSum, abs_div, abs_of_pos (Real.rpow_pos_of_pos hn' (t+δ))] at hi
  exact ((div_lt_iff₀ (by positivity)).mp hi).le

private theorem oriented (ht : t ∈ Frac) {p : ℕ → ℝ} {n : ℕ} {a b d : ℝ}
    (hc : c = 1 ∨ c = -1) (ha : Interior t t p n a) (hb : a = c * b)
    (h : |pole t t p n 0| ≤ d) :
    (0 ≤ b → c * pole t t p n a ≤ d) ∧ (b ≤ 0 → -d ≤ c * pole t t p n a) := by
  have hz : Interior t t p n 0 := by
    intro i hi
    exact ⟨(ha i hi).1,by simpa using (ha i hi).1⟩
  rcases hc with rfl | rfl
  · rw [one_mul] at hb ⊢
    exact ⟨fun he ↦ (anti ht hz (he.trans_eq hb.symm)).trans (abs_le.mp h).2,
      fun he ↦ (abs_le.mp h).1.trans (anti ht ha (hb.trans_le he))⟩
  · rw [neg_one_mul] at hb ⊢
    constructor
    · intro he
      exact neg_le.mpr ((abs_le.mp h).1.trans (anti ht ha (hb.trans_le (neg_nonpos.mpr he))))
    · intro he
      exact neg_le_neg ((anti ht hz ((neg_nonneg.mpr he).trans_eq hb.symm)).trans (abs_le.mp h).2)

theorem mild_pair (ht : t ∈ Frac) (hf : SignedPaths t t s H X)
    (hg : SignedPaths t t u K Y) (hc : c = 1 ∨ c = -1)
    (he : ∀ᶠ i in highProbability P, c * X i.1 i.2 + Y i.1 i.2 = 0 ∧
      H i.1 i.2 = c * K i.1 i.2) :
    Mild s t H ∧ Mild u t K := by
  have hall (δ : ℝ) (hd : 0 < δ) (ε : ℝ) (hε : 0 < ε) :
      ∀ᶠ i in highProbability P,
        dist (total s t H i.1 i.2 / (i.1:ℝ)^(t+δ)) 0 < ε ∧
        dist (total u t K i.1 i.2 / (i.1:ℝ)^(t+δ)) 0 < ε := by
    have h8 : 0 < ε / 8 := by positivity
    filter_upwards [small_base s ht hd h8,small_base u ht hd h8,
      FKMLLinked.compare ht ht hf h8,FKMLLinked.compare ht ht hg h8,he,
      highProbability_atTop P (eventually_gt_atTop 0)] with i h1 h2 h3 h4 he' hn
    have hn' : 1 ≤ (i.1:ℝ) := by exact_mod_cast (show 1 ≤ i.1 from hn)
    have hn0 := zero_lt_one.trans_le hn'
    let N := (i.1:ℝ)^(t+δ)
    have hN : 0 < N := by unfold N; positivity
    let d := ε / 8 * N
    have hD : ε / 8 * (i.1:ℝ)^t ≤ d := mul_le_mul_of_nonneg_left
      (Real.rpow_le_rpow_of_exponent_le hn' (le_add_of_nonneg_right hd.le)) h8.le
    let a := total s t H i.1 i.2
    let b := total u t K i.1 i.2
    have hL := oriented ht hc h3.1 he'.2 h1
    have hR := oriented ht (c := 1) (Or.inl rfl) h4.1 (one_mul _).symm h2
    simp only [one_mul] at hR
    have hab : (c*a ≤ d ∧ b ≤ d) ∨ (-d ≤ c*a ∧ -d ≤ b) := by
      rcases le_total 0 (K i.1 i.2) with hh | hh
      · exact Or.inl ⟨hL.1 hh,hR.1 hh⟩
      · exact Or.inr ⟨hL.2 hh,hR.2 hh⟩
    have habs : |c| = 1 := by rcases hc with rfl | rfl <;> norm_num
    have hl : |c * X i.1 i.2 - c*a| ≤ |c*a|/2 + d := by
      rw [← mul_sub,abs_mul,abs_mul,habs,one_mul,one_mul]
      exact h3.2.trans (add_le_add le_rfl hD)
    have hr : |Y i.1 i.2 - b| ≤ |b|/2 + d := h4.2.trans (add_le_add le_rfl hD)
    have hh := order_bound (show 0 ≤ d by unfold d; positivity) he'.1 hl hr hab
    rw [abs_mul,habs,one_mul] at hh
    have bound (z : ℝ) (hz : |z| ≤ 7*d) : dist (z / N) 0 < ε := by
      rw [Real.dist_eq,sub_zero,abs_div,abs_of_pos hN,div_lt_iff₀ hN]
      unfold d at hz
      linarith [mul_pos hε hN]
    exact ⟨bound a hh.1,bound b hh.2⟩
  constructor
  · intro δ hd
    exact Metric.tendsto_nhds.mpr fun ε hε ↦ (hall δ hd ε hε).mono fun _ h ↦ h.1
  · intro δ hd
    exact Metric.tendsto_nhds.mpr fun ε hε ↦ (hall δ hd ε hε).mono fun _ h ↦ h.2

end Asymptotics.FKMLLinked
