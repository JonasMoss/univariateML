module

public import Asymptotics.Families.FKMLTransitionEndpoint
import all Asymptotics.Families.FKMLTransitionBalance
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two free endpoints at fixed shapes, issue #142

The error estimate charges the opposite displacement only to the extent
that it exceeds the current one. This permits localization in two steps.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
namespace Asymptotics.FKMLTransition

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r k : ℝ} {H K : ℕ → Ω → ℝ}

def Equation (s : IIDSample P unitLaw) (t r : ℝ) (H K : ℕ → Ω → ℝ) : Prop :=
  ∀ᵐ w ∂P, Tendsto (fun n ↦ H n w) atTop (𝓝 0) ∧ Tendsto (fun n ↦ K n w) atTop (𝓝 0) ∧
    ∀ᶠ n in atTop, ∃ ρ > (0:ℝ), |ρ-1| ≤ |H n w|+|K n w| ∧
      ∃ u : ℕ → ℝ, (∑ i ∈ Finset.range n, endpoint t r (u i)) = 0 ∧
        ∀ i < n, u i ∈ Ioo (0:ℝ) 1 ∧ gap t r (s.obs i w)+H n w = ρ * gap t r (u i)

def scaled (t : ℝ) (H : ℕ → Ω → ℝ) (n : ℕ) (w : Ω) := (n:ℝ)^t * H n w

def Control (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (H K : ℕ → Ω → ℝ) : Prop :=
  ∀ k ∈ Ioc (0:ℝ) (1/2), ∃ M > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    let x := scaled t H n w
    x ∈ FKMLJoint.region t r g n w ∧
      ∀ B ≥ (0:ℝ), |K n w| ≤ |H n w| + B/√(n:ℝ) →
        |residualAt g n w x + scaledSum s (smoothTerm t r) t n w| ≤
          k * |residualAt g n w x - residualAt g n w 0| + M*B*(√(n:ℝ)/(n:ℝ)^t)

private theorem gap_move (ht : t ∈ Range) (hr : r ∈ Range) {p u ρ h b : ℝ}
    (hu : u ∈ Ioo (0:ℝ) 1) (he : gap t r p+h = ρ*gap t r u) (hb : 0 ≤ b)
    (hρ : |ρ-1| ≤ |h|+(|h|+b)) :
    |gap t r u-gap t r p| ≤ 8*(|h|+b) := by
  have hg := gap_inside (pos ht) (pos hr) hu
  have hrt : t/r ≤ 2 := (div_le_iff₀ (pos hr)).mpr (by linarith [ht.2,hr.1])
  rw [show gap t r u-gap t r p = h-(ρ-1)*gap t r u by linarith]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_of_pos hg.1]
  linarith [mul_le_mul hρ (show gap t r u ≤ 3 by linarith [hg.2]) hg.1.le (by positivity),
    abs_nonneg h]

theorem control_of_equation (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (ht : t ∈ Range) (hr : r ∈ Range)
    (hg : ∀ᵐ w ∂P, ∀ i, g.obs i w = gap t r (s.obs i w))
    (he : Equation s t r H K) : Control s g H K := by
  intro k hk
  have hk0 := hk.1
  obtain ⟨W,hm,hi,hW⟩ := endpoint_change ht hr (half_pos hk0) (by linarith [hk.2])
  let C := |∫ p, W p ∂unitLaw|+1
  have hC : 0 < C := by unfold C; positivity
  have hmean : (∫ p, W p ∂unitLaw) < C := (le_abs_self _).trans_lt (lt_add_one _)
  obtain ⟨δ,hδ,hd⟩ := pole_dominates_closed s ht (dom hr)
    (div_pos (show 0 < 8*C by positivity) (half_pos hk0))
  refine ⟨8*C,by positivity,?_⟩
  filter_upwards [he,hg,hd,s.empiricalMean_tendsto_ae hm hi,FKMLRegular.sample_interior s]
    with w hw hgw hdom hsum hp
  have hlim := hw.1.abs.add hw.2.1.abs
  rw [abs_zero,add_zero] at hlim
  filter_upwards [hw.2.2,hdom,hsum.eventually (ge_mem_nhds hmean),
    hlim.eventually (ge_mem_nhds (lt_min hδ (show 0 < k/2/4 by positivity))),
    eventually_gt_atTop 0] with n hn hd' hw' hh hn'
  obtain ⟨ρ,hρ,hρ',u,hzero,hu⟩ := hn
  let p := fun i ↦ s.obs i w
  let h := H n w
  have hn0 : (0:ℝ) < n := Nat.cast_pos.mpr hn'
  have hpow := rpow_pos_of_pos hn0 t
  have ha : Interior t r p n h := by
    intro i hil
    exact ⟨(gap_inside (pos ht) (pos hr) (hp i)).1,
      lt_of_lt_of_eq (mul_pos hρ (gap_inside (pos ht) (pos hr) (hu i hil).1).1) (hu i hil).2.symm⟩
  constructor
  · intro i hil
    simp only [rate,hgw,scaled,← mul_add]
    exact mul_pos hpow (ha i hil).2
  intro B hB hK
  let b := B/√(n:ℝ)
  have hb : 0 ≤ b := by unfold b; positivity
  have hws : ∑ i ∈ Finset.range n, W (p i) ≤ C*n := by
    simp only [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ hn0] at hw'
    rwa [mul_comm C]
  have hz := hd' h ((le_add_of_nonneg_right (abs_nonneg (K n w))).trans (le_min_iff.mp hh).1) ha
  rw [div_mul_eq_mul_div,div_mul_eq_mul_div,div_le_iff₀ (half_pos hk0)] at hz
  have hz' : 8*C*n*|h| ≤ |total t r p n h-total t r p n 0| * (k/2) := by
    rw [← sum_change ht ha]
    exact hz
  have hest (i) (hil : i ∈ Finset.range n) :=
    hW (p i) (hp i) _ (hu i (Finset.mem_range.mp hil)).1 ρ h (8*(|h|+b)) hρ
      (hρ'.trans (le_min_iff.mp hh).2) (by
        have := hρ'.trans (add_le_add le_rfl hK)
        change |ρ-1| ≤ |h|+(|h|+b) at this
        linarith [abs_nonneg h]) (hu i (Finset.mem_range.mp hil)).2
      (gap_move ht hr (hu i (Finset.mem_range.mp hil)).1 (hu i (Finset.mem_range.mp hil)).2
        hb (hρ'.trans (add_le_add le_rfl hK)))
  have Hs := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hest)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,hzero,
    zero_sub,abs_neg,sum_change ht ha] at Hs
  unfold residualAt scaled scaledSum
  rw [score_identity g hn' w _ hgw,score_identity g hn' w 0 hgw,zero_div,
    mul_div_cancel_left₀ _ hpow.ne',← add_div,← sub_div,abs_div,abs_div,abs_of_pos hpow,
    ← mul_div_assoc,← mul_div_assoc,← add_div]
  apply div_le_div_of_nonneg_right _ hpow.le
  apply Hs.trans
  have hnb : b*n = B*√(n:ℝ) := by
    unfold b
    have hx := sqrt_pos.mpr hn0
    field_simp
    rw [sq_sqrt hn0.le]
  unfold total at hz' ⊢
  dsimp only [p,h] at *
  linarith only [hz',mul_le_mul_of_nonneg_left hws (show 0 ≤ 8*(|H n w|+b) by positivity),
    congrArg (fun x ↦ 8*C*x) hnb]

end Asymptotics.FKMLTransition
