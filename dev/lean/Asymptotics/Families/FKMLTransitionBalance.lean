module

public import Asymptotics.Families.FKMLTransitionPair
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stationarity compared with the two centered pole sums, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
namespace Asymptotics.FKMLTransition

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r h k : ℝ} {n : ℕ} {p : ℕ → ℝ}

def total (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) :=
  ∑ i ∈ Finset.range n, poleTerm t r (p i) h

def other (p : ℕ → ℝ) (i : ℕ) := 1-p i

def Stationary (loc : Bool) (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) :=
  ∃ u : ℕ → ℝ, (∑ i ∈ Finset.range n, actual loc t r (u i)) = 0 ∧
    ∀ i < n, u i ∈ Ioo (0:ℝ) 1 ∧ gap t r (p i)+h = stretch loc h * gap t r (u i)

private theorem sum_change (ht : t ∈ Range) (hi : Interior t r p n h) :
    (∑ i ∈ Finset.range n, |change t r (p i) h|) =
      |total t r p n h-total t r p n 0| := by
  unfold total
  rw [← Finset.sum_sub_distrib]
  change _ = |∑ i ∈ Finset.range n, change t r (p i) h|
  rcases pole_sign_closed ht hi with h1|h1
  · have h2 (i) (j : i ∈ Finset.range n) : 0 ≤ change t r (p i) h :=
      sub_nonneg.mpr (h1 i (Finset.mem_range.mp j))
    rw [abs_of_nonneg (Finset.sum_nonneg h2)]
    exact Finset.sum_congr rfl fun i j ↦ abs_of_nonneg (h2 i j)
  have h2 (i) (j : i ∈ Finset.range n) : change t r (p i) h ≤ 0 :=
    sub_nonpos.mpr (h1 i (Finset.mem_range.mp j))
  rw [abs_of_nonpos (Finset.sum_nonpos h2), ← Finset.sum_neg_distrib]
  exact Finset.sum_congr rfl fun i j ↦ abs_of_nonpos (h2 i j)

omit [IsProbabilityMeasure P] in
theorem balance (s : IIDSample P unitLaw) (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range)
    (hk : 0 < k) {H : ℕ → Ω → ℝ}
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, Stationary loc t r (fun i ↦ s.obs i w) n (H n w))
    (hl : ∀ᵐ w ∂P, Tendsto (fun n ↦ H n w) atTop (𝓝 0)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let p := fun i ↦ s.obs i w
      let c := link loc t r
      let h := H n w
      Interior t r p n h ∧ Interior r t (other p) n (c*h) ∧
      |total t r p n h+c*total r t (other p) n (c*h) +
        ((∑ i ∈ Finset.range n, smoothTerm t r (p i)) +
          c*(∑ i ∈ Finset.range n, smoothTerm r t (other p i)))| ≤
      k*(|total t r p n h-total t r p n 0| +
          |total r t (other p) n (c*h)-total r t (other p) n 0|) := by
  obtain ⟨W,hm,hi,hW⟩ := comparison loc ht hr (half_pos hk)
  let K := |∫ p, W p ∂unitLaw|+1
  have hK : 0 < K := by unfold K; positivity
  have hmean : (∫ p, W p ∂unitLaw) < K := (le_abs_self _).trans_lt (lt_add_one _)
  obtain ⟨δ,hδ,hd⟩ := pole_dominates_closed s ht (dom hr) (div_pos hK (half_pos hk))
  filter_upwards [hf,hl,hd,s.empiricalMean_tendsto_ae hm hi,FKMLRegular.sample_interior s]
    with w hw hlim hdom hsum hp
  have hlim' := hlim.abs
  rw [abs_zero] at hlim'
  filter_upwards [hw,hdom,hsum.eventually (ge_mem_nhds hmean),
    hlim'.eventually (ge_mem_nhds (lt_min hδ (by norm_num : (0:ℝ)<1/2))),eventually_gt_atTop 0]
    with n hn hd' hw' hh hn'
  let p := fun i ↦ s.obs i w
  let c := link loc t r
  let h := H n w
  obtain ⟨u,hzero,hu⟩ := hn
  have hρ : 0 < stretch loc h := by
    have := (abs_le.mp (le_min_iff.mp hh).2).1
    cases loc <;> simp [stretch,h]; linarith
  have ha : Interior t r p n h := by
    intro i hil
    refine ⟨(gap_inside (pos ht) (pos hr) (hp i)).1, ?_⟩
    exact lt_of_lt_of_eq (mul_pos hρ (gap_inside (pos ht) (pos hr) (hu i hil).1).1) (hu i hil).2.symm
  have hb : Interior r t (other p) n (c*h) := by
    intro i hil
    refine ⟨(gap_inside (pos hr) (pos ht) (rev (hp i))).1, ?_⟩
    exact lt_of_lt_of_eq (mul_pos hρ (gap_inside (pos hr) (pos ht) (rev (hu i hil).1)).1)
      (shift_other loc ht hr (hu i hil).2).symm
  refine ⟨ha,hb,?_⟩
  have hn0 : (0:ℝ) < n := Nat.cast_pos.mpr hn'
  have hws : ∑ i ∈ Finset.range n, W (p i) ≤ K*n := by
    simp only [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ hn0] at hw'
    rwa [mul_comm K]
  have hz := hd' h (le_min_iff.mp hh).1 ha
  rw [div_mul_eq_mul_div,div_mul_eq_mul_div,div_le_iff₀ (half_pos hk)] at hz
  let E := fun i ↦ actual loc t r (u i) / stretch loc h -
    ((poleTerm t r (p i) h+c*poleTerm r t (other p i) (c*h)) +
      (smoothTerm t r (p i)+c*smoothTerm r t (other p i)))
  have he (i) (hil : i ∈ Finset.range n) : |E i| ≤ W (p i)*|h| + k/2 *
      (|change t r (p i) h|+|change r t (other p i) (c*h)|) := by
    have he' := hW _ (hp i) _ (hu i (Finset.mem_range.mp hil)).1 h
      (le_min_iff.mp hh).2 (hu i (Finset.mem_range.mp hil)).2
    rw [actual_eq loc ht hr (p i)] at he'
    unfold E smoothTerm
    convert he' using 2 <;> try rfl
    unfold change other c
    ring
  have Hs := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum he)
  simp only [E,Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.sum_div,
    ← Finset.mul_sum,← Finset.sum_mul,hzero,zero_div,zero_sub,abs_neg,
    sum_change ht ha,sum_change hr hb] at Hs
  have hz' : K*n*|h| ≤ |total t r p n h-total t r p n 0| *(k/2) := by
    rw [← sum_change ht ha]
    exact hz
  apply Hs.trans
  linarith only [hz',mul_le_mul_of_nonneg_right hws (abs_nonneg h),
    mul_nonneg hk.le (abs_nonneg (total r t (other p) n (c*h)-total r t (other p) n 0))]

private theorem anti (ht : t ∈ Range) {x y : ℝ} (hx : Interior t r p n x) (h : x ≤ y) :
    total t r p n y ≤ total t r p n x := by
  apply Finset.sum_le_sum
  intro i hi
  exact mul_le_mul_of_nonneg_left
    (sub_le_sub (inv_anti₀ (hx i (Finset.mem_range.mp hi)).2 (by gcongr)) le_rfl)
    (sub_pos.mpr ((one_lt_div (pos ht)).mpr ht.2)).le

private theorem triangle {A B U c : ℝ} (hc : 1/2 ≤ |c| ∧ |c| ≤ 2)
    (h : (0 ≤ A ∧ c*U ≤ c*B) ∨ (A ≤ 0 ∧ c*B ≤ c*U)) :
    |A|+|B| ≤ 2*|A+c*B|+8*|U| := by
  have he : |A|+|c*B-c*U| = |A+c*B-c*U| := by
    rw [add_sub_assoc]
    rcases h with ⟨h1,h2⟩|⟨h1,h2⟩
    · rw [abs_of_nonneg h1,abs_of_nonneg (sub_nonneg.mpr h2),
        abs_of_nonneg (add_nonneg h1 (sub_nonneg.mpr h2))]
    rw [abs_of_nonpos h1,abs_of_nonpos (sub_nonpos.mpr h2),
      abs_of_nonpos (add_nonpos h1 (sub_nonpos.mpr h2)),neg_add]
  have hb := abs_add_le (c*B-c*U) (c*U)
  rw [sub_add_cancel,abs_mul c B] at hb
  have hu : |c*U| ≤ 2*|U| := by rw [abs_mul]; gcongr; exact hc.2
  linarith only [he,hb,hu,abs_sub (A+c*B) (c*U),abs_nonneg A,
    mul_le_mul_of_nonneg_right hc.1 (abs_nonneg B)]

theorem order_bound (ht : t ∈ Range) (hr : r ∈ Range) {c z : ℝ}
    (hc : 1/2 ≤ |c| ∧ |c| ≤ 2)
    (ha : Interior t r p n h) (hb : Interior r t (other p) n (c*h))
    (hz : Interior t r p n z) (hu : Interior r t (other p) n (c*z))
    (he : total t r p n z = 0) :
    |total t r p n h| + |total r t (other p) n (c*h)| ≤
      2*|total t r p n h+c*total r t (other p) n (c*h)| + 8*|total r t (other p) n (c*z)| := by
  apply triangle hc
  rcases le_total h z with hh|hh
  · left
    refine ⟨he ▸ anti ht ha hh, ?_⟩
    rcases le_total 0 c with h'|h'
    · exact mul_le_mul_of_nonneg_left (anti hr hb (mul_le_mul_of_nonneg_left hh h')) h'
    exact mul_le_mul_of_nonpos_left (anti hr hu (mul_le_mul_of_nonpos_left hh h')) h'
  right
  refine ⟨(anti ht hz hh).trans_eq he, ?_⟩
  rcases le_total 0 c with h'|h'
  · exact mul_le_mul_of_nonneg_left (anti hr hu (mul_le_mul_of_nonneg_left hh h')) h'
  exact mul_le_mul_of_nonpos_left (anti hr hb (mul_le_mul_of_nonpos_left hh h')) h'

theorem absorb {A B U c F G X Y D R ε : ℝ}
    (hD : 0 < D) (hε : 0 < ε) (hk : 0 < k) (hk' : k ≤ 1/8) (hkR : k*R ≤ ε/32)
    (hc : |c| ≤ 2) (hx : |X| ≤ R*D) (hy : |Y| ≤ ε/32*D)
    (hf : |F| ≤ ε/32*D) (hg : |G| ≤ ε/32*D) (hu : |U| ≤ ε/32*D)
    (ho : |A|+|B| ≤ 2*|A+c*B|+8*|U|)
    (he : |A+c*B+(F+c*G)| ≤ k*(|A-X|+|B-Y|)) :
    |A| < ε*D := by
  have h1 : |A+c*B| ≤ k*(|A|+|B|)+k*R*D+k*(ε/32*D)+3*(ε/32*D) := by
    have h2 := abs_sub (A+c*B+(F+c*G)) (F+c*G)
    rw [add_sub_cancel_right] at h2
    have h3 := abs_add_le F (c*G)
    rw [abs_mul] at h3
    linarith only [h2,h3,he,hf,mul_le_mul hc hg (abs_nonneg _) (by norm_num),
      mul_le_mul_of_nonneg_left ((abs_sub A X).trans (add_le_add le_rfl hx)) hk.le,
      mul_le_mul_of_nonneg_left ((abs_sub B Y).trans (add_le_add le_rfl hy)) hk.le]
  linarith only [ho,hu,h1,abs_nonneg B,mul_pos hε hD,
    mul_le_mul_of_nonneg_right hk' (add_nonneg (abs_nonneg A) (abs_nonneg B)),
    mul_le_mul_of_nonneg_right hk' (show 0 ≤ ε/32*D by positivity),
    mul_le_mul_of_nonneg_right hkR hD.le]

end Asymptotics.FKMLTransition
