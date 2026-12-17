module

public import Asymptotics.Families.SgedUsc

set_option linter.style.header false

/-! # Compact upper levels and attainment for the all-free SGED

Two separated observations control the total charge from below by
the observed gap divided by the total width, less one. This confines
the width away from zero. The height bounds it from above. Reusing
the charge bounds then confines both endpoints separately.

## Deviations

The sample is nonconstant. The likelihood includes the two half
faces and the uniform face with contact allowed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedData
open SgedFree Rate2EndpointCriterion
open Twopiece4GedProfilePath (gammaTerm gammaTerm_continuousOn)

variable {n : ℕ} {y : Fin n → ℝ} {x : Trial}

private theorem boundary (i : Fin n) {r d : ℝ} {b : Bool}
    (hr : r ∈ Icc (0 : ℝ) 1) (hx : x ∈ box n) (hc : covered y b r d x.2.2) :
    0 ≤ depth b n (y i) + d + n * width n x *
      charge y b r (width n x) d x.2.2 := by
  refine (charge_bound i hr.1 hx.2.2 hx.2.1 hc).trans (add_le_add_right ?_ _)
  apply mul_le_mul_of_nonneg_right _ (charge_nn ..)
  rw [mul_right_comm]
  exact mul_le_mul_of_nonneg_right
    ((mul_le_of_le_one_left hx.2.1.1 hr.2).trans hx.2.1.2) hx.2.2.le

private theorem bounds {N D : ℝ} (hn : 0 < N) (hd : 0 < D) (B : ℝ) :
    ∃ l > 0, ∃ u > 0, ∃ A ≥ 0, ∀ W > 0, ∀ p ≥ 0, p ≤ -N * log W + B →
      D / W ≤ 1 + p → W ∈ Icc l u ∧ p ≤ A := by
  let a := D / (2*N)
  have ha : 0 < a := by unfold a; positivity
  let C := 1 + |1 + B - N - N * log a|
  have hc : 0 < C := by unfold C; positivity
  let l := N*a/C
  have hl : 0 < l := by unfold l; positivity
  refine ⟨l,hl,exp (B/N),exp_pos _,|-N * log l + B|,abs_nonneg _,?_⟩
  intro W hW p hp hb hg
  have he : D / W = 2 * N * (a / W) := by unfold a; field_simp
  rw [he] at hg
  have hlog := log_le_sub_one_of_pos (div_pos ha hW)
  rw [log_div ha.ne' hW.ne'] at hlog
  have hc' : 1 + B - N - N * log a ≤ C :=
    (le_abs_self _).trans (le_add_of_nonneg_left zero_le_one)
  have hl' : l ≤ W := by
    rw [show l = N*a/C from rfl, div_le_iff₀ hc, mul_comm W, ← div_le_iff₀ hW, mul_div_assoc]
    linarith only [hc',hb,hg,mul_le_mul_of_nonneg_left hlog hn.le]
  refine ⟨⟨hl',?_⟩,hb.trans ?_⟩
  · rw [← log_le_iff_le_exp hW, le_div_iff₀ hn]
    linarith only [hb,hp]
  · exact le_trans (add_le_add_left
      (mul_le_mul_of_nonpos_left (log_le_log hl hl') (neg_nonpos.mpr hn.le)) _) (le_abs_self _)

/-- Every finite superlevel lies inside a compact subset of the parameter box. -/
theorem compact (hy : ∃ i j, y i ≠ y j) (L : ℝ) :
    ∃ K : Set Trial, IsCompact K ∧ K ⊆ box n ∧
      ∀ x, feasible y x → L ≤ ll y x → x ∈ K := by
  obtain ⟨i,j,hij⟩ : ∃ i j, y i < y j := by
    obtain ⟨i,j,hij⟩ := hy
    rcases lt_or_gt_of_ne hij with h | h
    · exact ⟨i,j,h⟩
    · exact ⟨j,i,h⟩
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  obtain ⟨t,_,hm⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hn.le)
    (gammaTerm_continuousOn n)
  obtain ⟨l,hl,u,hu,A,hA,hb⟩ := bounds hn (sub_pos.mpr hij) (gammaTerm n t - L)
  let a := -(n : ℝ) * y i - n*u*A
  let b := -(n : ℝ) * (1 - y j) - n*u*A
  let M := (n : ℝ)*u - n
  let K : Set Trial := ((Icc a (M-b) ×ˢ Icc b (M-a)) ×ˢ
    (Icc (0 : ℝ) 1 ×ˢ Icc (0 : ℝ) n)) ∩ {x | l ≤ width n x}
  refine ⟨K,?_,fun _ h ↦ ⟨h.1.2.1,h.1.2.2,hl.trans_le h.2⟩,?_⟩
  · exact ((isCompact_Icc.prod isCompact_Icc).prod
      (isCompact_Icc.prod isCompact_Icc)).inter_right
        (isClosed_le continuous_const (width_cont n))
  rintro x ⟨hx,hlc,hrc⟩ hL
  have hW := hx.2.2
  have hs : x.1.1 + x.1.2 = n * width n x - n := by
    unfold width totalWidth
    field_simp
    ring
  have hlb := boundary i hx.1 hx hlc
  have hrb := boundary j ⟨sub_nonneg.mpr hx.1.2,sub_le_self 1 hx.1.1⟩ hx hrc
  simp only [depth, Bool.false_eq_true, ↓reduceIte] at hlb hrb
  have hγ : gammaTerm n x.2.2 ≤ gammaTerm n t := hm hx.2.1
  let p := charge y true x.2.1 (width n x) x.1.1 x.2.2
  let q := charge y false (1-x.2.1) (width n x) x.1.2 x.2.2
  have hp : 0 ≤ p := charge_nn ..
  have hq : 0 ≤ q := charge_nn ..
  have hpay : p + q ≤ -(n : ℝ) * log (width n x) + (gammaTerm n t - L) := by
    rw [ll, height_eq] at hL
    unfold p q
    linarith only [hL,hγ]
  have hgap : (y j - y i) / width n x ≤ 1 + (p+q) := by
    rw [div_le_iff₀ hW, ← mul_le_mul_iff_right₀ hn]
    unfold p q
    linarith only [hlb,hrb,hs]
  obtain ⟨hw,hcost⟩ := hb _ hW _ (add_nonneg hp hq) hpay hgap
  have hcap (v : ℝ) (hv : v ≤ p + q) : n * width n x * v ≤ n*u*A :=
    (mul_le_mul_of_nonneg_left (hv.trans hcost) (mul_pos hn hW).le).trans
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hw.2 hn.le) hA)
  have ha' : a ≤ x.1.1 := by
    have h := hcap p (le_add_of_nonneg_right hq)
    unfold p at h
    unfold a
    linarith only [hlb,h]
  have hb' : b ≤ x.1.2 := by
    have h := hcap q (le_add_of_nonneg_left hp)
    unfold q at h
    unfold b
    linarith only [hrb,h]
  have hM : x.1.1 + x.1.2 ≤ M := hs.le.trans
    (sub_le_sub_right (mul_le_mul_of_nonneg_left hw.2 hn.le) _)
  exact ⟨⟨⟨⟨ha',by linarith only [hM,hb']⟩,⟨hb',by linarith only [hM,ha']⟩⟩,hx.1,hx.2.1⟩,hw.1⟩

/-- The likelihood on the full closed chart attains its maximum on
any nonconstant sample. -/
theorem attain (hy : ∃ i j, y i ≠ y j) : ∃ x, win y x := by
  classical
  obtain ⟨i,j,hij⟩ := hy
  have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let q : Trial := ((0,0),1/2,n)
  have hq : feasible y q := by
    refine ⟨⟨by norm_num [q],⟨hn'.le,le_rfl⟩,by norm_num [width,totalWidth,q]⟩,?_,?_⟩
    · exact fun h ↦ ((mul_pos (by norm_num : (0 : ℝ) < 1/2) hn').ne' h).elim
    · exact fun h ↦ ((mul_pos (by norm_num : (0 : ℝ) < 1-1/2) hn').ne' h).elim
  obtain ⟨K,hK,hs,hcomp⟩ := compact ⟨i,j,hij⟩ (ll y q)
  have hk := hcomp q hq le_rfl
  obtain ⟨f,_,hf⟩ := exists_measurable_extended_argmax (F := value (n := n)) hK
    ⟨q,hk⟩ ((usc hn).mono (fun _ hz ↦ ⟨hz.1,hs hz.2⟩))
  have hm := isMaxOn_iff.mp (hf y).2
  have hq' := hm q hk
  rw [value,ite_eq_left hq] at hq'
  have ha : feasible y (f y) := by
    by_contra h
    simp [value,h] at hq'
  refine ⟨f y,ha,?_⟩
  intro p _
  change value y p ≤ value y (f y)
  by_cases hp : feasible y p
  · rcases le_total (ll y p) (ll y q) with hl | hl
    · rw [value,ite_eq_left hp]
      exact (EReal.coe_le_coe_iff.mpr hl).trans hq'
    · exact hm p (hcomp p hp hl)
  · rw [value,ite_eq_right hp]
    exact bot_le

end Asymptotics.SgedData
