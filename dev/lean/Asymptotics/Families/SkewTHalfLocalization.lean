module

public import Asymptotics.Families.SkewTHalfProfile
public import Asymptotics.Families.SkewTHalfRace
public import Asymptotics.Families.SkewTHalfWindow

set_option linter.style.header false

/-! # Localizing the slant and displacement of skew-t maximizers

On the spacing coupling, consistency implies enough early observations
are available for the paired comparison. The bound applies at the fitted
scale and inverse degrees of freedom, including their endpoints.

## Deviations

This pathwise theorem requires convergence of the nuisance parameters,
the join and two empirical averages. These inputs are separate from
the spacing argument.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfLocalization
open SkewTHalfProfile SkewTHalfRace SkewTHalfWindow SkewTHalfBulk
open SkewTHalfQuantile SkewTHalfPenalty HalfSkewStudentConfine
open TwoPieceStudentRegular (V)
open Twopiece4GedProfilePath (first)
open LeftEMGEdgeWindow (Point smooth)

def win {n : ℕ} (y : Fin n → ℝ) (q : V) : Prop :=
  q ∈ D ∧ 0 < q 2 ∧ 0 < (∏ i, density (y i) q) ∧
    ∀ v ∈ D, (∏ i, density (y i) v) ≤ ∏ i, density (y i) q

noncomputable def low (n : ℕ) (y : Fin n → ℝ) := if hn : 0 < n then first hn y else 0

variable {b t : ℝ} {x : ℕ → ℝ} {n : ℕ}

theorem low_scaled_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i) :
    Tendsto (fun n : ℕ ↦ (n : ℝ)*c b t*low n (obs b t n x)) atTop (𝓝 (x 0)) := by
  refine (min_limit hb ht hx).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [low, dite_eq_left hn, obs_min hb ht hn hx]

theorem low_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i) :
    Tendsto (fun n ↦ low n (obs b t n x)) atTop (𝓝 0) := by
  refine ((low_scaled_limit hb ht hx).div_atTop
    (tendsto_natCast_atTop_atTop.atTop_mul_const (c_pos hb t))).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  exact mul_div_cancel_left₀ _ (by positivity [c_pos hb t])

theorem split (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (f : ℝ → ℝ) :
    (∑ i, f ((n:ℝ)*c b t*(obs b t n x i - first hn (obs b t n x)))) =
      f 0 + ∑ i ∈ Finset.range (n-1), f (depth b t n x i) := by
  simpa using penalty_split hb ht hn hx f 0 1

private theorem available {K J : ℕ} (hK : 16 ≤ K) {N : ℕ → ℕ}
    (hN : Tendsto N atTop atTop) {s : ℕ → ℝ} (hs : Tendsto s atTop (𝓝 0)) :
    ∀ᶠ j in atTop, J ≤ N j / K ∧ N j / K ≤ N j - 1 ∧
      2*((N j:ℝ)*s j) ≤ 6/5*((N j / K : ℕ) : ℝ) := by
  have hk : 0 < K := by omega
  filter_upwards [hN.eventually (eventually_ge_atTop (K * (J+1))),
    hs.eventually (gt_mem_nhds (by positivity : (0:ℝ) < 1/(4*K)))] with j hj hs'
  have hh : J+1 ≤ N j / K := (Nat.le_div_iff_mul_le hk).mpr (by rwa [mul_comm])
  have hp := Nat.div_lt_self (show 0 < N j from lt_of_lt_of_le (by positivity) hj)
    (show 1 < K by omega)
  refine ⟨by omega, by omega, ?_⟩
  have hn : N j ≤ 2*K*(N j / K) := by
    have h := Nat.mod_add_div (N j) K
    have hm := Nat.mod_lt (N j) hk
    have hv := Nat.mul_le_mul_left K (show 1 ≤ N j / K by omega)
    nlinarith
  have hn' : (N j:ℝ) ≤ 2*K*((N j / K : ℕ) : ℝ) := by exact_mod_cast hn
  apply le_trans (mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_left hs'.le (Nat.cast_nonneg _)) two_pos.le)
  have hk' : (0:ℝ) < K := by positivity
  rw [← mul_assoc, ← mul_div_assoc, div_le_iff₀ (by positivity : (0:ℝ)<4*K)]
  nlinarith only [hn',Nat.cast_nonneg (α := ℝ) (N j)]

theorem confine (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hx : x ∈ LeftEMGEdgeUnique.good)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (hy : Good b t (N := N) (fun j ↦ obs b t (N j) x)) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 (truth b t)))
    (hf : ∀ᶠ j in atTop, win (obs b t (N j) x) (q j)) :
    ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth ∧ ∀ᶠ j in atTop,
      point (c b t) (low (N j) (obs b t (N j) x)) (N j) (q j) ∈ insert 0 K := by
  obtain ⟨K,hK,B,hB,hu⟩ := depth_upper hb ht hx.1 hx.2.2
  obtain ⟨J,ε,M,hε,hw⟩ := window hB
  refine ⟨Icc (0:ℝ) M ×ˢ Icc ε M, isCompact_Icc.prod isCompact_Icc,
    fun _ h ↦ hε.trans_le h.2.1, ?_⟩
  have hc := c_pos hb t
  have hq' (i : Fin 4) := ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).tendsto _).comp hq
  have hr : Tendsto (fun j ↦ q j 1) atTop (𝓝 b) := hq' 1
  have hl : Tendsto (fun j ↦ q j 0) atTop (𝓝 0) := hq' 0
  have hk : Tendsto (fun j ↦ q j 3) atTop (𝓝 t) := hq' 3
  have hm := (low_limit hb ht hx.1).comp hN
  obtain ⟨a,ha,he⟩ := expansion hb ht hN hy hr hk (hf.mono fun _ h ↦ h.1.2.2) hm hl
  have hR := (((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const hc).atTop_mul_pos hb
    (show Tendsto (fun j ↦ q j 1) atTop (𝓝 b) from hr)
  have hD := (hl.sub hm).const_mul (c b t)
  rw [sub_zero,mul_zero] at hD
  filter_upwards [hf,he,hN.eventually hu,hN.eventually (eventually_gt_atTop 0),
    available (J := J) hK hN hD, ha.eventually (lt_mem_nhds zero_lt_one),
    ha.eventually (gt_mem_nhds (by norm_num : (1:ℝ)<11/10)),
    hR.eventually (eventually_ge_atTop 1)] with j hj he' hu' hn hv ha' ha'' hR'
  rw [low, dite_eq_left hn]
  let y := obs b t (N j) x
  let m := first hn y
  let p := point (c b t) m (N j) (q j)
  obtain ⟨hp,hopt,_⟩ := profile hc hn hj.1 hj.2.1 hj.2.2.1 hj.2.2.2
  rcases hp with hp | hp
  · exact Or.inl hp
  refine Or.inr ?_
  have ht' : 0 < p.2 := hp
  have hval : 0 ≤ trial (c b t) hn y (q j 1) (q j 3) p := by
    exact (show trial (c b t) hn y (q j 1) (q j 3) 0 = 0 by simp [trial]).ge.trans
      (hopt (mem_insert _ _))
  have hloc : m + p.1 / (N j*c b t) = q j 0 := by
    change m + (N j*c b t*(q j 0-m))/(N j*c b t) = _
    rw [mul_div_cancel_left₀ _ (by positivity)]
    ring
  have hg : gain y (q j 1) (q j 3) m (q j 0) = a j * p.1 := by
    simp only [Function.comp_apply, low, dite_eq_left hn] at he'
    exact he'
  have hsize : 2*p.1 ≤ 6/5*((N j / K : ℕ) : ℝ) := by
    have hs := hv.2.2
    simp only [Function.comp_apply, low, dite_eq_left hn] at hs
    simpa only [p,point,m,y,mul_assoc] using hs
  have hwin := hw hj.1.2.2 (r := (N j:ℝ)*c b t*q j 1) (Or.inr hR')
    hv.1 ht' hsize hu'
  apply hwin
  intro l hl'
  rw [trial, ite_eq_left ht', sub_nonneg] at hval
  change _ ≤ gain y _ _ m (m + p.1 / (N j*c b t)) at hval
  rw [hloc,hg] at hval
  rw [show y = obs b t (N j) x from rfl, split hb ht hn hx.1] at hval
  let f := term (c b t) (N j) (q j 1) (q j 3) p.1 p.2
  have hnn (z : ℝ) : 0 ≤ f z := loss_nonneg hj.1.2.2 _
  have hprefix := Finset.sum_le_sum_of_subset_of_nonneg
    (Finset.range_subset_range.mpr (hl'.trans hv.2.1))
    (f := fun i ↦ f (depth b t (N j) x i)) (fun i _ _ ↦ hnn _)
  have hbd := (add_le_add_right hprefix (f 0)).trans hval
  have hle := hbd.trans (mul_le_mul ha''.le (le_max_left p.1 0) (by
    by_contra! h
    exact (add_nonneg (hnn _) (Finset.sum_nonneg fun _ _ ↦ hnn _)).not_gt
      (hbd.trans_lt (mul_neg_of_pos_of_neg ha' h))) (by norm_num))
  simpa only [f, term, zero_sub, arg] using hle

end Asymptotics.SkewTHalfLocalization
