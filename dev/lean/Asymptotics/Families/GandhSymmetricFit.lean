module

public import Asymptotics.Families.GandhSymmetric
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment at symmetric critical multiplicities above unit tail

For h > 1 the logarithmic correction tends to minus infinity at the
critical polynomial order. A nearest observation controls all ties,
and one may lose an arbitrarily large constant at every other point.

## Deviations

Both shapes are fixed with zero skew. For a held median only ties at
the prescribed value enter the criterion.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhSymmetric

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {h t y z : ℝ}

theorem nonnegative (hh : 0 < h) (he : atMedian x t * h ≤ n - atMedian x t) :
    0 ≤ ∑ i, δ (x i) t h := by
  have hδ (y : ℝ) : δ y t h =
      1/h - (if y = t then (1:ℝ) else 0) * (1+1/h) := by
    unfold δ
    split <;> ring
  simp_rw [hδ]
  rw [Finset.sum_sub_distrib,← Finset.sum_mul,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  unfold atMedian at he
  field_simp
  linarith

theorem small_sum (hn : 0 < n) (hh : 1 < h) {C u : ℝ} (ht : Tail (f h) C u)
    (he : atMedian x t * h ≤ n - atMedian x t) (B : ℝ) :
    ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s → (∀ i, |t - q 0| ≤ |x i - q 0|) →
      finLogLikelihood (L (f h)) x q < B := by
  have hp := zero_lt_one.trans hh
  have hst : 0 < n - atMedian x t := by
    have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
    by_contra! hn''
    have ha : 0 < atMedian x t := by linarith
    linarith [mul_pos ha hp]
  let A := (B - 1 - n*C)/(n - atMedian x t)
  let c (i : Fin n) := C + (1 - (if x i = t then (1:ℝ) else 0)) * A
  have hsum : (∑ i, c i) = B - 1 := by
    unfold c
    rw [Finset.sum_add_distrib,← Finset.sum_mul,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,nsmul_eq_mul,mul_one]
    change n*C + (n - atMedian x t)*A = B - 1
    unfold A
    rw [mul_div_cancel₀ _ hst.ne']
    ring
  have hi (i : Fin n) : ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s →
      |t-q 0| ≤ |x i-q 0| → L (f h) (x i) q ≤ c i + δ (x i) t h * log s := by
    by_cases e : x i = t
    · filter_upwards with s q hq _
      simp only [L,c,δ,ite_eq_left e,sub_self,zero_mul,add_zero,neg_one_mul,hq]
      linarith [ht.bound ((x i - q 0)/s)]
    have hd : 0 < |x i - t| := abs_pos.mpr (sub_ne_zero.mpr e)
    filter_upwards [small (y := x i) hh (half_pos hd) (C+A)] with s hs q hq hm
    have hd' : |x i-t|/2 ≤ |x i-q 0| := by
      have h' := abs_sub (x i - q 0) (t - q 0)
      rw [sub_sub_sub_cancel_right] at h'
      linarith
    simpa only [c,δ,ite_eq_right e,sub_zero,one_mul] using hs _ hq hd'
  filter_upwards [eventually_all.mpr hi,self_mem_nhdsWithin,
    mem_nhdsWithin_of_mem_nhds (gt_mem_nhds one_pos)] with s hs hs' hs'' q hq hm
  have hu := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hs i q hq (hm i)
  rw [Finset.sum_add_distrib,hsum,← Finset.sum_mul] at hu
  apply hu.trans_lt
  linarith [mul_nonpos_of_nonneg_of_nonpos (nonnegative hp he)
    (log_nonpos (show 0 < s from hs').le (show s < 1 from hs'').le)]

private theorem attained_on {S : Set V} (hS : IsClosed S) {p : V} (hp : p ∈ D) (ht : p ∈ S)
    {C u : ℝ} {g : ℝ → ℝ} (h : Tail g C u) (hn : 0 < n) (x : Fin n → ℝ)
    (hm : ∀ B : ℝ, ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q ∈ S, q 1 = s →
      finLogLikelihood (L g) x q < B) :
    ∃ q ∈ D ∩ S, IsMaxOn (finLogLikelihood (L g) x) (D ∩ S) q := by
  let b := finLogLikelihood (L g) x p
  obtain ⟨d,hd,hu⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hm b)
  let a := log d
  let c := C - b/n
  have hac (q : V) (hq : q ∈ D) (hs : q ∈ S) (hb : b ≤ finLogLikelihood (L g) x q) :
      log (q 1) ∈ Icc a c := by
    constructor
    · apply log_le_log hd
      exact le_of_not_gt (fun hlt ↦ (hu (show q 1 ∈ Ioo (0:ℝ) d from ⟨hq,hlt⟩) q hs rfl).not_ge hb)
    · have hv : finLogLikelihood (L g) x q ≤ ∑ _i : Fin n, (C - log (q 1)) :=
        Finset.sum_le_sum fun _ _ ↦ sub_le_sub (h.bound _) le_rfl
      rw [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hv
      unfold c
      rw [le_sub_comm,div_le_iff₀ (by positivity)]
      linarith
  let B := (C + (u - 1) * c - b / n + 1) / u
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hr := zero_lt_one.trans h.order
  obtain ⟨m,_,hmed⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i|)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let R := |x m| + exp B
  let K := Icc (-R) R ×ˢ Icc (exp a) (exp c)
  let pair := fun u : ℝ × ℝ ↦ (!₂[u.1,u.2] : V)
  have hc : Continuous pair := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst
    · exact continuous_snd
  have hKD : pair '' K ⊆ D := by
    rintro _ ⟨u,hu,rfl⟩
    exact (exp_pos _).trans_le hu.2.1
  have hlevel (q : V) (hq : q ∈ D) (hs : q ∈ S) (hb : b ≤ finLogLikelihood (L g) x q) :
      q ∈ pair '' K := by
    obtain ⟨hl,hu⟩ := hac q hq hs hb
    refine ⟨(q 0,q 1),⟨?_,(le_log_iff_exp_le (show 0 < q 1 from hq)).mp hl,
      (log_le_iff_le_exp (show 0 < q 1 from hq)).mp hu⟩,?_⟩
    · apply abs_le.mp
      by_contra! hh
      have hi (i : Fin n) : exp B ≤ |x i - q 0| := by
        have he := abs_sub (x i) (x i - q 0)
        rw [sub_sub_cancel] at he
        change |x m| + exp B < |q 0| at hh
        linarith [hmed i (Finset.mem_univ _)]
      have hs : finLogLikelihood (L g) x q ≤ ∑ _i : Fin n, (b/n - 1) := by
        refine Finset.sum_le_sum fun i _ ↦ ?_
        have hh := h.distance hq (exp_pos _) (hi i)
        rw [log_exp] at hh
        unfold B at hh
        rw [mul_div_cancel₀ _ hr.ne'] at hh
        linarith [mul_le_mul_of_nonneg_left hu (sub_nonneg.mpr h.order.le)]
      rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
        mul_sub, mul_div_cancel₀ _ hn'.ne', mul_one] at hs
      linarith
    · ext i
      fin_cases i <;> rfl
  have hcomp : IsCompact (pair '' K) := (isCompact_Icc.prod isCompact_Icc).image hc
  have hf : ContinuousOn (finLogLikelihood (L g) x) (pair '' K) :=
    continuousOn_finsetSum _ fun i _ ↦ (h.continuous (x i)).mono hKD
  have hi : p ∈ pair '' K ∩ S := ⟨hlevel p hp ht (le_refl b),ht⟩
  obtain ⟨q,hq,hmax⟩ := (hcomp.inter_right hS).exists_isMaxOn ⟨p,hi⟩ (hf.mono inter_subset_left)
  refine ⟨q,⟨hKD hq.1,hq.2⟩,?_⟩
  intro w hw
  rcases le_total b (finLogLikelihood (L g) x w) with h|h
  · exact hmax (show w ∈ pair '' K ∩ S from ⟨hlevel w hw.1 hw.2 h,hw.2⟩)
  · exact h.trans (hmax hi)

theorem fit {C : Set ℝ} (hc : IsClosed C) (ht : t ∈ C) (hn : 0 < n) (hh : 1 < h)
    (hm : ∀ j : Fin n, x j ∈ C → atMedian x (x j) * h ≤ n - atMedian x (x j))
    (hcover : ∀ m ∈ C, ∃ j : Fin n, x j ∈ C ∧ ∀ i, |x j-m| ≤ |x i-m|) :
    ∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = h ∧ m ∈ C) v := by
  have hp := zero_lt_one.trans hh
  let u := 1 + 1/(2*h)
  have hu : 1 < u := lt_add_of_pos_right _ (by positivity)
  have hu' : u*h < 1 + h := by unfold u; field_simp; linarith
  obtain ⟨K,hK⟩ := GandhConsistency.tail 0 hp hu hu'
  let T := {q : V | q 0 ∈ C}
  have hT : IsClosed T := hc.preimage (PiLp.continuous_apply 2 _ 0)
  have hs (B : ℝ) : ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q ∈ T, q 1 = s →
      finLogLikelihood (L (f h)) x q < B := by
    have he (j : Fin n) : ∀ᶠ s in 𝓝[>] (0:ℝ), x j ∈ C → ∀ q : V, q 1 = s →
        (∀ i, |x j-q 0| ≤ |x i-q 0|) → finLogLikelihood (L (f h)) x q < B := by
      by_cases hj : x j ∈ C
      · exact (small_sum hn hh hK (hm _ hj) B).mono fun _ hs _ ↦ hs
      · exact .of_forall fun _ h' ↦ (hj h').elim
    filter_upwards [eventually_all.mpr he] with s hs q hq hq'
    obtain ⟨j,hj,hj'⟩ := hcover (q 0) hq
    exact hs j hj q hq' hj'
  obtain ⟨q,hq,hmax⟩ := attained_on (g := f h) hT (p := !₂[t,1])
    (show (0:ℝ) < 1 from one_pos) ht hK hn x hs
  have tr := GandhConsistency.transport 0 hp
  choose z hz using fun i ↦ tr.surj hq.1 (x i)
  refine ⟨finLogLikelihood (L (f h)) x q,
    ⟨q 0,q 1,0,h,z,⟨rfl,rfl,hq.2⟩,hq.1,hp.le,hz,
      fun _ ↦ tr.reg.positive hq.1 hp.le _,Finset.sum_congr rfl ?_⟩,?_⟩
  · intro i _
    rw [← hz i]
    exact (tr.score_eq hq.1 _).symm
  rintro _ ⟨m,σ,a,b,y,⟨rfl,rfl,hc'⟩,hσ,_,hy,_,rfl⟩
  refine le_trans (le_of_eq (Finset.sum_congr rfl ?_)) (hmax (show (!₂[m,σ] : V) ∈ D ∩ T from
    ⟨hσ,hc'⟩))
  intro i _
  rw [← hy i]
  exact (tr.score_eq (p := !₂[m,σ]) hσ _).symm

/-- The symmetric Tukey joint criterion, including critical ties. -/
theorem joint_iff (hn : 0 < n) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun _ _ a b ↦ a = 0 ∧ b = h) v) ↔
      ∀ j, mult x j * h < n - mult x j ∨ (mult x j * h = n - mult x j ∧ 1 < h) := by
  constructor
  · rintro ⟨v,hv⟩ j
    have he := le_of_not_gt (fun hb ↦ GandhTies.unbounded x j 0 hh hb ⟨v,hv.2⟩)
    rcases he.lt_or_eq with hl|he
    · exact Or.inl hl
    refine Or.inr ⟨he,?_⟩
    rcases lt_trichotomy h 1 with hl|rfl|hu
    · exact (unbounded (t := x j) hn hh hl he
        ((show BddAbove (values Gandh.shape x fun _ _ a b ↦ a = 0 ∧ b = h) from ⟨v,hv.2⟩).mono
          (values_mono Gandh.shape x (fun _ _ _ _ hp ↦ ⟨hp.1,hp.2.1⟩)))).elim
    · rw [mul_one] at he
      exact (GandhHalf.joint hn he ⟨v,hv⟩).elim
    exact hu
  intro hm
  by_cases hu : 1 < h
  · have hf := fit (x := x) isClosed_univ (mem_univ 0) hn hu
      (fun j _ ↦ (hm j).elim le_of_lt (fun he ↦ he.1.le))
    simp only [mem_univ,and_true] at hf
    apply hf
    intro m _
    obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i-m|)
      ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    exact ⟨j,trivial,fun i ↦ hj i (Finset.mem_univ _)⟩
  have hs (j : Fin n) := (hm j).resolve_right (fun he ↦ hu he.2)
  exact (GandhTies.attained_iff hn x 0 hh fun j ↦ (hs j).ne).mpr hs

/-- With median held, only its own multiplicity matters. -/
theorem scale_iff (hn : 0 < n) (hh : 0 < h) :
    (∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = h ∧ m = t) v) ↔
      atMedian x t * h < n - atMedian x t ∨ (atMedian x t * h = n - atMedian x t ∧ 1 < h) := by
  by_cases he : atMedian x t * h = n - atMedian x t
  · have hj : ∃ j, x j = t := by
      by_contra! hx
      simp [atMedian,hx] at he
      exact (show (0:ℝ) < n from by positivity).ne he
    constructor
    · rintro ⟨v,hv⟩
      refine Or.inr ⟨he,?_⟩
      rcases lt_trichotomy h 1 with hl|rfl|hu
      · exact (unbounded hn hh hl he ⟨v,hv.2⟩).elim
      · rw [mul_one] at he
        exact (GandhHalf.scale_only hn he ⟨v,hv⟩).elim
      exact hu
    intro hm
    have hu := (hm.resolve_left he.not_lt).2
    obtain ⟨j,hj⟩ := hj
    refine fit (x := x) isClosed_singleton (mem_singleton t) hn hu ?_ ?_
    · intro i hi
      rw [mem_singleton_iff] at hi
      rw [hi]
      exact he.le
    · intro m hm'
      rw [mem_singleton_iff] at hm'
      exact ⟨j,hj,fun i ↦ by rw [hj,hm',sub_self,abs_zero]; exact abs_nonneg _⟩
  simp only [he, false_and, or_false]
  exact GandhSections.scale_only_iff hn x t 0 hh he

end
end Asymptotics.GandhSymmetric
end
