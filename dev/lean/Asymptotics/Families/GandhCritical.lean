module

public import Asymptotics.Families.GandhSymmetric
import all Asymptotics.Families.GQuantileAttainment
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment from nearest-observation bounds in the Tukey family

At a critical multiplicity it suffices to gain an arbitrarily large loss
at each observation away from the nearest tie, after accounting for
the exact leading polynomial decay. Below criticality a slightly smaller
exponent is enough. Both arguments give compact upper level sets.

## Deviations

Both shapes are fixed and h is positive. The prescribed closed set of
medians must contain a nearest observation at each admissible median.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhCritical

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {g h t y z : ℝ}

open GandhSymmetric (δ)

def ℓ (g h : ℝ) := base (Gandh.shape g) h

def Small (x : Fin n → ℝ) (g h t : ℝ) :=
    ∀ B : ℝ, ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s → (∀ i, |t - q 0| ≤ |x i - q 0|) →
      finLogLikelihood (L (ℓ g h)) x q < B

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

theorem small_sum (hn : 0 < n) (hp : 0 < h) {C u : ℝ} (ht : Tail (ℓ g h) C u)
    (he : atMedian x t * h ≤ n - atMedian x t)
    (hl : ∀ i, x i ≠ t → ∀ A : ℝ, ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q : V, q 1 = s →
      |t-q 0| ≤ |x i-q 0| → L (ℓ g h) (x i) q ≤ A + (1/h) * log s) :
    Small x g h t := by
  intro B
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
      |t-q 0| ≤ |x i-q 0| → L (ℓ g h) (x i) q ≤ c i + δ (x i) t h * log s := by
    by_cases e : x i = t
    · filter_upwards with s q hq _
      simp only [L,c,δ,ite_eq_left e,sub_self,zero_mul,add_zero,neg_one_mul,hq]
      linarith [ht.bound ((x i - q 0)/s)]
    filter_upwards [hl i e (C+A)] with s hs q hq hm
    simpa only [c,δ,ite_eq_right e,sub_zero,one_mul] using hs _ hq hm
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

theorem fit_of_small {C : Set ℝ} (hc : IsClosed C) (ht : t ∈ C) (hn : 0 < n) (hp : 0 < h)
    (hm : ∀ j : Fin n, x j ∈ C → Small x g h (x j))
    (hcover : ∀ m ∈ C, ∃ j : Fin n, x j ∈ C ∧ ∀ i, |x j-m| ≤ |x i-m|) :
    ∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = g ∧ b = h ∧ m ∈ C) v := by
  let u := 1 + 1/(2*h)
  have hu : 1 < u := lt_add_of_pos_right _ (by positivity)
  have hu' : u*h < 1 + h := by unfold u; field_simp; linarith
  obtain ⟨K,hK⟩ := GandhConsistency.tail g hp hu hu'
  let T := {q : V | q 0 ∈ C}
  have hT : IsClosed T := hc.preimage (PiLp.continuous_apply 2 _ 0)
  have hs (B : ℝ) : ∀ᶠ s in 𝓝[>] (0:ℝ), ∀ q ∈ T, q 1 = s →
      finLogLikelihood (L (ℓ g h)) x q < B := by
    have he (j : Fin n) : ∀ᶠ s in 𝓝[>] (0:ℝ), x j ∈ C → ∀ q : V, q 1 = s →
        (∀ i, |x j-q 0| ≤ |x i-q 0|) → finLogLikelihood (L (ℓ g h)) x q < B := by
      by_cases hj : x j ∈ C
      · exact (hm _ hj B).mono fun _ hs _ ↦ hs
      · exact .of_forall fun _ h' ↦ (hj h').elim
    filter_upwards [eventually_all.mpr he] with s hs q hq hq'
    obtain ⟨j,hj,hj'⟩ := hcover (q 0) hq
    exact hs j hj q hq' hj'
  obtain ⟨q,hq,hmax⟩ := attained_on (g := ℓ g h) hT (p := !₂[t,1])
    (show (0:ℝ) < 1 from one_pos) ht hK hn x hs
  have tr := GandhConsistency.transport g hp
  choose z hz using fun i ↦ tr.surj hq.1 (x i)
  refine ⟨finLogLikelihood (L (ℓ g h)) x q,
    ⟨q 0,q 1,g,h,z,⟨rfl,rfl,hq.2⟩,hq.1,hp.le,hz,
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

theorem strict_small (g : ℝ) (hh : 0 < h) {j : Fin n}
    (hm : mult x j * h < n - mult x j) : Small x g h (x j) := by
  let a := 1 + 1 / h
  have ha : 1 < a := lt_add_of_pos_right _ (by positivity)
  have hd : a * mult x j < n * (a - 1) := by
    unfold a
    field_simp
    linarith
  have he : ∀ᶠ r : ℝ in 𝓝[<] a, r * mult x j < n * (r - 1) := by
    have ho : IsOpen {r : ℝ | r * mult x j < n * (r - 1)} :=
      isOpen_lt (by fun_prop) (by fun_prop)
    exact nhdsWithin_le_nhds (ho.mem_nhds hd)
  have hr : ∀ᶠ r : ℝ in 𝓝[<] a, r ∈ Ioo 1 a := Ioo_mem_nhdsLT ha
  obtain ⟨r,hr,hl⟩ := (he.and hr).exists
  have hs : r * h < 1 + h := by
    have hi := hl.2
    unfold a at hi
    field_simp at hi
    linarith
  obtain ⟨C,hC⟩ := GandhConsistency.tail g hh hl.1 hs
  intro B
  have hb := tendsto_log_nhdsGT_zero.const_mul_atBot (sub_pos.mpr hr)
  filter_upwards [self_mem_nhdsWithin,hb.eventually
    (eventually_lt_atBot (B - offset x r C j))] with s hs hlt q hq hi
  have hp : q ∈ D := show 0 < q 1 by rw [hq]; exact hs
  apply (nearest hC x hp j hi).trans_lt
  rw [hq]
  exact (lt_sub_iff_add_lt'.mp hlt)

end
end Asymptotics.GandhCritical
end
