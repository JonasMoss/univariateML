module

public import UnivariateML.Family.D7BBinom
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.LinearCombination
import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Topology.Algebra.InfiniteSum.Real
import Mathlib.Probability.Distributions.Poisson.Basic
import Mathlib.Topology.Algebra.InfiniteSum.ENNReal

set_option linter.style.header false

/-!
## Deviations

The held-alpha prefix theorem uses a strict witness. The unrestricted
equidispersion criterion uses weak comparison. Exact Poisson-height
separation is `AlgebraicBBinomHeights.held_size_ne_poisson`, and
`AE17BBinomAlpha.held_alpha_finite_sizes` gives a finite set of winning sizes
at held alpha. The semialgebraic size-profile decomposition is not proved.
-/

@[expose] public section

open Real Set Filter
open scoped Topology BigOperators

namespace UnivariateML.D8BBinomAlpha

open BetaBinomial Base8bBBinom

private noncomputable def rising (k : ℕ) (a : ℝ) : ℝ :=
  ∏ j ∈ Finset.range k, (a + j)

private theorem rising_pos (k : ℕ) {a : ℝ} (ha : 0 < a) : 0 < rising k a :=
  Finset.prod_pos fun _ _ ↦ by positivity

private noncomputable def cell (m k : ℕ) (a b : ℝ) :=
  (m.choose k : ℝ) * (rising k a * rising (m-k) b) / rising m (a+b)

private theorem cell_pos {m k : ℕ} (hk : k ≤ m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    0 < cell m k a b :=
  div_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos hk))
    (mul_pos (rising_pos _ ha) (rising_pos _ hb))) (rising_pos _ (add_pos ha hb))

private theorem log_cell {m k : ℕ} (hk : k ≤ m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    Real.log (cell m k a b) = Real.log (m.choose k) + risingLog k a +
      risingLog (m-k) b - risingLog m (a+b) := by
  have hr (k : ℕ) {z : ℝ} (hz : 0 < z) : Real.log (rising k z) = risingLog k z := by
    unfold rising risingLog
    exact Real.log_prod fun j _ ↦ (show 0 < z + (j : ℝ) by positivity).ne'
  have hchoose : 0 < (m.choose k : ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
  have hA := rising_pos k ha
  have hB := rising_pos (m-k) hb
  unfold cell
  rw [Real.log_div (mul_pos hchoose (mul_pos hA hB)).ne'
    (rising_pos _ (add_pos ha hb)).ne', Real.log_mul hchoose.ne' (mul_pos hA hB).ne',
    Real.log_mul hA.ne' hB.ne', hr _ ha, hr _ hb, hr _ (add_pos ha hb)]
  ring

private theorem exp_logLik_prod {n m : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    Real.exp (logLik m x a b) = ∏ i, cell m (x i) a b := by
  rw [← Real.exp_log (Finset.prod_pos fun i _ ↦ cell_pos (hx i) ha hb),
    Real.log_prod (fun i _ ↦ (cell_pos (hx i) ha hb).ne')]
  congr 1
  unfold logLik
  exact Finset.sum_congr rfl fun i _ ↦ (log_cell (hx i) ha hb).symm

private noncomputable def alphaFaceCell (k : ℕ) (a p : ℝ) :=
  p^a * (rising k a / k.factorial) * (1-p)^k

private theorem alpha_face_log {n : ℕ} (x : Fin n → ℕ) {a p : ℝ}
    (ha : 0 < a) (hp : p ∈ Ioo 0 1) :
    Real.log (∏ i, alphaFaceCell (x i) a p) = NegBinomial.logLik x a p := by
  have hq : 0 < 1-p := sub_pos.mpr hp.2
  have hpos (k : ℕ) : 0 < alphaFaceCell k a p :=
    mul_pos (mul_pos (Real.rpow_pos_of_pos hp.1 _) (div_pos (rising_pos _ ha) (by positivity)))
      (pow_pos hq _)
  have hlog (k : ℕ) : Real.log (alphaFaceCell k a p) =
      a*Real.log p + (∑ j ∈ Finset.range k, Real.log (a+j)) -
        Real.log (k.factorial : ℝ) + (k : ℝ)*Real.log (1-p) := by
    have hD : (k.factorial : ℝ) ≠ 0 := by positivity
    have hR : 0 < rising k a := rising_pos _ ha
    have hP : 0 < p^a := Real.rpow_pos_of_pos hp.1 _
    have hW : 0 < rising k a / k.factorial := div_pos hR (by positivity)
    unfold alphaFaceCell
    rw [Real.log_mul (mul_pos hP hW).ne' (pow_pos hq k).ne',
      Real.log_mul hP.ne' hW.ne', Real.log_rpow hp.1, Real.log_div hR.ne' hD, Real.log_pow]
    unfold rising
    rw [Real.log_prod (fun (j : ℕ) _ ↦ (show 0 < a+(j : ℝ) by positivity).ne')]
    ring
  rw [Real.log_prod (fun i _ ↦ (hpos (x i)).ne')]
  simp only [hlog, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
  unfold NegBinomial.logLik NegBinomial.total NegBinomial.constant
  ring

private theorem alpha_face_optimum {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {a p : ℝ} (ha : 0 < a) (hp : p ∈ Icc 0 1) :
    (∏ i, alphaFaceCell (x i) a p) ≤
      Real.exp (NegBinomial.profile x a) := by
  have H := NegBinomial.heldSize hn ((NegBinomial.mean_pos_iff hn x).mpr hx) ha
  by_cases hp' : p ∈ Ioo 0 1
  · have hpos : 0 < ∏ i, alphaFaceCell (x i) a p := by
      unfold alphaFaceCell
      apply Finset.prod_pos
      intro i _
      exact mul_pos (mul_pos (Real.rpow_pos_of_pos hp'.1 _)
        (div_pos (rising_pos _ ha) (by positivity))) (pow_pos (sub_pos.mpr hp'.2) _)
    rw [← Real.exp_log hpos, alpha_face_log x ha hp']
    by_cases he : p = NegBinomial.prob x a
    · simp [NegBinomial.profile,he]
    · exact Real.exp_le_exp.mpr (H.2 p hp' he).le
  · have he : p = 0 ∨ p = 1 := by
      by_contra! h
      exact hp' ⟨lt_of_le_of_ne hp.1 h.1.symm,lt_of_le_of_ne hp.2 h.2⟩
    obtain ⟨i,hi⟩ := hx
    have hz : alphaFaceCell (x i) a p = 0 := by
      rcases he with rfl | rfl
      · simp [alphaFaceCell,Real.zero_rpow ha.ne']
      · simp [alphaFaceCell,zero_pow hi.ne']
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz]
    exact (Real.exp_pos _).le

private theorem alpha_tail_cut {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {a v : ℝ} (ha : 0 < a)
    (hv : Real.exp (NegBinomial.profile x a) < v) :
    ∃ K : ℕ, ∀ m > K, (∀ i, x i ≤ m) → ∀ b > 0,
      Real.exp (logLik m x a b) < v := by
  classical
  by_contra! h
  choose N hN hNx b hb hL using h
  have hNt : Tendsto N atTop atTop :=
    tendsto_atTop_mono (fun j ↦ (hN j).le) tendsto_id
  let P (j : ℕ) := b j/(b j+(N j : ℝ))
  have hp (j : ℕ) : P j ∈ Icc 0 1 := by
    have hS : 0 < b j+(N j : ℝ) := by have := hb j; positivity
    exact ⟨div_nonneg (hb j).le hS.le,
      (div_le_one hS).mpr (le_add_of_nonneg_right (Nat.cast_nonneg _))⟩
  obtain ⟨p,hp',φ,hφ,hP⟩ := isCompact_Icc.tendsto_subseq hp
  have hN' := hNt.comp hφ.tendsto_atTop
  have hB : ∀ᶠ j in atTop, 0 < b (φ j) := Eventually.of_forall fun j ↦ hb (φ j)
  have H (k : ℕ) : Tendsto (fun j ↦ cell (N (φ j)) k a (b (φ j))) atTop
      (𝓝 (alphaFaceCell k a p)) :=
    held_alpha_growing_trace ha hp' hB hN' hP k
  have H' := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (fun i _ ↦ H (x i))
  have hV : v ≤ ∏ i, alphaFaceCell (x i) a p := by
    apply ge_of_tendsto H'
    exact Eventually.of_forall fun j ↦ by
      rw [← exp_logLik_prod x (hNx (φ j)) ha (hb (φ j))]
      exact hL (φ j)
  exact hv.not_ge (hV.trans (alpha_face_optimum hn x hx ha hp'))

/-- A strict finite witness at any positive held alpha reduces the full
maximizing set to a finite prefix of uniquely fitted conditional shapes.
Every size tie in the prefix is preserved. -/
theorem strict_witness_prefix {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a)
    (hnc : ∀ c, ¬ ∀ i, x i = c) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ∀ w ∈ D, NegBinomial.profile x a < L w →
    ∃ K : ℕ, ∃ b : ℕ → ℝ,
      let S : Set ℕ := {m | m ≤ K ∧ ∀ i, x i ≤ m}
      S.Finite ∧ w.1 ∈ S ∧
      (∀ m ∈ S, ∀ q > 0, IsMaxOn (logLik m x a) (Ioi 0) q ↔ q = b m) ∧
      (∀ m ∈ S, 0 < b m) ∧
      (∀ q ∈ D, K < q.1 → L q < L w) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 ∈ S ∧ q.2 = b q.1 ∧ IsMaxOn (fun m ↦ L (m,b m)) S q.1 := by
  classical
  intro D L w hw hF
  have hx : ∃ i, 0 < x i := by
    obtain ⟨i,hi⟩ := not_forall.mp (hnc 0)
    exact ⟨i,Nat.pos_of_ne_zero hi⟩
  obtain ⟨K,hK⟩ := alpha_tail_cut hn x hx ha (exp_lt_exp.mpr hF)
  let S : Set ℕ := {m | m ≤ K ∧ ∀ i, x i ≤ m}
  have hwK : w.1 ≤ K := by
    by_contra! h
    exact (lt_irrefl _) (hK _ h hw.1 _ hw.2)
  have hwS : w.1 ∈ S := ⟨hwK,hw.1⟩
  have hs (m : ℕ) (h : ∀ i, x i ≤ m) :=
    (held_alpha_criterion hn x ha).2 hnc m h
  let b (m : ℕ) : ℝ := if h : ∀ i, x i ≤ m then (hs m h).exists.choose else 1
  have hb {m : ℕ} (hm : ∀ i, x i ≤ m) :
      0 < b m ∧ IsMaxOn (logLik m x a) (Ioi 0) (b m) := by
    simpa only [b, dite_eq_left hm, mem_Ioi] using (hs m hm).exists.choose_spec
  have uniq {m : ℕ} (hm : ∀ i, x i ≤ m) {q : ℝ} (hq : 0 < q) :
      IsMaxOn (logLik m x a) (Ioi 0) q ↔ q = b m := by
    refine ⟨fun h ↦ (hs m hm).unique ⟨hq,h⟩ (hb hm), fun e ↦ ?_⟩
    rw [e]
    exact (hb hm).2
  have tail (q : ℕ × ℝ) (hq : q ∈ D) (h : K < q.1) : L q < L w :=
    exp_lt_exp.mp (hK _ h hq.1 _ hq.2)
  refine ⟨K,b,(finite_Iic K).subset (fun _ h ↦ h.1),hwS,
    fun _ hm _ hq ↦ uniq hm.2 hq,fun _ hm ↦ (hb hm.2).1,tail,?_⟩
  intro q hq
  constructor
  · intro hM
    have hqs : q.1 ∈ S := ⟨le_of_not_gt (fun h ↦ (tail q hq h).not_ge (hM hw)), hq.1⟩
    have eq : q.2 = b q.1 := (uniq hq.1 hq.2).mp (fun t ht ↦ hM (a := (q.1,t)) ⟨hq.1,ht⟩)
    refine ⟨hqs,eq,fun m hm ↦ ?_⟩
    have H := hM (a := (m,b m)) ⟨hm.2,(hb hm.2).1⟩
    simpa [L,← eq] using H
  · rintro ⟨_,eq,hM⟩ z hz
    have comp {m : ℕ} {t : ℝ} (hm : m ∈ S) (ht : 0 < t) : L (m,t) ≤ L q := by
      have H : L (m,b m) ≤ L (q.1,b q.1) := hM hm
      rw [← eq] at H
      exact ((hb hm.2).2 ht).trans H
    by_cases hzK : z.1 ≤ K
    · exact comp ⟨hzK,hz.1⟩ hz.2
    · exact (tail z hz (lt_of_not_ge hzK)).le.trans (comp hwS hw.2)

private theorem rising_mono (k : ℕ) {u v : ℝ} (hu : 0 < u) (h : u ≤ v) :
    rising k u ≤ rising k v :=
  Finset.prod_le_prod₀ (fun j _ ↦ by positivity)
    (fun _ _ ↦ add_le_add_left h _)

private theorem cell_sandwich {N k : ℕ} {l a u b : ℝ}
    (hl : 0 < l) (hla : l ≤ a) (hau : a ≤ u) (hb : 0 < b) :
    (rising k l / rising k u) * cell N k u b ≤ cell N k a b ∧
    cell N k a b ≤ (rising k u / rising k l) * cell N k l b := by
  have ha := hl.trans_le hla
  have hu := ha.trans_le hau
  let C := (N.choose k : ℝ) * rising (N-k) b
  have hC : 0 ≤ C := mul_nonneg (Nat.cast_nonneg _) (rising_pos _ hb).le
  have hCell (r : ℝ) : cell N k r b = C * rising k r / rising N (r+b) := by
    unfold cell C
    ring
  rw [hCell l, hCell a, hCell u]
  have hL : (rising k l / rising k u) * (C * rising k u / rising N (u+b)) =
      C * rising k l / rising N (u+b) := by
    field_simp [(rising_pos k hu).ne', (rising_pos N (add_pos hu hb)).ne']
  have hU : (rising k u / rising k l) * (C * rising k l / rising N (l+b)) =
      C * rising k u / rising N (l+b) := by
    field_simp [(rising_pos k hl).ne', (rising_pos N (add_pos hl hb)).ne']
  rw [hL,hU]
  exact ⟨div_le_div₀ (mul_nonneg hC (rising_pos _ ha).le) (mul_le_mul_of_nonneg_left (rising_mono k hl hla) hC)
      (rising_pos N (add_pos ha hb)) (rising_mono N (add_pos ha hb) (add_le_add_left hau _)),
    div_le_div₀ (mul_nonneg hC (rising_pos _ hu).le) (mul_le_mul_of_nonneg_left (rising_mono k ha hau) hC)
      (rising_pos N (add_pos hl hb)) (rising_mono N (add_pos hl hb) (add_le_add_left hla _))⟩

/-- The fixed-count negative-binomial trace holds when alpha moves to a
strictly positive finite limit. The limiting probability parameter may
include either endpoint. -/
theorem moving_finite_alpha_trace {ι : Type*} {F : Filter ι} {N : ι → ℕ}
    {a b : ι → ℝ} {A p : ℝ} (hA : 0 < A) (hp : p ∈ Icc 0 1)
    (ha : Tendsto a F (𝓝 A)) (hb : ∀ᶠ t in F, 0 < b t)
    (hN : Tendsto N F atTop)
    (hP : Tendsto (fun t ↦ b t / (b t + (N t : ℝ))) F (𝓝 p)) (k : ℕ) :
    Tendsto (fun t ↦
      ((N t).choose k : ℝ) * ((∏ j ∈ Finset.range k, (a t+(j : ℝ))) *
        (∏ j ∈ Finset.range (N t-k), (b t+(j : ℝ)))) /
          (∏ j ∈ Finset.range (N t), (a t+b t+(j : ℝ)))) F
      (𝓝 (p^A * ((∏ j ∈ Finset.range k, (A+(j : ℝ))) / k.factorial) * (1-p)^k)) := by
  change Tendsto (fun t ↦ cell (N t) k (a t) (b t)) F (𝓝 (alphaFaceCell k A p))
  let L (d : ℝ) := rising k (A-d) / rising k (A+d) * alphaFaceCell k (A+d) p
  let U (d : ℝ) := rising k (A+d) / rising k (A-d) * alphaFaceCell k (A-d) p
  have haD : ∀ᶠ d : ℝ in 𝓝[>] 0, 0 < d ∧ d < A := by
    filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0),
      nhdsWithin_le_nhds (gt_mem_nhds hA)] with d hd h
    exact ⟨hd,h⟩
  have riseCont : Continuous (rising k) := by
    unfold rising
    exact continuous_finsetProd _ (fun _ _ ↦ by fun_prop)
  have hpow : ContinuousAt (fun t : ℝ ↦ p^t) A := by
    by_cases e : p = 0
    · apply (continuousAt_const (y := (0 : ℝ))).congr_of_eventuallyEq
      filter_upwards [Ioi_mem_nhds hA] with t ht
      have ht' : 0 < t := ht
      simp [e, Real.zero_rpow ht'.ne']
    · exact continuousAt_const_rpow e
  have hface : ContinuousAt (fun t ↦ alphaFaceCell k t p) A := by
    unfold alphaFaceCell
    exact (hpow.mul (riseCont.continuousAt.div_const _)).mul continuousAt_const
  have hPlus : ContinuousAt (fun d : ℝ ↦ A+d) 0 := by fun_prop
  have hMinus : ContinuousAt (fun d : ℝ ↦ A-d) 0 := by fun_prop
  have hL : Tendsto L (𝓝[>] 0) (𝓝 (alphaFaceCell k A p)) := by
    have hc : ContinuousAt L 0 := by
      unfold L
      have h := hface
      rw [← add_zero A] at h
      exact (((riseCont.continuousAt.comp hMinus).div (riseCont.continuousAt.comp hPlus)
        (by simpa using (rising_pos k hA).ne')).mul (h.comp hPlus))
    have H : Tendsto L (𝓝[>] 0) (𝓝 (L 0)) := hc.continuousWithinAt
    simpa [L, (rising_pos k hA).ne'] using H
  have hU : Tendsto U (𝓝[>] 0) (𝓝 (alphaFaceCell k A p)) := by
    have hc : ContinuousAt U 0 := by
      unfold U
      have h := hface
      rw [← sub_zero A] at h
      exact (((riseCont.continuousAt.comp hPlus).div (riseCont.continuousAt.comp hMinus)
        (by simpa using (rising_pos k hA).ne')).mul (h.comp hMinus))
    have H : Tendsto U (𝓝[>] 0) (𝓝 (U 0)) := hc.continuousWithinAt
    simpa [U, (rising_pos k hA).ne'] using H
  have bounds {d : ℝ} (hd : 0 < d) (hdA : d < A) :
      ∀ᶠ t in F, (rising k (A-d)/rising k (A+d))*cell (N t) k (A+d) (b t) ≤
        cell (N t) k (a t) (b t) ∧ cell (N t) k (a t) (b t) ≤
          (rising k (A+d)/rising k (A-d))*cell (N t) k (A-d) (b t) := by
    filter_upwards [ha.eventually (Ioo_mem_nhds (sub_lt_self _ hd) (lt_add_of_pos_right _ hd)),hb]
      with t ht htB
    exact cell_sandwich (sub_pos.mpr hdA) ht.1.le ht.2.le htB
  rw [tendsto_order]
  constructor
  · intro q hq
    obtain ⟨d,⟨hd,hdA⟩,hqd⟩ := (haD.and (hL.eventually (lt_mem_nhds hq))).exists
    have H : Tendsto (fun t ↦ cell (N t) k (A+d) (b t)) F
        (𝓝 (alphaFaceCell k (A+d) p)) := held_alpha_growing_trace (by positivity) hp hb hN hP k
    filter_upwards [bounds hd hdA,
      (H.const_mul (rising k (A-d)/rising k (A+d))).eventually (lt_mem_nhds hqd)] with t h ht
    exact ht.trans_le h.1
  · intro q hq
    obtain ⟨d,⟨hd,hdA⟩,hdq⟩ := (haD.and (hU.eventually (gt_mem_nhds hq))).exists
    have H : Tendsto (fun t ↦ cell (N t) k (A-d) (b t)) F
        (𝓝 (alphaFaceCell k (A-d) p)) := held_alpha_growing_trace (sub_pos.mpr hdA) hp hb hN hP k
    filter_upwards [bounds hd hdA,
      (H.const_mul (rising k (A+d)/rising k (A-d))).eventually (gt_mem_nhds hdq)] with t h ht
    exact h.2.trans_lt ht

private theorem rising_append (m k : ℕ) (z : ℝ) :
    rising (m+k) z = rising m z * rising k (z+m) := by
  unfold rising
  rw [Finset.prod_range_add]
  congr 1
  apply Finset.prod_congr rfl
  intro j _
  push_cast
  ring

private theorem cell_zero (m : ℕ) (a b : ℝ) :
    cell m 0 a b = rising m b / rising m (a+b) := by
  simp [cell, rising]

private theorem cell_ratio_fixed_count {m k : ℕ} (hk : k ≤ m) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) :
    cell m k a b =
      cell m 0 a b * (rising k a / k.factorial) *
        (∏ j ∈ Finset.range k, ((m : ℝ)-j)/(b+(m : ℝ)-k+j)) := by
  have he : b+(m : ℝ)-k = b+((m-k : ℕ) : ℝ) := by rw [Nat.cast_sub hk]; ring
  have hR : rising m b = rising (m-k) b * rising k (b+(m : ℝ)-k) := by
    rw [he, ← rising_append, Nat.sub_add_cancel hk]
  have hchoose : (m.choose k : ℝ) * k.factorial =
      ∏ j ∈ Finset.range k, ((m : ℝ)-j) := by
    have h := congrArg (fun N : ℕ ↦ (N : ℝ)) (Nat.descFactorial_eq_factorial_mul_choose m k)
    simp only [Nat.descFactorial_eq_prod_range,Nat.cast_mul,Nat.cast_prod] at h
    rw [mul_comm,← h]
    apply Finset.prod_congr rfl
    intro j hj
    exact Nat.cast_sub ((Finset.mem_range.mp hj).le.trans hk)
  have hD : 0 < b+(m : ℝ)-k := by rw [he]; positivity
  rw [Finset.prod_div_distrib, ← hchoose, cell_zero]
  unfold cell
  change _ = _ * (_ / _) * (_ / rising k (b+(m : ℝ)-k))
  rw [hR]
  field_simp [(rising_pos _ hD).ne', (rising_pos m (add_pos ha hb)).ne']

private theorem zero_exponential_bounds (N : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    exp (-(N : ℝ)*a/b) ≤ cell N 0 a b ∧ cell N 0 a b ≤ exp (-(N : ℝ)*a/(a+b+N)) := by
  have zp := cell_pos (Nat.zero_le N) ha hb
  have hlog : log (cell N 0 a b) = -∑ j ∈ Finset.range N, log (1+a/(b+j)) := by
    rw [cell_zero, rising, rising, ← Finset.prod_div_distrib, log_prod]
    · rw [← Finset.sum_neg_distrib]
      apply Finset.sum_congr rfl
      intro j _
      have hb' : 0 < b+(j : ℝ) := by positivity
      rw [← log_inv]
      congr 1
      field_simp [hb'.ne', (show 0 < a+b+(j : ℝ) by positivity).ne',
        (show 0 < 1+a/(b+j) by positivity).ne']
      ring
    · exact fun j _ ↦ (show 0 < (b+(j : ℝ))/(a+b+(j : ℝ)) by positivity).ne'
  have hL : ∑ j ∈ Finset.range N, log (1+a/(b+j)) ≤ (N : ℝ)*(a/b) := by
    suffices H : _ ≤ (Finset.range N).card • (a/b) by simpa using H
    apply Finset.sum_le_card_nsmul
    intro j _
    have H := log_le_sub_one_of_pos (show 0 < 1+a/(b+(j : ℝ)) by positivity)
    exact (show log (1+a/(b+j)) ≤ a/(b+j) by linarith only [H]).trans
      (div_le_div_of_nonneg_left ha.le hb (le_add_of_nonneg_right (Nat.cast_nonneg j)))
  have hU : (N : ℝ)*(a/(a+b+N)) ≤ ∑ j ∈ Finset.range N, log (1+a/(b+j)) := by
    suffices H : (Finset.range N).card • (a/(a+b+N)) ≤ _ by simpa using H
    apply Finset.card_nsmul_le_sum
    intro j hj
    have hq : (j : ℝ) ≤ N := by exact_mod_cast (Finset.mem_range.mp hj).le
    have hb' : 0 < b+(j : ℝ) := by positivity
    have hpos : 0 < 1+a/(b+(j : ℝ)) := by positivity
    have H := one_sub_inv_le_log_of_pos hpos
    have he : 1-(1+a/(b+(j : ℝ)))⁻¹ = a/(a+b+j) := by
      field_simp [hb'.ne', hpos.ne', (show 0 < a+b+(j : ℝ) by positivity).ne']
      ring
    rw [he] at H
    exact (div_le_div_of_nonneg_left ha.le (by positivity) (by linarith)).trans H
  constructor
  · rw [← exp_log zp, exp_le_exp, hlog, neg_mul, neg_div, mul_div_assoc]
    exact neg_le_neg hL
  · rw [← exp_log zp, exp_le_exp, hlog, neg_mul, neg_div, mul_div_assoc]
    exact neg_le_neg hU

/-- In the jointly growing alpha and size chart, a finite limiting count
rate gives the Poisson trace at each fixed count. -/
theorem growing_alpha_poisson_trace {ι : Type*} {F : Filter ι} {N : ι → ℕ}
    {a b : ι → ℝ} {ell : ℝ} (hb : ∀ᶠ t in F, 0 < b t)
    (hA : Tendsto a F atTop) (hN : Tendsto N F atTop)
    (hR : Tendsto (fun t ↦ (N t : ℝ)*a t/(b t+(N t : ℝ))) F (𝓝 ell)) (k : ℕ) :
    Tendsto (fun t ↦
      ((N t).choose k : ℝ) * ((∏ j ∈ Finset.range k, (a t+(j : ℝ))) *
        (∏ j ∈ Finset.range (N t-k), (b t+(j : ℝ)))) /
          (∏ j ∈ Finset.range (N t), (a t+b t+(j : ℝ)))) F
      (𝓝 (exp (-ell) * ell^k / k.factorial)) := by
  change Tendsto (fun t ↦ cell (N t) k (a t) (b t)) F _
  let S (t : ι) := b t+(N t : ℝ)
  let R (t : ι) := (N t : ℝ)*a t/S t
  have hNr : Tendsto (fun t ↦ (N t : ℝ)) F atTop := tendsto_natCast_atTop_atTop.comp hN
  have hS : Tendsto S F atTop := by
    apply tendsto_atTop_mono' _ ?_ hNr
    filter_upwards [hb] with t ht
    exact le_add_of_nonneg_left ht.le
  have ha := hA.eventually_gt_atTop (0 : ℝ)
  have hNr0 := hNr.eventually_gt_atTop (0 : ℝ)
  have hS0 := hS.eventually_gt_atTop (0 : ℝ)
  have hRI : Tendsto R F (𝓝 ell) := hR
  have hNS : Tendsto (fun t ↦ (N t : ℝ)/S t) F (𝓝 0) := by
    have H := hRI.mul (tendsto_inv_atTop_zero.comp hA)
    rw [mul_zero] at H
    apply H.congr'
    filter_upwards [ha,hS0] with t ht hs
    dsimp [R]
    field_simp [ht.ne',hs.ne']
  have hAS : Tendsto (fun t ↦ a t/S t) F (𝓝 0) := by
    have H := hRI.mul (tendsto_inv_atTop_zero.comp hNr)
    rw [mul_zero] at H
    apply H.congr'
    filter_upwards [hNr0,hS0] with t ht hs
    dsimp [R]
    field_simp [ht.ne',hs.ne']
  have hLower : Tendsto (fun t ↦ exp (-(N t : ℝ)*a t/b t)) F (𝓝 (exp (-ell))) := by
    have H := continuous_exp.continuousAt.tendsto.comp (hRI.div (tendsto_const_nhds.sub hNS : Tendsto (fun t ↦ 1-(N t : ℝ)/S t) F
      (𝓝 (1-0))) (by norm_num)).neg
    simp only [sub_zero,div_one] at H
    apply H.congr'
    filter_upwards [hb,hS0] with t ht hs
    change exp (-(R t/(1-((N t : ℝ)/S t)))) = _
    congr 1
    dsimp [R,S] at *
    field_simp [ht.ne',hs.ne']
    ring
  have hUpper : Tendsto (fun t ↦ exp (-(N t : ℝ)*a t/(a t+b t+N t))) F (𝓝 (exp (-ell))) := by
    have H := continuous_exp.continuousAt.tendsto.comp (hRI.div (tendsto_const_nhds.add hAS : Tendsto (fun t ↦ 1+a t/S t) F
      (𝓝 (1+0))) (by norm_num)).neg
    simp only [add_zero,div_one] at H
    apply H.congr'
    filter_upwards [ha,hb,hS0] with t ht hbt hs
    change exp (-(R t/(1+a t/S t))) = _
    congr 1
    dsimp [R,S] at *
    field_simp [hs.ne', (show 0 < a t+b t+(N t : ℝ) by positivity).ne']
    ring
  have h0 : Tendsto (fun t ↦ cell (N t) 0 (a t) (b t)) F (𝓝 (exp (-ell))) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hLower hUpper
    · filter_upwards [ha,hb] with t ht hu
      exact (zero_exponential_bounds (N t) ht hu).1
    · filter_upwards [ha,hb] with t ht hu
      exact (zero_exponential_bounds (N t) ht hu).2
  have hFactor (j : ℕ) :
      Tendsto (fun t ↦ (a t+j)*((N t : ℝ)-j)/(S t-k+j)) F (𝓝 ell) := by
    have f₁ := (tendsto_const_nhds (x := (1 : ℝ))).add
      ((tendsto_inv_atTop_zero.comp hA).const_mul (j : ℝ))
    have f₂ := (tendsto_const_nhds (x := (1 : ℝ))).sub
      ((tendsto_inv_atTop_zero.comp hNr).const_mul (j : ℝ))
    have f₃ := (tendsto_const_nhds (x := (1 : ℝ))).add
      ((tendsto_inv_atTop_zero.comp hS).const_mul ((j : ℝ)-k))
    simp only [mul_zero,add_zero,sub_zero] at f₁ f₂ f₃
    have H := ((hRI.mul f₁).mul f₂).div f₃ one_ne_zero
    simp only [mul_one,div_one] at H
    apply H.congr'
    filter_upwards [ha,hb,hNr0,hS0,hN.eventually_ge_atTop k] with t ht hbt hn hs hk
    have hk' : (k : ℝ) ≤ (N t : ℝ) := by exact_mod_cast hk
    have hd : 0 < S t-(k : ℝ)+j := by dsimp [S]; linarith [Nat.cast_nonneg (α := ℝ) j]
    have he : 1+((j : ℝ)-k)*(S t)⁻¹ = (S t-k+j)/S t := by
      field_simp [hs.ne']
      ring
    change R t*(1+(j : ℝ)*(a t)⁻¹)*(1-(j : ℝ)*((N t : ℝ))⁻¹) /
      (1+((j : ℝ)-k)*(S t)⁻¹) = _
    rw [he]
    dsimp [R]
    field_simp [ht.ne', hn.ne', hs.ne', hd.ne']
  have hProd : Tendsto (fun t ↦ ∏ j ∈ Finset.range k,
      (a t+j)*((N t : ℝ)-j)/(S t-k+j)) F (𝓝 (ell^k)) := by
    simpa only [Finset.prod_const, Finset.card_range] using
      tendsto_finsetProd (Finset.range k) (fun j _ ↦ hFactor j)
  apply ((h0.mul hProd).div_const (k.factorial : ℝ)).congr'
  filter_upwards [ha,hb,hN.eventually_ge_atTop k] with t ht hu hk
  rw [cell_ratio_fixed_count hk ht hu]
  simp only [mul_div_assoc, Finset.prod_mul_distrib, rising]
  ring

private theorem rising_succ (k : ℕ) (a : ℝ) :
    rising (k + 1) a = rising k a * (a + k) :=
  Finset.prod_range_succ _ _

private theorem rising_convolution (m : ℕ) (a b : ℝ) :
    ∑ ij ∈ Finset.antidiagonal m,
      (m.choose ij.1 : ℝ) * (rising ij.1 a * rising ij.2 b) = rising m (a + b) := by
  induction m with
  | zero => simp [rising]
  | succ m ih =>
    rw [Finset.sum_antidiagonal_choose_succ_mul (fun i j ↦ rising i a * rising j b),
      rising_succ, ← ih, Finset.sum_mul, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro ij hij
    have hs := Finset.mem_antidiagonal.mp hij
    rw [rising_succ, rising_succ, ← Nat.choose_symm_of_eq_add hs.symm]
    have hc : (ij.1 : ℝ) + (ij.2 : ℝ) = m := by exact_mod_cast hs
    rw [← hc]
    ring

private theorem cell_sum (m : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∑ k ∈ Finset.range (m+1), cell m k a b = 1 := by
  have h := rising_convolution m a b
  rw [Finset.Nat.sum_antidiagonal_eq_sum_range_succ
    (fun i j ↦ (m.choose i : ℝ) * (rising i a * rising j b))] at h
  simp only [cell, ← Finset.sum_div, h, div_self (rising_pos _ (add_pos ha hb)).ne']

private theorem cell_le_one {N k : ℕ} (hk : k ≤ N) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) : cell N k a b ≤ 1 := by
  rw [← cell_sum N ha hb]
  exact Finset.single_le_sum (fun j hj ↦ (cell_pos (Nat.le_of_lt_succ
    (Finset.mem_range.mp hj)) ha hb).le) (Finset.mem_range.mpr (Nat.lt_succ_of_le hk))

private theorem cell_succ {N k : ℕ} (hk : k < N) {a b : ℝ} (hb : 0 < b) :
    cell N (k+1) a b =
      cell N k a b * (((N : ℝ)-k)*(a+k)/((k+1)*(b+((N-(k+1) : ℕ) : ℝ)))) := by
  have hch : (N.choose (k+1) : ℝ)*((k : ℝ)+1) = (N.choose k : ℝ)*((N : ℝ)-k) := by
    have H := congrArg (fun x : ℕ ↦ (x : ℝ)) (Nat.choose_succ_right_eq N k)
    simpa only [Nat.cast_mul, Nat.cast_add, Nat.cast_one, Nat.cast_sub hk.le] using H
  have hsub : N-k = N-(k+1)+1 := by omega
  unfold cell
  rw [hsub, rising_succ, rising_succ]
  have hden : 0 < b+((N-(k+1) : ℕ) : ℝ) := by positivity
  have hke : 0 < (k : ℝ)+1 := by positivity
  rw [(eq_div_iff hke.ne').mpr hch]
  by_cases hd : rising N (a+b) = 0
  · simp [hd]
  · field_simp [hden.ne',hke.ne',hd]

private theorem small_alpha_cell {N k : ℕ} (hk : 0 < k) (hN : 2*k ≤ N)
    {a b : ℝ} (ha : 0 < a) (ha1 : a ≤ 1) (hb : 0 < b) :
    cell N k a b ≤ (2 : ℝ)^k*a := by
  induction k with
  | zero => omega
  | succ k ih =>
    have hkN : k < N := by omega
    rw [cell_succ hkN hb]
    have hden : 0 < b+((N-(k+1) : ℕ) : ℝ) := by positivity
    have hk' : (k : ℝ) < N := by exact_mod_cast hkN
    have hNk : ((N : ℝ)-k) ≤ 2*(b+((N-(k+1) : ℕ) : ℝ)) := by
      rw [Nat.cast_sub (by omega : k+1 ≤ N), Nat.cast_add, Nat.cast_one]
      have h := show (2 : ℝ)*(k+1) ≤ N by exact_mod_cast hN
      linarith
    have fac : 0 ≤ ((N : ℝ)-k)*(a+k)/((k+1)*(b+((N-(k+1) : ℕ) : ℝ))) := by
      exact div_nonneg (mul_nonneg (sub_nonneg.mpr hk'.le) (by positivity)) (by positivity)
    by_cases hz : k = 0
    · subst k
      calc
        _ ≤ 1 * _ := mul_le_mul_of_nonneg_right (cell_le_one (k := 0) (Nat.zero_le N) ha hb) fac
        _ ≤ _ := by
          simp only [Nat.cast_zero, sub_zero, add_zero, zero_add, one_mul, pow_one] at hNk ⊢
          rw [div_le_iff₀ hden]
          nlinarith only [mul_le_mul_of_nonneg_right hNk ha.le]
    · have hR : ((N : ℝ)-k)*(a+k)/((k+1)*(b+((N-(k+1) : ℕ) : ℝ))) ≤ 2 := by
        apply (div_le_iff₀ (by positivity)).mpr
        calc
          _ ≤ (2*(b+((N-(k+1) : ℕ) : ℝ)))*(a+k) :=
            mul_le_mul_of_nonneg_right hNk (by positivity)
          _ ≤ 2*((k+1)*(b+((N-(k+1) : ℕ) : ℝ))) := by
            linear_combination
              mul_le_mul_of_nonneg_left (show a+(k : ℝ) ≤ (k : ℝ)+1 by linarith)
                (show 0 ≤ 2*(b+((N-(k+1) : ℕ) : ℝ)) by positivity)
      calc
        _ ≤ ((2 : ℝ)^k*a)*2 := mul_le_mul
          (ih (Nat.pos_of_ne_zero hz) (by omega)) hR fac (by positivity)
        _ = _ := by rw [pow_succ]; ring

private theorem rate_bound_of_positive_cell {N k : ℕ} (hk : 2*(k+1) ≤ N)
    {a b e : ℝ} (ha : 0 < a) (hb : 0 < b) (he : 0 < e) (hm : e ≤ cell N k a b) :
    (N : ℝ)*a/(b+N) ≤ 2*((k : ℝ)+1)/e := by
  have hkN : k < N := by omega
  have hkS : k+1 ≤ N := by omega
  have hden : 0 < b+((N-(k+1) : ℕ) : ℝ) := by positivity
  let R := (N : ℝ)*a/(b+N)
  let r := ((N : ℝ)-k)*(a+k)/((k+1)*(b+((N-(k+1) : ℕ) : ℝ)))
  have hR : R/(2*((k : ℝ)+1)) ≤ r := by
    have hn : (N : ℝ)/2 ≤ (N : ℝ)-k := by
      have h := show (2 : ℝ)*((k : ℝ)+1) ≤ N by exact_mod_cast hk
      linarith
    have h1 : (N : ℝ)*a/2 ≤ ((N : ℝ)-k)*(a+k) := by
      rw [mul_div_right_comm]
      exact mul_le_mul hn (le_add_of_nonneg_right (Nat.cast_nonneg k)) ha.le
        (sub_nonneg.mpr (by exact_mod_cast hkN.le))
    have h2 : ((k : ℝ)+1)*(b+((N-(k+1) : ℕ) : ℝ)) ≤ ((k : ℝ)+1)*(b+N) :=
      mul_le_mul_of_nonneg_left (add_le_add_right
        (show ((N-(k+1) : ℕ) : ℝ) ≤ N by exact_mod_cast Nat.sub_le N (k+1)) b) (by positivity)
    have h3 := div_le_div₀ (show 0 ≤ ((N : ℝ)-k)*(a+k) from
      mul_nonneg ((by exact_mod_cast hkN.le : (k : ℝ) ≤ N) |> sub_nonneg.mpr) (by positivity))
      h1 (show 0 < ((k : ℝ)+1)*(b+((N-(k+1) : ℕ) : ℝ)) by positivity) h2
    convert h3 using 1
    dsimp [R]
    rw [div_div, div_div]
    congr 1
    ring
  have hP := cell_le_one hkS ha hb
  rw [cell_succ hkN hb] at hP
  have hh : e*(R/(2*((k : ℝ)+1))) ≤ 1 :=
    (mul_le_mul hm hR (by dsimp [R]; positivity) (he.trans_le hm).le).trans hP
  apply (le_div_iff₀ he).mpr
  rw [← mul_div_assoc, div_le_iff₀ (by positivity), one_mul, mul_comm] at hh
  exact hh

private theorem compact_positive_scale (r : ℕ → ℝ) (hr : ∀ j, 0 < r j) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      (Tendsto (r ∘ φ) atTop atTop ∨
        ∃ A ≥ 0, Tendsto (r ∘ φ) atTop (𝓝 A)) := by
  let u (j : ℕ) := (r j+1)⁻¹
  have hu j : u j ∈ Icc (0 : ℝ) 1 :=
    ⟨inv_nonneg.mpr (add_pos (hr j) one_pos).le,
      inv_le_one_of_one_le₀ (le_add_of_nonneg_left (hr j).le)⟩
  obtain ⟨U,hU,φ,hφ,hlim⟩ := isCompact_Icc.tendsto_subseq hu
  have he (j : ℕ) : ((u ∘ φ) j)⁻¹ - 1 = (r ∘ φ) j := by simp [u, Function.comp_def]
  refine ⟨φ,hφ,?_⟩
  by_cases hz : U = 0
  · left
    have h := tendsto_nhdsWithin_iff.mpr ⟨hz ▸ hlim,
      Eventually.of_forall fun j ↦ show (u ∘ φ) j ∈ Ioi 0 from
        inv_pos.mpr (add_pos (hr (φ j)) one_pos)⟩
    have H : Tendsto (fun j ↦ ((u ∘ φ) j)⁻¹ - 1) atTop atTop := by
      simpa only [sub_eq_add_neg, Pi.inv_apply] using
        tendsto_atTop_add_const_right atTop (-1 : ℝ) h.inv_tendsto_nhdsGT_zero
    exact H.congr he
  · right
    refine ⟨U⁻¹-1, sub_nonneg.mpr ((one_le_inv₀ (lt_of_le_of_ne hU.1 (Ne.symm hz))).mpr hU.2),?_⟩
    simpa only [he] using (hlim.inv₀ hz).sub_const 1

/-- With size diverging, positive mass at one fixed positive count
forces a subsequential negative-binomial or Poisson trace. -/
theorem positive_growing_subsequence {N : ℕ → ℕ} {a b : ℕ → ℝ}
    (hN : Tendsto N atTop atTop) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    {m : ℕ} (hm : 0 < m) {e : ℝ} (he : 0 < e)
    (hmass : ∀ᶠ j in atTop,
      e ≤ ((N j).choose m : ℝ) * ((∏ i ∈ Finset.range m, (a j+(i : ℝ))) *
        (∏ i ∈ Finset.range (N j-m), (b j+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N j), (a j+b j+(i : ℝ)))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      let P := fun j k ↦ ((N (φ j)).choose k : ℝ) *
        ((∏ i ∈ Finset.range k, (a (φ j)+(i : ℝ))) *
         (∏ i ∈ Finset.range (N (φ j)-k), (b (φ j)+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N (φ j)), (a (φ j)+b (φ j)+(i : ℝ)))
      ((∃ A > 0, ∃ p ∈ Ioo (0 : ℝ) 1, ∀ k,
        Tendsto (fun j ↦ P j k) atTop
          (𝓝 (p^A*((∏ i ∈ Finset.range k, (A+(i : ℝ)))/k.factorial)*(1-p)^k))) ∨
      (∃ ell > 0, ∀ k, Tendsto (fun j ↦ P j k) atTop
        (𝓝 (exp (-ell)*ell^k/k.factorial)))) := by
  change ∀ᶠ j in atTop, e ≤ cell (N j) m (a j) (b j) at hmass
  obtain ⟨φ,hφ,hA | ⟨A,hA,hlim⟩⟩ := compact_positive_scale a ha
  · let R (j : ℕ) := (N (φ j) : ℝ)*a (φ j)/(b (φ j)+N (φ j))
    let U (j : ℕ) := min (2*((m : ℝ)+1)/e) (R j)
    have hU (j : ℕ) : U j ∈ Icc 0 (2*((m : ℝ)+1)/e) := by
      dsimp [U,R]
      exact ⟨le_min (by positivity) (by have := ha (φ j); have := hb (φ j); positivity),
        min_le_left _ _⟩
    obtain ⟨ell,hell,ψ,hψ,hR⟩ := isCompact_Icc.tendsto_subseq hU
    have hNR := hN.comp (hφ.comp hψ).tendsto_atTop
    have hm' := (hφ.comp hψ).tendsto_atTop.eventually hmass
    have heq : (fun j ↦ U (ψ j)) =ᶠ[atTop] (fun j ↦ R (ψ j)) := by
      filter_upwards [hNR.eventually_ge_atTop (2*(m+1)),hm'] with j hn hp
      exact min_eq_right (rate_bound_of_positive_cell hn (ha _) (hb _) he hp)
    have hr' : Tendsto (fun j ↦ R (ψ j)) atTop (𝓝 ell) := hR.congr' heq
    have ht (k : ℕ) : Tendsto (fun j ↦ cell (N (φ (ψ j))) k (a (φ (ψ j))) (b (φ (ψ j))))
        atTop (𝓝 (exp (-ell)*ell^k/k.factorial)) :=
      growing_alpha_poisson_trace (Eventually.of_forall fun _ ↦ hb _)
        (hA.comp hψ.tendsto_atTop) hNR hr' k
    have hp : 0 < ell := by
      by_contra! hn
      have hz := le_antisymm hn hell.1
      have hv := ge_of_tendsto (ht m) hm'
      simp [hz,zero_pow hm.ne'] at hv
      exact he.not_ge hv
    exact ⟨φ ∘ ψ,hφ.comp hψ,Or.inr ⟨ell,hp,ht⟩⟩
  · have hA' : 0 < A := by
      by_contra! h0
      have hZ : A = 0 := le_antisymm h0 hA
      have H : Tendsto (fun j ↦ (2 : ℝ)^m * a (φ j)) atTop (𝓝 0) := by
        simpa [hZ] using hlim.const_mul ((2 : ℝ)^m)
      have H' : e ≤ 0 := by
        apply ge_of_tendsto H
        filter_upwards [(hφ.tendsto_atTop.eventually hmass),
          (hN.comp hφ.tendsto_atTop).eventually_ge_atTop (2*m),
          hlim.eventually (gt_mem_nhds (by simp [hZ] : A < 1))] with j hM hNj haj
        exact hM.trans (small_alpha_cell hm hNj (ha _) haj.le (hb _))
      exact he.not_ge H'
    let Q (j : ℕ) := b (φ j)/(b (φ j)+(N (φ j) : ℝ))
    have hQ (j : ℕ) : Q j ∈ Icc 0 1 := by
      have H := hb (φ j)
      exact ⟨by dsimp [Q]; positivity, (div_le_one (by positivity)).mpr
        (le_add_of_nonneg_right (Nat.cast_nonneg _))⟩
    obtain ⟨p,hp,ψ,hψ,hP⟩ := isCompact_Icc.tendsto_subseq hQ
    have ht (k : ℕ) : Tendsto (fun j ↦ cell (N (φ (ψ j))) k (a (φ (ψ j))) (b (φ (ψ j))))
        atTop (𝓝 (alphaFaceCell k A p)) :=
      moving_finite_alpha_trace hA' hp (hlim.comp hψ.tendsto_atTop)
        (Eventually.of_forall fun _ ↦ hb _) (hN.comp (hφ.comp hψ).tendsto_atTop) hP k
    have hpos : 0 < alphaFaceCell m A p := he.trans_le
      (ge_of_tendsto (ht m) ((hφ.comp hψ).tendsto_atTop.eventually hmass))
    have hp' : p ∈ Ioo (0 : ℝ) 1 := by
      by_contra! H
      have e : p = 0 ∨ p = 1 := by
        by_contra! H'
        exact H ⟨lt_of_le_of_ne hp.1 H'.1.symm,lt_of_le_of_ne hp.2 H'.2⟩
      rcases e with rfl | rfl
      · simp [alphaFaceCell,Real.zero_rpow hA'.ne'] at hpos
      · simp [alphaFaceCell,zero_pow hm.ne'] at hpos
    exact ⟨φ ∘ ψ,hφ.comp hψ,Or.inl ⟨A,hA',p,hp',ht⟩⟩

private theorem poisson_height_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {r : ℝ} (hr : 0 < r) (hm : 0 < NegBinomial.mean x) :
    (∏ i, exp (-r)*r^(x i)/(x i).factorial) ≤ exp (NegBinomial.poisson x) := by
  have hlog (i : Fin n) :
      log (exp (-r)*r^(x i)/(x i).factorial) =
        -r+(x i : ℝ)*log r-log ((x i).factorial : ℝ) := by
    rw [log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
      log_exp, log_pow]
  have hp : 0 < ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
    Finset.prod_pos fun i _ ↦ by positivity
  rw [← exp_log hp, exp_le_exp, log_prod (fun i _ ↦ by positivity)]
  simp_rw [hlog, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  let u := NegBinomial.mean x
  have hup : 0 < u := hm
  have he : (∑ i, (x i : ℝ)) = (n : ℝ)*u := by
    dsimp [u, NegBinomial.mean, NegBinomial.total]
    rw [mul_div_cancel₀ _ (Nat.cast_pos.mpr hn).ne']
  unfold NegBinomial.poisson NegBinomial.constant NegBinomial.total
  change (n : ℝ)*(-r)+(∑ i, (x i : ℝ))*log r-∑ i, log ((x i).factorial : ℝ) ≤
    (∑ i, (x i : ℝ))*log u-(n : ℝ)*u-∑ i, log ((x i).factorial : ℝ)
  rw [he]
  have H := log_le_sub_one_of_pos (div_pos hr hup)
  rw [log_div hr.ne' hup.ne'] at H
  have H' := mul_le_mul_of_nonneg_left H (mul_nonneg (Nat.cast_nonneg n) hup.le)
  rw [show (n : ℝ)*u*(r/u-1) = n*(r-u) by field_simp [hup.ne']] at H'
  linarith only [H']

/-- Every height strictly above both optimized count faces is excluded
uniformly for all sufficiently large trial sizes and all positive shapes. -/
theorem growing_size_cutoff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {B v : ℝ}
    (hNB : ∀ a > 0, NegBinomial.profile x a ≤ B)
    (hPois : NegBinomial.poisson x ≤ B) (hv : B < v) :
    ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0,
      logLik N x a b < v := by
  classical
  by_contra! h
  choose N hN hNx a ha b hb hL using h
  have hNt : Tendsto N atTop atTop := tendsto_atTop_mono (fun j ↦ (hN j).le) tendsto_id
  have bounds j : exp v ≤ ∏ i, cell (N j) (x i) (a j) (b j) := by
    rw [← exp_logLik_prod x (hNx j) (ha j) (hb j)]
    exact exp_le_exp.mpr (hL j)
  obtain ⟨i,hi⟩ := hx
  have hc j : exp v ≤ cell (N j) (x i) (a j) (b j) := (bounds j).trans (by
    rw [← Finset.prod_erase_mul _ _ (Finset.mem_univ i)]
    apply mul_le_of_le_one_left (cell_pos (hNx j i) (ha j) (hb j)).le
    simpa only [Finset.prod_const_one] using Finset.prod_le_prod₀
      (g := fun _ ↦ (1 : ℝ)) (fun k _ ↦ (cell_pos (hNx j k) (ha j) (hb j)).le)
      (fun k _ ↦ cell_le_one (hNx j k) (ha j) (hb j)))
  obtain ⟨φ,_,H⟩ := positive_growing_subsequence hNt ha hb hi (exp_pos v)
    (Eventually.of_forall hc)
  dsimp only at H
  rcases H with ⟨A,hA,p,hp,ht⟩ | ⟨r,hr,ht⟩
  · have Hlim := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (fun i _ ↦ ht (x i))
    have hh : exp v ≤ ∏ i, alphaFaceCell (x i) A p :=
      ge_of_tendsto Hlim (Eventually.of_forall fun j ↦ bounds (φ j))
    exact (exp_lt_exp.mpr hv).not_ge
      (hh.trans ((alpha_face_optimum hn x ⟨i,hi⟩ hA ⟨hp.1.le,hp.2.le⟩).trans
        (exp_le_exp.mpr (hNB A hA))))
  · have Hlim := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (fun i _ ↦ ht (x i))
    have hh : exp v ≤ ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
      ge_of_tendsto Hlim (Eventually.of_forall fun j ↦ bounds (φ j))
    exact (exp_lt_exp.mpr hv).not_ge
      (hh.trans ((poisson_height_bound hn x hr ((NegBinomial.mean_pos_iff hn x).mpr ⟨i,hi⟩)).trans
        (exp_le_exp.mpr hPois)))

private theorem nb_sup_bounds {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < NegBinomial.mean x) :
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    G.Nonempty ∧ BddAbove G ∧
    (∀ a > 0, NegBinomial.profile x a ≤ sSup G) ∧
    NegBinomial.poisson x ≤ sSup G := by
  intro G
  have hP (a : ℝ) (ha : 0 < a) : NegBinomial.profile x a ∈ G :=
    ⟨(a,NegBinomial.prob x a),⟨ha,(NegBinomial.heldSize hn hm ha).1⟩,rfl⟩
  have hB : BddAbove G := by
    by_cases hv : NegBinomial.variance x ≤ NegBinomial.mean x
    · exact ⟨NegBinomial.poisson x,by
        rintro y ⟨q,hq,rfl⟩
        exact ((NegBinomial.poisson_supremum hn hm hv).1 q hq).le⟩
    · obtain ⟨q,⟨_,hq⟩,_⟩ := (NegBinomial.jointMLE_iff hn hm).mpr (lt_of_not_ge hv)
      exact hq.bddAbove
  refine ⟨⟨_,hP 1 one_pos⟩,hB,fun a ha ↦ le_csSup hB (hP a ha),?_⟩
  apply le_of_tendsto (NegBinomial.profile_tendsto_poisson hm)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
  exact le_csSup hB (hP a ha)

/-- On positive-count data the growing-size exterior is below every
strict upper comparison with the optimized active count face. At and
below equidispersion this face is Poisson, and above equidispersion it
is attained by the finite negative-binomial fit. -/
theorem active_face_cutoff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) :
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    let B := sSup G
    (NegBinomial.variance x ≤ NegBinomial.mean x → B = NegBinomial.poisson x) ∧
    (NegBinomial.mean x < NegBinomial.variance x →
      ∃ q ∈ NegBinomial.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        NegBinomial.logLik x q.1 q.2) NegBinomial.domain q ∧ B = NegBinomial.logLik x q.1 q.2) ∧
    (∀ v > B, ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0,
      logLik N x a b < v) := by
  intro G B
  have hm := (NegBinomial.mean_pos_iff hn x).mpr hx
  obtain ⟨hG,hBb,hB,hP⟩ := nb_sup_bounds hn x hm
  refine ⟨fun hv ↦ (NegBinomial.poisson_supremum hn hm hv).2, ?_,
    fun _ hv ↦ growing_size_cutoff hn x hx hB hP hv⟩
  intro hv
  obtain ⟨q,⟨hq,hM⟩,_⟩ := (NegBinomial.jointMLE_iff hn hm).mpr hv
  exact ⟨q,hq,hM, le_antisymm (csSup_le hG (by rintro _ ⟨p,hp,rfl⟩; exact hM hp))
    (le_csSup hBb ⟨q,hq,rfl⟩)⟩

private theorem alpha_face_reachable {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    let p := NegBinomial.prob x a
    let b (m : ℕ) := p/(1-p) * (m : ℝ)
    Tendsto (fun m : ℕ ↦ Real.exp (logLik m x a (b m))) atTop
      (𝓝 (Real.exp (NegBinomial.profile x a))) := by
  intro p b
  have hp := (NegBinomial.heldSize hn ((NegBinomial.mean_pos_iff hn x).mpr hx) ha).1
  have hq := sub_pos.mpr hp.2
  have hb : ∀ᶠ m : ℕ in atTop, 0 < b m := by
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with m hm
    exact mul_pos (div_pos hp.1 hq) (Nat.cast_pos.mpr hm)
  have hP : Tendsto (fun m : ℕ ↦ b m/(b m+(m : ℝ))) atTop (𝓝 p) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with m hm
    have hm' : 0 < (m : ℝ) := Nat.cast_pos.mpr hm
    have hn : 1-p ≠ 0 := hq.ne'
    have he : p/(1-p)*(m : ℝ)+(m : ℝ) = (m : ℝ)/(1-p) := by field_simp; ring
    change p = (p/(1-p)*(m : ℝ))/(p/(1-p)*(m : ℝ)+(m : ℝ))
    rw [he]
    field_simp [hn,hm'.ne']
  have H (k : ℕ) :
      Tendsto (fun m : ℕ ↦ cell m k a (b m)) atTop (𝓝 (alphaFaceCell k a p)) :=
    held_alpha_growing_trace ha ⟨hp.1.le,hp.2.le⟩ hb tendsto_id hP k
  have H' := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (fun i _ ↦ H (x i))
  have hpos : 0 < ∏ i, alphaFaceCell (x i) a p := by
    unfold alphaFaceCell
    exact Finset.prod_pos fun i _ ↦
      mul_pos (mul_pos (Real.rpow_pos_of_pos hp.1 _) (div_pos (rising_pos _ ha) (by positivity)))
        (pow_pos hq _)
  have he : (∏ i, alphaFaceCell (x i) a p) = Real.exp (NegBinomial.profile x a) := by
    rw [← Real.exp_log hpos,alpha_face_log x ha hp]
    rfl
  rw [he] at H'
  apply H'.congr'
  filter_upwards [hb,eventually_ge_atTop (Finset.univ.sup x)] with m hm hM
  have hmx (i : Fin n) : x i ≤ m := (Finset.le_sup (f := x) (Finset.mem_univ i)).trans hM
  exact (exp_logLik_prod x hmx ha hm).symm

private theorem all_free_upper_reaches_face {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {B : ℝ}
    (hB : ∀ N, (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0, logLik N x a b ≤ B) :
    sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain) ≤ B := by
  have hm := (NegBinomial.mean_pos_iff hn x).mpr hx
  apply csSup_le (nb_sup_bounds hn x hm).1
  rintro _ ⟨⟨a,p⟩,hq,rfl⟩
  have ha : 0 < a := hq.1
  have hp : p ∈ Ioo 0 1 := hq.2
  have H := NegBinomial.heldSize hn hm ha
  have hP : NegBinomial.logLik x a p ≤ NegBinomial.profile x a := by
    by_cases he : p = NegBinomial.prob x a
    · simp [NegBinomial.profile,he]
    · exact (H.2 p hp he).le
  apply hP.trans
  apply exp_le_exp.mp
  let b (m : ℕ) := NegBinomial.prob x a/(1-NegBinomial.prob x a)*(m : ℝ)
  apply le_of_tendsto (alpha_face_reachable hn x hx ha)
  filter_upwards [eventually_gt_atTop (0 : ℕ), eventually_ge_atTop (Finset.univ.sup x)] with m hm hM
  apply exp_le_exp.mpr
  exact hB m (fun i ↦ (Finset.le_sup (f := x) (Finset.mem_univ i)).trans hM)
    a ha (b m) (mul_pos (div_pos H.1.1 (sub_pos.mpr H.1.2)) (Nat.cast_pos.mpr hm))

/-- At or above equidispersion, with a strictly interior observed count
relative to the observed maximum, the full maximizing set is determined
by a weak comparison with the optimized count face. A strict witness
reduces all maximizers to a finite set of sizes. -/
theorem active_face_attainment {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x ≤ variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    ((∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, B ≤ L q) ∧
    (∀ w ∈ D, B < L w → ∃ K : ℕ,
      let P := {q ∈ D | q.1 ≤ K}
      w ∈ P ∧ ∃ q ∈ D, IsMaxOn L D q ∧
        ∀ q ∈ D, IsMaxOn L D q ↔ q ∈ P ∧ IsMaxOn L P q) := by
  classical
  intro D L B
  have hx : ∃ i, 0 < x i := by obtain ⟨i,h,_⟩ := hi; exact ⟨i,h⟩
  have hm : 0 < mean x := (NegBinomial.mean_pos_iff hn x).mpr hx
  have local_fit (N : ℕ) (hN : ∀ i, x i ≤ N) :
      ∃ p ∈ domain, IsMaxOn (fun p : ℝ × ℝ ↦ logLik N x p.1 p.2) domain p := by
    obtain ⟨i,hi0,hiM⟩ := hi
    obtain ⟨j,hj⟩ := hM
    have hMN : M ≤ N := hj ▸ hN j
    have h2 : 2 ≤ N := by omega
    have hN' : (0 : ℝ) < N := Nat.cast_pos.mpr (by omega)
    have hvar : (N : ℝ)*proportion N x*(1-proportion N x) < variance x := by
      have hiP : 0 < proportion N x := div_pos hm hN'
      have hEq : (N : ℝ)*proportion N x = mean x := by
        unfold proportion
        field_simp
      rw [hEq]
      exact (show mean x*(1-proportion N x) < mean x by
        nlinarith only [mul_pos hm hiP]).trans_le hv
    exact ((D7BBinom.held_size_criterion hn x hN).1).mpr
      (Or.inr (Or.inr ⟨h2,⟨i,hi0,hiM.trans_le hMN⟩,hvar⟩))
  have fit_prefix (w : ℕ × ℝ × ℝ) (hw : w ∈ D) (hF : B < L w) :
      ∃ K : ℕ, let P := {q ∈ D | q.1 ≤ K}
        w ∈ P ∧ ∃ q ∈ D, IsMaxOn L D q ∧
          ∀ q ∈ D, IsMaxOn L D q ↔ q ∈ P ∧ IsMaxOn L P q := by
    obtain ⟨K,hK⟩ := (active_face_cutoff hn x hx).2.2 (L w) hF
    have tail (q : ℕ × ℝ × ℝ) (hq : q ∈ D) (h : K < q.1) : L q < L w :=
      hK _ h hq.1 _ hq.2.1 _ hq.2.2
    have hwK : w.1 ≤ K := le_of_not_gt fun h ↦ (tail w hw h).false
    let S := (Finset.range (K+1)).filter fun N ↦ ∀ i, x i ≤ N
    have hS (N : ℕ) : N ∈ S ↔ N ≤ K ∧ ∀ i, x i ≤ N := by simp [S]
    let p (N : ℕ) : ℝ × ℝ := if h : ∀ i, x i ≤ N then (local_fit N h).choose else (1,1)
    have hp (N : ℕ) (h : ∀ i, x i ≤ N) :
        p N ∈ domain ∧ IsMaxOn (fun p : ℝ × ℝ ↦ logLik N x p.1 p.2) domain (p N) := by
      simpa only [p,dite_eq_left h] using (local_fit N h).choose_spec
    have hwS := (hS w.1).mpr ⟨hwK,hw.1⟩
    obtain ⟨N,hN,hmax⟩ := Finset.exists_max_image S (fun N ↦ L (N,p N)) ⟨w.1,hwS⟩
    have hNx := ((hS N).mp hN).2
    let q : ℕ × ℝ × ℝ := (N,p N)
    have hq : q ∈ D := ⟨hNx,(hp N hNx).1⟩
    have hloc (t : ℕ × ℝ × ℝ) (ht : t ∈ D) (h : t.1 ≤ K) : L t ≤ L q :=
      ((hp t.1 ht.1).2 ht.2).trans (hmax t.1 ((hS t.1).mpr ⟨h,ht.1⟩))
    refine ⟨K,⟨hw,hwK⟩,q,hq,?_,?_⟩
    · intro t ht
      by_cases hh : t.1 ≤ K
      · exact hloc t ht hh
      · exact (tail t ht (lt_of_not_ge hh)).le.trans (hloc w hw hwK)
    · intro t ht
      constructor
      · intro h
        exact ⟨⟨ht,le_of_not_gt (fun h' ↦ (tail t ht h').not_ge (h hw))⟩,
          fun _ hz ↦ h hz.1⟩
      · rintro ⟨_,h⟩ z hz
        by_cases hzK : z.1 ≤ K
        · exact h ⟨hz,hzK⟩
        · exact (tail z hz (lt_of_not_ge hzK)).le.trans (h ⟨hw,hwK⟩)
  refine ⟨⟨?_,?_⟩,fit_prefix⟩
  · rintro ⟨q,hq,hmax⟩
    exact ⟨q,hq,all_free_upper_reaches_face hn x hx
      (fun N hN a ha b hb ↦ hmax (a := (N,a,b)) ⟨hN,ha,hb⟩)⟩
  · rintro ⟨q,hq,hF⟩
    by_cases hA : ∃ w ∈ D, B < L w
    · obtain ⟨w,hw,hW⟩ := hA
      obtain ⟨_,_,t,ht,hmax,_⟩ := fit_prefix w hw hW
      exact ⟨t,ht,hmax⟩
    · exact ⟨q,hq,fun t ht ↦ (le_of_not_gt (fun h ↦ hA ⟨t,ht,h⟩)).trans hF⟩

/-- Joined unrestricted criterion. At equidispersion the comparison is
weak. `AlgebraicBBinomHeights.equidispersed_iff` makes it strict. -/
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let Attains := ∃ q ∈ D, IsMaxOn L D q
    (∀ c : ℕ, (∀ i, x i = c) → (Attains ↔ c = 0) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      Attains ∧ ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 = 1 ∧ q.2.1/(q.2.1+q.2.2) = proportion 1 x) ∧
    (∀ M : ℕ, 2 ≤ M → (∀ i, x i = 0 ∨ x i = M) →
      (∃ i, x i = 0) → (∃ i, x i = M) → ¬ Attains) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      variance x < mean x →
      (Attains ↔ ∃ q ∈ D, (q.1 : ℝ) < mean x ^ 2 / (mean x - variance x) ∧
        sSup (BinomialSize.profile x '' BinomialSize.feasible x) ≤ L q)) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      mean x ≤ variance x →
      let F := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
      (Attains ↔ ∃ q ∈ D, F ≤ L q)) := by
  intro D L Attains
  have H := D7BBinom.all_free_criterion_branches hn x
  exact ⟨H.1,H.2.1,H.2.2.1,H.2.2.2,
    fun _ hM hi hv ↦ (active_face_attainment hn x hM hi hv).1⟩

/-- A strictly losing Poisson tail leaves a finite size comparison with
the Poisson height as a threshold. Ties with the threshold and ties between
sizes are preserved in this characterization. -/
theorem losing_poisson_tail_prefix {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) (K : ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let P := {q ∈ D | q.1 ≤ K}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    (∀ q ∈ D, K < q.1 → L q < NegBinomial.poisson x) →
    ∀ q ∈ D, IsMaxOn L D q ↔
      q ∈ P ∧ NegBinomial.poisson x ≤ L q ∧ IsMaxOn L P q := by
  intro D P L htail q hq
  constructor
  · intro hM
    have hB := all_free_upper_reaches_face hn x hx
      (fun N hN a ha b hb ↦ hM (a := (N,a,b)) ⟨hN,ha,hb⟩)
    have hQ := ((nb_sup_bounds hn x ((NegBinomial.mean_pos_iff hn x).mpr hx)).2.2.2).trans hB
    exact ⟨⟨hq,le_of_not_gt (fun h ↦ (htail q hq h).not_ge hQ)⟩,hQ,fun _ ht ↦ hM ht.1⟩
  · rintro ⟨_,hQ,hM⟩ t ht
    by_cases h : t.1 ≤ K
    · exact hM ⟨ht,h⟩
    · exact (htail t ht (lt_of_not_ge h)).le.trans hQ

private theorem rising_first {m : ℕ} (hm : 0 < m) (a : ℝ) :
    rising m a = a * rising (m-1) (a+1) := by
  obtain ⟨j,rfl⟩ := Nat.exists_eq_succ_of_ne_zero hm.ne'
  unfold rising
  rw [Finset.prod_range_succ', mul_comm]
  simp only [Nat.succ_sub_one, Nat.cast_zero, add_zero, Nat.cast_add, Nat.cast_one,
    ← add_assoc, add_right_comm a]

private theorem cell_mean (N : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∑ k ∈ Finset.range (N+1), (k : ℝ)*cell N k a b = (N : ℝ)*a/(a+b) := by
  cases N with
  | zero => simp
  | succ N =>
    have hRow (k : ℕ) (hk : k < N+1) :
        ((k+1 : ℕ) : ℝ)*cell (N+1) (k+1) a b =
          (((N+1 : ℕ) : ℝ)*a/(a+b))*cell N k (a+1) b := by
      have hch := congrArg (fun n : ℕ ↦ (n : ℝ)) (Nat.add_one_mul_choose_eq N k)
      simp only [Nat.cast_mul] at hch
      have hs : 0 < a+b := add_pos ha hb
      have hr : 0 < rising N (a+1+b) := rising_pos _ (by positivity)
      unfold cell
      rw [rising_first (m := k+1) (by omega) a,
        rising_first (m := N+1) (by omega) (a+b)]
      simp only [Nat.add_sub_cancel, Nat.add_sub_add_right]
      rw [show a+b+1 = a+1+b by ring]
      field_simp [hs.ne',hr.ne']
      nlinarith only [congrArg (fun t : ℝ ↦ t*rising k (a+1)*rising (N-k) b) hch]
    rw [Finset.sum_range_succ',Nat.cast_zero,zero_mul,add_zero]
    rw [Finset.sum_congr rfl (fun k hk ↦ hRow k (Finset.mem_range.mp hk))]
    rw [← Finset.mul_sum,cell_sum N (by positivity) hb,mul_one]

private theorem finite_mass_head_bounds {N K : ℕ} (hK : K ≤ N+1) (hK0 : 0 < K)
    {a b C : ℝ} (ha : 0 < a) (hb : 0 < b) (hC : (N : ℝ)*a/(a+b) ≤ C) :
    1-C/(K : ℝ) ≤ ∑ k ∈ Finset.range K, cell N k a b ∧
      (∑ k ∈ Finset.range K, cell N k a b) ≤ 1 := by
  let S := Finset.range (N+1)
  let H := Finset.range K
  let T := SDiff.sdiff S H
  have hsub : H ⊆ S := Finset.range_mono hK
  have hSum₀ : (∑ k ∈ T, cell N k a b)+(∑ k ∈ H, cell N k a b) = 1 := by
    rw [Finset.sum_sdiff hsub,cell_sum N ha hb]
  have hT : 0 ≤ ∑ k ∈ T, cell N k a b := Finset.sum_nonneg fun k hk ↦
    (cell_pos (Nat.le_of_lt_succ (Finset.mem_range.mp (Finset.mem_sdiff.mp hk).1)) ha hb).le
  have hTK : (K : ℝ) * (∑ k ∈ T, cell N k a b) ≤ C := by
    rw [Finset.mul_sum]
    refine (Finset.sum_le_sum (g := fun k : ℕ ↦ (k : ℝ)*cell N k a b) (fun k hk ↦ ?_)).trans ?_
    · have hj : K ≤ k := le_of_not_gt (fun h ↦ (Finset.mem_sdiff.mp hk).2 (Finset.mem_range.mpr h))
      exact mul_le_mul_of_nonneg_right (Nat.cast_le.mpr hj)
        (cell_pos (Nat.le_of_lt_succ (Finset.mem_range.mp (Finset.mem_sdiff.mp hk).1)) ha hb).le
    · have hS : ∑ k ∈ S, (k : ℝ)*cell N k a b ≤ C := (cell_mean N ha hb).le.trans hC
      exact (Finset.sum_le_sum_of_subset_of_nonneg Finset.sdiff_subset (fun k hk _ ↦
        mul_nonneg (Nat.cast_nonneg _) (cell_pos (Nat.le_of_lt_succ
          (Finset.mem_range.mp hk)) ha hb).le)).trans hS
  have hU : (∑ k ∈ T, cell N k a b) ≤ C/(K : ℝ) := by
    apply (le_div_iff₀ (Nat.cast_pos.mpr hK0)).mpr
    rwa [mul_comm]
  constructor <;> linarith only [hSum₀,hT,hU]

/-- The negative-binomial mass obtained by the growing-size limit is
normalized. The proof uses an exact mean and uniform first-moment
tail control on the beta-binomial approximants. -/
theorem growing_nb_normalized {A p : ℝ} (hA : 0 < A) (hp : p ∈ Ioo 0 1) :
    HasSum (fun k : ℕ ↦ p^A*((∏ j ∈ Finset.range k, (A+(j : ℝ)))/k.factorial)*(1-p)^k) 1 := by
  let D := p/(1-p)
  have hD : 0 < D := div_pos hp.1 (sub_pos.mpr hp.2)
  let b (N : ℕ) := D*(N : ℝ)
  let P (k : ℕ) := alphaFaceCell k A p
  have hB : ∀ᶠ N in atTop, 0 < b N :=
    (eventually_gt_atTop (0 : ℕ)).mono fun N hN ↦ mul_pos hD (Nat.cast_pos.mpr hN)
  have hP : Tendsto (fun N ↦ b N/(b N+(N : ℝ))) atTop (𝓝 p) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with N hN
    have hN' : 0 < (N : ℝ) := Nat.cast_pos.mpr hN
    dsimp [b,D]
    field_simp [hN'.ne', (sub_pos.mpr hp.2).ne']
    <;> ring
  have hlim (k : ℕ) : Tendsto (fun N ↦ cell N k A (b N)) atTop (𝓝 (P k)) :=
    held_alpha_growing_trace hA ⟨hp.1.le,hp.2.le⟩ hB tendsto_id hP k
  have hPos k : 0 ≤ P k := by
    apply ge_of_tendsto (hlim k)
    filter_upwards [hB,eventually_ge_atTop k] with N hN hK
    exact (cell_pos hK hA hN).le
  have hcmp (K : ℕ) (hK : 0 < K) :
      1-(A/D)/(K : ℝ) ≤ ∑ k ∈ Finset.range K, P k ∧ (∑ k ∈ Finset.range K, P k) ≤ 1 := by
    have H := tendsto_finsetSum (Finset.range K) (fun k _ ↦ hlim k)
    have cmp : ∀ᶠ N in atTop, 1-(A/D)/(K : ℝ) ≤ ∑ k ∈ Finset.range K, cell N k A (b N) ∧
        (∑ k ∈ Finset.range K, cell N k A (b N)) ≤ 1 := by
      filter_upwards [hB,eventually_ge_atTop K] with N hb' hN
      apply finite_mass_head_bounds (hN.trans (Nat.le_succ _)) hK hA hb'
      dsimp [b]
      apply (div_le_div_iff₀ (add_pos hA hb') hD).mpr
      nlinarith only [sq_nonneg A]
    exact ⟨ge_of_tendsto H (cmp.mono fun _ h ↦ h.1),le_of_tendsto H (cmp.mono fun _ h ↦ h.2)⟩
  change HasSum P 1
  rw [hasSum_iff_tendsto_nat_of_nonneg hPos]
  have hLow : Tendsto (fun K : ℕ ↦ 1-(A/D)/(K : ℝ)) atTop (𝓝 1) := by
    have H := (tendsto_const_nhds (x := (1 : ℝ))).sub
      ((tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul (A/D))
    simpa only [mul_zero,sub_zero,div_eq_mul_inv,Function.comp_def] using H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hLow tendsto_const_nhds
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with K hK
    exact (hcmp K hK).1
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with K hK
    exact (hcmp K hK).2

private theorem fixed_cell_continuous (N k : ℕ) {r a : ℝ} (hr : 0 ≤ r) (ha : 0 ≤ a)
    (hs : 0 < r+a) :
    ContinuousAt (fun q : ℝ × ℝ ↦ cell N k q.1 q.2) (r,a) := by
  have H (m : ℕ) : Continuous (rising m) := by
    exact continuous_finsetProd _ (fun _ _ ↦ by fun_prop)
  unfold cell
  exact (continuousAt_const.mul (((H k).comp continuous_fst).continuousAt.mul
    (((H (N-k)).comp continuous_snd).continuousAt))).div
      (((H N).comp (continuous_fst.add continuous_snd)).continuousAt) (rising_pos N hs).ne'

private theorem rising_zero_of_pos {k : ℕ} (hk : 0 < k) : rising k 0 = 0 := by
  exact Finset.prod_eq_zero (Finset.mem_range.mpr hk) (by simp)

set_option maxHeartbeats 2000000 in
private theorem bounded_shape_escape {N : ℕ} (hN : 0 < N) {a b : ℕ → ℝ}
    (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (he : ∀ d M : ℝ, 0 < d → ∀ᶠ j in atTop,
      ¬ (a j ∈ Icc d M ∧ b j ∈ Icc d M)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ p ∈ Icc (0 : ℝ) 1,
      ((∀ k ≤ N, Tendsto (fun j ↦ cell N k (a (φ j)) (b (φ j))) atTop
        (𝓝 ((N.choose k : ℝ)*p^k*(1-p)^(N-k)))) ∨
      (∀ k ≤ N, Tendsto (fun j ↦ cell N k (a (φ j)) (b (φ j))) atTop
        (𝓝 (if k = 0 then 1-p else if k = N then p else 0)))) := by
  let S j := a j+b j
  let P j := a j/S j
  have hS j : 0 < S j := add_pos (ha j) (hb j)
  have hP j : P j ∈ Icc 0 1 := ⟨div_nonneg (ha j).le (hS j).le,
    (div_le_one (hS j)).mpr (le_add_of_nonneg_right (hb j).le)⟩
  obtain ⟨p,hp,φ,hφ,hPL⟩ := isCompact_Icc.tendsto_subseq hP
  obtain ⟨ψ,hψ,H⟩ := compact_positive_scale (S ∘ φ) (fun j ↦ hS _)
  let τ := φ ∘ ψ
  have hτ : StrictMono τ := hφ.comp hψ
  have hPL' : Tendsto (fun j ↦ P (τ j)) atTop (𝓝 p) :=
    hPL.comp hψ.tendsto_atTop
  have hpos : ∀ᶠ j in atTop, 0 < a (τ j) ∧ 0 < b (τ j) :=
    Eventually.of_forall fun j ↦ ⟨ha _,hb _⟩
  refine ⟨τ,hτ,p,hp,?_⟩
  rcases H with hInf | ⟨s,hs,hSL⟩
  · exact Or.inl fun k hk ↦ fixed_size_binomial_trace hpos hk hInf hPL'
  by_cases hs0 : s = 0
  · exact Or.inr fun k hk ↦ fixed_size_two_point_trace hpos hN hk (hs0 ▸ hSL) hPL'
  have hSp : 0 < s := lt_of_le_of_ne hs (Ne.symm hs0)
  have hA : Tendsto (fun j ↦ a (τ j)) atTop (𝓝 (p*s)) := by
    apply (hPL'.mul hSL).congr
    intro j
    exact div_mul_cancel₀ _ (hS _).ne'
  have hB : Tendsto (fun j ↦ b (τ j)) atTop (𝓝 ((1-p)*s)) := by
    have H := hSL.sub hA
    rw [show s-p*s = (1-p)*s by ring] at H
    apply H.congr
    intro j
    change S (τ j)-a (τ j) = b (τ j)
    unfold S
    ring
  have hpair : p = 0 ∨ p = 1 := by
    by_contra! h
    have hpa : 0 < p*s := mul_pos (lt_of_le_of_ne hp.1 h.1.symm) hSp
    have hpb : 0 < (1-p)*s := mul_pos (sub_pos.mpr (lt_of_le_of_ne hp.2 h.2)) hSp
    let d := min (p*s) ((1-p)*s)/2
    let M := max (p*s) ((1-p)*s)+1
    have hd : 0 < d := div_pos (lt_min hpa hpb) (by norm_num)
    have dl : d < min (p*s) ((1-p)*s) := by
      dsimp [d]
      linarith [lt_min hpa hpb]
    have ul : max (p*s) ((1-p)*s) < M := lt_add_of_pos_right _ one_pos
    have h₁ := hA.eventually (Icc_mem_nhds (dl.trans_le (min_le_left _ _))
      ((le_max_left _ _).trans_lt ul))
    have h₂ := hB.eventually (Icc_mem_nhds (dl.trans_le (min_le_right _ _))
      ((le_max_right _ _).trans_lt ul))
    obtain ⟨j,hh,hj⟩ := ((hτ.tendsto_atTop.eventually (he d M hd)).and (h₁.and h₂)).exists
    exact hh hj
  right
  intro k hk
  have hC : Tendsto (fun j ↦ cell N k (a (τ j)) (b (τ j))) atTop
      (𝓝 (cell N k (p*s) ((1-p)*s))) :=
    (fixed_cell_continuous N k (mul_nonneg hp.1 hs)
      (mul_nonneg (sub_nonneg.mpr hp.2) hs) (by nlinarith only [hSp])).tendsto.comp
        (hA.prodMk_nhds hB)
  have heq : cell N k (p*s) ((1-p)*s) = (if k = 0 then 1-p else if k = N then p else 0) := by
    rcases hpair with rfl | rfl
    · by_cases h : k = 0
      · subst k
        simp [cell_zero,(rising_pos N hSp).ne']
      · simp [cell, h, rising_zero_of_pos (Nat.pos_of_ne_zero h)]
    · by_cases h : k = N
      · subst k
        simp [cell,show rising 0 0 = 1 by simp [rising],(rising_pos N hSp).ne',hN.ne']
      · have hh : 0 < N-k := Nat.sub_pos_of_lt (lt_of_le_of_ne hk h)
        simp [cell,h, rising_zero_of_pos hh]

  rw [heq] at hC
  exact hC

/-- On a bounded-size escaping sequence, some fixed size has a
subsequence approaching a binomial or endpoint law. The binomial and
endpoint cases include both atoms. -/
theorem bounded_size_escape {N : ℕ → ℕ} {a b : ℕ → ℝ} {K : ℕ}
    (hN : ∀ j, N j ≤ K) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (he : ∀ d M : ℝ, 0 < d → ∀ᶠ j in atTop,
      ¬ (a j ∈ Icc d M ∧ b j ∈ Icc d M)) :
    ∃ m ≤ K, ∃ φ : ℕ → ℕ, StrictMono φ ∧ (∀ᶠ j in atTop, N (φ j) = m) ∧
      ∃ p ∈ Icc (0 : ℝ) 1,
      let P := fun j k ↦ ((N (φ j)).choose k : ℝ) *
        ((∏ i ∈ Finset.range k, (a (φ j)+(i : ℝ))) *
         (∏ i ∈ Finset.range (N (φ j)-k), (b (φ j)+(i : ℝ)))) /
          (∏ i ∈ Finset.range (N (φ j)), (a (φ j)+b (φ j)+(i : ℝ)))
      ((∀ k ≤ m, Tendsto (fun j ↦ P j k) atTop
        (𝓝 ((m.choose k : ℝ)*p^k*(1-p)^(m-k)))) ∨
      (∀ k ≤ m, Tendsto (fun j ↦ P j k) atTop
        (𝓝 (if k = 0 then 1-p else if k = m then p else 0)))) := by
  obtain ⟨m,hm,φ,hφ,hlim⟩ := (finite_Iic K).isCompact.tendsto_subseq hN
  have heq : ∀ᶠ j in atTop, N (φ j) = m := by
    simpa using hlim.eventually ((isOpen_discrete {m}).mem_nhds (by simp : m ∈ {m}))
  by_cases hm0 : m = 0
  · subst m
    refine ⟨0,hm,φ,hφ,heq,0,⟨le_rfl,zero_le_one⟩,Or.inl (fun k hk ↦ ?_)⟩
    have hk' : k = 0 := Nat.eq_zero_of_le_zero hk
    subst k
    apply tendsto_const_nhds.congr'
    filter_upwards [heq] with j hj
    simp [hj,cell,rising]
  obtain ⟨ψ,hψ,p,hp,H⟩ := bounded_shape_escape (Nat.pos_of_ne_zero hm0)
    (fun j ↦ ha (φ j)) (fun j ↦ hb (φ j))
    (fun d M hd ↦ hφ.tendsto_atTop.eventually (he d M hd))
  let τ := φ ∘ ψ
  have heq' := hψ.tendsto_atTop.eventually heq
  refine ⟨m,hm,τ,hφ.comp hψ,heq',p,hp,?_⟩
  rcases H with H | H
  · left
    intro k hk
    apply (H k hk).congr'
    filter_upwards [heq'] with j hj
    simp [τ,Function.comp_def,hj,cell,rising]
  · right
    intro k hk
    apply (H k hk).congr'
    filter_upwards [heq'] with j hj
    simp [τ,Function.comp_def,hj,cell,rising]

/-- The bounded-size boundary, the two proper growing-size limits on
positive-count data, and the all-zero maximizing branch in one statement. -/
theorem all_free_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let P := fun (m : ℕ) (a b : ℝ) (k : ℕ) ↦
      (m.choose k : ℝ) * ((∏ j ∈ Finset.range k, (a+(j : ℝ))) *
        (∏ j ∈ Finset.range (m-k), (b+(j : ℝ)))) /
          (∏ j ∈ Finset.range m, (a+b+(j : ℝ)))
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    ((∀ i, x i = 0) → IsLUB (L '' D) 0 ∧
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
      ∀ a > 0, ∀ k, Tendsto (fun N : ℕ ↦ P N a (((N : ℝ)+1)^2) k) atTop
        (𝓝 (if k = 0 then 1 else 0))) ∧
    (∀ (N : ℕ → ℕ) (a b : ℕ → ℝ) (K : ℕ),
      (∀ j, N j ≤ K) → (∀ j, 0 < a j) → (∀ j, 0 < b j) →
      (∀ d M : ℝ, 0 < d → ∀ᶠ j in atTop,
        ¬ (a j ∈ Icc d M ∧ b j ∈ Icc d M)) →
      ∃ m ≤ K, ∃ φ : ℕ → ℕ, StrictMono φ ∧ (∀ᶠ j in atTop, N (φ j) = m) ∧
        ∃ p ∈ Icc (0 : ℝ) 1,
        ((∀ k ≤ m, Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop
          (𝓝 ((m.choose k : ℝ)*p^k*(1-p)^(m-k)))) ∨
        (∀ k ≤ m, Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop
          (𝓝 (if k = 0 then 1-p else if k = m then p else 0))))) ∧
    (∀ (N : ℕ → ℕ) (a b : ℕ → ℝ),
      Tendsto N atTop atTop → (∀ j, 0 < a j) → (∀ j, 0 < b j) →
      ∀ m : ℕ, 0 < m → ∀ e : ℝ, 0 < e →
      (∀ᶠ j in atTop, e ≤ P (N j) (a j) (b j) m) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ A > 0, ∃ p ∈ Ioo (0 : ℝ) 1,
          let Q := fun k : ℕ ↦ p^A*((∏ i ∈ Finset.range k, (A+(i : ℝ)))/k.factorial)*(1-p)^k
          HasSum Q 1 ∧ ∀ k,
            Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop (𝓝 (Q k))) ∨
        (∃ ell > 0,
          let Q := fun k : ℕ ↦ exp (-ell)*ell^k/k.factorial
          HasSum Q 1 ∧ ∀ k,
            Tendsto (fun j ↦ P (N (φ j)) (a (φ j)) (b (φ j)) k) atTop (𝓝 (Q k))))) := by
  intro P D L
  refine ⟨?_,?_,?_⟩
  · intro hz
    have H := D7BBinom.all_zero_growing_escape hn x hz one_pos
    refine ⟨H.1,H.2.1,?_⟩
    intro a ha k
    let b (N : ℕ) := ((N : ℝ)+1)^2
    have hb (N : ℕ) : 0 < b N := by dsimp [b]; positivity
    have hI : Tendsto (fun N : ℕ ↦ ((N : ℝ)+1)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop)
    have hR : Tendsto (fun N : ℕ ↦ (N : ℝ)/(b N+(N : ℝ))) atTop (𝓝 0) := by
      apply squeeze_zero (fun N ↦ div_nonneg (Nat.cast_nonneg _) (by positivity)) _ hI
      intro N
      rw [← one_div]
      apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
      dsimp [b]
      nlinarith only [Nat.cast_nonneg (α := ℝ) N]
    have hB : Tendsto (fun N ↦ b N/(b N+(N : ℝ))) atTop (𝓝 1) := by
      have H := (tendsto_const_nhds (x := (1 : ℝ))).sub hR
      rw [sub_zero] at H
      apply H.congr
      intro N
      change 1-(N : ℝ)/(b N+(N : ℝ)) = _
      field_simp [(show 0 < b N+(N : ℝ) by positivity).ne']
      ring
    have H := held_alpha_growing_trace ha ⟨zero_le_one,le_rfl⟩
      (Eventually.of_forall hb) tendsto_id hB k
    cases k with
    | zero => simpa [P,b] using H
    | succ k => simpa [P,b,zero_pow (Nat.succ_ne_zero k)] using H
  · intro N a b K hN ha hb he
    exact bounded_size_escape hN ha hb he
  · intro N a b hN ha hb m hm e he h
    obtain ⟨φ,hφ,H⟩ := positive_growing_subsequence hN ha hb hm he h
    dsimp only at H
    rcases H with ⟨A,hA,p,hp,H⟩ | ⟨ell,hell,H⟩
    · exact ⟨φ,hφ,Or.inl ⟨A,hA,p,hp,growing_nb_normalized hA hp,H⟩⟩
    · exact ⟨φ,hφ,Or.inr ⟨ell,hell,ProbabilityTheory.hasSum_one_poissonMeasure ⟨ell,hell.le⟩,H⟩⟩

end UnivariateML.D8BBinomAlpha
end
