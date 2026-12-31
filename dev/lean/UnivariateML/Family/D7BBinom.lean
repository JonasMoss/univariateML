module

public import UnivariateML.Family.Base8bBBinom

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-binomial attainment and maximizing sets

## Deviations

The unrestricted comparison covers the saturated branches and the
underdispersed finite size prefix. The equidispersed and overdispersed
criteria are in `AlgebraicBBinomHeights.all_free_criterion`, the finite size
cutoffs in `AE17BBinomFree.finite_comparison`, and the exclusion of
Poisson-height equality is `AlgebraicBBinomHeights.held_size_ne_poisson`. The
cutoffs at and above equidispersion are existential.
-/

@[expose] public section

open Set Filter Real
open scoped Topology BigOperators

namespace UnivariateML.D7BBinom

open BetaBinomial Base8bBBinom

/-- Complete compatible held-size attainment criterion, with the maximizing
sets on the unidentifiable zero-size and mixed binary branches. -/
theorem held_size_criterion {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    ((∃ q ∈ domain, IsMaxOn L domain q) ↔
      m = 0 ∨ (m = 1 ∧ (∃ i, x i = 0) ∧ ∃ i, x i = 1) ∨
        (2 ≤ m ∧ (∃ i, 0 < x i ∧ x i < m) ∧
          (m : ℝ) * proportion m x * (1 - proportion m x) < variance x)) ∧
    (m = 0 → ∀ q ∈ domain, IsMaxOn L domain q) ∧
    (m = 1 → (∃ i, x i = 0) → (∃ i, x i = 1) →
      ∀ q ∈ domain, IsMaxOn L domain q ↔ q.1 / (q.1 + q.2) = proportion m x) := by
  dsimp only
  refine ⟨Base8bBBinom.held_size_criterion hn x hx, ?_, ?_⟩
  · rintro rfl q _ r _
    have hz (i : Fin n) : x i = 0 := Nat.eq_zero_of_le_zero (hx i)
    simp [logLik, risingLog, hz]
  · rintro rfl h0 h1 q hq
    have H := (mixed_binary_maximizers hn x hx h0 h1).1 (1,q.1,q.2) ⟨hx,hq⟩
    simp only [true_and] at H
    refine ⟨fun h ↦ H.mp ?_, fun h r hr ↦ (H.mpr h) (a := (1,r.1,r.2)) (show (1,r.1,r.2) ∈
      {q : ℕ × ℝ × ℝ | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain} from ⟨hx,hr⟩)⟩
    have hR := (mixed_binary_maximizers hn x hx h0 h1).2 1 one_pos
    obtain ⟨b,⟨hb,hm⟩,_⟩ := hR
    intro z hz
    exact (hm hz).trans (h (a := (1,b)) ⟨one_pos,hb.2.2⟩)

/-- The excluded held-size suprema, including constant data at size one. -/
theorem held_size_failure {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    let Excluded := fun v ↦ IsLUB (L '' domain) v ∧ ∀ q ∈ domain, L q < v
    ((∃ i, 0 < x i ∧ x i < m) →
      variance x ≤ (m : ℝ) * proportion m x * (1 - proportion m x) →
      Excluded (binomialLogLik m x (proportion m x)) ∧
      Tendsto (fun s : ℝ ↦ logLik m x (proportion m x / s)
        ((1 - proportion m x) / s)) (𝓝[>] 0) (𝓝 (binomialLogLik m x (proportion m x)))) ∧
    (0 < m → (∀ i, x i = 0) → Excluded 0) ∧
    (0 < m → (∀ i, x i = m) → Excluded 0) ∧
    (2 ≤ m → (∀ i, x i = 0 ∨ x i = m) → (∃ i, x i = 0) → (∃ i, x i = m) →
      let y : Fin n → ℕ := fun i ↦ if x i = 0 then 0 else 1
      let p := proportion 1 y
      let B := binomialLogLik 1 y p
      Excluded B ∧
        Tendsto (fun s : ℝ ↦ logLik m x (p*s) ((1-p)*s)) (𝓝[>] 0) (𝓝 B)) ∧
    (m = 0 → ∀ q ∈ domain, L q = 0 ∧ IsMaxOn L domain q) ∧
    (m = 1 → ((¬ ∃ q ∈ domain, IsMaxOn L domain q) ↔
      (∀ i, x i = 0) ∨ (∀ i, x i = 1))) := by
  intro L Excluded
  have excluded_zero (he : sSup (L '' domain) = 0) (hlt : ∀ q ∈ domain, L q < 0) :
      Excluded 0 := by
    refine ⟨?_, hlt⟩
    rw [← he]
    exact isLUB_csSup ⟨_, ⟨(1,1), ⟨one_pos,one_pos⟩, rfl⟩⟩
      ⟨0, by rintro _ ⟨q,hq,rfl⟩; exact (hlt q hq).le⟩
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro hi
    have hm : 2 ≤ m := by obtain ⟨i,h₁,h₂⟩ := hi; omega
    exact (Base8bBBinom.held_size_failure hm hn x hx).1 hi
  · intro hm hz
    exact excluded_zero (allZero_sup hm hn hz).1 (allZero_sup hm hn hz).2
  · intro hm hz
    exact excluded_zero (allSize_sup hm hn hz).1 (allSize_sup hm hn hz).2
  · intro hm
    exact (Base8bBBinom.held_size_failure hm hn x hx).2.2.2

  · rintro rfl q hq
    have hz (i : Fin n) : x i = 0 := Nat.eq_zero_of_le_zero (hx i)
    refine ⟨by simp [L,logLik,risingLog,hz],?_⟩
    intro r hr
    simp [L,logLik,risingLog,hz]
  · rintro rfl
    have H := (held_size_criterion hn x hx).1
    rw [show (∃ q ∈ domain, IsMaxOn L domain q) ↔
      (∃ i, x i = 0) ∧ (∃ i, x i = 1) from by
        simpa [L] using H]
    rw [not_and_or]
    push Not
    have h01 (i : Fin n) : x i = 0 ∨ x i = 1 := by have := hx i; omega
    constructor
    · rintro (h | h)
      · exact Or.inr fun i ↦ (h01 i).resolve_left (h i)
      · exact Or.inl fun i ↦ (h01 i).resolve_right (h i)
    · rintro (h | h)
      · exact Or.inr fun i ↦ by simp [h i]
      · exact Or.inl fun i ↦ by simp [h i]

/-- Exact unrestricted-size criterion for constants, mixed binary data,
mixed endpoints, and underdispersed samples with an interior count at
their smallest compatible size. The remaining dispersion cases are in
`AlgebraicBBinomHeights.all_free_criterion`. -/
theorem all_free_criterion_branches {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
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
        sSup (BinomialSize.profile x '' BinomialSize.feasible x) ≤ L q)) := by
  intro D L Attains
  refine ⟨?_, ?_, ?_, fun M hM hi hv ↦ underdispersed_global_criterion hn x hM hi hv⟩
  · intro c hx
    have H := (all_free_constant hn x hx).2
    refine ⟨⟨?_,?_⟩,H⟩
    · rintro ⟨q,hq,hm⟩
      have he := (H q hq).mp hm
      exact Nat.eq_zero_of_le_zero (by simpa [he,hx] using hq.1 ⟨0,hn⟩)
    · rintro rfl
      have hq : (0,1,1) ∈ D := ⟨fun i ↦ (hx i).le,one_pos,one_pos⟩
      exact ⟨_,hq,(H _ hq).mpr rfl⟩
  · intro hx h0 h1
    have H := mixed_binary_maximizers hn x hx h0 h1
    obtain ⟨b,⟨hb,hm⟩,_⟩ := H.2 1 one_pos
    exact ⟨⟨_,hb,hm⟩,H.1⟩
  · intro M hM hx h0 h1
    have H := all_free_mixed_endpoint_failure hn hM x hx h0 h1
    rintro ⟨q,hq,hm⟩
    exact (not_le_of_gt (H.2.1 q hq)) (H.1.2
      (by rintro _ ⟨r,hr,rfl⟩; exact hm hr))

/-- For underdispersed samples outside the saturated branches, every
unrestricted maximum is recovered by comparison over the finite size
prefix, with equality to the best binomial height allowed. -/
theorem underdispersed_maximizers {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : variance x < mean x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let cutoff := mean x ^ 2 / (mean x - variance x)
    let B := sSup (BinomialSize.profile x '' BinomialSize.feasible x)
    let C : Set (ℕ × ℝ × ℝ) := {q ∈ D | (q.1 : ℝ) < cutoff}
    ∀ q ∈ D, IsMaxOn L D q ↔ q ∈ C ∧ B ≤ L q ∧ IsMaxOn L C q := by
  intro D L cutoff B C
  have hb := underdispersed_global_criterion hn x hM hi hv
  have inside {q : ℕ × ℝ × ℝ} (hq : q ∈ D) (hm : IsMaxOn L D q) : q ∈ C := by
    obtain ⟨i,hxi⟩ := hM
    obtain ⟨j,hj,hjM⟩ := hi
    have hsize : M ≤ q.1 := by simpa [hxi] using hq.1 i
    have h₂ : 2 ≤ q.1 := by omega
    have hlocal : IsMaxOn (fun s : ℝ × ℝ ↦ logLik q.1 x s.1 s.2) domain q.2 :=
      fun s hs ↦ hm (show (q.1,s) ∈ D from ⟨hq.1,hs⟩)
    exact ⟨hq,(underdispersed_attained_size_prefix h₂ hn x hq.1
      ⟨j,hj,hjM.trans_le hsize⟩ hv).mp ⟨q.2,hq.2,hlocal⟩⟩
  intro q hq
  constructor
  · intro hm
    obtain ⟨r,hr,_,hB⟩ := hb.mp ⟨q,hq,hm⟩
    exact ⟨inside hq hm,hB.trans (hm hr),fun r hr ↦ hm hr.1⟩
  · rintro ⟨hc,hB,hm⟩
    obtain ⟨r,hr,hrmax⟩ := hb.mpr ⟨q,hq,hc.2,hB⟩
    exact fun s hs ↦ (hrmax hs).trans (hm (inside hr hrmax))

/-- With alpha held positive, the all-zero ray and the mixed binary
singleton are the complete maximizing sets on those branches. -/
theorem held_alpha_elementary_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ((∀ i, x i = 0) → ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    (∀ c > 0, (∀ i, x i = c) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 1 ∧ a/(a+q.2) = proportion 1 x) ∧
      ∃! q, q ∈ D ∧ IsMaxOn L D q) := by
  intro D L
  let E : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
  let F := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
  have restrict {q : ℕ × ℝ} (h : IsMaxOn F E (q.1,a,q.2)) : IsMaxOn L D q :=
    fun r hr ↦ h (a := (r.1,a,r.2)) (show (r.1,a,r.2) ∈ E from ⟨hr.1,ha,hr.2⟩)
  have extend {q s : ℕ × ℝ} (hs : s ∈ D) (hm : IsMaxOn F E (s.1,a,s.2))
      (h : IsMaxOn L D q) : IsMaxOn F E (q.1,a,q.2) :=
    fun r hr ↦ (hm hr).trans (h hs)
  refine ⟨?_,?_,?_⟩
  · intro hx q hq
    have H := (all_free_constant hn x hx).2
    have hs : (0,1) ∈ D := ⟨fun i ↦ (hx i).le,one_pos⟩
    have hsm := (H (0,a,1) ⟨hs.1,ha,hs.2⟩).mpr rfl
    have hEq := H (q.1,a,q.2) ⟨hq.1,ha,hq.2⟩
    exact ⟨fun h ↦ hEq.mp (extend hs hsm h),fun h ↦ restrict (hEq.mpr h)⟩
  · intro c hc hx
    have H := (Base8bBBinom.held_alpha_criterion hn x ha).1
    rintro ⟨q,hq,hm⟩
    rcases H.mp ⟨q,hq,hm⟩ with hz | hnc
    · exact hc.ne' ((hx ⟨0,hn⟩).symm.trans (hz ⟨0,hn⟩))
    · exact hnc.1 c hx
  · intro hx h0 h1
    have H := mixed_binary_maximizers hn x hx h0 h1
    obtain ⟨b,⟨hb,hm⟩,huniq⟩ := H.2 a ha
    have hs : (1,b) ∈ D := ⟨hb.1,hb.2.2⟩
    refine ⟨fun q hq ↦ ?_,⟨(1,b),⟨hs,restrict hm⟩,?_⟩⟩
    · have hEq := H.1 (q.1,a,q.2) ⟨hq.1,ha,hq.2⟩
      exact ⟨fun h ↦ hEq.mp (extend hs hm h),fun h ↦ restrict (hEq.mpr h)⟩
    · rintro ⟨m,t⟩ ⟨hq,hqmax⟩
      have hl := extend hs hm hqmax
      have he := (H.1 (m,a,t) ⟨hq.1,ha,hq.2⟩).mp hl
      have hmt : m = 1 := he.1
      subst m
      exact Prod.ext rfl (huniq t ⟨⟨hq.1,ha,hq.2⟩,hl⟩)

/-- All-zero data attain at size zero and also approach the same
height along a growing-size path with the lower atom. -/
theorem all_zero_growing_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hz : ∀ i, x i = 0) {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    IsLUB (L '' D) 0 ∧
      (∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
      Tendsto (fun N : ℕ ↦ exp (L (N,a,((N : ℝ)+1)^2))) atTop (𝓝 1) := by
  intro D L
  have H := all_free_constant hn x hz
  let b (N : ℕ) : ℝ := ((N : ℝ)+1)^2
  have hbp (N : ℕ) : 0 < b N := by dsimp [b]; positivity
  have ht : Tendsto (fun N : ℕ ↦ b N/(N : ℝ)) atTop atTop := by
    apply tendsto_atTop_mono' atTop ?_ tendsto_natCast_atTop_atTop
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with N hN
    apply (le_div_iff₀ (Nat.cast_pos.mpr hN)).mpr
    dsimp [b]
    nlinarith [Nat.cast_nonneg (α := ℝ) N]
  have hb : (Tendsto (fun N : ℕ ↦ exp (logLik N x a (b N))) atTop (𝓝 1)) ↔
      Tendsto (fun N : ℕ ↦ b N/(N : ℝ)) atTop atTop :=
    ((Base8bBBinom.held_alpha_failure hn x ha).2.2 hz).2.2 hbp tendsto_id
  exact ⟨H.1,H.2,hb.mpr ht⟩

/-- The Poisson log height at the empirical mean bounds every upper
bound on finite beta-binomial log heights from below. -/
theorem poisson_height_le_upper_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hμ : 0 < mean x) {C : ℝ}
    (hC : ∀ (N : ℕ), (∀ i, x i ≤ N) → ∀ a > 0, ∀ b > 0, logLik N x a b ≤ C) :
    BinomialSize.poissonLogLik x ≤ C := by
  apply le_of_tendsto (BinomialSize.profile_tendsto_poisson x hn)
  filter_upwards [eventually_gt_atTop (Finset.univ.sup x)] with N hN
  have hfit (i : Fin n) : x i < N :=
    (Finset.le_sup (f := x) (Finset.mem_univ i)).trans_lt hN
  have hpos : 0 < N := Nat.zero_le _ |>.trans_lt hN
  have hp : 0 < proportion N x := div_pos hμ (Nat.cast_pos.mpr hpos)
  have hsum : (∑ i, (x i : ℝ)) < ∑ _i : Fin n, (N : ℝ) :=
    Finset.sum_lt_sum (fun i _ ↦ (Nat.cast_lt.mpr (hfit i)).le)
      ⟨⟨0,hn⟩,Finset.mem_univ _,Nat.cast_lt.mpr (hfit ⟨0,hn⟩)⟩
  have hmN : mean x < N := by
    unfold mean countSum
    apply (div_lt_iff₀ (Nat.cast_pos.mpr hn)).mpr
    simpa [mul_comm] using hsum
  have hp' : proportion N x < 1 := (div_lt_one (Nat.cast_pos.mpr hpos)).mpr hmN
  have hprof : BinomialSize.profile x N = binomialLogLik N x (proportion N x) := by
    rw [BinomialSize.profile_eq_binomial_logLik x hn hμ hpos (fun i ↦ (hfit i).le)]
    unfold binomialLogLik
    apply Finset.sum_congr rfl
    intro i _
    rw [Nat.cast_sub (hfit i).le]
    rfl
  rw [hprof]
  apply le_of_tendsto (logLik_tendsto (fun i ↦ (hfit i).le) hp hp')
  filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with s hs
  exact hC N (fun i ↦ (hfit i).le) _ (div_pos hp hs)
    _ (div_pos (sub_pos.mpr hp') hs)

end UnivariateML.D7BBinom
end
