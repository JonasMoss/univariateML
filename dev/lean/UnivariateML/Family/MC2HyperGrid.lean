module

public import UnivariateML.Family.D6Hypergeometric
public import UnivariateML.Family.D6HyperPoisson
public import UnivariateML.Family.MC2HyperExpansion
public import UnivariateML.Family.Base7bHyperResidue

import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

@[expose] public section

open Set Filter Real UnivariateML.Hypergeometric
open scoped Topology

namespace UnivariateML.MC2HyperGrid

private theorem binomial_face_max {h k : ℕ} (x : Fin h → ℕ) (hx : ∀ i, x i ≤ k)
    (hS : 0 < ∑ i, (x i : ℝ)) (hT : 0 < ∑ i, ((k : ℝ) - x i)) :
    let p : ℝ := (∑ i, (x i : ℝ)) / ((∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i))
    p ∈ Icc 0 1 ∧
      IsMaxOn (fun t ↦ ∏ i, Discrete4Hyper.binomialFace k (x i) t) (Icc 0 1) p := by
  intro p
  let S := ∑ i, x i
  let T := ∑ i, (k - x i)
  have hSr : (S : ℝ) = ∑ i, (x i : ℝ) := by simp [S]
  have hTr : (T : ℝ) = ∑ i, ((k : ℝ) - x i) := by
    simp only [T, Nat.cast_sum]
    exact Finset.sum_congr rfl fun i _ ↦ Nat.cast_sub (hx i)
  have hSp : 0 < (S : ℝ) := hSr ▸ hS
  have hTp : 0 < (T : ℝ) := hTr ▸ hT
  have hp : p = (S : ℝ) / (S + T) := by simp [p, hSr, hTr]
  have hpos : 0 < (S : ℝ) + T := add_pos hSp hTp
  have hpI : p ∈ Icc 0 1 := by
    rw [hp]
    exact ⟨div_nonneg hSp.le hpos.le, (div_le_one hpos).mpr (by linarith)⟩
  let C := ∏ i, (k.choose (x i) : ℝ)
  have hEq (t : ℝ) (ht : t ∈ Icc 0 1) :
      (∏ i, Discrete4Hyper.binomialFace k (x i) t) =
        C * Discrete.Binomial.likelihood (S : ℝ) (T : ℝ) t := by
    simp only [Discrete4Hyper.binomialFace, Finset.prod_mul_distrib, Finset.prod_pow_eq_pow_sum]
    have H : t ^ S * (1 - t) ^ T = Discrete.Binomial.likelihood (S : ℝ) (T : ℝ) t := by
      have hsn : S ≠ 0 := by exact_mod_cast hSp.ne'
      have htn : T ≠ 0 := by exact_mod_cast hTp.ne'
      by_cases he : t = 0
      · simp [he, hsn, Discrete.Binomial.likelihood, hSp.ne']
      by_cases he' : t = 1
      · simp [he', htn, Discrete.Binomial.likelihood, hTp.ne']
      have ha : 0 < t := ht.1.lt_of_ne (Ne.symm he)
      have hb : 0 < 1 - t := sub_pos.mpr (ht.2.lt_of_ne he')
      rw [Discrete.Binomial.likelihood, ite_eq_right (by simp [he, he']), exp_add,
        ← log_pow, ← log_pow, exp_log (pow_pos ha _), exp_log (pow_pos hb _)]
    rw [← H]
    dsimp [C, S, T]
    ring
  refine ⟨hpI, fun t ht ↦ ?_⟩
  change (∏ i, Discrete4Hyper.binomialFace k (x i) t) ≤ ∏ i, Discrete4Hyper.binomialFace k (x i) p
  rw [hEq t ht, hEq p hpI]
  have hm := ((Discrete.Binomial.fixed_size_mle hSp.le hTp.le hpos p hpI).mpr hp) ht
  exact mul_le_mul_of_nonneg_left hm (by dsimp [C]; positivity)

private theorem likelihood_le_one {K N k : ℕ} {x : Fin h → ℕ}
    (hx : ∀ i, Compatible K N k (x i)) : likelihood K N k x ≤ 1 := by
  unfold likelihood
  refine Finset.prod_le_one₀ (fun i _ ↦ ?_) (fun i _ ↦ ?_)
  · rw [mass_choose (hx i)]
    positivity
  · have hc := hx i
    rw [mass_choose hc, div_le_iff₀ (Nat.cast_pos.mpr (Nat.choose_pos hc.2.1)), one_mul]
    have hm : (x i, k-x i) ∈ Finset.antidiagonal k := by
      rw [Finset.mem_antidiagonal, Nat.add_sub_of_le hc.2.2.2.1]
    have he : K + (N-K) = N := Nat.add_sub_of_le hc.1
    exact_mod_cast (show K.choose (x i) * (N-K).choose (k-x i) ≤ N.choose k from by
      conv_rhs => rw [← he, Nat.add_choose_eq]
      exact Finset.single_le_sum
        (f := fun ij : ℕ × ℕ ↦ K.choose ij.1 * (N-K).choose ij.2)
        (fun _ _ ↦ Nat.zero_le _) hm)

private theorem fixed_face_lt_poisson {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hμ : 0 < BinomialSize.mean x) (hv : BinomialSize.mean x ≤ BinomialSize.variance x)
    {d : ℕ} (hd : d ∈ BinomialSize.feasible x) {p : ℝ} (hp : p ∈ Icc 0 1) :
    (∏ i, Discrete4Hyper.binomialFace d (x i) p) <
      ∏ i, BinomialSize.mean x ^ x i / (x i).factorial * exp (-BinomialSize.mean x) := by
  let μ := BinomialSize.mean x
  have hf := BinomialSize.profile_lt_poisson_of_overdispersion x hh hμ hv hd
  have hface : exp (BinomialSize.profile x d) =
      ∏ i, Discrete4Hyper.binomialFace d (x i) (μ / d) :=
    BinomialSize.exp_profile_eq_sampleLikelihood x hh hμ hd
  have hpoisson : exp (BinomialSize.poissonLogLik x) =
      ∏ i, μ ^ x i / (x i).factorial * exp (-μ) := by
    unfold BinomialSize.poissonLogLik
    rw [exp_sum]
    apply Finset.prod_congr rfl
    intro i _
    change exp ((x i : ℝ) * log μ - log ((x i).factorial : ℝ) - μ) = _
    rw [exp_sub, exp_sub, exp_nat_mul, exp_log hμ,
      exp_log (by positivity : 0 < ((x i).factorial : ℝ)), exp_neg, div_eq_mul_inv]
  rw [← hpoisson]
  apply lt_of_le_of_lt _ (exp_lt_exp.mpr hf)
  rw [hface]
  have hs : 0 < ∑ i, (x i : ℝ) := by
    have H : 0 < (∑ i, (x i : ℝ)) / h := hμ
    exact (div_pos_iff.mp H).resolve_right (fun H ↦ (Nat.cast_nonneg h).not_gt H.2) |>.1
  have ht : 0 < ∑ i, ((d : ℝ) - x i) := by
    have hv' : μ < d := by
      have hb := Discrete.avg_le x hd
      apply lt_of_le_of_ne hb
      intro he
      have hmean : (∑ i, (x i : ℝ)) = (h : ℝ) * d := by
        have H : (∑ i, (x i : ℝ)) / h = d := he
        exact ((div_eq_iff (by positivity : (h : ℝ) ≠ 0)).mp H).trans (mul_comm _ _)
      have hzero : ∑ i, ((d : ℝ) - x i) = 0 := by
        rw [Finset.sum_sub_distrib]
        simp [nsmul_eq_mul, hmean]
      have hconst (i : Fin h) : x i = d := by
        have H : (d : ℝ) - x i ≤ 0 := hzero ▸ Finset.single_le_sum
          (f := fun j ↦ (d : ℝ) - x j)
          (fun j _ ↦ sub_nonneg.mpr (by exact_mod_cast hd j)) (Finset.mem_univ i)
        have Hi : (x i : ℝ) = d := by linarith [show (x i : ℝ) ≤ d by exact_mod_cast hd i]
        exact_mod_cast Hi
      have hvar : BinomialSize.variance x = 0 := by
        simp [BinomialSize.variance, show BinomialSize.mean x = d from he, hconst]
      linarith
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
      sub_pos]
    exact (div_lt_iff₀ (by positivity : (0 : ℝ) < h)).mp hv' |>.trans_eq (mul_comm _ _)
  have hden : (∑ i, (x i : ℝ)) + ∑ i, ((d : ℝ)-x i) = (h : ℝ) * d := by
    simp [Finset.sum_sub_distrib, nsmul_eq_mul]
  have H := (binomial_face_max x hd hs ht).2 hp
  change (∏ i, Discrete4Hyper.binomialFace d (x i) p) ≤ _ at H
  rw [hden, ← div_div] at H
  exact H

/-- At or above Poisson dispersion, bounded-design urns below any
fixed design cutoff eventually fall strictly below the Poisson height. -/
theorem bounded_design_loses_to_poisson {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hμ : 0 < BinomialSize.mean x) (hv : BinomialSize.mean x ≤ BinomialSize.variance x)
    (S : ℕ) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    ∃ C : ℕ, ∀ K N k : ℕ, C ≤ N → min K k < S →
      (∀ i, Compatible K N k (x i)) → likelihood K N k x < P := by
  classical
  intro μ P
  have hP : 0 < P := by dsimp [P]; positivity
  by_contra! H
  choose K N k hN hs hc hL using H
  have hNtop : Tendsto N atTop atTop :=
    tendsto_atTop_mono (fun t ↦ hN t) tendsto_id
  have hI t : likelihood (K t) (N t) (k t) x ∈ Icc P 1 :=
    ⟨hL t, likelihood_le_one (hc t)⟩
  obtain ⟨L, hLi, f, hf, hlim⟩ := isCompact_Icc.tendsto_subseq hI
  have hpos : 0 < L := hP.trans_le hLi.1
  have hcases := Base7bHyper.positive_population_escape hh x
    (K ∘ f) (N ∘ f) (k ∘ f) (fun t i ↦ hc (f t) i)
    (hNtop.comp hf.tendsto_atTop) hpos hlim
  rcases hcases with ⟨d, hd, p, hp, g, hg, hside, hval, _⟩ |
    ⟨r, hr, g, hg, hK, hk, hrate, hR, hval, hconstant⟩
  · exact (fixed_face_lt_poisson hh x hμ hv hd hp).not_ge (hval ▸ hLi.1)
  · obtain ⟨j, hKj, hkj⟩ :=
      ((tendsto_atTop.mp hK S).and (tendsto_atTop.mp hk S)).exists
    exact (hs (f (g j))).not_ge (le_min hKj hkj)

private theorem poisson_reachable {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    ∀ B : ℝ, (∀ K N k, (∀ i, Compatible K N k (x i)) → likelihood K N k x ≤ B) →
      P ≤ B := by
  intro μ P B hB
  let A := ∑ i, x i
  let M := Finset.univ.sup x
  let U (t : ℕ) := t + M + 2
  let K (t : ℕ) := A * U t
  let N (t : ℕ) := h * A * (U t)^2
  have hK : Tendsto K atTop atTop := tendsto_atTop_mono (fun t ↦ by
    have H : U t ≤ K t := by
      simpa [K, A] using Nat.mul_le_mul_right (U t) hX
    exact (show t ≤ U t by dsimp [U]; omega).trans H) tendsto_id
  have hcompat (t : ℕ) (i : Fin h) : Compatible (K t) (N t) (K t) (x i) := by
    have hUK : U t ≤ K t := by
      simpa [K] using Nat.mul_le_mul_right (U t) hX
    have hKN : K t + K t ≤ N t := by
      change A * U t + A * U t ≤ h * A * (U t)^2
      have htwo : 2 ≤ h * U t := by
        exact (show 2 ≤ U t by dsimp [U]; omega).trans
          (by simpa using Nat.mul_le_mul_right (U t) hh)
      have H := Nat.mul_le_mul_right (A * U t) htwo
      nlinarith only [H]
    have H : x i ≤ M := Finset.le_sup (Finset.mem_univ i)
    exact ⟨by omega, by omega, by dsimp [U] at hUK; omega,
      by dsimp [U] at hUK; omega, by omega⟩
  have hrate : (fun t ↦ (K t : ℝ) * K t / N t) = fun _ ↦ μ := by
    funext t
    have hA : (A : ℝ) ≠ 0 := by exact_mod_cast hX.ne'
    have hH : (h : ℝ) ≠ 0 := by exact_mod_cast hh.ne'
    have hU : (U t : ℝ) ≠ 0 := by
      exact_mod_cast (show U t ≠ 0 by dsimp [U]; omega)
    have hμ : μ = (A : ℝ) / h := by simp [μ, A, BinomialSize.mean]
    rw [hμ]
    push_cast [K, N]
    field_simp
    <;> ring
  have hlim := Base7bHyper.joint_poisson_limit x K N K hK hK
    (Eventually.of_forall hcompat) (hrate.symm ▸ tendsto_const_nhds)
  exact le_of_tendsto' hlim fun t ↦ hB _ _ _ (hcompat t)

/-- In the Poisson branch all winners lie on a bounded population grid. -/
theorem poisson_grid {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hv : BinomialSize.mean x ≤ BinomialSize.variance x) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    ∃ C : ℕ,
      let G := {p ∈ D | p.2.1 < C}
      G.Finite ∧
      {p ∈ D | IsMaxOn L D p} =
        {p ∈ G | P < L p ∧ IsMaxOn L G p} := by
  intro μ P D L
  obtain ⟨S, hS⟩ := MC2HyperExpansion.poisson_corner_cutoff hh x hX hv
  have hμ : 0 < μ := div_pos (by exact_mod_cast hX) (by exact_mod_cast hh)
  obtain ⟨C, hC⟩ := bounded_design_loses_to_poisson hh x hμ hv S
  let G := {p ∈ D | p.2.1 < C}
  have hout (p : ℕ × ℕ × ℕ) (hp : p ∈ D) (hn : C ≤ p.2.1) : L p < P := by
    by_cases hs : S ≤ min p.1 p.2.2
    · exact hS _ _ _ ((le_min_iff.mp hs).1) ((le_min_iff.mp hs).2) hp
    · exact hC _ _ _ hn (lt_of_not_ge hs) hp
  refine ⟨C, ?_, ?_⟩
  · apply ((finite_lt_nat C).prod ((finite_lt_nat C).prod (finite_lt_nat C))).subset
    intro p hp
    have H := hp.1 ⟨0, hh⟩
    exact ⟨H.1.trans_lt hp.2, hp.2, H.2.1.trans_lt hp.2⟩
  · ext p
    constructor
    · rintro ⟨hp, hm⟩
      have hP : P ≤ L p := poisson_reachable hh x hX (L p) fun K N k hc ↦
        hm (a := (K,N,k)) hc
      have hG : p ∈ G := ⟨hp, lt_of_not_ge fun H ↦ (hout p hp H).not_ge hP⟩
      exact ⟨hG, hP.lt_of_ne (D6HyperPoisson.no_finite_poisson_tie hh x hX hp).symm,
        fun _ h ↦ hm h.1⟩
    · rintro ⟨hp, hP, hm⟩
      refine ⟨hp.1, fun q hq ↦ ?_⟩
      by_cases H : q.2.1 < C
      · exact hm ⟨hq, H⟩
      · exact (hout q hq (le_of_not_gt H)).le.trans hP.le

/-- The height of a compatible fixed-design slice is its rational
binomial face height if no urn beats it, and otherwise a finite prefix
maximum. Both orientations give the same height. -/
theorem fixed_design_slice_height {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hnc : ∃ i j, x i ≠ x j) (k : ℕ) (hx : ∀ i, x i ≤ k) :
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) *
      (((∑ i, x i : ℕ) : ℚ) / ((h*k : ℕ) : ℚ)) ^ x i *
      (1-((∑ i, x i : ℕ) : ℚ) / ((h*k : ℕ) : ℚ)) ^ (k-x i)
    let D := {p : ℕ × ℕ × ℕ | (∀ i, Compatible p.1 p.2.1 p.2.2 (x i)) ∧
      (p.1 = k ∨ p.2.2 = k)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let H := sSup (L '' D)
    ((∀ p ∈ D, L p ≤ (F : ℝ)) → H = (F : ℝ)) ∧
    ((∃ p ∈ D, (F : ℝ) < L p) → ∃ C : ℕ,
      let G := {p ∈ D | p.2.1 < C}
      G.Finite ∧ ∃ p ∈ G, IsMaxOn L G p ∧ H = L p) := by
  classical
  intro F D L H
  let p₀ : ℝ := ((∑ i, x i : ℕ) : ℝ) / ((h*k : ℕ) : ℝ)
  have hk : 0 < k := by
    rcases hnc with ⟨i,j,hij⟩
    have := hx i
    have := hx j
    omega
  have hprob : p₀ ∈ Icc 0 1 := by
    refine ⟨by dsimp [p₀]; positivity, (div_le_one (by positivity)).mpr ?_⟩
    exact_mod_cast (show (∑ i, x i) ≤ h*k from by
      simpa [nsmul_eq_mul] using (Finset.sum_le_sum
        (s := (Finset.univ : Finset (Fin h))) (g := fun _ ↦ k) fun i _ ↦ hx i))
  have hF : (∏ i, Discrete4Hyper.binomialFace k (x i) p₀) = (F : ℝ) := by
    unfold Discrete4Hyper.binomialFace p₀ F
    push_cast
    rfl
  obtain ⟨A,N,_,hcompat,_,hlim⟩ := Discrete4Hyper.held_draw_reaches_binomial_face x k hx hprob
  have hb : BddAbove (L '' D) := ⟨1, by
    rintro _ ⟨p,hp,rfl⟩
    exact likelihood_le_one hp.1⟩
  constructor
  · intro h
    have hm (t : ℕ) : (A t,N t,k) ∈ D := ⟨hcompat t,Or.inr rfl⟩
    refine le_antisymm (csSup_le ⟨L (A 0,N 0,k),_,hm 0,rfl⟩ ?_) ?_
    · rintro _ ⟨p,hp,rfl⟩
      exact h p hp
    · rw [← hF]
      exact le_of_tendsto' hlim fun t ↦ le_csSup hb ⟨_,hm t,rfl⟩
  · rintro ⟨⟨K,N',k'⟩,⟨hcomp,hfix⟩,hw⟩
    let D' := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L' := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    have hr (p : ℕ × ℕ × ℕ) (hp : p ∈ D) :
        ∃ v ∈ D', v.2 = p.2.1 ∧ L' v = L p := by
      rcases p with ⟨K,N,k'⟩
      rcases hp with ⟨hc,hhold | hhold⟩
      · change K = k at hhold
        subst K
        have hsw (i : Fin h) : Compatible k' N k (x i) := by
          have hi : Compatible k N k' (x i) := hc i
          exact ⟨hi.2.1,hi.1,hi.2.2.2.1,hi.2.2.1,by rw [Nat.add_comm]; exact hi.2.2.2.2⟩
        exact ⟨(k',N),⟨(hsw ⟨0,hh⟩).1,(hsw ⟨0,hh⟩).2.1,hsw⟩,
          rfl,likelihood_swap _ _ _ _⟩
      · change k' = k at hhold
        subst k'
        exact ⟨(K,N),⟨(hc ⟨0,hh⟩).1,(hc ⟨0,hh⟩).2.1,hc⟩,rfl,rfl⟩
    obtain ⟨v,hv,_,hval⟩ := hr (K,N',k') ⟨hcomp,hfix⟩
    have hw' : (F : ℝ) < L' v := by rw [hval]; exact hw
    obtain ⟨C,hC⟩ := (Base7bHyperResidue.held_draw_winners hh k x hx).2.1 hnc
      |>.1 ⟨v,hv,hw'⟩
    have hmax : ∃ u ∈ D', IsMaxOn L' D' u := by
      rw [← hF] at hw'
      exact (Base7Hyper.held_draw_attains_iff hh x k hx hprob
          (by
            have hs : 0 < ∑ i, (x i : ℝ) := by
              obtain ⟨i,j,hij⟩ := hnc
              have ha : 0 < x i ∨ 0 < x j := by omega
              obtain ⟨t,ht⟩ : ∃ t, 0 < x t := ha.elim (fun H ↦ ⟨i,H⟩) (fun H ↦ ⟨j,H⟩)
              exact (Nat.cast_pos.mpr ht).trans_le (Finset.single_le_sum
                (fun t _ ↦ Nat.cast_nonneg (x t)) (Finset.mem_univ t))
            have ht : 0 < ∑ i, ((k : ℝ)-x i) := by
              obtain ⟨i,j,hij⟩ := hnc
              have ha : x i < k ∨ x j < k := by have := hx i; have := hx j; omega
              obtain ⟨t,ht⟩ : ∃ t, x t < k := ha.elim (fun H ↦ ⟨i,H⟩) (fun H ↦ ⟨j,H⟩)
              exact (sub_pos.mpr (by exact_mod_cast ht : (x t : ℝ) < k)).trans_le (Finset.single_le_sum
                (f := fun t ↦ (k : ℝ)-x t)
                (fun t _ ↦ sub_nonneg.mpr (by exact_mod_cast hx t)) (Finset.mem_univ t))
            have hp : p₀ = (∑ i, (x i : ℝ)) /
                ((∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ)-x i)) := by
              simp [p₀, Finset.sum_sub_distrib, nsmul_eq_mul]
            rw [hp]
            exact (binomial_face_max x hx hs ht).2)).mpr ⟨v,hv,hw'.le⟩
    obtain ⟨u,hu,hum⟩ := hmax
    have huC := ((hC u).mp ⟨hu,hum⟩).1.2
    let q := (u.1,u.2,k)
    have hq : q ∈ D := ⟨hu.2.2,Or.inr rfl⟩
    have hqm : IsMaxOn L D q := by
      intro p hp
      obtain ⟨z,hz,_,hval⟩ := hr p hp
      change L p ≤ L' u
      rw [← hval]
      exact hum hz
    refine ⟨C,?_,q,⟨hq,huC⟩,fun _ hp ↦ hqm hp.1,?_⟩
    · apply ((finite_lt_nat C).prod ((finite_lt_nat C).prod (finite_lt_nat C))).subset
      intro p hp
      have H := hp.1.1 ⟨0, hh⟩
      exact ⟨H.1.trans_lt hp.2,hp.2,H.2.1.trans_lt hp.2⟩
    · exact (hqm.isLUB hq).csSup_eq ⟨_,q,hq,rfl⟩

/-- Exact winner sets for constant samples and for each dispersion branch.
The slice comparison includes binomial equality, and the Poisson grid
uses strict comparison. -/
theorem all_free_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ ^ x i / (x i).factorial * exp (-μ)
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    (∀ c : ℕ, (∀ i, x i = c) →
      W.Nonempty ∧
      W = {p ∈ D | (c=0 ∧ (p.1=0 ∨ p.2.2=0)) ∨
        (p.1=p.2.1 ∧ p.2.2=c) ∨ (p.2.2=p.2.1 ∧ p.1=c)}) ∧
    ((∃ i j, x i ≠ x j) →
      ((BinomialSize.variance x < μ) →
        ∃ d ∈ BinomialSize.feasible x, ∃ S : ℕ,
          let F := ∏ i, Discrete4Hyper.binomialFace d (x i) (μ/d)
          let A := {p ∈ D | min p.1 p.2.2 < S}
          let Aₛ := fun j : ℕ ↦ {p ∈ D | p.1=j ∨ p.2.2=j}
          let H := {y : ℝ | ∃ j < S, (Aₛ j).Nonempty ∧ y = sSup (L '' Aₛ j)}
          IsMaxOn (BinomialSize.profile x) (BinomialSize.feasible x) d ∧
          P < F ∧ H.Finite ∧ sSup (L '' D) = max F (sSup H) ∧
          W = {p ∈ A | L p = max F (sSup H)} ∧
          (W.Nonempty ↔ ∃ p ∈ A, L p = max F (sSup H))) ∧
      ((μ ≤ BinomialSize.variance x) →
        (∀ p ∈ D, L p ≠ P) ∧
        (∃ C : ℕ,
          let G := {p ∈ D | p.2.1 < C}
          G.Finite ∧ W = {p ∈ G | P < L p ∧ IsMaxOn L G p} ∧
          (W.Nonempty ↔ ∃ p ∈ G, P < L p)))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let E := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (y i)}
     let K := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 y
     (∀ p ∈ E, IsMaxOn K E p ↔
       (p.2.2=1 ∧ 2*p.1=p.2.1) ∨ (p.1=1 ∧ 2*p.2.2=p.2.1)) ∧
     ∀ d > 0, (d,2*d,1) ∈ E ∧ IsMaxOn K E (d,2*d,1) ∧
       (1,2*d,d) ∈ E ∧ IsMaxOn K E (1,2*d,d)) := by
  intro μ P D L W
  refine ⟨?_,?_,(D6Hypergeometric.all_free_saturated hh 0).2.2⟩
  · intro c hc
    have he : x = fun _ ↦ c := funext hc
    subst x
    exact ⟨(D6Hypergeometric.all_free_saturated hh c).1,
      (D6Hypergeometric.all_free_saturated hh c).2.1⟩
  · rintro ⟨i,j,hij⟩
    have hX : 0 < ∑ i, x i := by
      have H : ∀ j, x j ≤ ∑ i, x i := fun j ↦
        Finset.single_le_sum (fun _ _ ↦ Nat.zero_le _) (Finset.mem_univ j)
      by_contra! h
      exact hij (by have := H i; have := H j; omega)
    refine ⟨?_, fun hv ↦ ⟨?_,?_⟩⟩
    · intro hv
      obtain ⟨d,hd,S,hbest,hsep,hfin,hheight,hwin⟩ :=
        D6Hypergeometric.all_free_underdispersion hh x hX hv
      exact ⟨d,hd,S,hbest,hsep,hfin,hheight,hwin, (congrArg Set.Nonempty hwin).to_iff⟩
    · intro p hp
      exact D6HyperPoisson.no_finite_poisson_tie hh x hX hp
    · obtain ⟨C,hfin,he⟩ := poisson_grid hh x hX hv
      refine ⟨C,hfin,he,?_⟩
      let G := {p ∈ D | p.2.1 < C}
      change W = {p ∈ G | P < L p ∧ IsMaxOn L G p} at he
      rw [he]
      constructor
      · rintro ⟨p,hp,hP,hm⟩
        exact ⟨p,hp,hP⟩
      · rintro ⟨p,hp,hP⟩
        classical
        have hp' : p ∈ hfin.toFinset := hfin.mem_toFinset.mpr hp
        obtain ⟨q,hq,hm⟩ := hfin.toFinset.exists_max_image L ⟨p,hp'⟩
        exact ⟨q,hfin.mem_toFinset.mp hq,hP.trans_le (hm p hp'),
          fun z hz ↦ hm z (hfin.mem_toFinset.mpr hz)⟩

end UnivariateML.MC2HyperGrid
end
