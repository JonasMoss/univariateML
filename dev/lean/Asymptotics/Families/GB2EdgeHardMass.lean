module

public import Asymptotics.Families.GB2EdgeResult
public import Asymptotics.Families.GB2EdgeCompress
public import Asymptotics.Families.GB2EdgeRefresh
public import Asymptotics.Families.GB2EdgeCrowd

set_option linter.style.header false

/-! # Positive probability of the hard GB2 endpoint

If a soft trial could compete almost surely, that would still hold
after compressing a growing finite prefix of the spacings. The resulting
competitors also compete on the original path, so have a convergent
subsequence. Yet on the compressed paths every fixed number of arrivals
coalesces at the endpoint, excluding such a limit.

## Deviations

This proves strict positivity in the limiting experiment. It supplies
no quantitative lower bound on the probability of the hard fit.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

private theorem small_prefix {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x)
    {ε : ℝ} (hε : 0 < ε) (n : ℕ) :
    ∀ᵐ x ∂stdExpSpace, ∃ y : Path, P y ∧ (∀ i, 0 < y i ∧ y i ≤ x i) ∧
      (∀ i < n, y i < ε) ∧ (∀ i, n ≤ i → y i = x i) := by
  induction n generalizing P with
  | zero =>
    filter_upwards [h,Twopiece4GedPathLaw.raw_positive] with x hx hp
    exact ⟨x,hx,fun i ↦ ⟨hp i,le_rfl⟩,by simp,fun _ _ ↦ rfl⟩
  | succ n ih =>
    filter_upwards [ih (refresh_small h n)] with x hx
    obtain ⟨y,hy,hle,hs,he⟩ := hx
    obtain ⟨t,ht,ht',hp⟩ := hy (min ε (y n)) (lt_min hε (hle n).1)
    obtain ⟨h₁,h₂⟩ := lt_min_iff.mp ht'
    refine ⟨Function.update y n t,hp,?_,?_,?_⟩
    · intro i
      by_cases hi : i = n
      · subst i
        rw [Function.update_self]
        exact ⟨ht,h₂.le.trans (hle n).2⟩
      rw [Function.update_of_ne hi]
      exact hle i
    · intro i hi
      rcases Nat.lt_succ_iff.mp hi |>.eq_or_lt with rfl|hlt
      · simpa using h₁
      rw [Function.update_of_ne hlt.ne]
      exact hs i hlt
    · intro i hi
      rw [Function.update_of_ne (by omega : i ≠ n)]
      exact he i (by omega)

theorem compress_ae {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x) :
    ∀ᵐ x ∂stdExpSpace, ∀ n, ∃ y, P y ∧ Compressed x y n := by
  rw [ae_all_iff]
  intro n
  exact small_prefix h (show 0 < 1 / ((n:ℝ)+1) ^ 2 by positivity) n

theorem compressed_score {x y : Path} {n : ℕ} (h : Arrival (marks x))
    (hc : Compressed x y n) (p : Trial) :
    limit (marks y) (some p) ≤ limit (marks x) (some p) := by
  have hy := hc.arrival h
  apply sub_le_sub_left
  apply (cost_summable h.strict h.growth p.pos p.left p.right p.unit p.b).tsum_le_tsum _
    (cost_summable hy.strict hy.growth p.pos p.left p.right p.unit p.b)
  intro i
  exact penalty_anti p.left p.right
    (sub_le_sub_right (div_le_div_of_nonneg_right (hc.le_gap i) p.pos.le) _)

/-- On sufficiently compressed paths every positive-width score is strictly negative. -/
theorem compressed_hard {x : Path} (h : Arrival (marks x)) {y : ℕ → Path}
    (hc : ∀ n, Compressed x (y n) n) :
    ∀ᶠ n in atTop, ∀ p : Trial, limit (marks (y n)) (some p) < 0 := by
  by_contra! hn
  obtain ⟨φ,hφ,hp⟩ := extraction_of_frequently_atTop hn
  choose p hp using hp
  obtain ⟨q,ψ,hψ,ha⟩ := compact_limit h.strict h.growth p
    (fun i ↦ (hp i).trans (compressed_score h (hc (φ i)) (p i)))
  exact no_crowd (fun i ↦ (hc (φ (ψ i))).arrival h)
    (fun i ↦ (compressed_limit hc i).comp (hφ.comp hψ).tendsto_atTop)
    ha (fun i ↦ hp (ψ i))

theorem hard_pos : 0 < hardProbability := by
  by_contra! hn
  have he : ∀ᵐ x ∂stdExpSpace, (winner x).2.2.2.2 ≠ 1 := by
    rw [ae_iff]
    simpa only [ne_eq,not_not] using (nonpos_iff_eq_zero.mp hn :
      stdExpSpace {x | (winner x).2.2.2.2 = 1} = 0)
  obtain ⟨x,hx,hc⟩ := (arrival_ae.and (compress_ae he)).exists
  choose y hy hs using hc
  obtain ⟨n,hn⟩ := (compressed_hard hx hs).exists
  obtain ⟨q,hq,heq⟩ := winner_spec _ ((hs n).arrival hx)
  cases q with
  | none => exact hy n (by rw [heq]; rfl)
  | some p => exact (hn p).not_ge (hq none)

theorem hard_bounds :
    0 < hardProbability ∧ hardProbability ≤ 1 - ENNReal.ofReal (Real.exp (-4)) :=
  ⟨hard_pos,hard_upper⟩

end Asymptotics.GB2Edge
end
