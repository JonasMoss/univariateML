module

public import Asymptotics.Families.GB2EdgeChart
import all Asymptotics.Families.GB2EdgeConsistency
import all Asymptotics.Families.GB2EdgeGlobal

set_option linter.style.header false

/-! # Attainment on every sufficiently large exponential spacing row

Take all positive-width trials tying or beating the fitted hard likelihood.
In canonical log coordinates these trials eventually lie in one bounded
set along the path. The bound is obtained by contradiction and applies to
all competitors, without first choosing a maximizer.

## Deviations

The onset of attainment and the compact set may depend on the arrival
path. This makes no claim about a fixed exceptional small sample.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

variable {E : Path}

theorem competitive_box (h : Arrival E) :
    ∃ B : ℝ, 0 ≤ B ∧ ∀ᶠ n in atTop, ∀ r > (0:ℝ), ∀ q : Trial,
      logLik E n (hardRate E n) none ≤ logLik E n r (some q) → ‖packed r q‖ ≤ B := by
  by_contra! hf
  have hex (i : ℕ) : ∃ n : ℕ, ∃ r : ℝ, ∃ q : Trial, i ≤ n ∧ 1 < n ∧ 0 < r ∧
      logLik E n (hardRate E n) none ≤ logLik E n r (some q) ∧ i < ‖packed r q‖ := by
    obtain ⟨n,⟨r,hr,q,hw,hb⟩,hi,hn⟩ := ((hf i (Nat.cast_nonneg i)).and_eventually
      ((eventually_ge_atTop i).and (eventually_gt_atTop 1))).exists
    exact ⟨n,r,q,hi,hn,hr,hw,hb⟩
  choose N r p hi hn hr hw hb using hex
  have hN : Tendsto N atTop atTop := tendsto_atTop_mono hi tendsto_id
  have : ∀ n, NeZero (N n) := fun n ↦ ⟨(zero_lt_one.trans (hn n)).ne'⟩
  have ht := positive_width h hN hr p (Eventually.of_forall fun i ↦
    (hard_best h (hn i) one_pos).trans (hw i))
  have hc : ∀ᶠ i in atTop, 0 ≤ sample E (N i) (r i) (some (p i)) := by
    refine Eventually.of_forall fun i ↦ ?_
    rw [← same_rate E (zero_lt_one.trans (hn i)) (hr i)]
    exact sub_nonneg.mpr ((hard_best h (hn i) (hr i)).trans (hw i))
  obtain ⟨q,φ,hφ,tw,tu,_,tb⟩ := sample_compact h hN hr ht.fst_nhds ht.snd_nhds hc
  have tp : Tendsto (fun i ↦ packed (r (φ i)) (p (φ i))) atTop (𝓝 (packed 1 q)) :=
    ((ht.fst_nhds.comp hφ.tendsto_atTop).log one_ne_zero).prodMk_nhds
      ((tw.log q.pos.ne').prodMk_nhds (tu.prodMk_nhds tb))
  obtain ⟨i,h1,h2⟩ := ((tp.norm.eventually (gt_mem_nhds (lt_add_one _))).and
    ((tendsto_natCast_atTop_atTop.comp hφ.tendsto_atTop).eventually
      (eventually_ge_atTop (‖packed 1 q‖+1)))).exists
  exact (hb (φ i)).not_ge (h1.le.trans h2)

/-- All rates, both axes, the interior and the hard trial compete. -/
theorem chart_attained (h : Arrival E) :
    ∀ᶠ n in atTop, ∃ r > (0:ℝ), ∃ p, ∀ a > (0:ℝ), ∀ q,
      logLik E n a q ≤ logLik E n r p := by
  obtain ⟨B,hB,hbox⟩ := competitive_box h
  filter_upwards [hbox,eventually_gt_atTop 1] with n hb hn
  let z := fun i : Fin n ↦ excess E n i
  have hc : Continuous (softScore z) :=
    (softScore_continuous (zero_lt_one.trans hn)).comp (continuous_const.prodMk continuous_id)
  obtain ⟨x,_,hx⟩ := (isCompact_closedBall (0 : Coordinates) B).exists_isMaxOn
    ⟨0,Metric.mem_closedBall_self hB⟩ hc.continuousOn
  have he (a : Coordinates) :
      softScore z a = logLik E n (exp a.1) (some (soft a.2)) := score_eq _ _ _ _
  have hu (a : ℝ) (ha : 0 < a) (q : Trial)
      (hw : logLik E n (hardRate E n) none ≤ logLik E n a (some q)) :
      logLik E n a (some q) ≤ softScore z x := by
    have hm : packed a q ∈ Metric.closedBall (0 : Coordinates) B := by
      rw [Metric.mem_closedBall,dist_zero_right]
      exact hb a ha q hw
    have ht : softScore z (packed a q) ≤ softScore z x := hx hm
    rw [he] at ht
    simpa only [packed,exp_log ha,unpack] using ht
  rcases le_total (softScore z x) (logLik E n (hardRate E n) none) with hs|hs
  · refine ⟨_,hardRate_pos h.strict n,none,fun a ha q ↦ ?_⟩
    cases q with
    | none => exact hard_best h hn ha
    | some q =>
      by_contra! hgt
      exact hgt.not_ge ((hu a ha q hgt.le).trans hs)
  · refine ⟨_,exp_pos x.1,some (soft x.2),fun a ha q ↦ ?_⟩
    rw [← he x]
    cases q with
    | none => exact (hard_best h hn ha).trans hs
    | some q =>
      rcases le_total (logLik E n a (some q)) (logLik E n (hardRate E n) none) with hl|hl
      · exact hl.trans hs
      · exact hu a ha q hl

end
end Asymptotics.GB2Edge
end
