module

public import Asymptotics.Families.GB2EdgeExperiment
public import Asymptotics.Families.GB2EdgeExistence

set_option linter.style.header false

/-! # Selection on the joint GB2 edge experiment

Every subsequence has a further subsequence converging to a winner of the
completed experiment, retaining the exact hard indicator. A nonnegative
loss for fitting a different bulk rate is allowed. Comparing to each fixed
trial at the reference rate suffices to show that this loss vanishes.

## Deviations

These are pathwise conclusions for ordered observations. Consistency of
rate and physical width is assumed. The limit may have several winners.
A unique winner is needed for convergence of the full report, but not of
the maximized value. Open-axis indicators are not included.
-/

@[expose] public section
open Filter Topology Set
namespace Asymptotics.GB2Edge
noncomputable section

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ r L : ℕ → ℝ} {p : ℕ → Option Trial}

theorem attained (h : Arrival E) : ∃ q, Wins (limit E) q := by
  rcases exists_winner h.strict h.growth with h0|⟨q,hq,hm⟩
  · exact ⟨none, fun | none => le_rfl | some t => h0 t⟩
  · exact ⟨some q, fun | none => hq.le | some t => hm t⟩

/-- L is the loss of the exponential baseline at the fitted rate ρ compared
with the reference rate r. Taking r = ρ and L = 0 also gives a fixed-rate result. -/
structure Fit (E : ℕ → ℝ) (N : ℕ → ℕ) (ρ r L : ℕ → ℝ) (p : ℕ → Option Trial) : Prop where
  size : Tendsto N atTop atTop
  pos : ∀ n, 0 < ρ n
  rate : Tendsto ρ atTop (𝓝 1)
  reference : Tendsto r atTop (𝓝 1)
  consistent : Tendsto (fun n ↦ width (p n) / (N n : ℝ)) atTop (𝓝 0)
  nonneg : ∀ n, 0 ≤ L n
  compare : ∀ t, ∀ᶠ n in atTop,
    sample E (N n) (r n) t ≤ sample E (N n) (ρ n) (p n) - L n

def net (E : ℕ → ℝ) (n : ℕ) (ρ L : ℝ) (q : Option Trial) := sample E n ρ q - L

theorem Fit.subseq (hp : Fit E N ρ r L p) {φ : ℕ → ℕ} (ht : Tendsto φ atTop atTop) :
    Fit E (N ∘ φ) (ρ ∘ φ) (r ∘ φ) (L ∘ φ) (p ∘ φ) :=
  ⟨hp.size.comp ht, fun n ↦ hp.pos (φ n), hp.rate.comp ht, hp.reference.comp ht,
    hp.consistent.comp ht, fun n ↦ hp.nonneg (φ n), fun t ↦ ht.eventually (hp.compare t)⟩

theorem subsequence (h : Arrival E) (hp : Fit E N ρ r L p) :
    ∃ q, Wins (limit E) q ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (fun n ↦ report (ρ (φ n)) (sample E (N (φ n)) (ρ (φ n))) (p (φ n)))
        atTop (𝓝 (report 1 (limit E) q)) ∧
      Tendsto (L ∘ φ) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ net E (N (φ n)) (ρ (φ n)) (L (φ n)) (p (φ n)))
        atTop (𝓝 (limit E q)) := by
  suffices hs : ∃ q, ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (fun n ↦ report (ρ (φ n)) (sample E (N (φ n)) (ρ (φ n))) (p (φ n)))
        atTop (𝓝 (report 1 (limit E) q)) ∧
      Tendsto (fun n ↦ sample E (N (φ n)) (ρ (φ n)) (p (φ n))) atTop (𝓝 (limit E q)) by
    obtain ⟨q,φ,hm,hr,hg⟩ := hs
    have t := hm.tendsto_atTop
    have hf (s) := fixed_limit h (hp.size.comp t) (hp.reference.comp t) s
    have hl : Tendsto (L ∘ φ) atTop (𝓝 0) := by
      have hd := hg.sub (hf q)
      rw [sub_self] at hd
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hd
        (.of_forall fun n ↦ hp.nonneg _) ?_
      filter_upwards [t.eventually (hp.compare q)] with n hn
      exact le_sub_comm.mp hn
    have hn := hg.sub hl
    rw [sub_zero] at hn
    exact ⟨q, fun s ↦ le_of_tendsto_of_tendsto (hf s) hn (t.eventually (hp.compare s)),
      φ,hm,hr,hl,hn⟩
  by_cases hh : ∀ᶠ n in atTop, p n = none
  · refine ⟨none,id,strictMono_id,tendsto_const_nhds.congr' ?_,tendsto_const_nhds.congr' ?_⟩
    · filter_upwards [hh] with n hn
      simp [hn,report,sample,limit]
    · filter_upwards [hh] with n hn
      simp [hn,sample,limit]
  obtain ⟨φ,hφ,hne⟩ := extraction_of_frequently_atTop (not_eventually.mp hh)
  choose a ha using fun n ↦ Option.ne_none_iff_exists'.mp (hne n)
  have t := hφ.tendsto_atTop
  have hs : Tendsto (fun n ↦ (a n).w / (N (φ n):ℝ)) atTop (𝓝 0) := by
    apply (hp.consistent.comp t).congr
    intro n
    simp [ha,width]
  have hc : ∀ᶠ n in atTop, 0 ≤ sample E (N (φ n)) (ρ (φ n)) (some (a n)) := by
    filter_upwards [t.eventually (hp.compare none)] with n hn
    rw [← ha n]
    exact hn.trans (sub_le_self _ (hp.nonneg (φ n)))
  obtain ⟨q,ψ,hψ,ht⟩ := sample_compact h (hp.size.comp t) (fun n ↦ hp.pos (φ n))
    (hp.rate.comp t) hs hc
  have tt := (hφ.comp hψ).tendsto_atTop
  refine ⟨some q,φ ∘ ψ,hφ.comp hψ,?_,?_⟩
  · apply (report_limit h (hp.size.comp tt) (hp.rate.comp tt) ht).congr
    intro n
    simp [ha]
  · apply (gain_limit h (hp.size.comp tt) (hp.rate.comp tt) ht).congr
    intro n
    simp [ha]

theorem Fit.loss_limit (hp : Fit E N ρ r L p) (h : Arrival E) : Tendsto L atTop (𝓝 0) := by
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  obtain ⟨_,_,ψ,_,_,hl,_⟩ := subsequence h (hp.subseq hφ)
  exact ⟨ψ,hl⟩

theorem Fit.value_limit (hp : Fit E N ρ r L p) (h : Arrival E)
    {q : Option Trial} (hq : Wins (limit E) q) :
    Tendsto (fun n ↦ net E (N n) (ρ n) (L n) (p n)) atTop (𝓝 (limit E q)) := by
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  obtain ⟨s,hs,ψ,_,_,_,ht⟩ := subsequence h (hp.subseq hφ)
  rw [le_antisymm (hs q) (hq s)]
  exact ⟨ψ,ht⟩

theorem Fit.selection (hp : Fit E N ρ r L p) (h : Arrival E)
    {q : Option Trial} (hi : ∀ s, Wins (limit E) s → s = q) :
    Tendsto (fun n ↦ report (ρ n) (sample E (N n) (ρ n)) (p n))
      atTop (𝓝 (report 1 (limit E) q)) := by
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  obtain ⟨s,hs,ψ,_,ht,_⟩ := subsequence h (hp.subseq hφ)
  rw [← hi s hs]
  exact ⟨ψ,ht⟩

end
end Asymptotics.GB2Edge
end
