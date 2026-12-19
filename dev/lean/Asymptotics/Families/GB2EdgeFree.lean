module

public import Asymptotics.Families.GB2EdgeSelection
public import Asymptotics.Families.GB2EdgeRate

set_option linter.style.header false

/-! # Joint edge fit with a free exponential rate

The fitted rate and the fitted hard rate agree at root sample size scale.
This follows by comparing the fit to each fixed limiting trial at the
hard rate, without differentiating along either axis. The value is the
log likelihood gain over the fitted hard law.

## Deviations

The observation path is the ordered exponential coupling. The two rates
converge to one, and the total physical width vanishes, by hypothesis.
The contact and widths have a joint limit when the limiting winner is
unique. The exact hard indicator is included. The two separate open-axis
decisions, almost sure uniqueness and global consistency are separate.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

/-- Physical log likelihood on standardized log excesses centered at the
sample minimum. The hard contact is at zero. -/
def logLik (E : ℕ → ℝ) (n : ℕ) (ρ : ℝ) : Option Trial → ℝ
  | none => ∑ i ∈ Finset.range n, (log ρ - ρ * (depth E n i / n))
  | some q => ∑ i ∈ Finset.range n, trialLog ρ (q.w*q.u/(n*ρ)) (q.w*q.k/(n*ρ))
      (depth E n i / n - q.w*q.b/(n*ρ))

variable {E : ℕ → ℝ} {n : ℕ} {N : ℕ → ℕ} {ρ r : ℕ → ℝ} {p : ℕ → Option Trial}

theorem same_rate (E : ℕ → ℝ) (hn : 0 < n) {a : ℝ} (ha : 0 < a) (q : Option Trial) :
    logLik E n a q - logLik E n a none = sample E n a q := by
  cases q with
  | none => simp [sample]
  | some q =>
    simp only [logLik, sample, gain_eq E hn ha q.pos q.left q.right q.unit,
      Finset.sum_sub_distrib]

theorem fitted_gain (E : ℕ → ℝ) (hn : 0 < n) {a c : ℝ} (ha : 0 < a) (hc : 0 < c)
    (hs : ∑ i ∈ Finset.range n, depth E n i / n = n / c) (q : Option Trial) :
    logLik E n a q - logLik E n c none = net E n a (loss n a c) q := by
  have he : logLik E n c none - logLik E n a none = loss n a c :=
    baseline_loss_sum _ ha hc hs
  rw [net, ← same_rate E hn ha, ← he]
  ring

/-- It suffices to win against every fixed rescaled trial at the hard fitted
rate. This includes maximization over a fixed neighborhood of the truth. -/
structure FreeFit (E : ℕ → ℝ) (N : ℕ → ℕ) (ρ r : ℕ → ℝ) (p : ℕ → Option Trial) : Prop where
  size : Tendsto N atTop atTop
  pos : ∀ n, 0 < ρ n
  hard_pos : ∀ n, 0 < r n
  rate : Tendsto ρ atTop (𝓝 1)
  hard_rate : Tendsto r atTop (𝓝 1)
  consistent : Tendsto (fun n ↦ width (p n) / (N n : ℝ)) atTop (𝓝 0)
  hard_fit : ∀ᶠ n in atTop, (∑ i ∈ Finset.range (N n), depth E (N n) i / N n) = N n / r n
  compare : ∀ t, ∀ᶠ n in atTop, logLik E (N n) (r n) t ≤ logLik E (N n) (ρ n) (p n)

theorem FreeFit.fit (hp : FreeFit E N ρ r p) :
    Fit E N ρ r (fun n ↦ loss (N n) (ρ n) (r n)) p := by
  refine ⟨hp.size, hp.pos, hp.rate, hp.hard_rate, hp.consistent,
    fun n ↦ loss_nonneg _ (hp.pos n) (hp.hard_pos n), fun t ↦ ?_⟩
  filter_upwards [hp.hard_fit,hp.size.eventually (eventually_gt_atTop 0),hp.compare t]
    with n hs hn ht
  rw [← same_rate E hn (hp.hard_pos n)]
  change _ ≤ net E (N n) (ρ n) _ _
  rw [← fitted_gain E hn (hp.pos n) (hp.hard_pos n) hs]
  exact sub_le_sub_right ht _

theorem FreeFit.rate_limit (hp : FreeFit E N ρ r p) (h : Arrival E) :
    Tendsto (fun n ↦ √(N n : ℝ) * (ρ n - r n)) atTop (𝓝 0) :=
  rate_equivalent hp.pos hp.hard_pos hp.rate hp.hard_rate (hp.fit.loss_limit h)

theorem FreeFit.gain_limit (hp : FreeFit E N ρ r p) (h : Arrival E)
    {q : Option Trial} (hq : Wins (limit E) q) :
    Tendsto (fun n ↦ logLik E (N n) (ρ n) (p n) - logLik E (N n) (r n) none)
      atTop (𝓝 (limit E q)) := by
  apply (hp.fit.value_limit h hq).congr'
  filter_upwards [hp.hard_fit,hp.size.eventually (eventually_gt_atTop 0)] with n hs hn
  exact (fitted_gain E hn (hp.pos n) (hp.hard_pos n) hs _).symm

theorem FreeFit.selection (hp : FreeFit E N ρ r p) (h : Arrival E)
    {q : Option Trial} (hi : ∀ s, Wins (limit E) s → s = q) :
    Tendsto (fun n ↦ report (ρ n)
      (fun t ↦ logLik E (N n) (ρ n) t - logLik E (N n) (r n) none) (p n))
      atTop (𝓝 (report 1 (limit E) q)) ∧
    ∀ᶠ n in atTop, p n = none ↔ q = none := by
  have ht := hp.fit.selection h hi
  have hq : Wins (limit E) q := by
    obtain ⟨s,hs⟩ := attained h
    rwa [← hi s hs]
  have hv := hp.gain_limit h hq
  have ht' := ht.snd_nhds
  have hi' := ht'.snd_nhds.snd_nhds.snd_nhds
  constructor
  · have hc := ht.fst_nhds.prodMk_nhds (ht'.fst_nhds.prodMk_nhds
      (ht'.snd_nhds.fst_nhds.prodMk_nhds (hv.prodMk_nhds hi')))
    have he (a : ℝ) (f g : Option Trial → ℝ) (x : Option Trial) :
        ((report a f x).1, (report a f x).2.1, (report a f x).2.2.1,
          g x, (report a f x).2.2.2.2) = report a g x := by cases x <;> rfl
    simp only [he] at hc
    apply hc.congr
    intro n
    cases p n <;> rfl
  · cases q with
    | none =>
      filter_upwards [hi'.eventually_const_lt (by norm_num [report] :
        (1:ℝ)/2 < (report 1 (limit E) none).2.2.2.2)] with n hn
      cases e : p n <;> simp [e, report] at hn ⊢
      linarith
    | some q =>
      filter_upwards [hi'.eventually_lt_const (by norm_num [report] :
        (report 1 (limit E) (some q)).2.2.2.2 < (1:ℝ)/2)] with n hn
      cases e : p n <;> simp [e, report] at hn ⊢
      linarith

end
end Asymptotics.GB2Edge
end
