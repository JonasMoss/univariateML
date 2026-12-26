module

public import UnivariateML.Family.TransformedGamma
public import UnivariateML.Family.Transfers2
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Public gamma-family fits from strict profile brackets

Use the same gamma score for four transformations. Each free shape comes
with a strict bracket. The second coordinate uses the exact real shape
and transformed mean, including when the public coordinate is a scale.

## Deviations

This covers positive observations (above one for log-gamma) and positive
parameters. Nakagami uses the full positive shape domain. This argument
verifies brackets and makes no assumption about numerical convergence.
-/

@[expose] public section
namespace UnivariateML.Gamma.Profiles
open Real Set

inductive Family
  | gamma
  | invgamma
  | lgamma
  | naka
  deriving DecidableEq

inductive Mode
  | joint
  | heldShape
  | heldOther
  deriving DecidableEq

noncomputable section
variable {n : ℕ} {x : Fin n → ℝ} {k b l r : ℝ}

def y (f : Family) (x : Fin n → ℝ) : Fin n → ℝ :=
  match f with
  | .gamma => x
  | .invgamma => fun i ↦ (x i)⁻¹
  | .lgamma => fun i ↦ log (x i)
  | .naka => fun i ↦ x i ^ 2

def second (f : Family) (m k : ℝ) : ℝ :=
  match f with
  | .gamma => m / k
  | .invgamma | .lgamma => k / m
  | .naka => m

def score (f : Family) (mode : Mode) (m L b t : ℝ) : ℝ :=
  match mode with
  | .joint => scoreGap t - (log m - L)
  | .heldShape => 0
  | .heldOther =>
    match f with
    | .gamma => (L - log b) - digamma t
    | .invgamma | .lgamma => (L + log b) - digamma t
    | .naka => scoreGap t - (log b - L + m / b - 1)

def logLik (f : Family) (x : Fin n → ℝ) (k b : ℝ) : ℝ :=
  match f with
  | .gamma => Gamma.logLik x k b⁻¹
  | .invgamma => Transfer.InvGamma.logLik x k b
  | .lgamma => LogGamma.logLik x k b
  | .naka => Nakagami.logLik x k b

def Support (f : Family) (x : Fin n → ℝ) :=
  ∀ i, (if f = .lgamma then (1 : ℝ) else 0) < x i

private theorem strict_iff {α : Type} {s : Set α} {p : α} {v : α → ℝ} (hp : p ∈ s)
    (lt : ∀ q ∈ s, q ≠ p → v q < v p) (q : α) :
    q ∈ s ∧ IsMaxOn v s q ↔ q = p := by
  constructor
  · rintro ⟨hq, hm⟩
    exact Classical.byContradiction fun h ↦ (lt q hq h).not_ge (hm hp)
  · rintro rfl
    refine ⟨hp, fun z hz ↦ ?_⟩
    by_cases h : z = q
    · exact h ▸ le_rfl
    exact (lt z hz h).le

private theorem bracket {v g : ℝ → ℝ} (hl : 0 < l) (hr : 0 < r)
    (hd : ∀ t > 0, HasDerivAt v (g t) t) (anti : StrictAntiOn g (Ioi 0))
    (hlo : 0 < g l) (hhi : g r < 0) :
    ∃ t ∈ Ioo l r, ∀ s > 0, s ≠ t → v s < v t := by
  obtain ⟨t, ⟨ht, hm⟩, hu⟩ := maximum_of_score hd anti ⟨l, hl, hlo⟩ ⟨r, hr, hhi⟩
  have hz := (hm.isLocalMax (Ioi_mem_nhds ht)).hasDerivAt_eq_zero (hd t ht)
  refine ⟨t, ⟨(anti.lt_iff_gt ht hl).mp (hz.trans_lt hlo),
    (anti.lt_iff_gt hr ht).mp (hhi.trans_eq hz.symm)⟩, ?_⟩
  intro s hs ne
  exact (hm hs).lt_of_ne fun eq ↦ ne (hu s ⟨hs, fun _ h ↦ (hm h).trans_eq eq.symm⟩)

private def beta (f : Family) (k b : ℝ) :=
  match f with
  | .gamma => b⁻¹
  | .invgamma | .lgamma => b
  | .naka => k / b

private theorem transfer (f : Family) (hn : 0 < n) (hx : Support f x)
    {a c : ℝ} (ha : 0 < a) (hc : 0 < c) (hk : 0 < k) (hb : 0 < b)
    (lt : Gamma.logLik (y f x) a (beta f a c) < Gamma.logLik (y f x) k (beta f k b)) :
    logLik f x a c < logLik f x k b := by
  cases f
  · exact lt
  · simp only [logLik, Transfer.InvGamma.logLik_transfer hn, add_lt_add_iff_right]
    exact lt
  · simp only [logLik, LogGamma.logLik_transfer hn, add_lt_add_iff_right]
    exact lt
  · have h : ∀ i, 0 < x i := hx
    simp only [logLik, Nakagami.logLik_square hn h ha hc, Nakagami.logLik_square hn h hk hb,
      add_lt_add_iff_right]
    exact mul_lt_mul_of_pos_left lt (by exact_mod_cast hn)

private theorem y_pos (f : Family) (hx : Support f x) (i : Fin n) : 0 < y f x i := by
  cases f
  · exact hx i
  · exact inv_pos.mpr (hx i)
  · exact log_pos (hx i)
  · exact sq_pos_of_pos (hx i)

private theorem optimal (f : Family) (hn : 0 < n) (hx : Support f x) (hk : 0 < k) :
    0 < second f (avg (y f x)) k ∧
    Gamma.logLik (y f x) k (beta f k (second f (avg (y f x)) k)) = profile (y f x) k ∧
    ∀ b > 0, b ≠ second f (avg (y f x)) k →
      Gamma.logLik (y f x) k (beta f k b) < profile (y f x) k := by
  have hy := y_pos f hx
  have hm : 0 < avg (y f x) :=
    div_pos (Finset.sum_pos (fun i _ ↦ hy i)
      (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hn))) (by exact_mod_cast hn)
  have ht := Gamma.heldShape hn hy hk
  generalize y f x = z at *
  have he : beta f k (second f (avg z) k) = rate z k := by
    cases f <;> simp [beta, second, rate, inv_div]
  rw [he]
  refine ⟨?_, rfl, fun b hb ne ↦ ht.2 _ ?_ ?_⟩
  · cases f <;> simp only [second] <;> positivity
  · cases f <;> simp only [beta] <;> positivity
  · rw [← he]
    cases f
    · exact inv_injective.ne ne
    · exact ne
    · exact ne
    · intro eq
      change k / b = k / avg z at eq
      apply ne
      change b = avg z
      field_simp at eq
      exact eq.symm

theorem joint (f : Family) (hn : 0 < n) (hx : Support f x) (hl : 0 < l) (hr : 0 < r)
    (hlo : 0 < score f .joint (avg (y f x)) (avgLog (y f x)) 0 l)
    (hhi : score f .joint (avg (y f x)) (avgLog (y f x)) 0 r < 0) :
    ∃ t ∈ Ioo l r, ∀ p : ℝ × ℝ,
      p ∈ domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ logLik f x q.1 q.2) domain p ↔
      p = (t, second f (avg (y f x)) t) := by

  have hd := fun t (ht : 0 < t) ↦ hasDerivAt_profile hn (y_pos f hx) ht
  have anti : StrictAntiOn (fun t ↦ scoreGap t - jensenGap (y f x)) (Ioi 0) :=
    fun _ ha _ hb hab ↦ sub_lt_sub_right (scoreGap_strictAnti ha hb hab) _
  obtain ⟨t, ht, best⟩ := bracket hl hr hd anti hlo hhi
  have hp := hl.trans ht.1
  obtain ⟨hb, he, lt⟩ := optimal f hn hx hp
  refine ⟨t, ht, strict_iff (s := domain) (p := (t, second f (avg (y f x)) t))
    (v := fun q ↦ logLik f x q.1 q.2) ⟨hp, hb⟩ ?_⟩
  rintro ⟨a, b⟩ ⟨ha, hbb⟩ ne
  change 0 < a at ha
  change 0 < b at hbb
  apply transfer f hn hx ha hbb hp hb
  rw [he]
  by_cases eq : a = t
  · subst a
    exact lt b hbb (fun h ↦ ne (Prod.ext rfl h))
  obtain ⟨_, hea, lta⟩ := optimal f hn hx ha
  apply lt_of_le_of_lt _ (best a ha eq)
  by_cases eqb : b = second f (avg (y f x)) a
  · subst b
    exact hea.le
  exact (lta b hbb eqb).le

theorem heldShape (f : Family) (hn : 0 < n) (hx : Support f x) (hk : 0 < k) :
    ∀ u, u ∈ Ioi 0 ∧ IsMaxOn (logLik f x k) (Ioi 0) u ↔
      u = second f (avg (y f x)) k := by

  obtain ⟨hb, he, lt⟩ := optimal f hn hx hk
  refine strict_iff (s := Ioi 0) (v := logLik f x k) hb ?_
  intro b hbb ne
  apply transfer f hn hx hk hbb hk hb
  rw [he]
  exact lt b hbb ne

private theorem other_deriv (f : Family) (hn : 0 < n) (hx : Support f x)
    (hb : 0 < b) (t : ℝ) (ht : 0 < t) :
    HasDerivAt (fun s ↦ Gamma.logLik (y f x) s (beta f s b))
      (score f .heldOther (avg (y f x)) (avgLog (y f x)) b t) t := by
  cases f
  · simp only [score, show avgLog (y .gamma x) - log b = log b⁻¹ + avgLog (y .gamma x)
      by rw [log_inv]; ring]
    exact hasDerivAt_heldRate x b⁻¹ ht
  · simp only [score, add_comm _ (log b)]
    exact hasDerivAt_heldRate _ b ht
  · simp only [score, add_comm _ (log b)]
    exact hasDerivAt_heldRate _ b ht
  · have h : ∀ i, 0 < x i := hx
    have D := Nakagami.held_deriv hn h hb ht
    rw [Nakagami.heldGap_formula hn h hb] at D
    have eq : log b - avgLog (Nakagami.squared x) + avg (Nakagami.squared x) / b - 1 =
        avg (Nakagami.squared x) / b - 1 - avgLog (Nakagami.squared x) + log b := by ring
    change HasDerivAt _ (scoreGap t -
      (log b - avgLog (Nakagami.squared x) + avg (Nakagami.squared x) / b - 1)) _
    rw [eq]
    exact D

theorem heldOther (f : Family) (hn : 0 < n) (hx : Support f x) (hb : 0 < b)
    (hl : 0 < l) (hr : 0 < r)
    (hlo : 0 < score f .heldOther (avg (y f x)) (avgLog (y f x)) b l)
    (hhi : score f .heldOther (avg (y f x)) (avgLog (y f x)) b r < 0) :
    ∃ t ∈ Ioo l r, ∀ u, u ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ logLik f x s b) (Ioi 0) u ↔ u = t := by
  have anti : StrictAntiOn (score f .heldOther (avg (y f x)) (avgLog (y f x)) b) (Ioi 0) := by
    intro a ha c hc hac
    cases f
    · exact sub_lt_sub_left (digamma_strictMono ha hc hac) _
    · exact sub_lt_sub_left (digamma_strictMono ha hc hac) _
    · exact sub_lt_sub_left (digamma_strictMono ha hc hac) _
    · exact sub_lt_sub_right (scoreGap_strictAnti ha hc hac) _
  obtain ⟨t, ht, best⟩ := bracket hl hr (other_deriv f hn hx hb) anti hlo hhi
  have hp := hl.trans ht.1
  refine ⟨t, ht, strict_iff (s := Ioi 0) (v := fun s ↦ logLik f x s b) hp ?_⟩
  intro s hs ne
  exact transfer f hn hx hs hb hp hb (best s hs ne)

end
end UnivariateML.Gamma.Profiles
