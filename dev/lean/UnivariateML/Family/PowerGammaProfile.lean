module

public import UnivariateML.Family.GammaProfiles
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-power transformed gamma profiles

Both signs of the power use the same gamma profile. A positive scale
maps to the gamma scale by exponentiating its signed log, so the inverse
map is evaluated at the exact maximizing shape.

## Deviations

The power is held positive. Joint localization assumes a strict score
bracket. No claim about a search budget is made.
-/

@[expose] public section
noncomputable section
namespace UnivariateML.PowerGamma
open Real Set Filter

variable {n : ℕ} {x : Fin n → ℝ} {k p l r : ℝ}

def signed (inv : Bool) (p : ℝ) := if inv then -p else p

def sample (inv : Bool) (x : Fin n → ℝ) (p : ℝ) :=
  fun i ↦ exp (signed inv p * log (x i))

def scale (inv : Bool) (x : Fin n → ℝ) (p t : ℝ) :=
  exp ((log (Gamma.avg (sample inv x p)) - log t) / signed inv p)

def logLik (inv : Bool) (x : Fin n → ℝ) (p t a : ℝ) :=
  if inv then InverseTransformedGamma.logLik x t p a else TransformedGamma.logLik x t p a

theorem avg_pos (inv : Bool) (hn : 0 < n) (x : Fin n → ℝ) (p : ℝ) :
    0 < Gamma.avg (sample inv x p) := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  exact div_pos (Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty)
    (by exact_mod_cast hn)

private def mapped (inv : Bool) (p a : ℝ) := exp (signed inv p * log a)

private theorem recover (inv : Bool) (hn : 0 < n) (x : Fin n → ℝ) (hp : 0 < p)
    (hk : 0 < k) {a : ℝ} (ha : 0 < a) :
    mapped inv p a = Gamma.avg (sample inv x p) / k ↔ a = scale inv x p k := by
  have hs : signed inv p ≠ 0 := by cases inv <;> simp [signed, hp.ne']
  have hm := avg_pos inv hn x p
  rw [← log_injOn_pos.eq_iff (show mapped inv p a ∈ Ioi 0 from exp_pos _)
    (show Gamma.avg (sample inv x p) / k ∈ Ioi 0 from div_pos hm hk),
    ← log_injOn_pos.eq_iff (show a ∈ Ioi 0 from ha)
    (show scale inv x p k ∈ Ioi 0 from exp_pos _),
    mapped, log_exp, log_div hm.ne' hk.ne', scale, log_exp, eq_div_iff hs, mul_comm]

private theorem reduction (inv : Bool) (hn : 0 < n) (x : Fin n → ℝ) (p t a : ℝ) :
    logLik inv x p t a =
      Gamma.Profiles.logLik .gamma (sample inv x p) t (mapped inv p a) +
        (log (signed inv p) + (signed inv p - 1) * Gamma.avgLog x) := by
  have he : logLik inv x p t a = TransformedGamma.logLik x t (signed inv p) a := by
    cases inv
    · rfl
    · simp only [logLik, ite_true, signed, InverseTransformedGamma.logLik,
        TransformedGamma.logLik, log_neg_eq_log, neg_mul, ← mul_neg, neg_sub]
  rw [he, TransformedGamma.logLik_power hn]
  simp only [Gamma.Profiles.logLik, TransformedGamma.powerRate, neg_mul, exp_neg, mapped]
  rfl

private theorem transfer {α : Type} {s : Set α} {u : α} {f g : α → ℝ} {c : ℝ}
    {m : α → α} (hu : u ∈ s) (hm : MapsTo m s s) (he : ∀ a, f a = g (m a) + c)
    (best : ∀ a, a ∈ s ∧ IsMaxOn g s a ↔ a = m u)
    (uniq : ∀ a ∈ s, m a = m u → a = u) (a : α) :
    a ∈ s ∧ IsMaxOn f s a ↔ a = u := by
  have top := ((best (m u)).mpr rfl).2
  constructor
  · rintro ⟨ha, h⟩
    apply uniq a ha
    apply (best (m a)).mp
    have hle : f u ≤ f a := h hu
    rw [he, he, add_le_add_iff_right] at hle
    exact ⟨hm ha, fun _ hb ↦ (top hb).trans hle⟩
  · rintro rfl
    refine ⟨hu, fun b hb ↦ ?_⟩
    change f b ≤ f a
    rw [he, he]
    exact add_le_add_left (top (hm hb)) _

private theorem support (inv : Bool) (x : Fin n → ℝ) (p : ℝ) :
    Gamma.Profiles.Support .gamma (sample inv x p) := by
  intro i
  simp [sample, exp_pos]

theorem heldShape (inv : Bool) (hn : 0 < n) (_hx : ∀ i, 0 < x i) (hp : 0 < p)
    (hk : 0 < k) :
    ∀ a, a ∈ Ioi 0 ∧ IsMaxOn (logLik inv x p k) (Ioi 0) a ↔ a = scale inv x p k := by
  have pos : 0 < scale inv x p k := exp_pos _
  have eq := (recover inv hn x hp hk pos).mpr rfl
  refine transfer (m := mapped inv p) (g := Gamma.Profiles.logLik .gamma (sample inv x p) k)
    pos (fun _ _ ↦ exp_pos _) (reduction inv hn x p k) ?_ ?_
  · rw [eq]
    exact Gamma.Profiles.heldShape .gamma hn (support inv x p) hk
  · exact fun a ha h ↦ (recover inv hn x hp hk ha).mp (h.trans eq)

theorem joint (inv : Bool) (hn : 0 < n) (_hx : ∀ i, 0 < x i) (hp : 0 < p)
    (hl : 0 < l) (hr : 0 < r)
    (hlo : 0 < Gamma.scoreGap l - (log (Gamma.avg (sample inv x p)) -
      Gamma.avg (fun i ↦ signed inv p * log (x i))))
    (hhi : Gamma.scoreGap r - (log (Gamma.avg (sample inv x p)) -
      Gamma.avg (fun i ↦ signed inv p * log (x i))) < 0) :
    ∃ t ∈ Ioo l r, ∀ q : ℝ × ℝ, q ∈ Gamma.domain ∧
      IsMaxOn (fun z : ℝ × ℝ ↦ logLik inv x p z.1 z.2) Gamma.domain q ↔
      q = (t, scale inv x p t) := by
  have he : Gamma.avgLog (sample inv x p) = Gamma.avg (fun i ↦ signed inv p * log (x i)) := by
    simp [Gamma.avgLog, sample]
  rw [← he] at hlo hhi
  obtain ⟨t, ht, best⟩ := Gamma.Profiles.joint .gamma hn (support inv x p) hl hr hlo hhi
  have hk := hl.trans ht.1
  have pos : 0 < scale inv x p t := exp_pos _
  have eq := (recover inv hn x hp hk pos).mpr rfl
  refine ⟨t, ht, transfer (m := fun z ↦ (z.1, mapped inv p z.2))
    (g := fun z ↦ Gamma.Profiles.logLik .gamma (sample inv x p) z.1 z.2)
    ⟨hk, pos⟩ (fun _ h ↦ ⟨h.1, exp_pos _⟩) (fun z ↦ reduction inv hn x p z.1 z.2) ?_ ?_⟩
  · simp only [eq]
    exact best
  · intro a ha h
    have fst := congrArg Prod.fst h
    have snd := congrArg Prod.snd h
    exact Prod.ext fst
      ((recover inv hn x hp hk ha.2).mp (snd.trans eq))

theorem constant_unbounded (inv : Bool) (hn : 0 < n) (c : ℝ) (hp : 0 < p) :
    Tendsto (fun t ↦ logLik inv (fun _ : Fin n ↦ c) p t
      (scale inv (fun _ : Fin n ↦ c) p t)) atTop atTop := by
  let x := fun _ : Fin n ↦ c
  let d := exp (signed inv p * log c)
  have hd : 0 < d := exp_pos _
  have hav : Gamma.avg (sample inv x p) = d := by
    simp [Gamma.avg, sample, x, d, (show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne')]
  refine (tendsto_atTop_add_const_right atTop
    (log (signed inv p) + (signed inv p - 1) * Gamma.avgLog x)
    (Gamma.constant_unbounded hn hd)).congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  change Gamma.logLik (fun _ : Fin n ↦ d) t (t / d) + _ = logLik inv x p t (scale inv x p t)
  have eq := (recover inv hn x hp ht (a := scale inv x p t) (exp_pos _)).mpr rfl
  rw [reduction inv hn, eq, hav, Gamma.Profiles.logLik, inv_div]
  rfl

end UnivariateML.PowerGamma
