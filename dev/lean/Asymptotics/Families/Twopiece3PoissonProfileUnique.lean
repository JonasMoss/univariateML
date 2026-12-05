module
public import Asymptotics.Families.Twopiece2UniformProfile
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Topology.Algebra.InfiniteSum.Real
import Mathlib.MeasureTheory.Measure.Typeclasses.NullSingletonClass

set_option linter.style.header false
@[expose] public section
open Real Set MeasureTheory Filter Topology
namespace Asymptotics.Twopiece3PoissonProfileUnique

/-- Strict decreasing differences order all maximizers at two distinct
values of the perturbing scalar. Consequently, at most countably many
perturbation values have a non-singleton maximizing set. This does not
require concavity of the objective in its fitted coordinate. -/
theorem countable_ties (F : ℝ → ℝ → ℝ) (D K : Set ℝ)
    (h : ∀ a∈D, ∀ b∈D, a<b → ∀ s∈K, ∀ t∈K, s<t →
      F b t-F a t<F b s-F a s) :
    {a | a∈D ∧ ∃ s∈K, ∃ t∈K, s<t ∧ IsMaxOn (F a) K s ∧ IsMaxOn (F a) K t}.Countable := by
  classical
  let A := {a | a∈D ∧ ∃ s∈K, ∃ t∈K, s<t ∧ IsMaxOn (F a) K s ∧ IsMaxOn (F a) K t}
  have hsep {a b : ℝ} (ha : a∈D) (hb : b∈D) (hab : a<b)
      {s t : ℝ} (hs : s∈K) (ht : t∈K)
      (hsa : IsMaxOn (F a) K s) (htb : IsMaxOn (F b) K t) : t≤s := by
    by_contra! hst
    have hh := h a ha b hb hab s hs t ht hst
    have h1 : F a t≤F a s := hsa ht
    have h2 : F b s≤F b t := htb hs
    exact (not_lt_of_ge (show F b s-F a s≤F b t-F a t by linarith [h1,h2])) hh
  have hQ (a : A) : ∃ q : ℚ, ∃ s∈K, ∃ t∈K,
      s<(q:ℝ) ∧ (q:ℝ)<t ∧ IsMaxOn (F a) K s ∧ IsMaxOn (F a) K t := by
    obtain ⟨_,s,hs,t,ht,hst,hm,hn⟩ := a.property
    obtain ⟨q,hq,hq'⟩ := exists_rat_btwn hst
    exact ⟨q,s,hs,t,ht,hq,hq',hm,hn⟩
  choose q hq using hQ
  have hinj : Function.Injective q := by
    intro a b hab
    apply Subtype.ext
    by_contra! hne
    obtain ⟨s,hs,t,ht,hsq,hqt,hm,hn⟩ := hq a
    obtain ⟨u,hu,v,hv,huq,hqv,ho,hp⟩ := hq b
    rw [hab] at hsq hqt
    rcases lt_or_gt_of_ne hne with hlt|hlt
    · have hle := hsep a.property.1 b.property.1 hlt hs hv hm hp
      linarith
    · have hle := hsep b.property.1 a.property.1 hlt hu ht ho hn
      linarith
  have : Countable A := hinj.countable
  exact Set.to_countable A

noncomputable def tailSum (u : ℕ→ℝ) (τ : ℝ) := ∑' i,exp (-u i/τ)

/-- The part of the profiled likelihood that depends on the first edge
mark. For the free-location symmetric model use weight 1/2; for a
held location use weight 1. Remaining terms are arbitrary in shape. -/
noncomputable def profile (u : ℕ→ℝ) (c : ℝ) (C : ℝ→ℝ) (t τ : ℝ) :=
  C τ + if τ=0 then c*t else -c*τ*log (exp (-t/τ)+tailSum u τ)

noncomputable def weight (u : ℕ→ℝ) (t τ : ℝ) :=
  if τ=0 then 1 else (1+∑' i,exp ((t-u i)/τ))⁻¹

theorem tailSum_positive (u : ℕ→ℝ) {τ : ℝ}
    (hs : Summable (fun i ↦ exp (-u i/τ))) : 0<tailSum u τ := by
  exact (exp_pos (-u 0/τ)).trans_le (hs.le_tsum 0 (fun _ _ ↦ (exp_pos _).le))

theorem relative_sum_eq (u : ℕ→ℝ) (t τ : ℝ) :
    (∑' i,exp ((t-u i)/τ))=exp (t/τ)*tailSum u τ := by
  unfold tailSum
  rw [← tsum_mul_left]
  apply tsum_congr
  intro i
  rw [← exp_add]
  congr 1
  ring

theorem profile_derivative (u : ℕ→ℝ) (c : ℝ) (C : ℝ→ℝ) (t : ℝ) {τ : ℝ}
    (hτ : 0≤τ) (hs : τ≠0 → Summable (fun i ↦ exp (-u i/τ))) :
    HasDerivAt (fun a ↦ profile u c C a τ) (c*weight u t τ) t := by
  by_cases h : τ=0
  · simp [profile,weight,h]
    simpa using ((hasDerivAt_id t).const_mul c).const_add (C 0)
  · have hτp : 0<τ := lt_of_le_of_ne hτ (Ne.symm h)
    have hp : 0<exp (-t/τ)+tailSum u τ :=
      add_pos (exp_pos _) (tailSum_positive u (hs h))
    have hd := ((((hasDerivAt_id t).neg.div_const τ).exp.add_const (tailSum u τ)).log hp.ne').const_mul (-c*τ)
    have h' := hd.const_add (C τ)
    convert h' using 1
    · funext a
      simp [profile,h]
    · simp only [weight,ite_eq_right h,relative_sum_eq]
      have he : exp (t/τ)*exp (-t/τ)=1 := by rw [← exp_add,show t/τ+ -t/τ=0 by ring,exp_zero]
      have heq : 1+exp (t/τ)*tailSum u τ=exp (t/τ)*(exp (-t/τ)+tailSum u τ) := by rw [mul_add,he]
      rw [heq]
      simp only [Pi.neg_apply,id_eq]
      field_simp [h,hp.ne',(exp_pos (t/τ)).ne']
      rw [mul_assoc,exp_neg,mul_inv_cancel₀ (exp_pos _).ne',mul_one]

/-- The weight of a unique first mark strictly decreases with the
positive local inverse-shape coordinate; the zero face has weight one. -/
theorem weight_strictAnti (u : ℕ→ℝ) {t s τ : ℝ} (ht : ∀ i,t<u i)
    (hs : 0≤s) (hst : s<τ)
    (hS : s≠0 → Summable (fun i ↦ exp (-u i/s)))
    (hT : Summable (fun i ↦ exp (-u i/τ))) :
    weight u t τ<weight u t s := by
  have hτ : 0<τ := hs.trans_lt hst
  have hrel (a : ℝ) (ha : Summable (fun i ↦ exp (-u i/a))) :
      Summable (fun i ↦ exp ((t-u i)/a)) := by
    convert ha.mul_left (exp (t/a)) using 1
    funext i
    rw [← exp_add]
    congr 1
    ring
  have hpos (a : ℝ) (ha : Summable (fun i ↦ exp ((t-u i)/a))) :
      0<∑' i,exp ((t-u i)/a) :=
    (exp_pos ((t-u 0)/a)).trans_le (ha.le_tsum 0 (fun _ _ ↦ (exp_pos _).le))
  rw [weight,ite_eq_right hτ.ne']
  by_cases hz : s=0
  · rw [weight,ite_eq_left hz]
    exact inv_lt_one_of_one_lt₀ (by linarith [hpos τ (hrel τ hT)])
  · rw [weight,ite_eq_right hz]
    have hsp : 0<s := lt_of_le_of_ne hs (Ne.symm hz)
    have hlt (i : ℕ) : exp ((t-u i)/s)<exp ((t-u i)/τ) := by
      apply exp_lt_exp.mpr
      apply (div_lt_div_iff₀ hsp hτ).2
      nlinarith only [mul_neg_of_neg_of_pos (sub_neg.mpr (ht i)) (sub_pos.mpr hst)]
    have hsum := Summable.tsum_lt_tsum (fun i ↦ (hlt i).le) (hlt 0)
      (hrel s (hS hz)) (hrel τ hT)
    exact (inv_lt_inv₀ (by linarith [hpos τ (hrel τ hT)]) (by linarith [hpos s (hrel s (hS hz))])).2 (by linarith)

/-- For every fixed tail configuration with all other marks above d,
the first mark in (-∞,d) yields a unique profiled argmax except for
a countable set. The hard-edge zero shape is included. -/
theorem first_mark_countable_ties (u : ℕ→ℝ) {d c : ℝ}
    (hc : 0<c) (hu : ∀ i,d≤u i) (C : ℝ→ℝ) (K : Set ℝ)
    (hK : K⊆Ici 0)
    (hs : ∀ τ∈K, τ≠0 → Summable (fun i ↦ exp (-u i/τ))) :
    {t | t<d ∧ ∃ s∈K, ∃ τ∈K, s<τ ∧
      IsMaxOn (profile u c C t) K s ∧ IsMaxOn (profile u c C t) K τ}.Countable := by
  apply countable_ties (profile u c C) (Iio d) K
  intro a ha b hb hab s hS τ hT hst
  let G (t : ℝ) := profile u c C t τ-profile u c C t s
  have hD (t : ℝ) : HasDerivAt G (c*(weight u t τ-weight u t s)) t := by
    convert (profile_derivative u c C t (hK hT) (hs τ hT)).sub
      (profile_derivative u c C t (hK hS) (hs s hS)) using 1 <;> ring
  have hanti : StrictAntiOn G (Iio d) := by
    apply strictAntiOn_of_deriv_neg (convex_Iio d) (fun t _ ↦ (hD t).continuousAt.continuousWithinAt)
    intro t ht
    rw [(hD t).deriv]
    have ht' : t<d := by simpa using (interior_subset ht : t∈Iio d)
    exact mul_neg_of_pos_of_neg hc (sub_neg.mpr
      (weight_strictAnti u (fun i ↦ ht'.trans_le (hu i)) (hK hS) hst (hs s hS)
        (hs τ hT (lt_of_le_of_lt (hK hS) hst).ne')))
  have h := hanti ha hb hab
  dsimp [G] at h
  linarith

#print axioms first_mark_countable_ties
end Asymptotics.Twopiece3PoissonProfileUnique
