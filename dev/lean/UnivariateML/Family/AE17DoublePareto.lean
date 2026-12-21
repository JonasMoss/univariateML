module

public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.DoublePareto
public import UnivariateML.Family.LocScaleDoublePareto

import Mathlib.MeasureTheory.Measure.Haar.Disintegration
import Mathlib.MeasureTheory.Function.Jacobian
import Mathlib.Tactic

set_option linter.style.header false

/-! Fixed-count almost-everywhere uniqueness for the double Pareto fits: all
free, held left rate, and held right rate. The held rate is any positive
constant fixed before the sample.

The likelihoods and domains are those of `DoublePareto.joint_maximizers`,
`LocScaleDoublePareto.held_left_maximizers` and
`LocScaleDoublePareto.held_right_maximizers`. There is no cutoff on the number
of levels and the levels need not be assumed distinct.

The first three theorems use the log sample. The last three use the positive
sample itself, with the mean of `DoublePareto.logDensity` and a positive scale.

The proof does not compare gradients. Two winning kinks lie at observed levels
with a level `k` below both. Moving level `k` alone changes both left
deviations by the same amount and no right deviation. Since the optimal height
is strictly convex in the left deviation, the two heights agree for at most one
position of level `k`, so the ties are null by Fubini. The fit with held left
rate is the reflection of the one with held right rate. -/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE17DoublePareto

open DoublePareto UnivariateML.AE5Lomax

noncomputable section

variable {n N : ℕ}

private theorem convex_cross {g : ℝ → ℝ} (hg : StrictConvexOn ℝ (Ioi 0) g)
    {x y d : ℝ} (hx : 0 < x) (hxy : x < y) (hd : 0 < d) :
    g y + g (x + d) < g x + g (y + d) := by
  have hD : 0 < y + d - x := by linarith
  have hu : 0 < d / (y + d - x) := by positivity
  have hv : 0 < (y - x) / (y + d - x) := div_pos (by linarith) hD
  have hs : d / (y + d - x) + (y - x) / (y + d - x) = 1 := by field_simp; ring
  have hx' : x ∈ Ioi (0 : ℝ) := hx
  have hy' : y + d ∈ Ioi (0 : ℝ) := show 0 < y + d by linarith
  have hne : x ≠ y + d := by linarith
  have h1 := hg.2 hx' hy' hne hu hv hs
  have h2 := hg.2 hx' hy' hne hv hu (by rw [add_comm]; exact hs)
  simp only [smul_eq_mul] at h1 h2
  have e1 : d / (y + d - x) * x + (y - x) / (y + d - x) * (y + d) = y := by
    field_simp; ring
  have e2 : (y - x) / (y + d - x) * x + d / (y + d - x) * (y + d) = x + d := by
    field_simp; ring
  rw [e1] at h1
  rw [e2] at h2
  have e3 : d / (y + d - x) * g x + (y - x) / (y + d - x) * g (y + d) +
      ((y - x) / (y + d - x) * g x + d / (y + d - x) * g (y + d)) = g x + g (y + d) := by
    linear_combination (g x + g (y + d)) * hs
  linarith

private theorem left_lt {z : Fin N → ℝ} {c d : ℝ} (hcd : c < d) {r : Fin N} (hr : z r ≤ c) :
    left z c < left z d := by
  have hN : (0 : ℝ) < N := by exact_mod_cast r.pos
  unfold left mean
  refine (div_lt_div_iff_of_pos_right hN).2 (Finset.sum_lt_sum
    (fun _ _ ↦ max_le_max (sub_le_sub_right hcd.le _) le_rfl) ⟨r, Finset.mem_univ r, ?_⟩)
  rw [max_eq_left (by linarith), max_eq_left (by linarith)]
  linarith

private theorem continuous_left (σ : Fin N → Fin n) (i : Fin n) :
    Continuous fun x : Fin n → ℝ ↦ left (x ∘ σ) (x i) := by
  unfold left mean
  simp only [Function.comp_apply]
  fun_prop

private theorem continuous_right (σ : Fin N → Fin n) (i : Fin n) :
    Continuous fun x : Fin n → ℝ ↦ right (x ∘ σ) (x i) := by
  unfold right mean
  simp only [Function.comp_apply]
  fun_prop

/-- Moving a level that stays below `c` shifts the left deviation at `c`. -/
private theorem left_shift (σ : Fin N → Fin n) (x : Fin n → ℝ) {k : Fin n} {c s : ℝ}
    (h : x k < c) (hs : x k + s < c) :
    left ((x + (Pi.single k s : Fin n → ℝ)) ∘ σ) c =
      left (x ∘ σ) c - (Finset.univ.filter fun r ↦ σ r = k).card / N * s := by
  have ht (r : Fin N) : max (c - (x + (Pi.single k s : Fin n → ℝ)) (σ r)) 0 =
      max (c - x (σ r)) 0 - if σ r = k then s else 0 := by
    by_cases hr : σ r = k
    · rw [ite_eq_left hr, hr, Pi.add_apply, Pi.single_eq_same,
        max_eq_left (by linarith), max_eq_left (by linarith)]
      ring
    · rw [ite_eq_right hr, Pi.add_apply, Pi.single_eq_of_ne hr, add_zero, sub_zero]
  unfold left mean
  simp only [Function.comp_apply, ht, Finset.sum_sub_distrib]
  rw [← Finset.sum_filter, Finset.sum_const, nsmul_eq_mul]
  ring

private theorem right_shift (σ : Fin N → Fin n) (x : Fin n → ℝ) {k : Fin n} {c s : ℝ}
    (h : x k < c) (hs : x k + s < c) :
    right ((x + (Pi.single k s : Fin n → ℝ)) ∘ σ) c = right (x ∘ σ) c := by
  unfold right mean
  congr 1
  refine Finset.sum_congr rfl fun r _ ↦ ?_
  simp only [Function.comp_apply]
  by_cases hr : σ r = k
  · rw [hr, Pi.add_apply, Pi.single_eq_same, max_eq_right (by linarith),
      max_eq_right (by linarith)]
  · rw [Pi.add_apply, Pi.single_eq_of_ne hr, add_zero]

/-- Two kinks `c < d` above level `k` that tie no longer tie after level `k` moves up. -/
private theorem no_second_tie (σ : Fin N → Fin n) (hσ : Function.Surjective σ) {g h : ℝ → ℝ}
    (hg : StrictConvexOn ℝ (Ioi 0) g) {i j k : Fin n} {x : Fin n → ℝ}
    (hx : x k < x i ∧ x i < x j)
    (he : g (left (x ∘ σ) (x i)) + h (right (x ∘ σ) (x i)) =
      g (left (x ∘ σ) (x j)) + h (right (x ∘ σ) (x j)))
    {s : ℝ} (hs : 0 < s) {y : Fin n → ℝ} (hy : y = x + (Pi.single k s : Fin n → ℝ))
    (hyU : y k < y i ∧ y i < y j)
    (he' : g (left (y ∘ σ) (y i)) + h (right (y ∘ σ) (y i)) =
      g (left (y ∘ σ) (y j)) + h (right (y ∘ σ) (y j))) : False := by
  classical
  obtain ⟨hki, hij⟩ := hx
  have hik : i ≠ k := by rintro rfl; exact lt_irrefl _ hki
  have hjk : j ≠ k := by rintro rfl; exact lt_irrefl _ (hki.trans hij)
  have ei : y i = x i := by rw [hy, Pi.add_apply, Pi.single_eq_of_ne hik, add_zero]
  have ej : y j = x j := by rw [hy, Pi.add_apply, Pi.single_eq_of_ne hjk, add_zero]
  have ek : y k = x k + s := by rw [hy, Pi.add_apply, Pi.single_eq_same]
  rw [ei, ej] at he' hyU
  have hk : x k + s < x i := ek ▸ hyU.1
  obtain ⟨r, hr⟩ := hσ k
  have hm : 0 < ((Finset.univ.filter fun r ↦ σ r = k).card : ℝ) / N * s := by
    have h1 : 0 < (Finset.univ.filter fun r ↦ σ r = k).card :=
      Finset.card_pos.mpr ⟨r, by simp [hr]⟩
    have h2 := r.pos
    positivity
  have hLi := left_shift σ x hki hk
  have hLj := left_shift σ x (hki.trans hij) (hk.trans hij)
  have hRi := right_shift σ x hki hk
  have hRj := right_shift σ x (hki.trans hij) (hk.trans hij)
  rw [← hy] at hLi hLj hRi hRj
  have hyr : (y ∘ σ) r < x i := by rw [Function.comp_apply, hr]; exact hyU.1
  have hcross := convex_cross hg ((left_pos_iff _ _).2 ⟨r, hyr⟩) (left_lt hij hyr.le) hm
  rw [hLi, hLj, sub_add_cancel, sub_add_cancel, ← hLi, ← hLj] at hcross
  rw [hRi, hRj] at he'
  linarith

/-- Two kinks above a common level tie only on a null set, for every height
that is strictly convex in the left deviation. -/
private theorem tie_null (σ : Fin N → Fin n) (hσ : Function.Surjective σ) {g h : ℝ → ℝ}
    (hg : StrictConvexOn ℝ (Ioi 0) g) (hh : Continuous h) (i j k : Fin n) :
    ∀ᵐ x : Fin n → ℝ, ¬ ((x k < x i ∧ x i < x j) ∧
      g (left (x ∘ σ) (x i)) + h (right (x ∘ σ) (x i)) =
        g (left (x ∘ σ) (x j)) + h (right (x ∘ σ) (x j))) := by
  classical
  let U : Set (Fin n → ℝ) := {x | x k < x i ∧ x i < x j}
  let F (x : Fin n → ℝ) : ℝ := g (left (x ∘ σ) (x i)) + h (right (x ∘ σ) (x i)) -
    (g (left (x ∘ σ) (x j)) + h (right (x ∘ σ) (x j)))
  have hU : IsOpen U := (isOpen_lt (continuous_apply k) (continuous_apply i)).inter
    (isOpen_lt (continuous_apply i) (continuous_apply j))
  have hpos {x : Fin n → ℝ} {c : ℝ} (hc : x k < c) : 0 < left (x ∘ σ) c := by
    obtain ⟨r, hr⟩ := hσ k
    exact (left_pos_iff _ _).2 ⟨r, by simpa [hr] using hc⟩
  have hgc : ContinuousOn g (Ioi 0) := hg.convexOn.continuousOn isOpen_Ioi
  have hF : ContinuousOn F U :=
    ((hgc.comp (continuous_left σ i).continuousOn fun x (hx : x ∈ U) ↦ hpos hx.1).add
      (hh.comp (continuous_right σ i)).continuousOn).sub
    ((hgc.comp (continuous_left σ j).continuousOn fun x (hx : x ∈ U) ↦ hpos (hx.1.trans hx.2)).add
      (hh.comp (continuous_right σ j)).continuousOn)
  let B : Set (Fin n → ℝ) := {x | x ∈ U ∧ F x = 0}
  have hB : MeasurableSet B := by
    have he : B = U \ (U ∩ F ⁻¹' {0}ᶜ) := by
      ext x
      simp only [B, mem_ofPred_eq, mem_sdiff, mem_inter_iff, mem_preimage, mem_compl_iff,
        mem_singleton_iff]
      tauto
    rw [he]
    exact hU.measurableSet.diff
      (hF.isOpen_inter_preimage hU isClosed_singleton.isOpen_compl).measurableSet
  have hstep {x : Fin n → ℝ} (hx : x ∈ B) {s : ℝ} (hs : 0 < s) :
      x + (Pi.single k s : Fin n → ℝ) ∉ B := fun hx' ↦
    no_second_tie σ hσ hg hx.1 (sub_eq_zero.mp hx.2) hs rfl hx'.1 (sub_eq_zero.mp hx'.2)
  have hae : ∀ᵐ x : Fin n → ℝ, x ∈ Bᶜ := by
    refine ae_mem_of_ae_add_linearMap_mem (LinearMap.single ℝ (fun _ : Fin n ↦ ℝ) k)
      (volume : Measure ℝ) volume hB.compl fun x ↦ ?_
    have hsub : {s : ℝ | x + (Pi.single k s : Fin n → ℝ) ∈ B}.Subsingleton := by
      have key {s t : ℝ} (hs : x + (Pi.single k s : Fin n → ℝ) ∈ B)
          (ht : x + (Pi.single k t : Fin n → ℝ) ∈ B) :
          ¬ s < t := by
        intro hst
        apply hstep hs (sub_pos.mpr hst)
        rwa [add_assoc, ← Pi.single_add, add_sub_cancel]
      intro s hs t ht
      exact le_antisymm (not_lt.mp (key ht hs)) (not_lt.mp (key hs ht))
    have h0 := hsub.measure_zero (volume : Measure ℝ)
    rw [ae_iff]
    simpa using h0
  filter_upwards [hae] with x hx hx'
  exact hx ⟨hx'.1, sub_eq_zero.mpr hx'.2⟩

private def index (w : Fin n → ℕ) (j : Fin (Fintype.card (Σ i, Fin (w i)))) : Fin n :=
  ((Fintype.equivFin (Σ i, Fin (w i))).symm j).1

private theorem expanded_eq (w : Fin n → ℕ) (x : Fin n → ℝ) : expanded w x = x ∘ index w := rfl

private theorem index_surjective {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) :
    Function.Surjective (index w) := fun i ↦
  ⟨Fintype.equivFin (Σ i, Fin (w i)) ⟨i, ⟨0, hw i⟩⟩, by simp [index]⟩

private theorem card_pos {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    0 < Fintype.card (Σ i, Fin (w i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨⟨0, hn⟩, ⟨0, hw _⟩⟩⟩

private theorem attained_iff {α : Type*} {P : α → Prop} (h : ∀ p q, P p → P q → p = q) :
    (∃ p, P p) ↔ ∃! p, P p :=
  ⟨fun ⟨p, hp⟩ ↦ ⟨p, hp, fun q hq ↦ h q p hq hp⟩, fun h ↦ h.exists⟩

/-! ### All free -/

private theorem no_constant_max {z : Fin N → ℝ} (hz : ¬ Nonconstant z) (p : ℝ × (ℝ × ℝ)) :
    ¬ IsMaxOn (jointLik z) domain p := by
  intro hm
  obtain ⟨c, rfl⟩ : ∃ c, z = fun _ ↦ c := by
    rcases Nat.eq_zero_or_pos N with rfl | hN
    · exact ⟨0, Subsingleton.elim _ _⟩
    · refine ⟨z ⟨0, hN⟩, funext fun i ↦ ?_⟩
      unfold Nonconstant at hz
      push Not at hz
      exact le_antisymm (hz _ _) (hz _ _)
  obtain ⟨a, b, ha, hb, hab⟩ := constant_unbounded (n := N) c (jointLik (fun _ ↦ c) p)
  exact hab.not_ge (hm (show (c, a, b) ∈ domain from ⟨mem_univ _, ha, hb⟩))

/-- For every fixed positive-count vector, almost every log sample has at most
one global double Pareto maximizer, so a fit is attained exactly when it is unique. -/
theorem ae_unique_all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ z : Fin n → ℝ,
      let y := expanded w z
      (∀ p q, (p ∈ domain ∧ IsMaxOn (jointLik y) domain p) →
        (q ∈ domain ∧ IsMaxOn (jointLik y) domain q) → p = q) ∧
      ((∃ p, p ∈ domain ∧ IsMaxOn (jointLik y) domain p) ↔
        ∃! p, p ∈ domain ∧ IsMaxOn (jointLik y) domain p) := by
  have hsqrt : StrictConvexOn ℝ (Ioi 0) fun t ↦ -√t :=
    (strictConcaveOn_sqrt.subset Ioi_subset_Ici_self (convex_Ioi 0)).neg
  have hae := ae_all_iff.2 fun i ↦ ae_all_iff.2 fun j ↦ ae_all_iff.2 fun k ↦
    tie_null (index w) (index_surjective hw) hsqrt
      (h := fun t ↦ -√t) continuous_sqrt.neg i j k
  filter_upwards [hae] with z hz
  dsimp only
  rw [expanded_eq]
  have key {p q : ℝ × (ℝ × ℝ)}
      (hp : p ∈ domain ∧ IsMaxOn (jointLik (z ∘ index w)) domain p)
      (hq : q ∈ domain ∧ IsMaxOn (jointLik (z ∘ index w)) domain q) : ¬ p.1 < q.1 := by
    intro hlt
    by_cases hnc : Nonconstant (z ∘ index w)
    · obtain ⟨⟨r, hr⟩, ⟨t, ht⟩, -, hpm, -⟩ := (joint_maximizers hnc p).1 hp
      obtain ⟨⟨s, hs⟩, ⟨t', ht'⟩, -, hqm, -⟩ := (joint_maximizers hnc q).1 hq
      have he : profile (z ∘ index w) p.1 = profile (z ∘ index w) q.1 :=
        le_antisymm (hr ▸ hqm r) (hs ▸ hpm s)
      have hposr {c : ℝ} (h : ∃ i, (z ∘ index w) i < c) :
          0 < radius (left (z ∘ index w) c) (right (z ∘ index w) c) :=
        add_pos_of_pos_of_nonneg (sqrt_pos.2 ((left_pos_iff _ _).2 h)) (sqrt_nonneg _)
      have hrad := log_injOn_pos (hposr ⟨t, ht⟩) (hposr ⟨t', ht'⟩) (by
        unfold profile height at he; linarith)
      unfold radius at hrad
      simp only [Function.comp_apply] at hr hs ht
      apply hz (index w r) (index w s) (index w t)
      rw [hr, hs]
      exact ⟨⟨ht, hlt⟩, by linarith⟩
    · exact no_constant_max hnc p hp.2
  have huniq : ∀ p q, (p ∈ domain ∧ IsMaxOn (jointLik (z ∘ index w)) domain p) →
      (q ∈ domain ∧ IsMaxOn (jointLik (z ∘ index w)) domain q) → p = q := by
    intro p q hp hq
    have h1 : p.1 = q.1 := le_antisymm (not_lt.mp (key hq hp)) (not_lt.mp (key hp hq))
    by_cases hnc : Nonconstant (z ∘ index w)
    · exact Prod.ext h1 (((joint_maximizers hnc p).1 hp).2.2.2.2.trans
        (h1 ▸ ((joint_maximizers hnc q).1 hq).2.2.2.2.symm))
    · exact (no_constant_max hnc p hp.2).elim
  exact ⟨huniq, attained_iff huniq⟩

/-! ### Right rate held -/

private theorem rate_score {L b a : ℝ} (hb : 0 < b) (ha : 0 < a)
    (hm : IsMaxOn (fun t ↦ objective L 0 t b) (Ioi 0) a) : b / (a * (a + b)) = L := by
  have haux : (fun t ↦ objective L 0 t b) =ᶠ[nhds a]
      fun t ↦ log t + log b - log (t + b) - t * L := by
    filter_upwards [Ioi_mem_nhds ha] with t ht
    have ht : 0 < t := ht
    unfold objective
    rw [log_div (mul_pos ht hb).ne' (add_pos ht hb).ne', log_mul ht.ne' hb.ne']
    ring
  have hd : HasDerivAt (fun t ↦ objective L 0 t b) (b / (a * (a + b)) - L) a := by
    apply HasDerivAt.congr_of_eventuallyEq _ haux
    have h := ((((hasDerivAt_id a).log ha.ne').add_const (log b)).sub
      (((hasDerivAt_id a).add_const b).log (add_pos ha hb).ne')).sub
      ((hasDerivAt_id a).mul_const L)
    refine h.congr_deriv ?_
    simp only [id_eq, one_mul]
    field_simp
    ring
  exact sub_eq_zero.mp ((hm.isLocalMax (Ioi_mem_nhds ha)).hasDerivAt_eq_zero hd)

/-- The optimal height over the free left rate, without its right deviation term. -/
private def best (b L : ℝ) : ℝ := sSup ((fun a ↦ objective L 0 a b) '' Ioi 0)

private theorem best_eq {b L a : ℝ} (ha : 0 < a)
    (hm : IsMaxOn (fun t ↦ objective L 0 t b) (Ioi 0) a) : best b L = objective L 0 a b :=
  IsGreatest.csSup_eq ⟨⟨a, ha, rfl⟩, by rintro _ ⟨t, ht, rfl⟩; exact hm ht⟩

private theorem best_strictConvex {b : ℝ} (hb : 0 < b) : StrictConvexOn ℝ (Ioi 0) (best b) := by
  refine ⟨convex_Ioi 0, ?_⟩
  intro x hx y hy hxy u v hu hv huv
  simp only [smul_eq_mul]
  have hx : 0 < x := hx
  have hy : 0 < y := hy
  have hm : 0 < u * x + v * y := by positivity
  obtain ⟨a, ⟨ha, hma⟩, -⟩ := HeldSweepDoublePareto.held_right_rate_unique (R := 0) hb hm
  have hsa := rate_score hb ha hma
  have bound {t : ℝ} (ht : 0 < t) (hne : t ≠ u * x + v * y) :
      objective t 0 a b < best b t := by
    obtain ⟨c, ⟨hc, hmc⟩, -⟩ := HeldSweepDoublePareto.held_right_rate_unique (R := 0) hb ht
    rw [best_eq hc hmc]
    refine lt_of_le_of_ne (hmc ha) fun he ↦ hne ?_
    rw [← hsa]
    exact (rate_score hb ha fun s hs ↦ (hmc hs).trans_eq he.symm).symm
  have h1 := bound hx (by
    intro h
    exact hxy (mul_left_cancel₀ hv.ne' (by linear_combination h + x * huv)))
  have h2 := bound hy (by
    intro h
    exact hxy (mul_left_cancel₀ hu.ne' (by linear_combination -(y * huv) - h)))
  rw [best_eq ha hma]
  have he : objective (u * x + v * y) 0 a b = u * objective x 0 a b + v * objective y 0 a b := by
    unfold objective
    linear_combination -(log (a * b / (a + b))) * huv
  rw [he]
  exact add_lt_add (mul_lt_mul_of_pos_left h1 hu) (mul_lt_mul_of_pos_left h2 hv)

private theorem objective_right (L R a b : ℝ) :
    objective L R a b = objective L 0 a b + -(b * R) := by
  unfold objective
  ring

/-- With the right rate held at any positive constant, almost every log sample has at
most one global maximizer, so a fit is attained exactly when it is unique. -/
theorem ae_unique_held_right (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {b : ℝ} (hb : 0 < b) :
    ∀ᵐ z : Fin n → ℝ,
      let y := expanded w z
      let W := fun p : ℝ × ℝ ↦
        0 < p.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y p.1 p.2 b
      (∀ p q, W p → W q → p = q) ∧ ((∃ p, W p) ↔ ∃! p, W p) := by
  have hae := ae_all_iff.2 fun i ↦ ae_all_iff.2 fun j ↦ ae_all_iff.2 fun k ↦
    tie_null (index w) (index_surjective hw) (best_strictConvex hb)
      (h := fun R ↦ -(b * R)) (by fun_prop) i j k
  filter_upwards [hae] with z hz
  dsimp only
  rw [expanded_eq]
  let y := z ∘ index w
  have hN := card_pos hw hn
  obtain ⟨l, -, hl⟩ := Finset.exists_min_image Finset.univ y ⟨⟨0, hN⟩, Finset.mem_univ _⟩
  have facts {p : ℝ × ℝ}
      (hp : 0 < p.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y p.1 p.2 b) :
      p.1 ∈ range y ∧ 0 < left y p.1 ∧
        logLik y p.1 p.2 b = best b (left y p.1) + -(b * right y p.1) := by
    obtain ⟨⟨hr, hL, ha, hm⟩, -⟩ := (LocScaleDoublePareto.held_right_maximizers hN hb
      (fun i ↦ hl i (Finset.mem_univ i)) p.1 p.2).1 hp
    refine ⟨hr, hL, ?_⟩
    rw [logLik, objective_right, best_eq ha]
    intro t ht
    have := hm ht
    simpa only [mem_ofPred_eq, objective_right (left y p.1) (right y p.1),
      add_le_add_iff_right] using this
  have key {p q : ℝ × ℝ}
      (hp : 0 < p.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y p.1 p.2 b)
      (hq : 0 < q.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y q.1 q.2 b) :
      ¬ p.1 < q.1 := by
    intro hlt
    obtain ⟨⟨r, hr⟩, hL, hvp⟩ := facts hp
    obtain ⟨⟨s, hs⟩, -, hvq⟩ := facts hq
    obtain ⟨t, ht⟩ := (left_pos_iff _ _).1 hL
    have he := le_antisymm (hq.2 p.1 p.2 hp.1) (hp.2 q.1 q.2 hq.1)
    rw [hvp, hvq] at he
    simp only [y, Function.comp_apply] at hr hs ht
    apply hz (index w r) (index w s) (index w t)
    rw [hr, hs]
    exact ⟨⟨ht, hlt⟩, he⟩
  have huniq : ∀ p q : ℝ × ℝ,
      (0 < p.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y p.1 p.2 b) →
      (0 < q.2 ∧ ∀ d r, 0 < r → logLik y d r b ≤ logLik y q.1 q.2 b) → p = q := by
    intro p q hp hq
    have h1 : p.1 = q.1 := le_antisymm (not_lt.mp (key hq hp)) (not_lt.mp (key hp hq))
    refine Prod.ext h1 ((HeldSweepDoublePareto.held_right_rate_unique
      (L := left y p.1) (R := right y p.1) hb (facts hp).2.1).unique
      ⟨hp.1, fun r hr ↦ hp.2 p.1 r hr⟩ ⟨hq.1, fun r hr ↦ ?_⟩)
    have := hq.2 q.1 r hr
    rw [← h1] at this
    exact this
  exact ⟨huniq, attained_iff huniq⟩

/-! ### Left rate held -/

private theorem lik_reflect (z : Fin N → ℝ) (c a b : ℝ) :
    logLik (fun i ↦ -z i) (-c) b a = logLik z c a b := by
  have hl : left (fun i ↦ -z i) (-c) = right z c := by
    simp [left, right, sub_eq_add_neg, add_comm]
  have hr : right (fun i ↦ -z i) (-c) = left z c := by
    simp [left, right, sub_eq_add_neg, add_comm]
  rw [logLik, hl, hr, logLik]
  unfold objective
  rw [mul_comm b a, add_comm b a]
  ring

/-- With the left rate held at any positive constant, almost every log sample has at
most one global maximizer, so a fit is attained exactly when it is unique. -/
theorem ae_unique_held_left (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {a : ℝ} (ha : 0 < a) :
    ∀ᵐ z : Fin n → ℝ,
      let y := expanded w z
      let W := fun p : ℝ × ℝ ↦
        0 < p.2 ∧ ∀ d r, 0 < r → logLik y d a r ≤ logLik y p.1 a p.2
      (∀ p q, W p → W q → p = q) ∧ ((∃ p, W p) ↔ ∃! p, W p) := by
  have hae := (Measure.measurePreserving_neg
    (volume : Measure (Fin n → ℝ))).quasiMeasurePreserving.ae (ae_unique_held_right hn w hw ha)
  filter_upwards [hae] with z hz
  dsimp only at hz ⊢
  have hneg : expanded w (-z) = fun i ↦ -expanded w z i := rfl
  have flip {p : ℝ × ℝ}
      (hp : 0 < p.2 ∧ ∀ d r, 0 < r →
        logLik (expanded w z) d a r ≤ logLik (expanded w z) p.1 a p.2) :
      0 < (-p.1, p.2).2 ∧ ∀ d r, 0 < r → logLik (expanded w (-z)) d r a ≤
        logLik (expanded w (-z)) (-p.1, p.2).1 (-p.1, p.2).2 a := by
    refine ⟨hp.1, fun d r hr ↦ ?_⟩
    have h := hp.2 (-d) r hr
    rwa [← lik_reflect _ (-d), ← lik_reflect _ p.1, neg_neg, ← hneg] at h
  have huniq : ∀ p q : ℝ × ℝ,
      (0 < p.2 ∧ ∀ d r, 0 < r →
        logLik (expanded w z) d a r ≤ logLik (expanded w z) p.1 a p.2) →
      (0 < q.2 ∧ ∀ d r, 0 < r →
        logLik (expanded w z) d a r ≤ logLik (expanded w z) q.1 a q.2) → p = q := by
    intro p q hp hq
    have h := hz.1 _ _ (flip hp) (flip hq)
    exact Prod.ext (neg_injective (congrArg Prod.fst h)) (Prod.mk.inj h).2
  exact ⟨huniq, attained_iff huniq⟩

/-! ### The positive sample -/

/-- A property of almost every log sample holds for almost every positive sample. -/
private theorem ae_log {P : (Fin n → ℝ) → Prop} (h : ∀ᵐ z, P z) :
    ∀ᵐ x : Fin n → ℝ, (∀ i, 0 < x i) → P fun i ↦ log (x i) := by
  rw [ae_iff] at h ⊢
  refine measure_mono_null ?_ (addHaar_image_eq_zero_of_differentiableOn_of_addHaar_eq_zero volume
    (f := fun z : Fin n → ℝ ↦ fun i ↦ exp (z i)) (by fun_prop) h)
  intro x hx
  simp only [mem_ofPred_eq, Classical.not_imp] at hx
  exact ⟨fun i ↦ log (x i), hx.2, funext fun i ↦ exp_log (hx.1 i)⟩

/-- The mean log likelihood of the positive sample, at scale, left rate and right rate. -/
def sampleLik (x : Fin N → ℝ) (scale a b : ℝ) : ℝ := mean fun i ↦ logDensity (x i) scale a b

private theorem sampleLik_le {x : Fin N → ℝ} (hN : 0 < N) (hx : ∀ i, 0 < x i)
    {s s' a b a' b' : ℝ} (hs : 0 < s) (hs' : 0 < s') :
    sampleLik x s a b ≤ sampleLik x s' a' b' ↔
      logLik (fun i ↦ log (x i)) (log s) a b ≤ logLik (fun i ↦ log (x i)) (log s') a' b' := by
  unfold sampleLik
  rw [mean_logDensity_eq hN hx hs, mean_logDensity_eq hN hx hs', sub_le_sub_iff_right]

/-- Almost every positive sample has at most one global maximizer over all positive
scales and rates, so a fit is attained exactly when it is unique. -/
theorem ae_unique_all_free_sample (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ, (∀ i, 0 < x i) →
      let D : Set (ℝ × (ℝ × ℝ)) := Ioi 0 ×ˢ rates
      let ℓ := fun p : ℝ × (ℝ × ℝ) ↦ sampleLik (expanded w x) p.1 p.2.1 p.2.2
      (∀ p q, (p ∈ D ∧ IsMaxOn ℓ D p) → (q ∈ D ∧ IsMaxOn ℓ D q) → p = q) ∧
      ((∃ p, p ∈ D ∧ IsMaxOn ℓ D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn ℓ D p) := by
  filter_upwards [ae_log (ae_unique_all_free w hw)] with x hx hpos
  have hz := (hx hpos).1
  dsimp only at hz ⊢
  have hN := card_pos hw hn
  have hy : ∀ i, 0 < expanded w x i := fun i ↦ hpos _
  have lift {p : ℝ × (ℝ × ℝ)} (hp : p ∈ Ioi (0 : ℝ) ×ˢ rates)
      (hm : IsMaxOn (fun p : ℝ × (ℝ × ℝ) ↦ sampleLik (expanded w x) p.1 p.2.1 p.2.2)
        (Ioi 0 ×ˢ rates) p) :
      (log p.1, p.2) ∈ domain ∧
        IsMaxOn (jointLik (expanded w fun i ↦ log (x i))) domain (log p.1, p.2) := by
    refine ⟨⟨mem_univ _, hp.2⟩, fun q hq ↦ ?_⟩
    have h := (sampleLik_le hN hy (exp_pos q.1) hp.1).1
      (hm (show (exp q.1, q.2) ∈ Ioi (0 : ℝ) ×ˢ rates from ⟨exp_pos _, hq.2⟩))
    rwa [log_exp] at h
  have huniq : ∀ p q : ℝ × (ℝ × ℝ), (p ∈ Ioi (0 : ℝ) ×ˢ rates ∧
      IsMaxOn (fun p : ℝ × (ℝ × ℝ) ↦ sampleLik (expanded w x) p.1 p.2.1 p.2.2)
        (Ioi 0 ×ˢ rates) p) → (q ∈ Ioi (0 : ℝ) ×ˢ rates ∧
      IsMaxOn (fun p : ℝ × (ℝ × ℝ) ↦ sampleLik (expanded w x) p.1 p.2.1 p.2.2)
        (Ioi 0 ×ˢ rates) q) → p = q := by
    intro p q hp hq
    have h := hz _ _ (lift hp.1 hp.2) (lift hq.1 hq.2)
    exact Prod.ext (log_injOn_pos hp.1.1 hq.1.1 (congrArg Prod.fst h))
      (Prod.mk.inj h).2
  exact ⟨huniq, attained_iff huniq⟩

/-- With the right rate held, almost every positive sample has at most one global maximizer
over positive scale and left rate, so a fit is attained exactly when it is unique. -/
theorem ae_unique_held_right_sample (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {b : ℝ} (hb : 0 < b) :
    ∀ᵐ x : Fin n → ℝ, (∀ i, 0 < x i) →
      let y := expanded w x
      let W := fun p : ℝ × ℝ ↦ (0 < p.1 ∧ 0 < p.2) ∧
        ∀ s r, 0 < s → 0 < r → sampleLik y s r b ≤ sampleLik y p.1 p.2 b
      (∀ p q, W p → W q → p = q) ∧ ((∃ p, W p) ↔ ∃! p, W p) := by
  filter_upwards [ae_log (ae_unique_held_right hn w hw hb)] with x hx hpos
  have hz := (hx hpos).1
  dsimp only at hz ⊢
  have hN := card_pos hw hn
  have hy : ∀ i, 0 < expanded w x i := fun i ↦ hpos _
  refine (fun h ↦ ⟨h, attained_iff h⟩) fun p q hp hq ↦ ?_
  have h := hz (log p.1, p.2) (log q.1, q.2)
    ⟨hp.1.2, fun d r hr ↦ by
      have h := (sampleLik_le hN hy (exp_pos d) hp.1.1).1 (hp.2 _ r (exp_pos d) hr)
      rwa [log_exp] at h⟩
    ⟨hq.1.2, fun d r hr ↦ by
      have h := (sampleLik_le hN hy (exp_pos d) hq.1.1).1 (hq.2 _ r (exp_pos d) hr)
      rwa [log_exp] at h⟩
  exact Prod.ext (log_injOn_pos hp.1.1 hq.1.1 (congrArg Prod.fst h)) (Prod.mk.inj h).2

/-- With the left rate held, almost every positive sample has at most one global maximizer
over positive scale and right rate, so a fit is attained exactly when it is unique. -/
theorem ae_unique_held_left_sample (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {a : ℝ} (ha : 0 < a) :
    ∀ᵐ x : Fin n → ℝ, (∀ i, 0 < x i) →
      let y := expanded w x
      let W := fun p : ℝ × ℝ ↦ (0 < p.1 ∧ 0 < p.2) ∧
        ∀ s r, 0 < s → 0 < r → sampleLik y s a r ≤ sampleLik y p.1 a p.2
      (∀ p q, W p → W q → p = q) ∧ ((∃ p, W p) ↔ ∃! p, W p) := by
  filter_upwards [ae_log (ae_unique_held_left hn w hw ha)] with x hx hpos
  have hz := (hx hpos).1
  dsimp only at hz ⊢
  have hN := card_pos hw hn
  have hy : ∀ i, 0 < expanded w x i := fun i ↦ hpos _
  refine (fun h ↦ ⟨h, attained_iff h⟩) fun p q hp hq ↦ ?_
  have h := hz (log p.1, p.2) (log q.1, q.2)
    ⟨hp.1.2, fun d r hr ↦ by
      have h := (sampleLik_le hN hy (exp_pos d) hp.1.1).1 (hp.2 _ r (exp_pos d) hr)
      rwa [log_exp] at h⟩
    ⟨hq.1.2, fun d r hr ↦ by
      have h := (sampleLik_le hN hy (exp_pos d) hq.1.1).1 (hq.2 _ r (exp_pos d) hr)
      rwa [log_exp] at h⟩
  exact Prod.ext (log_injOn_pos hp.1.1 hq.1.1 (congrArg Prod.fst h)) (Prod.mk.inj h).2

end

end UnivariateML.AE17DoublePareto

end
