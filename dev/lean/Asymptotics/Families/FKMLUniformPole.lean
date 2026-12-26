module

public import Asymptotics.Families.FKMLUniformClearance
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML endpoint score at free location and scale

Scale about the opposite endpoint. The inverse rank map is differentiable
at interior observations. Observations at the fixed endpoint have a
separate derivative along the same path.

## Deviations
The moving endpoint has strictly positive clearance and both shapes
are positive.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Pole

def gap (a b p : ℝ) := p ^ a / a + tail b (1 - p)
def jac (a b p : ℝ) := p ^ (a - 1) + (1 - p) ^ (b - 1)
def slope (a b p : ℝ) :=
  (1 - a) * p ^ (a - 1) / p - (1 - b) * (1 - p) ^ (b - 1) / (1 - p)

def pole (a b p : ℝ) := gap b a (1 - p) * slope a b p / jac a b p ^ 2

variable {a b p : ℝ}

private theorem inverseRank (ha : 0 < a) (hb : 0 < b) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ u : ℝ → ℝ, u 1 = p ∧
      HasDerivAt u (gap b a (1 - p) / jac a b p) 1 ∧
      ∀ᶠ t in 𝓝 1, u t ∈ Ioo (0 : ℝ) 1 ∧ t * gap b a (1 - u t) = gap b a (1 - p) := by
  let F := fun z ↦ gap b a (1 - z)
  have hp' := hp.1
  have hq := sub_pos.mpr hp.2
  have hd : HasStrictDerivAt F (-jac a b p) p := by
    have h1 := ((hasStrictDerivAt_rpow_const_of_ne hq.ne' b).comp p
      ((hasStrictDerivAt_id p).const_sub 1)).div_const b
    have h2 := ((hasStrictDerivAt_rpow_const_of_ne hp'.ne' a).const_sub 1).div_const a
    convert h1.add h2 using 1
    · ext x; simp [F, gap, tail, ha.ne']
    · unfold jac; field_simp; ring
  have hj : 0 < jac a b p := by unfold jac; positivity
  have hn := (neg_lt_zero.mpr hj).ne
  let g := hd.localInverse F _ _ hn
  let H := fun t : ℝ ↦ F p / t
  have hh : HasDerivAt H (-F p) 1 := by
    simpa [H, div_eq_mul_inv] using (hasDerivAt_inv (by norm_num : (1 : ℝ) ≠ 0)).const_mul (F p)
  have h1 : H 1 = F p := div_one _
  have hg : HasDerivAt g (-jac a b p)⁻¹ (H 1) := by
    rw [h1]; exact (hd.to_localInverse hn).hasDerivAt
  have hu : (g ∘ H) 1 = p := by
    rw [Function.comp_apply, h1]; exact (hd.eventually_left_inverse hn).self_of_nhds
  refine ⟨g ∘ H, hu, ?_, ?_⟩
  · simpa [div_eq_mul_inv, mul_comm, F] using hg.comp 1 hh
  filter_upwards [(hg.comp 1 hh).continuousAt.eventually (isOpen_Ioo.mem_nhds (hu.symm ▸ hp)),
    hh.continuousAt.eventually (show ∀ᶠ z in 𝓝 (H 1), F (g z) = z by
      rw [h1]; exact hd.eventually_right_inverse hn), eventually_ne_nhds one_ne_zero]
    with t ht he hn'
  exact ⟨ht, by change t * F (g (H t)) = F p; rw [he]; exact mul_div_cancel₀ _ hn'⟩

private theorem jac_deriv (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (jac a b) (-slope a b p) p := by
  have hp' := hp.1
  have hq := sub_pos.mpr hp.2
  have h := (hasDerivAt_rpow_const (x := p) (p := a - 1) (.inl hp'.ne')).add
    ((hasDerivAt_rpow_const (x := 1 - p) (p := b - 1) (.inl hq.ne')).comp p
      ((hasDerivAt_id' p).const_sub 1))
  convert h using 1
  · rfl
  unfold slope
  rw [rpow_sub_one hp'.ne' (a - 1), rpow_sub_one hq.ne' (b - 1)]
  ring

def move (j : Bool) (q : Chart) (t : ℝ) : Chart :=
  ((q.1.1 + (if j then t - 1 else 1 - t) * reach (!j) q, t * q.1.2), q.2)

variable {j : Bool} {q : Chart} {x : ℝ}

theorem move_mem {t : ℝ} (hq : q ∈ domain) (ht : 0 < t) : move j q t ∈ domain :=
  ⟨mul_pos ht hq.1, hq.2⟩

theorem move_one (j : Bool) (q : Chart) : move j q 1 = q := by simp [move]

private theorem point (ha : 0 < shape j q) (hb : 0 < shape (!j) q)
    (p : ℝ) (t : ℝ) :
    orient j q.1.1 (FKMLGlobal.physical (move j q t) (if j then 1 - p else p)) =
    reach (!j) q - q.1.2 * (t * gap (shape (!j) q) (shape j q) (1 - p)) := by
  cases j <;> simp [shape] at ha hb <;>
    simp [orient, FKMLGlobal.physical, move, reach, shape, gap, tail, ha.ne', hb.ne'] <;> ring

def distance (j : Bool) (q : Chart) (x : ℝ) := orient j q.1.1 x + reach j q

private theorem point_deriv (hq : q ∈ domain) (ha : 0 < shape j q)
    (hb : 0 < shape (!j) q) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hx : FKMLGlobal.physical q (if j then 1 - p else p) = x) :
    distance j q x = q.1.2 * gap (shape j q) (shape (!j) q) p ∧
    HasDerivAt (fun t ↦ log (density x (move j q t)))
      (pole (shape j q) (shape (!j) q) p - 1) 1 ∧ (∀ᶠ t in 𝓝 1, 0 < density x (move j q t)) := by
  have h0 := point ha hb p 1
  rw [move_one, hx, one_mul] at h0
  constructor
  · rw [distance, h0, reach, reach]
    simp only [gap, tail, ha.ne', hb.ne', ite_false, sub_sub_cancel]
    ring
  obtain ⟨u, hu, hd, he⟩ := inverseRank ha hb hp
  let a := shape j q
  let b := shape (!j) q
  let D := fun t ↦ jac a b (u t)
  have hj : HasDerivAt D (-slope a b p * (gap b a (1 - p) / jac a b p)) 1 := by
    have h : HasDerivAt (jac a b) (-slope a b p) (u 1) := by rw [hu]; exact jac_deriv hp
    exact h.comp 1 hd
  have h1 : D 1 = jac a b p := by simp [D, hu]
  have h2 : 0 < jac a b p := by have := hp.1; have := sub_pos.mpr hp.2; unfold jac; positivity
  have h3 := hq.1
  have hlog := (((hasDerivAt_id' (1 : ℝ)).mul_const q.1.2).mul hj).log (by
    simp only [Pi.mul_apply, h1]; positivity)
  have hg : HasDerivAt (fun t ↦ -log (t * q.1.2 * D t)) (pole a b p - 1) 1 := by
    convert hlog.neg using 1
    unfold pole
    simp only [Pi.mul_apply, h1]
    field_simp
    ring
  suffices H : ∀ᶠ t in 𝓝 1, log (density x (move j q t)) = -log (t * q.1.2 * D t) ∧
      0 < density x (move j q t) from
    ⟨hg.congr_of_eventuallyEq (H.mono fun _ h ↦ h.1), H.mono fun _ h ↦ h.2⟩
  filter_upwards [he, lt_mem_nhds (by norm_num : (0 : ℝ) < 1)] with t ht ht'
  have hx' := point ha hb (u t) t
  rw [ht.2, ← h0] at hx'
  have hm : FKMLGlobal.physical (move j q t) (if j then 1 - u t else u t) = x := by
    cases j <;> simpa [orient] using hx'
  have hm' : (if j then 1 - u t else u t) ∈ Ioo (0 : ℝ) 1 := by
    split
    · exact ⟨sub_pos.mpr ht.1.2, by linarith [ht.1.1]⟩
    · exact ht.1
  rw [← hm, density_on (move_mem hq ht') hm']
  refine ⟨?_, weight_pos (move_mem hq ht') hm'⟩
  rw [weight, log_inv]
  cases j <;> simp [move, D, jac, a, b, shape, add_comm]

private theorem ranked (hq : q ∈ domain) (ha : 0 < shape j q)
    (hb : 0 < shape (!j) q) (hx : 0 < density x q) (hd : 0 < distance j q x) :
    ∃ p ∈ Ioc (0 : ℝ) 1, distance j q x = q.1.2 * gap (shape j q) (shape (!j) q) p ∧
      HasDerivAt (fun t ↦ log (density x (move j q t)))
        (pole (shape j q) (shape (!j) q) p - 1) 1 ∧ (∀ᶠ t in 𝓝 1, 0 < density x (move j q t)) := by
  by_cases hi : ∃ u ∈ Ioo (0 : ℝ) 1, FKMLGlobal.physical q u = x
  · obtain ⟨u, hu, he⟩ := hi
    let p := if j then 1 - u else u
    have hp : p ∈ Ioo (0 : ℝ) 1 := by
      unfold p; split
      · exact ⟨sub_pos.mpr hu.2, by linarith [hu.1]⟩
      exact hu
    refine ⟨p, ⟨hp.1, hp.2.le⟩, point_deriv hq ha hb hp ?_⟩
    cases j <;> simpa [p] using he
  have hc : contact q x := by
    rw [density, dite_eq_right hi] at hx
    by_contra h
    simp [h] at hx
  have h : shape (!j) q = 1 ∧ orient j q.1.1 x = q.1.2 := by
    cases j <;> rcases hc with ⟨he, rfl⟩|⟨he, rfl⟩ <;>
      simp [shape, distance, reach, orient, he] at hd ⊢
  refine ⟨1, ⟨one_pos, le_rfl⟩, ?_, ?_⟩
  · rw [distance, h.2, reach, h.1]
    simp [gap, tail]; ring
  rw [h.1, show pole (shape j q) 1 1 = 0 by
    simp [pole, gap, tail, ha.ne']]
  have hs := hq.1
  have hg : HasDerivAt (fun t ↦ -log (2 * (t * q.1.2))) (0 - 1) 1 := by
    convert ((((hasDerivAt_id' (1 : ℝ)).mul_const q.1.2).const_mul 2).log (by positivity)).neg
      using 1
    field_simp
    ring
  suffices H : ∀ᶠ t in 𝓝 1, log (density x (move j q t)) = -log (2 * (t * q.1.2)) ∧
      0 < density x (move j q t) from
    ⟨hg.congr_of_eventuallyEq (H.mono fun _ h ↦ h.1), H.mono fun _ h ↦ h.2⟩
  filter_upwards [lt_mem_nhds (by norm_num : (0 : ℝ) < 1)] with t ht
  have hm : contact (move j q t) x := by
    cases j <;> simp only [Bool.not_true, Bool.not_false, shape, orient,
      Bool.false_eq_true, ite_false, ite_true] at h
    · right
      simp [move, reach, shape, h.1]; linarith [h.2]
    left
    simp [move, reach, shape, h.1]; linarith [h.2]
  rw [contact_eq (move_mem hq ht) hm, log_inv]
  exact ⟨rfl, by change 0 < (2 * (t * q.1.2))⁻¹; positivity⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  (y : IIDSample P ν) {n : ℕ} {w : Ω} {f : Bool → Bool}

theorem balance (hq : q ∈ freeDomain f) (ha : 0 < shape j q)
    (hb : 0 < shape (!j) q) (hp : Positive y n w q)
    (hd : ∀ i : Fin n, 0 < distance j q (y.obs i w))
    (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) q) :
    ∃ p : Fin n → ℝ, (∀ i, p i ∈ Ioc (0 : ℝ) 1 ∧
      distance j q (y.obs i w) = q.1.2 * gap (shape j q) (shape (!j) q) (p i)) ∧
      ∑ i, pole (shape j q) (shape (!j) q) (p i) = n := by
  choose p h1 h2 h3 h4 using fun i : Fin n ↦ ranked hq.1 ha hb (hp i) (hd i)
  refine ⟨p, fun i ↦ ⟨h1 i, h2 i⟩, ?_⟩
  have he : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [he, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hq] at hm
  have hl : IsLocalMax (fun t ↦ ∑ i : Fin n, log (density (y.obs i w) (move j q t))) 1 := by
    filter_upwards [lt_mem_nhds (by norm_num : (0 : ℝ) < 1), eventually_all.mpr h4] with t ht hx
    have hq' : move j q t ∈ freeDomain f :=
      ⟨move_mem hq.1 ht, ⟨trivial, trivial⟩, hq.2.2⟩
    have h := log_le_log (Finset.prod_pos fun i _ ↦ hx i) (isMaxOn_iff.mp hm _ hq')
    rw [log_prod (fun i _ ↦ (hx i).ne'), log_prod (fun i _ ↦ (hp i).ne')] at h
    simpa only [move_one] using h
  have h := hl.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ h3 i)
  simpa [Finset.sum_sub_distrib, sub_eq_zero] using h

end Asymptotics.FKMLGlobal.Uniform.Cone.Pole
