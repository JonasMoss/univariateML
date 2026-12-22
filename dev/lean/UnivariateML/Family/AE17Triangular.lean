module

public import UnivariateML.Family.J4Triangular
public import UnivariateML.Family.J6Triangular
public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Generic.AE7Envelope

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Triangular fits with held endpoints: almost-everywhere uniqueness

Three regimes: lower endpoint held, upper endpoint held, both held. The held values are
arbitrary constants. The likelihoods and domains are those of `J4Triangular.held_lower`,
`J4Triangular.held_upper` and `Triangular.j6_heldEndpoints_maximizers`.

Those criteria put the mode of every winner at an observation and fix the free endpoint
given the mode, so only ties between two knots remain. Tied winners have equal sample
gradients almost everywhere (`AE7Envelope.ae_cross_derivative`). A level strictly between the
modes has scores of opposite sign, so the modes are adjacent. If both winners have the same
upper endpoint, the two mode equations are incompatible. The other case has a free upper
endpoint and the upper mode at the top level, which is then the endpoint. There the equations
force a fixed ratio of the two distances to the held lower endpoint, a null event. The held
upper endpoint is the reflection.

Every number of levels is covered, including one. Levels need not be listed in order. The
maximum is attained for almost every sample in the support, so the conclusion is `∃!`.

## Deviations

None from the written proof. Samples with a level equal to a held endpoint, or with two equal
levels, are discarded as null events.
-/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE17Triangular

open Triangular LocScaleTriangular

variable {n r : ℕ}

/-! ### Heights at a fixed knot -/

/-- Weighted log factors of the levels off the knot `k`, with upper endpoint `B`. -/
private noncomputable def side (a B : ℝ) (w : Fin r → ℕ) (k : Fin r) (x : Fin r → ℝ) : ℝ :=
  ∑ j, (w j : ℝ) * (if j < k then log (x j - a) - log (x k - a)
    else if k < j then log (B - x j) - log (B - x k) else 0)

private noncomputable def sideGrad (a B : ℝ) (w : Fin r → ℕ) (k : Fin r) (x : Fin r → ℝ) :
    (Fin r → ℝ) →L[ℝ] ℝ :=
  ∑ j, (w j : ℝ) • (if j < k then
      (x j - a)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) j -
        (x k - a)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) k
    else if k < j then
      (B - x k)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) k -
        (B - x j)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) j
    else 0)

private noncomputable def lo (w : Fin r → ℕ) (k : Fin r) : ℝ := ∑ j, if j < k then (w j : ℝ) else 0
private noncomputable def hi (w : Fin r → ℕ) (k : Fin r) : ℝ := ∑ j, if k < j then (w j : ℝ) else 0
private noncomputable def tot (w : Fin r → ℕ) : ℝ := ∑ j, (w j : ℝ)

private theorem side_hasFDerivAt {a B : ℝ} (w : Fin r → ℕ) (k : Fin r) {x : Fin r → ℝ}
    (hx : ∀ j, a < x j ∧ x j < B) : HasFDerivAt (side a B w k) (sideGrad a B w k x) x := by
  unfold side sideGrad
  apply HasFDerivAt.fun_sum
  intro j _
  have hl (i : Fin r) : HasFDerivAt (fun y : Fin r → ℝ ↦ log (y i - a))
      ((x i - a)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) i) x :=
    ((hasFDerivAt_apply i x).sub_const a).log (sub_pos.mpr (hx i).1).ne'
  have hu (i : Fin r) : HasFDerivAt (fun y : Fin r → ℝ ↦ log (B - y i))
      ((B - x i)⁻¹ • -ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) i) x :=
    ((hasFDerivAt_apply i x).const_sub B).log (sub_pos.mpr (hx i).2).ne'
  split_ifs with h₁ h₂
  · exact ((hl j).sub (hl k)).const_mul (w j : ℝ)
  · refine (((hu j).sub (hu k)).const_mul (w j : ℝ)).congr_fderiv ?_
    congr 1
    simp only [smul_neg]
    abel
  · exact (hasFDerivAt_const (0 : ℝ) x).const_mul (w j : ℝ)

private theorem sideGrad_below {a B : ℝ} (w : Fin r → ℕ) {i k : Fin r} (h : i < k)
    (x : Fin r → ℝ) : sideGrad a B w k x (Pi.single i 1) = (w i : ℝ) / (x i - a) := by
  unfold sideGrad
  rw [_root_.sum_apply, Finset.sum_eq_single i]
  · simp [h, h.ne', div_eq_mul_inv]
  · intro j _ hj
    split_ifs <;> simp [h.ne', hj]
  · simp

private theorem sideGrad_above {a B : ℝ} (w : Fin r → ℕ) {i k : Fin r} (h : k < i)
    (x : Fin r → ℝ) : sideGrad a B w k x (Pi.single i 1) = -((w i : ℝ) / (B - x i)) := by
  unfold sideGrad
  rw [_root_.sum_apply, Finset.sum_eq_single i]
  · simp [h, h.not_gt, h.ne, div_eq_mul_inv]
  · intro j _ hj
    split_ifs <;> simp [h.ne, hj]
  · simp

private theorem sideGrad_own {a B : ℝ} (w : Fin r → ℕ) (k : Fin r) (x : Fin r → ℝ) :
    sideGrad a B w k x (Pi.single k 1) = hi w k / (B - x k) - lo w k / (x k - a) := by
  unfold sideGrad hi lo
  rw [_root_.sum_apply, Finset.sum_div, Finset.sum_div, ← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rcases lt_trichotomy j k with h | rfl | h
  · simp [h, h.not_gt, h.ne, div_eq_mul_inv]
  · simp
  · simp [h, h.not_gt, h.ne', div_eq_mul_inv]

/-- The upper endpoint at knot `k`. When it is free (`t`) and `k` is the top level, it is
that level; otherwise it is the parameter `β q`. -/
private noncomputable def upper (t : Bool) (β : ℝ → ℝ) (k : Fin r) (q : ℝ) (x : Fin r → ℝ) : ℝ :=
  if t = true ∧ ¬ ∃ j, k < j then x k else β q

private noncomputable def height (t : Bool) (β : ℝ → ℝ) (a : ℝ) (w : Fin r → ℕ) (k : Fin r)
    (q : ℝ) (x : Fin r → ℝ) : ℝ :=
  tot w * (log 2 - log (upper t β k q x - a)) + side a (β q) w k x

private noncomputable def heightGrad (t : Bool) (β : ℝ → ℝ) (a : ℝ) (w : Fin r → ℕ) (k : Fin r)
    (q : ℝ) (x : Fin r → ℝ) : (Fin r → ℝ) →L[ℝ] ℝ :=
  (if t = true ∧ ¬ ∃ j, k < j then
    -(tot w * (x k - a)⁻¹) • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) k
    else 0) + sideGrad a (β q) w k x

private def chart (β : ℝ → ℝ) (a : ℝ) : Set (ℝ × (Fin r → ℝ)) :=
  {z | ∀ j, a < z.2 j ∧ z.2 j < β z.1}

private theorem chart_open {β : ℝ → ℝ} (hβ : Continuous β) (a : ℝ) :
    IsOpen (chart (r := r) β a) := by
  have : chart (r := r) β a = ⋂ j, {z | a < z.2 j} ∩ {z | z.2 j < β z.1} := by
    ext z; simp [chart]
  rw [this]
  exact isOpen_iInter_of_finite fun j ↦ (isOpen_lt (by fun_prop) (by fun_prop)).inter
    (isOpen_lt (by fun_prop) (by fun_prop))

private theorem height_hasFDerivAt (t : Bool) {β : ℝ → ℝ} {a : ℝ} (w : Fin r → ℕ)
    (k : Fin r) (q : ℝ) (x : Fin r → ℝ) (h : (q, x) ∈ chart β a) :
    HasFDerivAt (height t β a w k q) (heightGrad t β a w k q x) x := by
  have hs := side_hasFDerivAt w k h
  unfold height heightGrad upper
  split_ifs with ht
  · refine HasFDerivAt.add ?_ hs
    have hl : HasFDerivAt (fun y : Fin r → ℝ ↦ log (y k - a))
        ((x k - a)⁻¹ • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin r ↦ ℝ) k) x :=
      ((hasFDerivAt_apply k x).sub_const a).log (sub_pos.mpr (h k).1).ne'
    refine ((hl.const_sub (log 2)).const_mul (tot w)).congr_fderiv ?_
    ext v
    simp [mul_assoc]
  · rw [zero_add]
    exact hs.const_add _

private theorem height_continuousOn (t : Bool) {β : ℝ → ℝ} (hβ : Continuous β) (a : ℝ)
    (w : Fin r → ℕ) (k : Fin r) :
    ContinuousOn (fun z : ℝ × (Fin r → ℝ) ↦ height t β a w k z.1 z.2) (chart β a) := by
  intro z hz
  apply ContinuousAt.continuousWithinAt
  have hl (i : Fin r) : ContinuousAt (fun z : ℝ × (Fin r → ℝ) ↦ log (z.2 i - a)) z :=
    ContinuousAt.log (by fun_prop) (sub_pos.mpr (hz i).1).ne'
  have hu (i : Fin r) : ContinuousAt (fun z : ℝ × (Fin r → ℝ) ↦ log (β z.1 - z.2 i)) z :=
    ContinuousAt.log (by fun_prop) (sub_pos.mpr (hz i).2).ne'
  have hw : ContinuousAt (fun z : ℝ × (Fin r → ℝ) ↦ log (β z.1 - a)) z :=
    ContinuousAt.log (by fun_prop) (sub_pos.mpr ((hz k).1.trans (hz k).2)).ne'
  unfold height upper side
  refine ContinuousAt.add ?_ (tendsto_finsetSum _ fun j _ ↦ ?_)
  · split_ifs
    · exact continuousAt_const.mul (continuousAt_const.sub (hl k))
    · exact continuousAt_const.mul (continuousAt_const.sub hw)
  · split_ifs
    · exact continuousAt_const.mul ((hl j).sub (hl k))
    · exact continuousAt_const.mul ((hu j).sub (hu k))
    · exact continuousAt_const

private theorem heightGrad_continuousOn (t : Bool) {β : ℝ → ℝ} (hβ : Continuous β) (a : ℝ)
    (w : Fin r → ℕ) (k : Fin r) :
    ContinuousOn (fun z : ℝ × (Fin r → ℝ) ↦ heightGrad t β a w k z.1 z.2) (chart β a) := by
  intro z hz
  apply ContinuousAt.continuousWithinAt
  have hl (i : Fin r) : ContinuousAt (fun z : ℝ × (Fin r → ℝ) ↦ (z.2 i - a)⁻¹) z :=
    ContinuousAt.inv₀ (by fun_prop) (sub_pos.mpr (hz i).1).ne'
  have hu (i : Fin r) : ContinuousAt (fun z : ℝ × (Fin r → ℝ) ↦ (β z.1 - z.2 i)⁻¹) z :=
    ContinuousAt.inv₀ (by fun_prop) (sub_pos.mpr (hz i).2).ne'
  unfold heightGrad sideGrad
  refine ContinuousAt.add ?_ (tendsto_finsetSum _ fun j _ ↦ ?_)
  · split_ifs
    · exact (continuousAt_const.mul (hl k)).neg.smul continuousAt_const
    · exact continuousAt_const
  · have hlj := hl j
    have hlk := hl k
    have huj := hu j
    have huk := hu k
    change ContinuousAt _ z
    split_ifs <;> fun_prop

private theorem ae_equal_gradients (t : Bool) {β : ℝ → ℝ} (hβ : Continuous β) (a : ℝ)
    (w : Fin r → ℕ) : ∀ᵐ x : Fin r → ℝ, ∀ k l, ∀ p q,
      UniqueAE.Winner (chart β a) (height t β a w k) x p →
      UniqueAE.Winner (chart β a) (height t β a w l) x q →
      height t β a w k p x = height t β a w l q x →
      heightGrad t β a w k p x = heightGrad t β a w l q x := by
  refine ae_all_iff.mpr fun k ↦ ae_all_iff.mpr fun l ↦ ?_
  exact AE7Envelope.ae_cross_derivative (chart_open hβ a) (chart_open hβ a)
    (height_continuousOn t hβ a w k) (height_continuousOn t hβ a w l)
    (heightGrad_continuousOn t hβ a w k) (heightGrad_continuousOn t hβ a w l)
    (height_hasFDerivAt t w k) (height_hasFDerivAt t w l) volume

/-! ### Ties between two knots are null -/

private theorem ae_functional_ne (a : ℝ) (f : (Fin r → ℝ) →L[ℝ] ℝ) (v : Fin r → ℝ)
    (hv : f v ≠ 0) : ∀ᵐ x : Fin r → ℝ, f (fun i ↦ x i - a) ≠ 0 := by
  have hker : LinearMap.ker f.toLinearMap ≠ ⊤ := fun he ↦
    hv (LinearMap.mem_ker.mp (he ▸ Submodule.mem_top : v ∈ LinearMap.ker f.toLinearMap))
  have h : ∀ᵐ y : Fin r → ℝ, f y ≠ 0 := by
    rw [ae_iff]
    have hs : {y : Fin r → ℝ | ¬ f y ≠ 0} = (LinearMap.ker f.toLinearMap : Set (Fin r → ℝ)) := by
      ext y
      simp
    rw [hs]
    exact Measure.addHaar_submodule volume _ hker
  exact (measurePreserving_sub_right (volume : Measure (Fin r → ℝ))
    (fun _ ↦ a)).quasiMeasurePreserving.ae h

private theorem ae_ne_const (a : ℝ) : ∀ᵐ x : Fin r → ℝ, ∀ i, x i ≠ a := by
  refine ae_all_iff.mpr fun i ↦ ?_
  filter_upwards [ae_functional_ne a (ContinuousLinearMap.proj i) (Pi.single i 1) (by simp)]
    with x hx he
  exact hx (by simp [he])

private theorem ae_not_proportional (a : ℝ) {c d : ℝ} (hc : c ≠ 0) {k l : Fin r} (hkl : k ≠ l) :
    ∀ᵐ x : Fin r → ℝ, c * (x l - a) ≠ d * (x k - a) := by
  filter_upwards [ae_functional_ne a
    (c • ContinuousLinearMap.proj l - d • ContinuousLinearMap.proj k) (Pi.single l 1)
    (by simp [hkl, hc])] with x hx he
  exact hx (by simp [he])

private theorem ae_injective : ∀ᵐ x : Fin r → ℝ, Function.Injective x := by
  have h : ∀ᵐ x : Fin r → ℝ, ∀ i j, i ≠ j → x i ≠ x j := by
    refine ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ ?_
    by_cases hij : i = j
    · exact Filter.Eventually.of_forall fun x h ↦ (h hij).elim
    filter_upwards [ae_not_proportional 0 (c := 1) (d := 1) one_ne_zero (Ne.symm hij)]
      with x hx _ he
    exact hx (by rw [he])
  filter_upwards [h] with x hx i j he
  by_contra hij
  exact hx i j hij he

private theorem lo_nonneg (w : Fin r → ℕ) (k : Fin r) : 0 ≤ lo w k :=
  Finset.sum_nonneg fun j _ ↦ by split_ifs <;> positivity

private theorem hi_nonneg (w : Fin r → ℕ) (k : Fin r) : 0 ≤ hi w k :=
  Finset.sum_nonneg fun j _ ↦ by split_ifs <;> positivity

private theorem lo_adjacent (w : Fin r → ℕ) {k l : Fin r} (hkl : k < l)
    (hs : ¬ ∃ j, k < j ∧ j < l) : lo w l = lo w k + w k := by
  have h : (w k : ℝ) = ∑ j, if j = k then (w j : ℝ) else 0 := by simp
  rw [h, lo, lo, ← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rcases lt_trichotomy j k with h | rfl | h
  · simp [h, h.trans hkl, h.ne]
  · simp [hkl]
  · have : ¬ j < l := fun h' ↦ hs ⟨j, h, h'⟩
    simp [h.not_gt, h.ne', this]

private theorem hi_adjacent (w : Fin r → ℕ) {k l : Fin r} (hkl : k < l)
    (hs : ¬ ∃ j, k < j ∧ j < l) : hi w k = hi w l + w l := by
  have h : (w l : ℝ) = ∑ j, if j = l then (w j : ℝ) else 0 := by simp
  rw [h, hi, hi, ← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rcases lt_trichotomy j l with h | rfl | h
  · have : ¬ k < j := fun h' ↦ hs ⟨j, h', h⟩
    simp [h.not_gt, h.ne, this]
  · simp [hkl]
  · simp [h, hkl.trans h, h.ne']

private theorem tot_split (w : Fin r → ℕ) (k : Fin r) : tot w = lo w k + w k + hi w k := by
  have h : (w k : ℝ) = ∑ j, if j = k then (w j : ℝ) else 0 := by simp
  rw [h, tot, lo, hi, ← Finset.sum_add_distrib, ← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rcases lt_trichotomy j k with h | rfl | h
  · simp [h, h.not_gt, h.ne]
  · simp
  · simp [h, h.not_gt, h.ne']

private theorem heightGrad_off (t : Bool) (β : ℝ → ℝ) (a : ℝ) (w : Fin r → ℕ) {i k : Fin r}
    (h : i ≠ k) (q : ℝ) (x : Fin r → ℝ) :
    heightGrad t β a w k q x (Pi.single i 1) = sideGrad a (β q) w k x (Pi.single i 1) := by
  unfold heightGrad
  split_ifs <;> simp [h.symm]

private theorem heightGrad_own (t : Bool) (β : ℝ → ℝ) (a : ℝ) (w : Fin r → ℕ) (k : Fin r)
    (q : ℝ) (x : Fin r → ℝ) : heightGrad t β a w k q x (Pi.single k 1) =
      hi w k / (β q - x k) - lo w k / (x k - a) -
        if t = true ∧ ¬ ∃ j, k < j then tot w / (x k - a) else 0 := by
  unfold heightGrad
  rw [add_apply, sideGrad_own]
  split_ifs
  · simp [div_eq_mul_inv]
    ring
  · simp

/-- Two different knots have different optimized heights almost everywhere. The upper
endpoint is free when `β` is the identity and `t` holds, and held when `β` is constant. -/
private theorem ae_no_knot_ties (t : Bool) {β : ℝ → ℝ} (hβ : Continuous β)
    (hfix : t = true ∨ ∀ p q, β p = β q) (a : ℝ) (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → ∀ k l, k < l → ∀ p q,
      UniqueAE.Winner (chart β a) (height t β a w k) x p →
      UniqueAE.Winner (chart β a) (height t β a w l) x q →
      height t β a w k p x ≠ height t β a w l q x := by
  have hP {k l : Fin r} (hkl : k < l) (hs : ¬ ∃ j, k < j ∧ j < l) : 0 < lo w l := by
    rw [lo_adjacent w hkl hs]
    exact add_pos_of_nonneg_of_pos (lo_nonneg w k) (Nat.cast_pos.mpr (hw k))
  have hnull : ∀ᵐ x : Fin r → ℝ, ∀ k l, k < l → 0 < lo w l →
      2 * lo w l * (x l - a) ≠ (lo w l + tot w) * (x k - a) := by
    refine ae_all_iff.mpr fun k ↦ ae_all_iff.mpr fun l ↦ ?_
    by_cases hkl : k < l
    · by_cases hl : 0 < lo w l
      · filter_upwards [ae_not_proportional a (c := 2 * lo w l) (d := lo w l + tot w)
          (by positivity) hkl.ne] with x hx _ _
        exact hx
      · exact Filter.Eventually.of_forall fun x _ h ↦ (hl h).elim
    · exact Filter.Eventually.of_forall fun x h ↦ (hkl h).elim
  filter_upwards [ae_equal_gradients t hβ a w, hnull] with x hgrad hnull hx k l hkl p q hp hq he
  have hg (i : Fin r) := congrArg (fun d : (Fin r → ℝ) →L[ℝ] ℝ ↦ d (Pi.single i 1))
    (hgrad k l p q hp hq he)
  have hwp (i : Fin r) : (0 : ℝ) < w i := Nat.cast_pos.mpr (hw i)
  have hpx (i : Fin r) : a < x i ∧ x i < β p := hp.1 i
  have hqx (i : Fin r) : a < x i ∧ x i < β q := hq.1 i
  -- A level strictly between the modes has scores of opposite sign.
  have hs : ¬ ∃ j, k < j ∧ j < l := by
    rintro ⟨j, hkj, hjl⟩
    have h := hg j
    simp only [heightGrad_off t β a w hkj.ne', heightGrad_off t β a w hjl.ne,
      sideGrad_above w hkj, sideGrad_below w hjl] at h
    have h₁ := div_pos (hwp j) (sub_pos.mpr (hpx j).2)
    have h₂ := div_pos (hwp j) (sub_pos.mpr (hpx j).1)
    linarith
  have hu : 0 < x k - a := sub_pos.mpr (hpx k).1
  have hv : 0 < x l - a := sub_pos.mpr (hpx l).1
  have hbu : 0 < β p - x k := sub_pos.mpr (hpx k).2
  have hbv : 0 < β p - x l := sub_pos.mpr (hpx l).2
  have hbv' : 0 < β q - x l := sub_pos.mpr (hqx l).2
  have hlt : x k < x l := hx hkl
  have hL := lo_adjacent w hkl hs
  have hH := hi_adjacent w hkl hs
  have hPl := hP hkl hs
  have hk := hg k
  have hl := hg l
  simp only [heightGrad_off t β a w hkl.ne, heightGrad_off t β a w hkl.ne', heightGrad_own,
    sideGrad_above w hkl, sideGrad_below w hkl] at hk hl
  rw [ite_eq_right (fun h ↦ h.2 ⟨l, hkl⟩), sub_zero] at hk
  -- The equation at the lower mode holds in every case.
  have hk' : hi w k * (x k - a) = lo w l * (β p - x k) := by
    have : hi w k / (β p - x k) = lo w l / (x k - a) := by rw [hL, add_div]; linarith
    rwa [div_eq_div_iff hbu.ne' hu.ne'] at this
  by_cases ht : t = true ∧ ¬ ∃ j, l < j
  · -- The upper mode is the top level and its endpoint moves with it.
    have hz : hi w l = 0 := by
      refine Finset.sum_eq_zero fun j _ ↦ ite_eq_right fun h ↦ ht.2 ⟨j, h⟩
    have hT := tot_split w l
    rw [hz] at hT hH hl
    rw [ite_eq_left ht, zero_div] at hl
    have hl' : (w l : ℝ) * (x l - a) = (lo w l + tot w) * (β p - x l) := by
      have : (w l : ℝ) / (β p - x l) = (lo w l + tot w) / (x l - a) := by
        rw [add_div]; linarith
      rwa [div_eq_div_iff hbv.ne' hv.ne'] at this
    apply hnull k l hkl hPl
    rw [hH] at hk'
    rw [hT] at hl' ⊢
    have hc : (lo w l + w l) *
        (2 * lo w l * (x l - a) - (lo w l + (lo w l + w l + 0)) * (x k - a)) = 0 := by
      linear_combination lo w l * hl' - (lo w l + (lo w l + w l + 0)) * hk'
    have := (mul_eq_zero.mp hc).resolve_left (add_pos hPl (hwp l)).ne'
    linarith
  · -- Both winners have the same upper endpoint.
    rw [ite_eq_right ht, sub_zero] at hl
    have hB : β p = β q := by
      rcases hfix with h | h
      · obtain ⟨j, hj⟩ : ∃ j, l < j := by
          by_contra h'
          exact ht ⟨h, h'⟩
        have h := hg j
        simp only [heightGrad_off t β a w hj.ne', heightGrad_off t β a w (hkl.trans hj).ne',
          sideGrad_above w hj, sideGrad_above w (hkl.trans hj), neg_inj] at h
        rw [div_eq_div_iff (sub_pos.mpr (hpx j).2).ne' (sub_pos.mpr (hqx j).2).ne'] at h
        have := mul_left_cancel₀ (hwp j).ne' h
        linarith
      · exact h p q
    rw [← hB] at hl
    have hl' : hi w k * (x l - a) = lo w l * (β p - x l) := by
      have : hi w k / (β p - x l) = lo w l / (x l - a) := by rw [hH, add_div]; linarith
      rwa [div_eq_div_iff hbv.ne' hv.ne'] at this
    have hR : 0 < hi w k := by
      rw [hH]
      exact add_pos_of_nonneg_of_pos (hi_nonneg w l) (hwp l)
    have h₁ := mul_lt_mul_of_pos_left hlt hR
    have h₂ := mul_lt_mul_of_pos_left hlt hPl
    linarith

/-! ### Heights are log likelihoods -/

private theorem knot_value (g : Fin n → Fin r) {w : Fin r → ℕ}
    (hw : ∀ i, w i = (Finset.univ.filter (fun j ↦ g j = i)).card)
    {x : Fin r → ℝ} (hx : StrictMono x) {k : Fin r} {a B : ℝ} (hab : a < B)
    (hl : ∀ j, a < x j) (hr : ∀ j, k < j → x j < B) :
    likelihood a B (x ∘ g) (x k) = exp (tot w * (log 2 - log (B - a)) + side a B w k x) := by
  classical
  have hb : 0 < B - a := sub_pos.mpr hab
  have hF (j : Fin r) : 0 < factor a B (x k) (x j) ∧ log (factor a B (x k) (x j)) =
      if j < k then log (x j - a) - log (x k - a)
        else if k < j then log (B - x j) - log (B - x k) else 0 := by
    have hj := sub_pos.mpr (hl j)
    have hk := sub_pos.mpr (hl k)
    rcases lt_trichotomy j k with h | rfl | h
    · simp only [factor, ite_eq_left (hx h), ite_eq_left h]
      exact ⟨div_pos hj hk, log_div hj.ne' hk.ne'⟩
    · simp [factor]
    · have hj' := sub_pos.mpr (hr j h)
      have hk' := sub_pos.mpr ((hx h).trans (hr j h))
      simp only [factor, ite_eq_right (hx h).not_gt, ite_eq_left (hx h),
        ite_eq_right h.not_gt, ite_eq_left h]
      exact ⟨div_pos hj' hk', log_div hj'.ne' hk'.ne'⟩
  have hg (u : Fin r → ℝ) : (∑ j, u (g j)) = ∑ i, (w i : ℝ) * u i := by
    rw [← Finset.sum_fiberwise' Finset.univ g u]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp [hw i, nsmul_eq_mul]
  have hW : tot w = n := by simpa [tot] using (hg (fun _ ↦ 1)).symm
  have h₁ : 0 < (2 / (B - a)) ^ n := by positivity
  have h₂ : 0 < ∏ j, factor a B (x k) (x (g j)) := Finset.prod_pos fun j _ ↦ (hF (g j)).1
  change (2 / (B - a)) ^ n * ∏ j, factor a B (x k) (x (g j)) = _
  rw [← exp_log (mul_pos h₁ h₂), log_mul h₁.ne' h₂.ne', log_pow,
    log_prod fun j _ ↦ (hF (g j)).1.ne', hg fun j ↦ log (factor a B (x k) (x j)),
    log_div two_ne_zero hb.ne', hW, side]
  simp only [(hF _).2]

private theorem side_top {w : Fin r → ℕ} {k : Fin r} (h : ¬ ∃ j, k < j) (a B B' : ℝ)
    (x : Fin r → ℝ) : side a B w k x = side a B' w k x := by
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  have : ¬ k < j := fun hj ↦ h ⟨j, hj⟩
  simp [this]

private theorem chart_value (g : Fin n → Fin r) {w : Fin r → ℕ}
    (hw : ∀ i, w i = (Finset.univ.filter (fun j ↦ g j = i)).card)
    {x : Fin r → ℝ} (hx : StrictMono x) (t : Bool) {β : ℝ → ℝ} {k : Fin r} {a q : ℝ}
    (h : (q, x) ∈ chart β a) :
    likelihood a (upper t β k q x) (x ∘ g) (x k) = exp (height t β a w k q x) := by
  unfold height upper
  split_ifs with ht
  · rw [knot_value g hw hx (h k).1 (fun j ↦ (h j).1) (fun j hj ↦ (ht.2 ⟨j, hj⟩).elim),
      side_top ht.2 a (x k) (β q)]
  · exact knot_value g hw hx ((h k).1.trans (h k).2) (fun j ↦ (h j).1) (fun j _ ↦ (h j).2)

private noncomputable def fiber (g : Fin n → Fin r) (i : Fin r) : ℕ :=
  (Finset.univ.filter (fun j ↦ g j = i)).card

private theorem fiber_pos {g : Fin n → Fin r} (hg : Function.Surjective g) (i : Fin r) :
    0 < fiber g i := by
  obtain ⟨j, hj⟩ := hg i
  exact Finset.card_pos.mpr ⟨j, by simp [hj]⟩

/-! ### Almost every sample of strictly increasing levels -/

private theorem lower_winner (hn : 0 < n) (g : Fin n → Fin r) (hg : Function.Surjective g)
    {a : ℝ} {x : Fin r → ℝ} (hx : StrictMono x) (ha : ∀ i, a < x i)
    {k : Fin r} {p : ℝ × (ℝ × ℝ)} (hp : p ∈ heldLowerDomain (x ∘ g) a)
    (hm : IsMaxOn (jointLikelihood (x ∘ g)) (heldLowerDomain (x ∘ g) a) p) (hk : x k = p.2.2) :
    ∃ q, UniqueAE.Winner (chart id a) (height true id a (fiber g) k) x q ∧
      jointLikelihood (x ∘ g) p = exp (height true id a (fiber g) k q x) := by
  obtain ⟨l, b, c⟩ := p
  obtain rfl : l = a := hp.2
  obtain rfl : x k = c := hk
  have hpos := (((J4Triangular.held_lower hn (x ∘ g)).1 _ hp).mp hm).1
  have hb (j : Fin r) : x j ≤ b := by
    obtain ⟨i, rfl⟩ := hg j
    exact (hp.1.2.2 i).2
  have hle (q : ℝ) (hq : (q, x) ∈ chart id l) :
      exp (height true id l (fiber g) k q x) ≤ jointLikelihood (x ∘ g) (l, b, x k) := by
    rw [← chart_value g (w := fiber g) (fun _ ↦ rfl) hx true hq]
    refine hm (a := (l, upper true id k q x, x k))
      ⟨⟨?_, ⟨(ha k).le, ?_⟩, fun i ↦ ⟨(ha _).le, ?_⟩⟩, rfl⟩
    all_goals
      dsimp only [upper]
      split_ifs with ht
    · exact ha k
    · exact (hq k).1.trans (hq k).2
    · exact le_rfl
    · exact (hq k).2.le
    · exact hx.le_iff_le.mpr (le_of_not_gt fun h ↦ ht.2 ⟨_, h⟩)
    · exact (hq _).2.le
  suffices H : ∃ q, (q, x) ∈ chart id l ∧
      jointLikelihood (x ∘ g) (l, b, x k) ≤ exp (height true id l (fiber g) k q x) by
    obtain ⟨q, hq, hv⟩ := H
    have he := le_antisymm hv (hle q hq)
    exact ⟨q, ⟨hq, fun u hu ↦ exp_le_exp.mp (he ▸ hle u hu)⟩, he⟩
  by_cases ht : ∃ j, k < j
  · obtain ⟨j, hj⟩ := ht
    have hc := ((likelihood_pos_iff hp.1.1 hp.1.2.2 hp.1.2.1).mp hpos).2
    have hq : (b, x) ∈ chart id l := by
      refine fun i ↦ ⟨ha i, (hb i).lt_of_ne fun h ↦ ?_⟩
      obtain ⟨m, rfl⟩ := hg i
      have hkb : x k = b := hc m h
      exact ((hx hj).trans_le (hb j)).ne hkb
    refine ⟨b, hq, ?_⟩
    rw [← chart_value g (w := fiber g) (fun _ ↦ rfl) hx true hq, upper,
      ite_eq_right fun h ↦ h.2 ⟨j, hj⟩]
    exact le_rfl
  · have hq : (b + 1, x) ∈ chart id l :=
      fun i ↦ ⟨ha i, (hb i).trans_lt (lt_add_one b)⟩
    refine ⟨b + 1, hq, ?_⟩
    rw [← chart_value g (w := fiber g) (fun _ ↦ rfl) hx true hq, upper, ite_eq_left ⟨rfl, ht⟩]
    change (2 / (b - l)) ^ n * ∏ i, factor l b (x k) (x (g i)) ≤
      (2 / (x k - l)) ^ n * ∏ i, factor l (x k) (x k) (x (g i))
    have hf (i : Fin n) : factor l b (x k) (x (g i)) = factor l (x k) (x k) (x (g i)) := by
      have : ¬ x k < x (g i) := fun h ↦ ht ⟨_, hx.lt_iff_lt.mp h⟩
      simp [factor, this]
    have hw := sub_pos.mpr (ha k)
    simp only [hf]
    refine mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (div_nonneg zero_le_two ?_) ?_ n)
      (Finset.prod_nonneg fun i _ ↦ ?_)
    · linarith [hb k]
    · exact div_le_div_of_nonneg_left zero_le_two hw (by linarith [hb k])
    · rw [factor]
      split_ifs with h₁ h₂
      · exact div_nonneg (sub_pos.mpr (ha _)).le hw.le
      · exact (ht ⟨_, hx.lt_iff_lt.mp h₂⟩).elim
      · exact zero_le_one

private theorem ae_lower_sorted (a : ℝ) (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → (∀ i, a < x i) →
      ∃! p, p ∈ heldLowerDomain (x ∘ g) a ∧
        IsMaxOn (jointLikelihood (x ∘ g)) (heldLowerDomain (x ∘ g) a) p := by
  filter_upwards [ae_no_knot_ties true continuous_id (Or.inl rfl) a (fiber g) (fiber_pos hg)]
    with x hx hs ha
  obtain ⟨p, hp, _, hm⟩ := (held_lower_criterion hn (x ∘ g) a).mpr
    ⟨fun j ↦ (ha _).le, ⟨0, hn⟩, (ha _).ne'⟩
  refine ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ ?_⟩
  have hJ := J4Triangular.held_lower hn (x ∘ g) (a := a)
  obtain ⟨i, hi⟩ := ((hJ.1 p hp).mp hm).2.1
  obtain ⟨j, hj⟩ := ((hJ.1 q hq).mp hqm).2.1
  obtain ⟨u, hu, hv⟩ := lower_winner hn g hg hs ha hp hm hi
  obtain ⟨u', hu', hv'⟩ := lower_winner hn g hg hs ha hq hqm hj
  have he := exp_injective (hv.symm.trans ((le_antisymm (hqm hp) (hm hq)).trans hv'))
  refine hJ.2 p hp hm q hq hqm (hj.symm.trans (Eq.trans ?_ hi))
  rcases lt_trichotomy (g i) (g j) with h | h | h
  · exact (hx hs _ _ h _ _ hu hu' he).elim
  · exact congrArg x h.symm
  · exact (hx hs _ _ h _ _ hu' hu he.symm).elim

private theorem ae_both_sorted {a b : ℝ} (hab : a < b) (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → (∀ i, x i ∈ Ioo a b) →
      ∃! c, c ∈ Icc a b ∧ IsMaxOn (likelihood a b (x ∘ g)) (Icc a b) c := by
  filter_upwards [ae_no_knot_ties false (continuous_const (y := b)) (Or.inr fun _ _ ↦ rfl) a
    (fiber g) (fiber_pos hg)] with x hx hs hxb
  have hI (i : Fin n) : (x ∘ g) i ∈ Icc a b := Ioo_subset_Icc_self (hxb _)
  have hJ := (j6_heldEndpoints_maximizers hab hn hI).2 fun h ↦ by
    obtain ⟨i, hi⟩ := h.1
    exact (hxb (g i)).1.ne' hi
  obtain ⟨c, hc, hm⟩ := exists_isMaxOn hab hn hI
  refine ⟨c, ⟨hc, hm⟩, fun d ⟨hd, hdm⟩ ↦ ?_⟩
  obtain ⟨i, rfl⟩ := ((hJ c hc).mp hm).2.1
  obtain ⟨j, rfl⟩ := ((hJ d hd).mp hdm).2.1
  have hW (k : Fin r) : UniqueAE.Winner (chart (fun _ ↦ b) a)
      (height false (fun _ ↦ b) a (fiber g) k) x 0 :=
    ⟨fun j ↦ hxb j, fun _ _ ↦ le_rfl⟩
  have hv (k : Fin r) := chart_value g (w := fiber g) (fun _ ↦ rfl) hs false (k := k) (hW k).1
  simp only [upper, Bool.false_eq_true, false_and, ite_false] at hv
  have he : likelihood a b (x ∘ g) (x (g i)) = likelihood a b (x ∘ g) (x (g j)) :=
    le_antisymm (hdm hc) (hm hd)
  rw [hv, hv] at he
  have he := exp_injective he
  rcases lt_trichotomy (g i) (g j) with h | h | h
  · exact (hx hs _ _ h _ _ (hW _) (hW _) he).elim
  · exact congrArg x h.symm
  · exact (hx hs _ _ h _ _ (hW _) (hW _) he.symm).elim

/-! ### Unordered levels -/

/-- A property of samples that holds for almost every increasing vector of levels, at every
assignment of observations to levels, holds for almost every vector of levels. -/
private theorem ae_of_sorted {Q : (Fin n → ℝ) → Prop} {T : Set ℝ}
    (h : ∀ g : Fin n → Fin r, Function.Surjective g →
      ∀ᵐ x : Fin r → ℝ, StrictMono x → (∀ i, x i ∈ T) → Q (x ∘ g))
    (g : Fin n → Fin r) (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, x i ∈ T) → Q (x ∘ g) := by
  have hperm : ∀ᵐ x : Fin r → ℝ, ∀ σ : Equiv.Perm (Fin r),
      StrictMono (x ∘ σ) → (∀ i, x (σ i) ∈ T) → Q ((x ∘ σ) ∘ (σ.symm ∘ g)) := by
    refine ae_all_iff.mpr fun σ ↦ ?_
    have H := (volume_measurePreserving_piCongrLeft (fun _ : Fin r ↦ ℝ)
      σ.symm).quasiMeasurePreserving.ae (h (σ.symm ∘ g) (σ.symm.surjective.comp hg))
    filter_upwards [H] with x hx
    have he : MeasurableEquiv.piCongrLeft (fun _ : Fin r ↦ ℝ) σ.symm x = x ∘ σ := by
      funext i
      rw [MeasurableEquiv.coe_piCongrLeft]
      simpa using Equiv.piCongrLeft_apply (fun _ : Fin r ↦ ℝ) σ.symm x i
    rwa [he] at hx
  filter_upwards [hperm, ae_injective] with x hx hinj hT
  have hs : StrictMono (x ∘ Tuple.sort x) :=
    (Tuple.monotone_sort x).strictMono_of_injective (hinj.comp (Tuple.sort x).injective)
  have := hx (Tuple.sort x) hs fun i ↦ hT _
  convert this using 1
  funext i
  simp

/-! ### Final theorems -/

/-- Triangular fit with the lower endpoint held at `a`: for almost every vector of levels in
the support, at any fixed assignment of observations to levels, the maximum is attained and
the maximizer over the whole domain is unique. -/
theorem held_lower_ae_unique (a : ℝ) (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, a ≤ x i) →
      ∃! p, p ∈ heldLowerDomain (x ∘ g) a ∧
        IsMaxOn (jointLikelihood (x ∘ g)) (heldLowerDomain (x ∘ g) a) p := by
  have H := ae_of_sorted (T := Ioi a) (Q := fun y ↦ ∃! p, p ∈ heldLowerDomain y a ∧
    IsMaxOn (jointLikelihood y) (heldLowerDomain y a) p)
    (fun g hg ↦ ae_lower_sorted a hn g hg) g hg
  filter_upwards [H, ae_ne_const a] with x hx hne ha
  exact hx fun i ↦ (ha i).lt_of_ne (hne i).symm

private def reflect (p : ℝ × (ℝ × ℝ)) : ℝ × (ℝ × ℝ) := (-p.2.1, -p.1, -p.2.2)

private theorem reflect_reflect (p : ℝ × (ℝ × ℝ)) : reflect (reflect p) = p := by
  simp [reflect]

private theorem reflect_mem (y : Fin n → ℝ) (b : ℝ) (p : ℝ × (ℝ × ℝ)) :
    reflect p ∈ heldLowerDomain (fun j ↦ -y j) (-b) ↔ p ∈ heldUpperDomain y b := by
  simp only [heldLowerDomain, heldUpperDomain, jointDomain, reflect, mem_inter_iff,
    Set.mem_ofPred_eq, neg_lt_neg_iff, mem_Icc, neg_le_neg_iff, neg_inj]
  refine and_congr_left fun _ ↦ and_congr_right fun _ ↦ and_congr and_comm ?_
  exact forall_congr' fun _ ↦ and_comm

private theorem reflect_value (y : Fin n → ℝ) (p : ℝ × (ℝ × ℝ)) :
    jointLikelihood (fun j ↦ -y j) (reflect p) = jointLikelihood y p := by
  obtain ⟨a, b, c⟩ := p
  have hf (z : ℝ) : factor (-b) (-a) (-c) (-z) = factor a b c z := by
    simp only [factor, neg_lt_neg_iff, neg_sub_neg]
    rcases lt_trichotomy z c with h | rfl | h
    · simp only [h, h.not_gt, ite_true, ite_false]
    · simp
    · simp only [h, h.not_gt, ite_true, ite_false]
  simp only [jointLikelihood, likelihood, reflect, hf, neg_sub_neg]

private theorem reflect_unique {y : Fin n → ℝ} {b : ℝ}
    (h : ∃! p, p ∈ heldLowerDomain (fun j ↦ -y j) (-b) ∧ IsMaxOn (jointLikelihood fun j ↦ -y j)
      (heldLowerDomain (fun j ↦ -y j) (-b)) p) :
    ∃! p, p ∈ heldUpperDomain y b ∧ IsMaxOn (jointLikelihood y) (heldUpperDomain y b) p := by
  obtain ⟨p, ⟨hp, hm⟩, hu⟩ := h
  refine ⟨reflect p, ⟨?_, fun q hq ↦ ?_⟩, fun q ⟨hq, hqm⟩ ↦ ?_⟩
  · rwa [← reflect_mem, reflect_reflect]
  · have := hm ((reflect_mem y b q).mpr hq)
    change jointLikelihood y q ≤ jointLikelihood y (reflect p)
    rw [← reflect_value y q, ← reflect_value y (reflect p), reflect_reflect]
    exact this
  · rw [← reflect_reflect q, hu (reflect q) ⟨(reflect_mem y b q).mpr hq, fun u hu ↦ ?_⟩]
    change jointLikelihood _ u ≤ jointLikelihood _ (reflect q)
    rw [reflect_value, ← reflect_reflect u, reflect_value]
    exact hqm (by rwa [← reflect_mem, reflect_reflect])

/-- Triangular fit with the upper endpoint held at `b`: for almost every vector of levels in
the support, at any fixed assignment of observations to levels, the maximum is attained and
the maximizer over the whole domain is unique. -/
theorem held_upper_ae_unique (b : ℝ) (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, x i ≤ b) →
      ∃! p, p ∈ heldUpperDomain (x ∘ g) b ∧
        IsMaxOn (jointLikelihood (x ∘ g)) (heldUpperDomain (x ∘ g) b) p := by
  filter_upwards [(Measure.measurePreserving_neg
    (volume : Measure (Fin r → ℝ))).quasiMeasurePreserving.ae
      (held_lower_ae_unique (-b) hn g hg)] with x hx hb
  exact reflect_unique (hx fun i ↦ neg_le_neg (hb i))

/-- Triangular fit with both endpoints held at `a < b`: for almost every vector of levels in
the support, at any fixed assignment of observations to levels, the maximum is attained and
the maximizing mode in `[a, b]` is unique. -/
theorem held_both_ae_unique {a b : ℝ} (hab : a < b) (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, x i ∈ Icc a b) →
      ∃! c, c ∈ Icc a b ∧ IsMaxOn (likelihood a b (x ∘ g)) (Icc a b) c := by
  have H := ae_of_sorted (T := Ioo a b) (Q := fun y ↦ ∃! c, c ∈ Icc a b ∧
    IsMaxOn (likelihood a b y) (Icc a b) c) (fun g hg ↦ ae_both_sorted hab hn g hg) g hg
  filter_upwards [H, ae_ne_const a, ae_ne_const b] with x hx hna hnb hI
  exact hx fun i ↦ ⟨(hI i).1.lt_of_ne (hna i).symm, (hI i).2.lt_of_ne (hnb i)⟩

/-! ### Positive counts -/

private theorem expanded_eq (w : Fin r → ℕ) (hw : ∀ i, 0 < w i) :
    ∃ g : Fin (Fintype.card (Σ i, Fin (w i))) → Fin r, Function.Surjective g ∧
      ∀ x : Fin r → ℝ, AE5Lomax.expanded w x = x ∘ g := by
  refine ⟨fun j ↦ ((Fintype.equivFin (Σ i, Fin (w i))).symm j).1, fun i ↦ ?_, fun _ ↦ rfl⟩
  exact ⟨Fintype.equivFin _ ⟨i, ⟨0, hw i⟩⟩, by simp⟩

private theorem card_pos (w : Fin r → ℕ) (hw : ∀ i, 0 < w i) (hr : 0 < r) :
    0 < Fintype.card (Σ i, Fin (w i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨⟨0, hr⟩, ⟨0, hw _⟩⟩⟩

/-- Held lower endpoint, for every fixed vector of positive counts at one or more levels. -/
theorem held_lower_counts_ae_unique (a : ℝ) (hr : 0 < r) (w : Fin r → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, a ≤ x i) →
      let y := AE5Lomax.expanded w x
      ∃! p, p ∈ heldLowerDomain y a ∧ IsMaxOn (jointLikelihood y) (heldLowerDomain y a) p := by
  obtain ⟨g, hg, he⟩ := expanded_eq w hw
  simp only [he]
  exact held_lower_ae_unique a (card_pos w hw hr) g hg

/-- Held upper endpoint, for every fixed vector of positive counts at one or more levels. -/
theorem held_upper_counts_ae_unique (b : ℝ) (hr : 0 < r) (w : Fin r → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, x i ≤ b) →
      let y := AE5Lomax.expanded w x
      ∃! p, p ∈ heldUpperDomain y b ∧ IsMaxOn (jointLikelihood y) (heldUpperDomain y b) p := by
  obtain ⟨g, hg, he⟩ := expanded_eq w hw
  simp only [he]
  exact held_upper_ae_unique b (card_pos w hw hr) g hg

/-- Both endpoints held, for every fixed vector of positive counts at one or more levels. -/
theorem held_both_counts_ae_unique {a b : ℝ} (hab : a < b) (hr : 0 < r) (w : Fin r → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin r → ℝ, (∀ i, x i ∈ Icc a b) →
      let y := AE5Lomax.expanded w x
      ∃! c, c ∈ Icc a b ∧ IsMaxOn (likelihood a b y) (Icc a b) c := by
  obtain ⟨g, hg, he⟩ := expanded_eq w hw
  simp only [he]
  exact held_both_ae_unique hab (card_pos w hw hr) g hg

end UnivariateML.AE17Triangular
end
