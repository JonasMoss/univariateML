module

public import Asymptotics.Families.FrechetMajorantComparison
public import Asymptotics.Families.FrechetFixedJoint
public import Asymptotics.Families.FrechetFixedThreshold

set_option linter.style.header false

/-!
# Local and global Fréchet maxima in fixed-shape coordinates

Center a nonempty sample at its minimum to convert the free location to
a positive gap. The transformed log likelihood is finite exactly on the
feasible side, where the fixed-shape profile results apply.

## Deviations

This is a deterministic result. It requires a feasible local maximum
and does not assert one exists for every sample.
-/

@[expose] public section

open Set Filter Topology
open UnivariateML.Frechet (logLik)

namespace Asymptotics.Frechet

variable {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin d)

/-- Free location and scale, in that order. -/
def freeLocationScale : Fin 2 ↪ Fin 3 := ⟨![1, 2], by decide⟩

/-- Only the location is fitted. -/
def freeLocation : Fin 1 ↪ Fin 3 := ⟨![1], by decide⟩

/-- Every feasible local maximum strictly dominates every other trial. -/
def FixedShapeChart (e : Fin d ↪ Fin 3) : Prop :=
  ∀ {p : V}, p ∈ vectorAmbient → ∀ {n : ℕ}, 0 < n → ∀ x : ℕ → ℝ,
    let f := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
    let D := f ⁻¹' vectorAmbient
    let L := fun z ↦ ∑ i ∈ Finset.range n, VLogE (x i) (f z)
    ∀ a ∈ D, (∀ i ∈ Finset.range n, f a 1 < x i) → IsLocalMax L a →
      ∀ z ∈ D, z ≠ a → L z < L a

private theorem fixed_chart_of_centered (e : Fin d ↪ Fin 3)
    (hc : ∀ {p : V}, p ∈ vectorAmbient → ∀ {n : ℕ}, 0 < n →
      ∀ g : Fin n → ℝ, (∀ i, 0 ≤ g i) → ∀ m : ℝ,
        let f := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
        let D := f ⁻¹' vectorAmbient
        let R := fun z ↦ logLik g (f z 0) (m - f z 1) (f z 2)
        ∀ a ∈ D, 0 < m - f a 1 → IsLocalMax R a →
          ∀ z ∈ D, 0 < m - f z 1 → z ≠ a → R z < R a) :
    FixedShapeChart e := by
  intro p hp n hn x f D L a ha hobs hmax z hz hne
  obtain ⟨j, hj, hmin⟩ := (Finset.range n).exists_min_image x
    (Finset.nonempty_range_iff.mpr hn.ne')
  let m := x j
  let g := fun i : Fin n ↦ x i - m
  let R := fun v ↦ logLik g (f v 0) (m - f v 1) (f v 2)
  have hg (i : Fin n) : 0 ≤ g i := sub_nonneg.mpr (hmin i (Finset.mem_range.mpr i.isLt))
  have heq (v : U) (hv : f v 1 < m) : L v = (R v : EReal) := by
    unfold R logLik L g
    rw [coe_sum_ereal, ← Fin.sum_univ_eq_sum_range]
    apply Finset.sum_congr rfl
    intro i _
    have hi := hv.trans_le (hmin i (Finset.mem_range.mpr i.isLt))
    rw [VLogE, logDensity, ite_eq_left (show (physicalV (f v)).2.1 < x i from hi)]
    rw [sub_add_sub_cancel]
    rfl
  have ham : f a 1 < m := hobs j hj
  rw [heq a ham]
  by_cases hzm : f z 1 < m
  · rw [heq z hzm, EReal.coe_lt_coe_iff]
    refine hc hp hn g hg m a ha (sub_pos.mpr ham) ?_ z hz (sub_pos.mpr hzm) hne
    have hf : Continuous (fun v ↦ f v 1) := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).comp
      (Held.chart_isometry _ (Held.includeCoordinates_isometry e) p (Held.freeTruth e p)).continuous
    change ∀ᶠ v in 𝓝 a, L v ≤ L a at hmax
    change ∀ᶠ v in 𝓝 a, R v ≤ R a
    filter_upwards [hmax, hf.continuousAt.eventually (gt_mem_nhds ham)] with v h hv
    rw [heq v hv, heq a ham, EReal.coe_le_coe_iff] at h
    exact h
  · unfold L
    rw [← Finset.add_sum_erase _ _ hj, VLogE, logDensity,
      ite_eq_right (show ¬ (physicalV (f z)).2.1 < x j from hzm), EReal.bot_add]
    exact EReal.bot_lt_coe _

/-- The two-dimensional chart permits both location and scale to move. -/
theorem fixedShapeChart_joint : FixedShapeChart freeLocationScale := by
  apply fixed_chart_of_centered
  intro p hp n hn g hg m f D R a ha he hm z hz hze hne
  have hl (v : EuclideanSpace ℝ (Fin 2)) : f v 1 = v 0 :=
    Held.chart_free freeLocationScale p v 0
  have hs (v : EuclideanSpace ℝ (Fin 2)) : f v 2 = v 1 :=
    Held.chart_free freeLocationScale p v 1
  have hk (v : EuclideanSpace ℝ (Fin 2)) : f v 0 = p 0 :=
    Held.chart_held freeLocationScale p v (by decide)
  let b := (m - f a 1, f a 2)
  let phi (u : ℝ × ℝ) := (!₂[m - u.1, u.2] : EuclideanSpace ℝ (Fin 2))
  have hb : phi b = a := by
    ext i
    fin_cases i <;> simp [phi, b, hl, hs]
  have hc : Continuous phi := by
    unfold phi
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact (continuous_const (y := m)).sub continuous_fst
    · exact continuous_snd
  have hu : IsLocalMax (fun u : ℝ × ℝ ↦ logLik g (p 0) u.1 u.2) b := by
    change IsLocalMax R a at hm
    rw [← hb] at hm
    have h := hm.comp_continuous hc.continuousAt
    have hR : R ∘ phi = fun u : ℝ × ℝ ↦ logLik g (p 0) u.1 u.2 := by
      funext u
      simp [R, hk, hl, hs, phi]
    rwa [hR] at h
  have hneq : (m - f z 1, f z 2) ≠ b := by
    intro h
    apply hne
    rw [← hb, ← h]
    ext i
    fin_cases i <;> simp [phi, hl, hs]
  unfold R
  rw [hk z, hk a]
  exact fixed_joint_strict hn hg hp.1 he ha.2 hu (m - f z 1, f z 2) ⟨hze, hz.2⟩ hneq

/-- On the location-only chart the scale retains its true value. -/
theorem fixedShapeChart_single : FixedShapeChart freeLocation := by
  apply fixed_chart_of_centered
  intro p hp n hn g hg m f D R a ha he hm z hz hze hne
  have hl (v : EuclideanSpace ℝ (Fin 1)) : f v 1 = v 0 :=
    Held.chart_free freeLocation p v 0
  have hs (v : EuclideanSpace ℝ (Fin 1)) : f v 2 = p 2 :=
    Held.chart_held freeLocation p v (by decide)
  have hk (v : EuclideanSpace ℝ (Fin 1)) : f v 0 = p 0 :=
    Held.chart_held freeLocation p v (by decide)
  let b := m - f a 1
  let phi (u : ℝ) := (!₂[m - u] : EuclideanSpace ℝ (Fin 1))
  have hb : phi b = a := by
    ext i
    fin_cases i
    simp [phi, b, hl]
  have hc : Continuous phi := by
    unfold phi
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    exact (continuous_const (y := m)).sub continuous_id
  have hu : IsLocalMax (fun u : ℝ ↦ logLik g (p 0) u (p 2)) b := by
    change IsLocalMax R a at hm
    rw [← hb] at hm
    have h := hm.comp_continuous hc.continuousAt
    have hR : R ∘ phi = fun u : ℝ ↦ logLik g (p 0) u (p 2) := by
      funext u
      simp [R, hk, hl, hs, phi]
    rwa [hR] at h
  have hneq : m - f z 1 ≠ b := by
    intro h
    apply hne
    rw [← hb, ← h]
    ext i
    fin_cases i
    simp [phi, hl]
  unfold R
  rw [hk z, hk a, hs z, hs a]
  exact fixed_threshold_global hn hg hp.1 he hp.2 hu (m - f z 1) hze hneq

end Asymptotics.Frechet

end
