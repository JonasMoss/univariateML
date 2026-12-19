module

public import Asymptotics.Families.GB2CubicProcess
import Mathlib.Topology.Order.Compact

set_option linter.style.header false

/-! # Compact nuisance profiling at either Huber face

At each window point maximize over the same compact set of location
and scale pairs. Center at the separately maximized endpoint value.
A uniform bound for increments at fixed nuisance values carries over
to the profile, even if the maximizers differ or there are ties.

## Deviations

The search region is deterministic, compact and nonempty with positive
scales. Continuity of the total likelihood contrast is an input.
-/

@[expose] public section
open Set MeasureTheory Real Filter
namespace Asymptotics.HuberProfile
open GB2Cubic (Window Paths lo)
noncomputable section

structure Search where
  region : Set (ℝ × ℝ)
  compact : IsCompact region
  ne : region.Nonempty
  pos : ∀ p ∈ region, 0 < p.2

instance (K : Search) : CompactSpace K.region := isCompact_iff_compactSpace.mp K.compact
instance (K : Search) : Nonempty K.region := K.ne.to_subtype

/-- Deterministic search regions staying inside a fixed root-n box. -/
def Local (K : ℕ → Search) :=
  ∃ R : ℝ, 0 ≤ R ∧ ∀ᶠ n : ℕ in atTop, ∀ p ∈ (K n).region,
    |p.1| ≤ R / sqrt n ∧ |p.2 - 1| ≤ R / sqrt n

variable (K : Search) (L : (ℕ → ℝ) → Window → ℝ × ℝ → ℝ)
  (hL : Continuous (fun z : (ℕ → ℝ) × Window × K.region ↦ L z.1 z.2.1 z.2.2))

def maximum (x : ℕ → ℝ) (s : Window) :=
  sSup ((fun p : K.region ↦ L x s p) '' univ)

include hL in
theorem attained (x : ℕ → ℝ) (s : Window) :
    ∃ p ∈ K.region, maximum K L x s = L x s p ∧ ∀ q ∈ K.region, L x s q ≤ L x s p := by
  have hc : Continuous (fun p : K.region ↦ L x s p) :=
    hL.comp (continuous_const.prodMk (continuous_const.prodMk continuous_id))
  obtain ⟨p,_,hp,h⟩ := isCompact_univ.exists_sSup_image_eq_and_ge univ_nonempty hc.continuousOn
  exact ⟨p.val,p.property,hp,fun q hq ↦ h ⟨q,hq⟩ (mem_univ _)⟩

include hL in
theorem maximum_cont {Y : Type*} [TopologicalSpace Y] {x : Y → ℕ → ℝ} {s : Y → Window}
    (hx : Continuous x) (hs : Continuous s) :
    Continuous (fun y ↦ maximum K L (x y) (s y)) := by
  apply isCompact_univ.continuous_sSup (f := fun y (p : K.region) ↦ L (x y) (s y) p)
  exact hL.comp ((hx.comp continuous_fst).prodMk
    ((hs.comp continuous_fst).prodMk continuous_snd))

/-- The gain over the fitted endpoint as a continuous path. -/
def profile (x : ℕ → ℝ) : Paths :=
  ⟨fun s ↦ maximum K L x s - maximum K L x lo,
    (maximum_cont K L hL continuous_const continuous_id).sub continuous_const⟩

@[simp] theorem profile_lo (x : ℕ → ℝ) : profile K L hL x lo = 0 := sub_self _

theorem profile_continuous : Continuous (profile K L hL) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact (maximum_cont K L hL continuous_fst continuous_snd).sub
    (maximum_cont K L hL continuous_fst continuous_const)

theorem profile_meas : Measurable (profile K L hL) := (profile_continuous K L hL).measurable

/-- The maximizer at the endpoint gives the lower comparison, and a
maximizer at the trial point gives the upper comparison. -/
theorem profile_close (x : ℕ → ℝ) (curve : Paths) {ε : ℝ}
    (h : ∀ p ∈ K.region, ∀ s, |L x s p - L x lo p - curve s| < ε) :
    dist (profile K L hL x) curve < ε := by
  obtain ⟨p,hp,ep,mp⟩ := attained K L hL x lo
  apply (ContinuousMap.dist_lt_iff ((abs_nonneg _).trans_lt (h p hp lo))).mpr
  intro s
  obtain ⟨q,hq,eq,mq⟩ := attained K L hL x s
  rw [Real.dist_eq,abs_lt]
  change -ε < maximum K L x s - maximum K L x lo - curve s ∧
    maximum K L x s - maximum K L x lo - curve s < ε
  rw [ep, eq]
  constructor
  · linarith only [mq p hp,(abs_lt.mp (h p hp s)).1]
  · linarith only [mp q hq,(abs_lt.mp (h q hq s)).2]

end
end Asymptotics.HuberProfile
end
