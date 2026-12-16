module

public import Asymptotics.Basic.Model
public import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false

/-!
# Rational witnesses for corners of an upper envelope

Suppose two differentiable functions touch an envelope from below with
different slopes. For every slope strictly between them, subtracting the
corresponding linear function gives a local minimum at the contact point.
Two rational slopes and a common rational interval suffice to witness it.

## Deviations

The envelope itself need not be continuous or differentiable.
-/

public section

open Set Filter Topology

namespace Asymptotics.Envelope

theorem corner_of_touch {f g h : ℝ → ℝ} {x s t : ℝ}
    (hg : HasDerivAt g s x) (hh : HasDerivAt h t x) (hst : s < t)
    (hge : g x = f x) (hhe : h x = f x)
    (hgf : g ≤ᶠ[𝓝 x] f) (hhf : h ≤ᶠ[𝓝 x] f) :
    ∃ a b r q : ℚ, r < q ∧ x ∈ Icc (a : ℝ) b ∧
      IsMinOn (fun y ↦ f y - (r : ℝ) * y) (Icc (a : ℝ) b) x ∧
      IsMinOn (fun y ↦ f y - (q : ℝ) * y) (Icc (a : ℝ) b) x := by
  have hmin (c : ℝ) (hsc : s < c) (hct : c < t) :
      ∀ᶠ y in 𝓝 x, f x - c * x ≤ f y - c * y := by
    have hleft := (hasDerivAt_iff_tendsto_slope_left_right.mp hg).1.eventually (Iio_mem_nhds hsc)
    have hright := (hasDerivAt_iff_tendsto_slope_left_right.mp hh).2.eventually (Ioi_mem_nhds hct)
    filter_upwards [eventually_nhdsWithin_iff.mp hleft, eventually_nhdsWithin_iff.mp hright,
      hgf, hhf] with y hly hry hgy hhy
    rcases lt_trichotomy y x with hlt | rfl | hgt
    · have he : slope g x y < c := hly hlt
      rw [slope_def_field, div_lt_iff_of_neg (sub_neg.mpr hlt)] at he
      linarith only [he, hge, hgy]
    · exact le_rfl
    · have he : c < slope h x y := hry hgt
      rw [slope_def_field, lt_div_iff₀ (sub_pos.mpr hgt)] at he
      linarith only [he, hhe, hhy]
  obtain ⟨r, hsr, hrt⟩ := exists_rat_btwn hst
  obtain ⟨q, hrq, hqt⟩ := exists_rat_btwn hrt
  have hm := (hmin r hsr hrt).and (hmin q (hsr.trans hrq) hqt)
  obtain ⟨l, u, hx, hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp hm
  obtain ⟨a, hla, hax⟩ := exists_rat_btwn hx.1
  obtain ⟨b, hxb, hbu⟩ := exists_rat_btwn hx.2
  have hI : Icc (a : ℝ) b ⊆ Ioo l u :=
    fun _ hy ↦ ⟨hla.trans_le hy.1, hy.2.trans_lt hbu⟩
  exact ⟨a, b, r, q, by exact_mod_cast hrq, ⟨hax.le, hxb.le⟩,
    fun _ hy ↦ (hsub (hI hy)).1, fun _ hy ↦ (hsub (hI hy)).2⟩

end Asymptotics.Envelope

end
