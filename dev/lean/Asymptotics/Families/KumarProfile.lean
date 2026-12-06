module

public import UnivariateML.Family.Kumaraswamy
import Mathlib.Analysis.Convex.Slope

set_option linter.style.header false

@[expose] public section

open Set Real

namespace Asymptotics.KumarProfile

open UnivariateML.Kumaraswamy

/-- Two profile comparisons give uniform exclusion of every first shape
outside a fixed interval, independently of the second shape. -/
theorem outside_profile {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, x i ∈ Ioo 0 1) {L a₀ U b₀ δ : ℝ}
    (hL : 0 < L) (hLa : L < a₀) (haU : a₀ < U) (hδ : 0 < δ)
    (hleft : profile x L ≤ logLik x a₀ b₀ - δ)
    (hright : profile x U ≤ logLik x a₀ b₀ - δ)
    (hb₀ : 0 < b₀) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hout : a ≤ L ∨ U ≤ a) :
    logLik x a b ≤ logLik x a₀ b₀ - δ := by
  have hprof (c d : ℝ) (hc : 0 < c) (hd : 0 < d) :
      logLik x c d ≤ profile x c := by
    by_cases he : d = shape x c
    · rw [he]; exact le_rfl
    · exact ((held_a hn hx hc).2 d hd he).le
  have htruth := hprof a₀ b₀ (hL.trans hLa) hb₀
  have hconc := (profile_strictConcave hn hx).concaveOn
  apply (hprof a b ha hb).trans
  rcases hout with h | h
  · rcases h.lt_or_eq with h | rfl
    · have hs := hconc.slope_anti_adjacent (show a ∈ Ioi 0 from ha)
        (show a₀ ∈ Ioi 0 from hL.trans hLa) h hLa
      have hpos : 0 ≤ (profile x a₀ - profile x L) / (a₀ - L) :=
        div_nonneg (by linarith) (sub_pos.mpr hLa).le
      have hh := (le_div_iff₀ (sub_pos.mpr h)).mp (hpos.trans hs)
      linarith
    · exact hleft
  · rcases h.lt_or_eq with h | he
    · have hs := hconc.slope_anti_adjacent (show a₀ ∈ Ioi 0 from hL.trans hLa)
        (show a ∈ Ioi 0 from ha) haU h
      have hneg : (profile x U - profile x a₀) / (U - a₀) ≤ 0 :=
        div_nonpos_of_nonpos_of_nonneg (by linarith) (sub_pos.mpr haU).le
      have hh := (div_le_iff₀ (sub_pos.mpr h)).mp (hs.trans hneg)
      linarith
    · rw [← he]; exact hright

end Asymptotics.KumarProfile
