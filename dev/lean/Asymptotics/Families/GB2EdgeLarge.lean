module

public import Asymptotics.Families.GB2EdgeContact
public import Asymptotics.Families.GB2EdgeSum
public import Asymptotics.Families.GB2EdgeEnvelope
public import Asymptotics.Families.GB2EdgeContinuous

set_option linter.style.header false

/-! # Exclusion of diverging total widths at a GB2 edge

The observation at twice the width bounds the relative contact. On a
subsequence where that contact converges, the cost over the growing
collection of ranks is bounded below by the half-line integral. A
strict gap in the limiting direction then rules out competition.

## Deviations

This is a deterministic result assuming the depth law at the proposed
scale, a limiting unit direction and a strict integral gap.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Edge

theorem no_diverge {N : ℕ → ℕ} {Y : ℕ → ℕ → ℝ} {u k w b c a : ℕ → ℝ} {U K C : ℝ}
    (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n) (hwid : ∀ n, u n + k n = 1)
    (hw : ∀ n, 0 < w n) (tu : Tendsto u atTop (𝓝 U)) (tk : Tendsto k atTop (𝓝 K))
    (tw : Tendsto w atTop atTop) (tc : Tendsto c atTop (𝓝 C))
    (ha : ∀ n, 1 ≤ a n) (hord : ∀ n, MonotoneOn (Y n) (Iio (N n)))
    (tn : Tendsto (fun n ↦ (N n : ℝ) / w n) atTop atTop)
    (ty : ∀ v : ℝ, 0 < v → Tendsto (fun n ↦ Y n ⌊w n * v⌋₊ / w n) atTop (𝓝 v))
    (hC : ∀ d : ℝ, d + C < ∫ z in Ioi 0, penalty U K (z-d))
    (hfit : ∀ᶠ n in atTop, a n * (∑ i ∈ Finset.range (N n),
      penalty (u n) (k n) (Y n i / w n - b n)) ≤ w n * (b n + c n)) : False := by
  have hU : 0 ≤ U := ge_of_tendsto tu (.of_forall hu)
  have hK : 0 ≤ K := ge_of_tendsto tk (.of_forall hk)
  have hUK : U + K = 1 :=
    tendsto_nhds_unique (tu.add tk) (tendsto_const_nhds.congr (fun n ↦ (hwid n).symm))
  have hb : ∀ᶠ n in atTop, b n ∈ Icc (-C-1) (5+C) :=
    contact_bounds (.of_forall hu) (.of_forall hk) (.of_forall hwid) tw
      (.of_forall ha) (.of_forall hord) tn
      (by simpa only [mul_comm (2:ℝ)] using ty 2 (by norm_num)) tc hfit
  obtain ⟨d,_,φ,hφ,td⟩ := isCompact_Icc.tendsto_subseq' hb.frequently
  have tφ := hφ.tendsto_atTop
  obtain ⟨r,hr,hr'⟩ := exists_between (hC d)
  let g (n : ℕ) (z : ℝ) := penalty (u (φ n)) (k (φ n)) (z - b (φ n))
  have hlim (v : ℝ) (_ : 0 < v) (z : ℕ → ℝ) (hz : Tendsto z atTop (𝓝 v)) :
      Tendsto (fun n ↦ g n (z n)) atTop (𝓝 (penalty U K (v-d))) :=
    penalty_limit (fun n ↦ hu (φ n)) (fun n ↦ hk (φ n)) (by rw [hUK]; exact one_pos)
      (tu.comp tφ) (tk.comp tφ) (hz.sub td)
  have hlower := sum_lower (N := N ∘ φ) (Y := Y ∘ φ) (H := w ∘ φ) (g := g)
    (fun n ↦ hw (φ n)) (tw.comp tφ) (tn.comp tφ) (fun v hv ↦ (ty v hv).comp tφ)
    (fun n _ ↦ penalty_nonneg (hu (φ n)) (hk (φ n)) _)
    (penalty_integrable hU hK hUK d) hlim hr'
  obtain ⟨n,hn,hb',hfit'⟩ := (hlower.and
    (((td.add (tc.comp tφ)).eventually_lt_const hr).and (tφ.eventually hfit))).exists
  have hs : 0 ≤ ∑ i ∈ Finset.range (N (φ n)), g n (Y (φ n) i / w (φ n)) :=
    Finset.sum_nonneg fun _ _ ↦ penalty_nonneg (hu (φ n)) (hk (φ n)) _
  refine hn.not_ge ?_
  apply (div_le_iff₀' (hw (φ n))).mpr
  exact ((le_mul_of_one_le_left hs (ha (φ n))).trans hfit').trans
    (mul_le_mul_of_nonneg_left hb'.le (hw (φ n)).le)

end Asymptotics.GB2Edge
end
