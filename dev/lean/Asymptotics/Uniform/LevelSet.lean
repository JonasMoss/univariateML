module

public import Asymptotics.Uniform.HypoSup
public import Mathlib.Analysis.Normed.Affine.AddTorsor
public import Mathlib.Analysis.Convex.Basic
import Mathlib.Analysis.Convex.Topology
import Mathlib.Tactic

set_option linter.style.header false

/-! # Level sets in the limit

Proposition 6 of `dev/research/uniform-wilks/interest.md`. Let `T n` be convex sets with limit `T`,
and let `f n` be continuous on `T n`, in the application `f n t = φ (p n t) - φ (p n o)`. Suppose
that `a n * f n` converges to `g` uniformly near each point, with `a n > 0`. For the level sets
`F n = {t ∈ T n | f n t = 0}`:

* `levelLimit_subset`: every limit `F` of the `F n` is contained in `{g = 0} ∩ T`;
* `setTendsto_zeroSet`: if `g` takes both signs on `T` near each of its zeros on `T`, then the
  `F n` converge to `{g = 0} ∩ T`, so that every limit is this set;
* `setTendsto_zeroSet_affine`: for affine `g`, in particular for linear `g`, it is enough that `g`
  takes both signs somewhere on `T`;
* `tendsto_rescaled_of_seq`: for sequences the uniformity follows from the written condition
  `a n * f n (t n) → g t` whenever `T n ∋ t n → t`.

## Deviations

The sets are in any real normed space, and the index set has any filter. The written
proposition has `ℝᵈ`. The inclusion needs neither convexity nor positive `a n`.
-/

public section

open Filter Set Topology

namespace Asymptotics.Uniform

variable {ι E : Type*} {l : Filter ι} {T : ι → Set E} {T' F : Set E} {f : ι → E → ℝ}
  {a : ι → ℝ} {g : E → ℝ}

/-- The written condition, along sequences, gives uniform convergence near each point. -/
theorem tendsto_rescaled_of_seq [TopologicalSpace E] [FirstCountableTopology E] {T : ℕ → Set E}
    {f : ℕ → E → ℝ} {a : ℕ → ℝ} (hne : ∀ n, (T n).Nonempty) (hT : SetTendsto T T' atTop)
    (h : ∀ (t : E) (u : ℕ → E), (∀ n, u n ∈ T n) → Tendsto u atTop (𝓝 t) →
      Tendsto (fun n ↦ a n * f n (u n)) atTop (𝓝 (g t))) {t : E} (ht : t ∈ T') :
    Tendsto (fun q : ℕ × E ↦ a q.1 * f q.1 q.2)
      ((atTop ×ˢ 𝓝 t) ⊓ 𝓟 {q | q.2 ∈ T q.1}) (𝓝 (g t)) := by
  classical
  obtain ⟨v, hv, hvT⟩ := (setTendsto_iff_seq.mp hT).2 t ht
  let v' n := if v n ∈ T n then v n else (hne n).some
  have hv' : Tendsto v' atTop (𝓝 t) := hv.congr' (hvT.mono fun n hn ↦ by simp [v', hn])
  have hvT' n : v' n ∈ T n := by
    by_cases hn : v n ∈ T n
    · simp [v', hn]
    · simpa [v', hn] using (hne n).some_mem
  refine tendsto_def.mpr fun W hW ↦ ?_
  exact eventually_inf_principal.mpr (eventually_prod_nhds_of_seq (R := fun n x ↦ x ∈ T n)
    (Q := fun n x ↦ a n * f n x ∈ W) hv' hvT' fun u hu huT ↦ (h t u huT hu).eventually hW)

/-- **Proposition 6, the inclusion.** -/
theorem levelLimit_subset [TopologicalSpace E] [l.NeBot] (hT : SetTendsto T T' l)
    (hlim : ∀ t ∈ T', Tendsto (fun q : ι × E ↦ a q.1 * f q.1 q.2)
      ((l ×ˢ 𝓝 t) ⊓ 𝓟 {q | q.2 ∈ T q.1}) (𝓝 (g t)))
    (hF : SetTendsto (fun i ↦ {t ∈ T i | f i t = 0}) F l) : F ⊆ {t ∈ T' | g t = 0} := by
  intro t ht
  have htT : t ∈ T' := by
    by_contra hn
    obtain ⟨b, hb, V, hV, hs⟩ := mem_prod_iff.mp (hT.upper t hn)
    obtain ⟨i, hi, x, hx, hxV⟩ := ((eventually_mem_set.mpr hb).and (hF.lower t ht V hV)).exists
    exact hs (mk_mem_prod hi hxV) hx.1
  refine ⟨htT, ?_⟩
  by_contra hg
  obtain ⟨b, hb, V, hV, hs⟩ := mem_prod_iff.mp
    (eventually_inf_principal.mp ((hlim t htT).eventually_ne hg))
  obtain ⟨i, hi, x, hx, hxV⟩ := ((eventually_mem_set.mpr hb).and (hF.lower t ht V hV)).exists
  exact hs (mk_mem_prod hi hxV) hx.1 (by simp [hx.2])

variable [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- **Proposition 6, equality.** If the limit `g` takes both signs on `T'` near each of its zeros,
the level sets converge to the zero set of `g` on `T'`. -/
theorem setTendsto_zeroSet (hT : SetTendsto T T' l) (hconv : ∀ i, Convex ℝ (T i))
    (ha : ∀ i, 0 < a i) (hf : ∀ i, ContinuousOn (f i) (T i))
    (hlim : ∀ t ∈ T', Tendsto (fun q : ι × E ↦ a q.1 * f q.1 q.2)
      ((l ×ˢ 𝓝 t) ⊓ 𝓟 {q | q.2 ∈ T q.1}) (𝓝 (g t)))
    (hsign : ∀ t ∈ T', g t = 0 → ∀ V ∈ 𝓝 t, (∃ x ∈ V ∩ T', g x < 0) ∧ ∃ x ∈ V ∩ T', 0 < g x) :
    SetTendsto (fun i ↦ {t ∈ T i | f i t = 0}) {t ∈ T' | g t = 0} l where
  upper t ht := by
    by_cases htT : t ∈ T'
    · have hg : g t ≠ 0 := fun h ↦ ht ⟨htT, h⟩
      filter_upwards [eventually_inf_principal.mp ((hlim t htT).eventually_ne hg)] with q hq hqF
      exact hq hqF.1 (by simp [hqF.2])
    · exact (hT.upper t htT).mono fun _ hq hqF ↦ hq hqF.1
  lower t ht V hV := by
    obtain ⟨ε, hε, hball⟩ := Metric.mem_nhds_iff.mp hV
    have hB : Metric.ball t ε ∈ 𝓝 t := Metric.ball_mem_nhds t hε
    -- points of `T i` near `x` where `f i` has the sign of `g x`
    have hpt (x : E) (hx : x ∈ Metric.ball t ε ∩ T') {U : Set ℝ} (hU : U ∈ 𝓝 (g x)) :
        ∀ᶠ i in l, ∃ y ∈ T i, y ∈ Metric.ball t ε ∧ a i * f i y ∈ U := by
      obtain ⟨b, hb, W, hW, hs⟩ := mem_prod_iff.mp
        (eventually_inf_principal.mp ((hlim x hx.2).eventually hU))
      filter_upwards [eventually_mem_set.mpr hb, hT.lower x hx.2 _
        (inter_mem hW (Metric.isOpen_ball.mem_nhds hx.1))] with i hi ⟨y, hyT, hyW, hyB⟩
      exact ⟨y, hyT, hyB, hs (mk_mem_prod hi hyW) hyT⟩
    obtain ⟨⟨x, hx, hxg⟩, y, hy, hyg⟩ := hsign t ht.1 ht.2 _ hB
    filter_upwards [hpt x hx (Iio_mem_nhds hxg), hpt y hy (Ioi_mem_nhds hyg)] with i
      ⟨x', hxT, hxB, hxn⟩ ⟨y', hyT, hyB, hyp⟩
    have hxn' : f i x' < 0 := by
      by_contra hn
      exact (mul_nonneg (ha i).le (not_lt.mp hn)).not_gt hxn
    have hyp' : 0 < f i y' := (pos_iff_pos_of_mul_pos hyp).mp (ha i)
    have hseg : segment ℝ x' y' ⊆ T i := (hconv i).segment_subset hxT hyT
    obtain ⟨z, hz, hz0⟩ := (convex_segment x' y').isPreconnected.intermediate_value
      (left_mem_segment ℝ x' y') (right_mem_segment ℝ x' y') ((hf i).mono hseg)
      ⟨hxn'.le, hyp'.le⟩
    exact ⟨z, ⟨hseg hz, hz0⟩, hball ((convex_ball t ε).segment_subset hxB hyB hz)⟩

/-- A limit of convex sets is convex. -/
theorem SetTendsto.convex [l.NeBot] (hT : SetTendsto T T' l) (hconv : ∀ i, Convex ℝ (T i)) :
    Convex ℝ T' := by
  intro x hx y hy b c hb hc hbc
  by_contra hn
  obtain ⟨d, hd, V, hV, hs⟩ := mem_prod_iff.mp (hT.upper _ hn)
  have hcont : ContinuousAt (fun q : E × E ↦ b • q.1 + c • q.2) (x, y) := by fun_prop
  obtain ⟨A, hA, B, hB, hAB⟩ := mem_nhds_prod_iff.mp (hcont hV)
  obtain ⟨i, hi, ⟨x', hxT, hxA⟩, y', hyT, hyB⟩ :=
    ((eventually_mem_set.mpr hd).and ((hT.lower x hx A hA).and (hT.lower y hy B hB))).exists
  exact hs (mk_mem_prod hi (hAB (mk_mem_prod hxA hyB))) (hconv i hxT hyT hb hc hbc)

/-- An affine function with both signs on a convex set has both signs near each of its zeros. -/
theorem affine_signs_near_zero (hT : Convex ℝ T') (g : E →ᵃ[ℝ] ℝ) (hneg : ∃ x ∈ T', g x < 0)
    (hpos : ∃ x ∈ T', 0 < g x) {t : E} (ht : t ∈ T') (h0 : g t = 0) {V : Set E} (hV : V ∈ 𝓝 t) :
    (∃ x ∈ V ∩ T', g x < 0) ∧ ∃ x ∈ V ∩ T', 0 < g x := by
  have key (x : E) (hx : x ∈ T') :
      ∃ ε : ℝ, 0 < ε ∧ AffineMap.lineMap t x ε ∈ V ∩ T' ∧
        g (AffineMap.lineMap t x ε) = ε * g x := by
    have hc : Tendsto (fun ε : ℝ ↦ AffineMap.lineMap t x ε) (𝓝[>] 0) (𝓝 t) := by
      have : Continuous fun ε : ℝ ↦ (AffineMap.lineMap t x ε : E) := by fun_prop
      simpa using (this.tendsto 0).mono_left nhdsWithin_le_nhds
    obtain ⟨ε, hεV, hε⟩ := ((hc.eventually hV).and
      (Ioo_mem_nhdsGT (zero_lt_one' ℝ))).exists
    refine ⟨ε, hε.1, ⟨hεV, hT.lineMap_mem ht hx ⟨hε.1.le, hε.2.le⟩⟩, ?_⟩
    rw [AffineMap.apply_lineMap, h0, AffineMap.lineMap_apply]
    simp
  obtain ⟨x, hx, hxg⟩ := hneg
  obtain ⟨y, hy, hyg⟩ := hpos
  obtain ⟨ε, hε, hm, he⟩ := key x hx
  obtain ⟨δ, hδ, hm', he'⟩ := key y hy
  exact ⟨⟨_, hm, he ▸ mul_neg_of_pos_of_neg hε hxg⟩, _, hm', he' ▸ mul_pos hδ hyg⟩

/-- **Proposition 6 for an affine limit** `g`, in particular for a linear one. It is enough that `g`
takes both signs somewhere on `T'`. -/
theorem setTendsto_zeroSet_affine [l.NeBot] (hT : SetTendsto T T' l)
    (hconv : ∀ i, Convex ℝ (T i)) (ha : ∀ i, 0 < a i) (hf : ∀ i, ContinuousOn (f i) (T i))
    (g : E →ᵃ[ℝ] ℝ) (hlim : ∀ t ∈ T', Tendsto (fun q : ι × E ↦ a q.1 * f q.1 q.2)
      ((l ×ˢ 𝓝 t) ⊓ 𝓟 {q | q.2 ∈ T q.1}) (𝓝 (g t)))
    (hneg : ∃ x ∈ T', g x < 0) (hpos : ∃ x ∈ T', 0 < g x) :
    SetTendsto (fun i ↦ {t ∈ T i | f i t = 0}) {t ∈ T' | g t = 0} l :=
  setTendsto_zeroSet hT hconv ha hf hlim fun _ ht h0 _ hV ↦
    affine_signs_near_zero (hT.convex hconv) g hneg hpos ht h0 hV

/-- **Proposition 6 for a linear limit** `g`. -/
theorem setTendsto_zeroSet_linear [l.NeBot] (hT : SetTendsto T T' l)
    (hconv : ∀ i, Convex ℝ (T i)) (ha : ∀ i, 0 < a i) (hf : ∀ i, ContinuousOn (f i) (T i))
    (g : E →ₗ[ℝ] ℝ) (hlim : ∀ t ∈ T', Tendsto (fun q : ι × E ↦ a q.1 * f q.1 q.2)
      ((l ×ˢ 𝓝 t) ⊓ 𝓟 {q | q.2 ∈ T q.1}) (𝓝 (g t)))
    (hneg : ∃ x ∈ T', g x < 0) (hpos : ∃ x ∈ T', 0 < g x) :
    SetTendsto (fun i ↦ {t ∈ T i | f i t = 0}) {t ∈ T' | g t = 0} l :=
  setTendsto_zeroSet_affine hT hconv ha hf g.toAffineMap hlim hneg hpos

end Asymptotics.Uniform

end
