module

public import Asymptotics.Families.GKSkewEscape
public import Asymptotics.Confine.Strong
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strong separation for every viable g-and-k restriction

A finite cover of competing profiles gives an almost-sure eventually
strict likelihood comparison against every parameter outside any
fixed neighborhood of the truth.

## Deviations

At least one of location, scale or tail must be fixed at truth. Closedness
is unnecessary for the comparison itself.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


variable {S B : Set Fit} {b : Fit → ℝ}

theorem separate (hp : p ∈ D) (hs : S ⊆ domain)
    (h : Control p g S b) (hB : B ⊆ S)
    (hne : ∀ q : ℕ → Fit, (∀ k, q k ∈ B) → ¬ Tendsto q atTop (𝓝 (p,g)))
    {w : Cube} (hw : w ∈ closure (attach b '' B)) :
    ∃ (U : Set Cube) (f : ℝ → ℝ), IsOpen U ∧ w ∈ U ∧ Measurable f ∧ Integrable f (μ g p) ∧
      (∀ᵐ x ∂μ g p, ∀ r ∈ B ∩ attach b ⁻¹' U, contrast p g b x r ≤ f x) ∧
      (∫ x, f x ∂μ g p) < 0 := by
  let _ := prob hp g
  obtain ⟨y,hy,hy'⟩ := mem_closure_iff_seq_limit.mp hw
  choose q hq hq' using hy
  have he : Tendsto (attach b ∘ q) atTop (𝓝 w) := by
    rw [show attach b ∘ q = y from funext hq']
    exact hy'
  let F := comap (attach b) (𝓝 w) ⊓ 𝓟 B
  have ht : Tendsto q atTop F := tendsto_inf.mpr
    ⟨tendsto_comap_iff.mpr he,tendsto_principal.mpr (Eventually.of_forall hq)⟩
  have := ht.neBot
  have hd : S ∈ F := mem_of_superset (show B ∈ F from
    mem_inf_of_right (mem_principal.mpr Subset.rfl)) hB
  have hlim : Tendsto (attach b) F (𝓝 w) := tendsto_comap.mono_left inf_le_left
  obtain ⟨f,hf,hfi,hf',hf₀⟩ := profile hp g hs h hd (fun he ↦ hne q hq (he.comp ht)) hlim
  obtain ⟨u,hu,hupper⟩ := h.upper
  apply exists_integrable_neighborhood_envelope (floor := f) (upper := u) _ _ hf hfi hu _ _ hf₀
  · exact fun r hr ↦ ((L_cont (p := r.1) (hs (hB hr)) r.2).measurable.sub
      (L_cont hp g).measurable).div_const _
  · intro x
    exact ((((continuous_logLike x).mono hs).sub continuousOn_const).div h.cont
      (fun v hv ↦ (zero_lt_one.trans_le (h.pos _ hv)).ne')).mono hB
  · exact hupper.mono fun _ hx v hv ↦ hx v (hB hv)
  · filter_upwards [hf'] with x hx ε hε
    obtain ⟨U,hU,hu⟩ := mem_comap.mp (mem_inf_principal.mp (hx ε hε))
    exact ⟨U,hU,fun v hv ↦ hu hv.2 hv.1⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exclusion (hp : p ∈ D) (s : IIDSample P (μ g p)) (hd : S ⊆ domain)
    (ha : admissible p S) {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ r ∈ S, ε ≤ dist r (p,g) →
      sampleLogLikelihood s logLike n ω r < sampleLogLikelihood s logLike n ω (p,g) := by
  classical
  let _ := prob hp g
  obtain ⟨b,h⟩ := control hp g hd ha
  let B := {q ∈ S | ε ≤ dist q (p,g)}
  let K := closure (attach b '' B)
  have hseq (q : ℕ → Fit) (hq : ∀ n, q n ∈ B) (he : Tendsto q atTop (𝓝 (p,g))) : False := by
    obtain ⟨n,hn⟩ := (Metric.tendsto_nhds.mp he ε hε).exists
    exact hn.not_ge (hq n).2
  have hs (z : K) := separate hp hd h (B := B) (fun _ hv ↦ hv.1) hseq z.prop
  choose W f hW hZ hm hi hb hg using hs
  have hk : IsCompact K := isClosed_closure.isCompact
  obtain ⟨F,hF⟩ := hk.elim_finite_subcover W hW
    (fun z hz ↦ mem_iUnion.mpr ⟨⟨z,hz⟩,hZ _⟩)
  have he : (fun x ↦ contrast p g b x (p,g)) = fun _ ↦ 0 := by funext x; simp [contrast,logLike]
  obtain ⟨δ,hδ,hex⟩ := StrongExcludes.excludes_finite (P := P)
    (C := meanGap s (contrast p g b) (p,g)) F (fun i ↦ B ∩ attach b ⁻¹' W i)
    (fun i _ ↦ StrongExcludes.excludes_of_envelope s (by rw [he]; exact measurable_const)
      (by rw [he]; exact integrable_const _) (hm i) (hi i) (hb i)
      (by rw [he,integral_zero]; exact hg i))
  filter_upwards [hex] with ω hω
  filter_upwards [hω] with n hn q hq hq'
  have hw : q ∈ B := ⟨hq,hq'⟩
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF (subset_closure (mem_image_of_mem (attach b) hw)))
  obtain ⟨hf,hv⟩ := mem_iUnion.mp hi
  have hneg := hδ.trans (hn q (mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hf,hw,hv⟩⟩))
  rw [meanGap,he] at hneg
  simp only [empiricalMean,Finset.sum_const_zero,mul_zero,zero_sub,neg_pos,smul_eq_mul] at hneg
  by_contra! hbad
  apply hneg.not_ge
  apply mul_nonneg (by positivity)
  unfold contrast logLike
  unfold sampleLogLikelihood logLike at hbad
  simp only [div_eq_mul_inv,← Finset.sum_mul,Finset.sum_sub_distrib]
  exact mul_nonneg (sub_nonneg.mpr hbad) (inv_nonneg.mpr (zero_le_one.trans (h.pos q hq)))

end
end Asymptotics.GKSkew
end
