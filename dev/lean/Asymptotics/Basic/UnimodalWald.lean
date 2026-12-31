module

public import Asymptotics.Basic.UnimodalLimit
public import Asymptotics.Basic.UnimodalRatio
public import Asymptotics.Confine.Strong
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-!
# Global likelihood separation for unimodal families

Compactify a sequence using the modes, positive divisors and densities
at rational observations. For finite divisors the limiting density ratio
recovers the parameters or gives a strictly losing envelope by Fatou's
lemma. A separate hypothesis handles diverging divisors.

## Deviations

The result requires a continuous log likelihood in the parameters,
an integrable upper bound after division, and recovery from almost
everywhere ratio convergence. The admissible set may be noncompact.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open scoped ENNReal

namespace Asymptotics.Unimodal

noncomputable section

abbrev Box := EReal × EReal × (ℚ → ℝ≥0∞)

variable {Θ : Type*} [MetricSpace Θ] [SecondCountableTopology Θ]
  {ν : Measure ℝ} {D : Set Θ} {p : Θ} {L : ℝ → Θ → ℝ} {b c : Θ → ℝ}

def contrast (L : ℝ → Θ → ℝ) (p : Θ) (b : Θ → ℝ) (x : ℝ) (q : Θ) :=
  (L x q - L x p) / b q

def embed (L : ℝ → Θ → ℝ) (b c : Θ → ℝ) (q : Θ) : Box :=
  (c q,b q,fun y ↦ ENNReal.ofReal (exp (L y q)))

structure Criteria (ν : Measure ℝ) (D : Set Θ) (p : Θ) (L : ℝ → Θ → ℝ) (b c : Θ → ℝ) : Prop where
  meas : ∀ q ∈ D, Measurable (fun x ↦ L x q)
  truth : Measurable (fun x ↦ L x p)
  cont : ∀ x, ContinuousOn (L x) D
  norm : ∀ q ∈ D, (∫⁻ x, ENNReal.ofReal (exp (L x q - L x p)) ∂ν) = 1
  modal : ∀ q ∈ D, MonotoneOn (fun x ↦ L x q) (Iic (c q)) ∧
    AntitoneOn (fun x ↦ L x q) (Ici (c q))
  recover : ∀ q : ℕ → Θ, (∀ i, q i ∈ D) →
    (∀ᵐ x ∂ν, Tendsto (fun n ↦ L x (q n)) atTop (𝓝 (L x p))) → Tendsto q atTop (𝓝 p)
  pos : ∀ q ∈ D, 1 ≤ b q
  divisor : ContinuousOn b D
  upper : ∃ u : ℝ → ℝ, Integrable u ν ∧ ∀ᵐ x ∂ν, ∀ q ∈ D, contrast L p b x q ≤ u x
  high : ∀ (F : Filter Θ) [NeBot F] (a : EReal), D ∈ F →
    Tendsto (fun q ↦ (c q : EReal)) F (𝓝 a) → Tendsto b F atTop →
    ∃ δ : ℝ, δ < 0 ∧ ∀ᵐ x ∂ν, ∀ᶠ q in F, contrast L p b x q ≤ δ

variable [IsProbabilityMeasure ν] [NullSingletonClass ν]

def limitRatio (L : ℝ → Θ → ℝ) (p : Θ) (z : Box) (x : ℝ) :=
  profile z.1 z.2.2 x * ENNReal.ofReal (exp (-L x p))

theorem limitRatio_tendsto (h : Criteria ν D p L b c)
    {F : Filter Θ} (hD : D ∈ F) {z : Box} (he : Tendsto (embed L b c) F (𝓝 z)) :
    ∀ᵐ x ∂ν, Tendsto (fun q ↦ ENNReal.ofReal (exp (L x q - L x p))) F
      (𝓝 (limitRatio L p z x)) := by
  let f (q : Θ) (x : ℝ) := ENNReal.ofReal (exp (L x q))
  have hm : ∀ᶠ q in F, MonotoneOn (f q) (Iic (c q)) ∧ AntitoneOn (f q) (Ici (c q)) := by
    filter_upwards [hD] with q hq
    exact ⟨fun _ hx _ hy hxy ↦ ENNReal.ofReal_le_ofReal (exp_le_exp.mpr
      ((h.modal q hq).1 hx hy hxy)),fun _ hx _ hy hxy ↦ ENNReal.ofReal_le_ofReal
        (exp_le_exp.mpr ((h.modal q hq).2 hx hy hxy))⟩
  have he' : Tendsto (fun q ↦ (embed L b c q).2.2) F (𝓝 z.2.2) := he.snd_nhds.snd_nhds
  have hz (r : ℚ) : Tendsto (fun q ↦ f q r) F (𝓝 (z.2.2 r)) :=
    (tendsto_pi_nhds.mp he') r
  filter_upwards [ae_limit (ν := ν) (f := f) (c := c) he.fst_nhds hz hm] with x hx
  simp only [sub_eq_add_neg,exp_add,ENNReal.ofReal_mul (exp_pos _).le,limitRatio]
  exact ENNReal.Tendsto.mul hx (Or.inr ENNReal.ofReal_ne_top) tendsto_const_nhds
    (Or.inl (ENNReal.ofReal_pos.mpr (exp_pos _)).ne')

theorem ratio_differs (h : Criteria ν D p L b c)
    {z : Box} {q : ℕ → Θ} (hq : ∀ n, q n ∈ D) (he : Tendsto (embed L b c ∘ q) atTop (𝓝 z))
    (hne : ¬ Tendsto q atTop (𝓝 p)) :
    (∫⁻ x, limitRatio L p z x ∂ν) ≤ 1 ∧ ¬ ∀ᵐ x ∂ν, (limitRatio L p z x).toReal = 1 := by
  have hd : D ∈ map q atTop := mem_map.mpr (Eventually.of_forall hq)
  have hl : ∀ᵐ x ∂ν, Tendsto (fun k ↦ ENNReal.ofReal (exp (L x (q k) - L x p)))
      atTop (𝓝 (limitRatio L p z x)) :=
    (limitRatio_tendsto h hd (tendsto_map'_iff.mpr he)).mono fun _ hx ↦ tendsto_map'_iff.mp hx
  refine ⟨ratio_mass (fun n ↦ ((h.meas _ (hq n)).sub h.truth).exp.ennreal_ofReal)
    (fun n ↦ h.norm _ (hq n)) hl,?_⟩
  intro ha
  apply hne
  apply h.recover _ hq
  filter_upwards [hl,ha] with x hx hx'
  have hf : limitRatio L p z x ≠ ∞ := by intro htop; simp [htop] at hx'
  have ht : Tendsto (fun k ↦ exp (L x (q k) - L x p)) atTop (𝓝 1) := by
    simpa only [Function.comp_def,ENNReal.toReal_ofReal (exp_pos _).le,hx'] using
      (ENNReal.tendsto_toReal hf).comp hx
  simpa [Function.comp_def] using ((ht.log one_ne_zero).add_const (L x p))

theorem separate (h : Criteria ν D p L b c) {B : Set Θ} (hB : B ⊆ D)
    (hne : ∀ q : ℕ → Θ, (∀ k, q k ∈ B) → ¬ Tendsto q atTop (𝓝 p))
    {z : Box} (hz : z ∈ closure (embed L b c '' B)) :
    ∃ (U : Set Box) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ q ∈ B ∩ embed L b c ⁻¹' U, contrast L p b x q ≤ g x) ∧
      (∫ x, g x ∂ν) < 0 := by
  obtain ⟨y,hy,hy'⟩ := mem_closure_iff_seq_limit.mp hz
  choose q hq hq' using hy
  have he : Tendsto (embed L b c ∘ q) atTop (𝓝 z) := by
    rw [show embed L b c ∘ q = y from funext hq']
    exact hy'
  let F := comap (embed L b c) (𝓝 z) ⊓ 𝓟 B
  have ht : Tendsto q atTop F := tendsto_inf.mpr
    ⟨tendsto_comap_iff.mpr he,tendsto_principal.mpr (Eventually.of_forall hq)⟩
  have := ht.neBot
  have hd : D ∈ F := mem_of_superset (show B ∈ F from
    mem_inf_of_right (mem_principal.mpr Subset.rfl)) hB
  have hlim : Tendsto (embed L b c) F (𝓝 z) := tendsto_comap.mono_left inf_le_left
  have hb : Tendsto (fun q ↦ (b q : EReal)) F (𝓝 z.2.1) := hlim.snd_nhds.fst_nhds
  have hc : Tendsto (fun q ↦ (c q : EReal)) F (𝓝 z.1) := hlim.fst_nhds
  have hb₁ : (1 : EReal) ≤ z.2.1 := by
    apply ge_of_tendsto hb
    filter_upwards [hd] with v hv
    exact_mod_cast h.pos v hv
  have floor : ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ ε > (0 : ℝ), ∀ᶠ q in F, contrast L p b x q ≤ g x + ε) ∧
      (∫ x, g x ∂ν) < 0 := by
    by_cases hu : z.2.1 = ⊤
    · have htop : Tendsto b F atTop := by
        rw [hu] at hb
        refine tendsto_atTop.mpr fun y ↦ ?_
        filter_upwards [hb.eventually (lt_mem_nhds (EReal.coe_lt_top y))] with v hv
        exact (EReal.coe_lt_coe_iff.mp hv).le
      obtain ⟨δ,hδ,hhi⟩ := h.high F z.1 hd hc htop
      refine ⟨fun _ ↦ δ,measurable_const,integrable_const _,?_,by simpa using hδ⟩
      filter_upwards [hhi] with x hx ε hε
      exact hx.mono fun _ hq ↦ hq.trans (le_add_of_nonneg_right hε.le)
    have hk := zero_lt_one.trans_le hb₁
    have ht' : Tendsto b F (𝓝 z.2.1.toReal) := by
      simpa only [Function.comp_def,EReal.toReal_coe] using
        (EReal.tendsto_toReal hu (ne_bot_of_gt hk)).comp hb
    have ht₀ := EReal.toReal_pos hk hu
    have hr : Measurable (limitRatio L p z) :=
      (profile_measurable z.1 z.2.2).mul h.truth.neg.exp.ennreal_ofReal
    obtain ⟨hm,hu'⟩ := ratio_differs h (fun k ↦ hB (hq k)) he (hne q hq)
    obtain ⟨hi,hneg⟩ := ratio_floor hr hm hu' ht₀
    refine ⟨_,by fun_prop,hi,?_,hneg⟩
    filter_upwards [limitRatio_tendsto h hd hlim,ae_lt_top hr
      (hm.trans_lt ENNReal.one_lt_top).ne] with x hx hx' ε hε
    exact upper_near ht' ht₀ hx'.ne hx hε
  obtain ⟨g,hg,hgi,hg',hg₀⟩ := floor
  obtain ⟨u,hu,hupper⟩ := h.upper
  apply exists_integrable_neighborhood_envelope (floor := g) (upper := u) _ _ hg hgi hu _ _ hg₀
  · exact fun v hv ↦ ((h.meas _ (hB hv)).sub h.truth).div_const _
  · intro x
    exact (((h.cont x).sub continuousOn_const).div h.divisor
      (fun v hv ↦ (zero_lt_one.trans_le (h.pos _ hv)).ne')).mono hB
  · exact hupper.mono fun _ hx v hv ↦ hx v (hB hv)
  · filter_upwards [hg'] with x hx ε hε
    obtain ⟨U,hU,hu⟩ := mem_comap.mp (mem_inf_principal.mp (hx ε hε))
    exact ⟨U,hU,fun v hv ↦ hu hv.2 hv.1⟩

theorem exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (h : Criteria ν D p L b c) (s : IIDSample P ν) {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ D, ε ≤ dist q p →
      sampleLogLikelihood s L n ω q < sampleLogLikelihood s L n ω p := by
  classical
  let B := {q ∈ D | ε ≤ dist q p}
  let K := closure (embed L b c '' B)
  have hseq (q : ℕ → Θ) (hq : ∀ n, q n ∈ B) (he : Tendsto q atTop (𝓝 p)) : False := by
    obtain ⟨n,hn⟩ := (Metric.tendsto_nhds.mp he ε hε).exists
    exact hn.not_ge (hq n).2
  have hs (z : K) := separate h (B := B) (fun _ hv ↦ hv.1) hseq z.prop
  choose W g hW hZ hm hi hb hg using hs
  have hk : IsCompact K := isClosed_closure.isCompact
  obtain ⟨F,hF⟩ := hk.elim_finite_subcover W hW
    (fun z hz ↦ mem_iUnion.mpr ⟨⟨z,hz⟩,hZ _⟩)
  have he : (fun x ↦ contrast L p b x p) = fun _ ↦ 0 := by funext x; simp [contrast]
  obtain ⟨δ,hδ,hex⟩ := StrongExcludes.excludes_finite (P := P)
    (C := meanGap s (contrast L p b) p) F (fun i ↦ B ∩ embed L b c ⁻¹' W i)
    (fun i _ ↦ StrongExcludes.excludes_of_envelope s (by rw [he]; exact measurable_const)
      (by rw [he]; exact integrable_const _) (hm i) (hi i) (hb i)
      (by rw [he,integral_zero]; exact hg i))
  filter_upwards [hex] with ω hω
  filter_upwards [hω] with n hn q hq hq'
  have hw : q ∈ B := ⟨hq,hq'⟩
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF (subset_closure (mem_image_of_mem (embed L b c) hw)))
  obtain ⟨hf,hv⟩ := mem_iUnion.mp hi
  have hneg := hδ.trans (hn q (mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hf,hw,hv⟩⟩))
  rw [meanGap,he] at hneg
  simp only [empiricalMean,Finset.sum_const_zero,mul_zero,zero_sub,neg_pos,smul_eq_mul] at hneg
  by_contra! hbad
  apply hneg.not_ge
  apply mul_nonneg (by positivity)
  unfold contrast
  simp only [div_eq_mul_inv,← Finset.sum_mul,Finset.sum_sub_distrib]
  exact mul_nonneg (sub_nonneg.mpr hbad) (inv_nonneg.mpr (zero_le_one.trans (h.pos q hq)))

end
end Asymptotics.Unimodal
end
