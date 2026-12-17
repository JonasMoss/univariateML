module

public import Asymptotics.Families.EMGRegular
public import Asymptotics.Families.LeftEMGEdgeKL
public import Asymptotics.Families.NIGQuasiUnimodal
import all Asymptotics.Families.EMGRegular
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-!
# Separating the exponential boundary of the EMG model

Use pairs of observations for an integrable likelihood envelope.
A continuous positive limiting density is excluded by a strict expected
log likelihood bound. A translated exponential with a threshold strictly
above the left endpoint puts zero mass on a set of positive probability.

## Deviations

This step retains the entire exponential family with threshold at or
below the true endpoint. Separating rates and thresholds within that
family is a separate comparison. The law-dependent hypotheses are
verified for the translated exponential in `excludes_outside`.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEMGEdgeConfine
open EMGRegular UnivariateML.SkewLSGaussian

section Bounds

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "Q" => Measure.pi (fun _ : Fin 2 ↦ ν)

private noncomputable def upper (x : Fin 2 → ℝ) :=
  log (4 * pairConst) + 2 * GenGamma.spike (x 1 - x 0)

private theorem upper_integrable {f : ℝ → ℝ} {C : ℝ}
    (hf : Measurable f) (hn : ∀ x, 0 ≤ f x) (hC : ∀ x, f x ≤ C)
    (hlaw : ν = volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) :
    Integrable upper Q := by
  have h := NIGDistinctEscape.pair_spike_integrable hf hn hC hlaw
  have H := (integrable_const (log (4 * pairConst))).add (h.const_mul 2)
  exact (measurePreserving_finTwoArrow ν).integrable_comp_of_integrable H

variable [NullSingletonClass ν]

private theorem pair_upper : ∀ᵐ x ∂Q, ∀ p ∈ domain,
    finLogLikelihood logDensity x p ≤ upper x := by
  have hne : ∀ᵐ x ∂ν.prod ν, x.1 ≠ x.2 := by
    have hm : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun measurable_fst measurable_snd).compl
    exact (Measure.ae_prod_iff_ae_ae hm).mpr (ae_of_all _ fun a ↦ by
      simpa [eq_comm] using ν.ae_ne a)
  have h := measurePreserving_finTwoArrow ν
  rw [← h.map_eq] at hne
  filter_upwards [ae_of_ae_map h.measurable.aemeasurable hne] with x hx p hp
  have hne' : x 0 ≠ x 1 := hx
  have hlog := log_le_log (mul_pos (density_pos hp _) (density_pos hp _)) (pair_bound hp x hne')
  rw [log_mul (density_pos hp _).ne' (density_pos hp _).ne',
    log_div (mul_ne_zero (by norm_num) pairConst_pos.ne')
      (pow_ne_zero _ (abs_pos.mpr (sub_ne_zero.mpr hne'.symm)).ne'),
    log_pow, log_abs] at hlog
  unfold upper GenGamma.spike finLogLikelihood logDensity
  simp only [Fin.sum_univ_two]
  norm_num at hlog
  linarith [le_max_right (0 : ℝ) (-log (x 1 - x 0))]

private def envelope (ν : Measure ℝ) (t : ℝ) (z : Fin 3 → EReal) : Prop :=
  ∃ (U : Set (Fin 3 → EReal)) (g : (Fin 2 → ℝ) → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧
    Integrable g (Measure.pi (fun _ : Fin 2 ↦ ν)) ∧
    (∀ᵐ x ∂(Measure.pi (fun _ : Fin 2 ↦ ν)), ∀ p ∈ domain ∩ compactify ⁻¹' U,
      finLogLikelihood logDensity x p ≤ g x) ∧
    (∫ x, g x ∂(Measure.pi (fun _ : Fin 2 ↦ ν))) < 2 * t

variable {t : ℝ} {z : Fin 3 → EReal}

private theorem envelope_of_zero (hu : Integrable upper Q)
    (h : ∀ᵐ x ∂Q, ∀ C : ℝ, ∃ W ∈ 𝓝 z, ∀ p ∈ domain ∩ compactify ⁻¹' W,
      finLogLikelihood logDensity x p ≤ C) : envelope ν t z := by
  let C := 2 * t - 1
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn (measurable_const (a := C)) (integrable_const C) hu pair_upper _ (by simp [C])
  filter_upwards [h] with x hx ε hε
  obtain ⟨W, hW, hb⟩ := hx C
  exact ⟨W, hW, fun p hp ↦ (hb p hp).trans (le_add_of_nonneg_right hε.le)⟩

private def StrictFloor (ν : Measure ℝ) (t : ℝ) : Prop :=
  ∀ {G : ℝ → ℝ}, Continuous G → Integrable (fun x ↦ exp (G x)) → (∫ x, exp (G x)) = 1 →
    ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g ν ∧ (∀ x, G x ≤ g x) ∧ (∫ x, g x ∂ν) < t

private theorem envelope_of_log_limit (hu : Integrable upper Q)
    (hf : StrictFloor ν t) {G : ℝ → ℝ}
    (hG : Continuous G) (hGi : Integrable (fun x ↦ exp (G x))) (hGn : (∫ x, exp (G x)) = 1)
    (hlim : ∀ x : ℝ, Tendsto (fun p ↦ logDensity x p) (boundaryFilter z) (𝓝 (G x))) :
    envelope ν t z := by
  obtain ⟨g, hgm, hgi, hgb, hgg⟩ := hf hG hGi hGn
  let u (x : Fin 2 → ℝ) := g (x 0) + g (x 1)
  have hm : Measurable u :=
    (hgm.comp (measurable_pi_apply _)).add (hgm.comp (measurable_pi_apply _))
  have hi (i : Fin 2) : Integrable (fun x : Fin 2 → ℝ ↦ g (x i)) Q :=
    (measurePreserving_eval (fun _ : Fin 2 ↦ ν) i).integrable_comp_of_integrable hgi
  have he (i : Fin 2) : (∫ x : Fin 2 → ℝ, g (x i) ∂Q) = ∫ x, g x ∂ν := by
    have h := measurePreserving_eval (fun _ : Fin 2 ↦ ν) i
    have H := integral_map (μ := Q) (φ := Function.eval i) (f := g)
      h.measurable.aemeasurable hgm.aestronglyMeasurable
    rw [h.map_eq] at H
    exact H.symm
  have hgap : (∫ x, u x ∂Q) < 2 * t := by
    unfold u
    rw [integral_add (hi 0) (hi 1), he 0, he 1]
    linarith
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hm ((hi 0).add (hi 1)) hu pair_upper _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  have H := (hlim (x 0)).add (hlim (x 1))
  apply boundary_nhds
  have hlt : G (x 0) + G (x 1) < u x + ε := by
    unfold u
    linarith [hgb (x 0), hgb (x 1)]
  filter_upwards [H.eventually_lt_const hlt] with p hp
  simpa [finLogLikelihood, Fin.sum_univ_two] using hp.le

private theorem envelope_normal (hu : Integrable upper Q) (hf : StrictFloor ν t)
    {m s : ℝ} (hm : z 0 = (m : EReal)) (hs : z 1 = (s : EReal)) (hs0 : 0 < s)
    (hr : z 2 = ⊤) : envelope ν t z := by
  let G (x : ℝ) := log (normalDensity m s x)
  have he (x : ℝ) : exp (G x) = normalDensity m s x := exp_log (normalDensity_pos m hs0 x)
  apply envelope_of_log_limit hu hf (G := G)
    ((normalDensity_continuous m s).log (fun x ↦ (normalDensity_pos m hs0 x).ne'))
    (by simp_rw [he]; exact normalDensity_integrable m hs0)
    (by simp_rw [he]; exact normalDensity_normalized m hs0)
  intro x
  exact (continuousAt_log (normalDensity_pos m hs0 x).ne').tendsto.comp
    (normal_joint_limit (eventually_domain z) (coordinate_finite z 0 m hm)
      (coordinate_finite z 1 s hs) hs0 (coordinate_top z 2 hr) x)

private theorem envelope_finite (hu : Integrable upper Q) (hf : StrictFloor ν t)
    {m s r : ℝ} (hm : z 0 = (m : EReal)) (hs : z 1 = (s : EReal))
    (hr : z 2 = (r : EReal)) (hs0 : 0 < s) (hr0 : 0 < r) : envelope ν t z := by
  let p : Parameter := WithLp.toLp 2 ![m, s, r]
  have hp : p ∈ domain := ⟨hs0, hr0⟩
  let G (x : ℝ) := logDensity x p
  have hG (x : ℝ) : exp (G x) = density p x := exp_log (density_pos hp x)
  apply envelope_of_log_limit hu hf (G := G)
    ((density_continuous p).log (fun x ↦ (density_pos hp x).ne'))
    (by simp_rw [hG]; exact density_integrable hp)
    (by simp_rw [hG]; exact density_normalized hp)
  intro x
  have he : compactify p = z := by
    funext i
    fin_cases i
    · exact hm.symm
    · exact hs.symm
    · exact hr.symm
  rw [← he]
  apply (logDensity_continuousOn x p hp).tendsto.comp
  apply tendsto_nhdsWithin_iff.mpr
  refine ⟨?_, eventually_domain _⟩
  exact compactify_isOpenEmbedding.isInducing.tendsto_nhds_iff.mpr
    (tendsto_comap.mono_left inf_le_left)

/-- A support violation at just one of the two observations gives an
arbitrarily large loss on an event of positive probability. -/
private theorem envelope_exponential (hu : Integrable upper Q)
    {m r : ℝ} (hm : z 0 = (m : EReal)) (hs : z 1 = 0) (hr : z 2 = (r : EReal))
    (hr0 : 0 < r) (hleft : 0 < ν (Iio m)) : envelope ν t z := by
  let A : Set (Fin 2 → ℝ) := {x | x 0 < m}
  have hA : MeasurableSet A := measurableSet_lt (measurable_pi_apply 0) measurable_const
  have hprob : 0 < (Q).real A := by
    have h := (measurePreserving_eval (fun _ : Fin 2 ↦ ν) 0).measure_preimage
      (measurableSet_Iio : MeasurableSet (Iio m)).nullMeasurableSet
    change Q A = ν (Iio m) at h
    rw [measureReal_def, h]
    exact ENNReal.toReal_pos hleft.ne' (measure_ne_top _ _)
  let C := 2 * log (r + 1)
  let D := (|C| + |2 * t| + 1) / (Q).real A
  have hD : 0 < D := by unfold D; positivity
  let g (x : Fin 2 → ℝ) := C - D * A.indicator (fun _ ↦ (1 : ℝ)) x
  have hgm : Measurable g :=
    measurable_const.sub (measurable_const.mul (measurable_const.indicator hA))
  have hi := (integrable_const (1 : ℝ) (μ := Q)).indicator hA
  have hgi : Integrable g Q := (integrable_const C).sub (hi.const_mul D)
  have hgint : (∫ x, g x ∂Q) = C - D * (Q).real A := by
    unfold g
    rw [integral_sub (integrable_const C) (hi.const_mul D), integral_const, probReal_univ, one_smul,
      integral_const_mul, integral_indicator hA, integral_const, smul_eq_mul, measureReal_def,
      Measure.restrict_apply_univ, mul_one, ← measureReal_def]
  have hgap : (∫ x, g x ∂Q) < 2 * t := by
    rw [hgint]
    have H : D * (Q).real A = |C| + |2 * t| + 1 := div_mul_cancel₀ _ hprob.ne'
    rw [H]
    linarith [le_abs_self C, neg_abs_le (2 * t)]
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hgm hgi hu pair_upper _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  by_cases hx : x ∈ A
  · obtain ⟨W, hW, hb⟩ := pair_zero_to_floor x (exponential_left_zero hm hs hr x hx) (g x)
    exact ⟨W, hW, fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩
  · have hh : g x = C := by simp [g, indicator_of_notMem hx]
    apply boundary_nhds
    filter_upwards [eventually_domain z, (coordinate_finite z 2 r hr).eventually_lt_const
      (lt_add_of_pos_right r zero_lt_one)] with w hw hwr
    have H := mul_le_mul (density_peak_rate hw (x 0)) (density_peak_rate hw (x 1))
      (density_pos hw _).le hw.2.le
    have H' := pow_le_pow_left₀ hw.2.le hwr.le 2
    have hprod : density w (x 0) * density w (x 1) ≤ exp C := by
      unfold C
      rw [show (2 : ℝ) * log (r + 1) = ((2 : ℕ) : ℝ) * log (r + 1) by norm_num,
        exp_nat_mul, exp_log (by positivity)]
      exact H.trans (by simpa [pow_two] using H')
    rw [hh]
    exact (pairLog_le_of_product hw x hprod).trans (le_add_of_nonneg_right hε.le)

private theorem boundary_envelope (hu : Integrable upper Q) (hf : StrictFloor ν t)
    {e : ℝ} (hleft : ∀ m, e < m → 0 < ν (Iio m)) {U : Set (Fin 3 → EReal)}
    (h0 : ∀ m r : ℝ, m ≤ e → 0 < r → ![(m : EReal), 0, (r : EReal)] ∈ U)
    (hz : z ∉ U) : envelope ν t z := by
  by_cases hm : z 0 = ⊤ ∨ z 0 = ⊥
  · exact envelope_of_zero hu (ae_of_all _ fun x C ↦ pair_zero_to_floor x
      (pair_zero_location hm x) C)
  by_cases hs : z 1 = ⊤
  · exact envelope_of_zero hu (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_scale hs x) C)
  by_cases hr : z 2 = 0
  · exact envelope_of_zero hu (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_rate hr x) C)
  by_cases hneg : z 1 < 0 ∨ z 2 < 0
  · apply envelope_of_zero hu
    exact ae_of_all _ fun x C ↦ by
      apply boundary_nhds
      rcases hneg with hneg | hneg
      · filter_upwards [eventually_domain z, (coordinate_tendsto z 1).eventually_lt_const hneg]
          with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.1.le) hn)
      · filter_upwards [eventually_domain z, (coordinate_tendsto z 2).eventually_lt_const hneg]
          with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.2.le) hn)
  have hm0 : z 0 = ((z 0).toReal : EReal) :=
    (EReal.coe_toReal (not_or.mp hm).1 (not_or.mp hm).2).symm
  have hsnon : 0 ≤ z 1 := le_of_not_gt (not_or.mp hneg).1
  have hrpos : 0 < z 2 := lt_of_le_of_ne (le_of_not_gt (not_or.mp hneg).2) (Ne.symm hr)
  have hs0 : z 1 = ((z 1).toReal : EReal) :=
    (EReal.coe_toReal hs (ne_bot_of_gt ((EReal.bot_lt_coe (0 : ℝ)).trans_le hsnon))).symm
  have hsn : 0 ≤ (z 1).toReal := EReal.coe_nonneg.mp (hs0 ▸ hsnon)
  by_cases hrTop : z 2 = ⊤
  · by_cases hsZero : z 1 = 0
    · apply envelope_of_zero hu
      have H : ∀ᵐ x ∂Q, x 0 ≠ (z 0).toReal := by
        have h := measurePreserving_eval (fun _ : Fin 2 ↦ ν) 0
        exact ae_of_ae_map (p := fun x ↦ x ≠ (z 0).toReal) h.measurable.aemeasurable
          (h.map_eq.symm ▸ ν.ae_ne (z 0).toReal)
      filter_upwards [H] with x hx C
      exact pair_zero_to_floor x (pair_zero_collapse hm0 hsZero hrTop x hx) C
    · have hspos : 0 < (z 1).toReal :=
        lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0, ← h]; rfl)
      exact envelope_normal hu hf hm0 hs0 hspos hrTop
  · have hr0 : z 2 = ((z 2).toReal : EReal) :=
      (EReal.coe_toReal hrTop (ne_bot_of_gt hrpos)).symm
    have hrp : 0 < (z 2).toReal := EReal.coe_pos.mp (hr0 ▸ hrpos)
    by_cases hsZero : z 1 = 0
    · apply envelope_exponential hu hm0 hsZero hr0 hrp
      apply hleft
      by_contra! h
      have he : z = ![((z 0).toReal : EReal), 0, ((z 2).toReal : EReal)] := by
        funext i
        fin_cases i
        · exact hm0
        · exact hsZero
        · exact hr0
      exact hz (he.symm ▸ h0 _ _ h hrp)
    · have hspos : 0 < (z 1).toReal :=
        lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0, ← h]; rfl)
      exact envelope_finite hu hf hm0 hs0 hr0 hspos hrp

end Bounds

open LeftEMGEdgeTruth LeftEMGEdgeSample

noncomputable def compare (e c x : ℝ) : Option Parameter → ℝ
  | none => truthLog e c x
  | some p => logDensity x p

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {e c : ℝ}

/-- With probability tending to one, every finite EMG fit outside
the given neighborhood loses to the true translated exponential by a
fixed margin per observation. The same event works for all fits. -/
theorem excludes_outside (hc : 0 < c) (sample : IIDSample P (translated e c))
    {U : Set (Fin 3 → EReal)} (hU : IsOpen U)
    (h0 : ∀ m r : ℝ, m ≤ e → 0 < r → ![(m : EReal), 0, (r : EReal)] ∈ U) :
    ∃ δ > 0, Excludes P (meanGap sample (compare e c) none)
      {q | ∃ p ∈ domain, q = some p ∧ compactify p ∉ U} δ := by
  let := prob (e := e) hc
  let : NullSingletonClass (translated e c) := by
    rw [truth_law hc]
    infer_instance
  have hu := upper_integrable (pdf_measurable (e := e) hc) (pdf_nonneg hc) (pdf_bound hc)
    (truth_law hc)
  let t := ∫ x, truthLog e c x ∂translated e c
  have hf : StrictFloor (translated e c) t := by
    intro G hG hGi hGn
    exact strict_floor hc hG hGi hGn
  let A := Uᶜ
  have hA : IsCompact A := hU.isClosed_compl.isCompact
  have h (z : A) : envelope (translated e c) t z :=
    boundary_envelope hu hf (fun _ h ↦ left_pos hc h) h0 z.2
  choose V g ho hz hm hi hb hg using h
  obtain ⟨F, hF⟩ := hA.elim_finite_subcover V ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z, hz'⟩, hz _⟩)
  let S (i : A) : Set (Option Parameter) := {q | ∃ p ∈ domain ∩ compactify ⁻¹' V i, q = some p}
  have ht : Measurable (truthLog e c) := by unfold truthLog; fun_prop
  obtain ⟨δ, hδ, hE⟩ := excludes_finite (P := P) F S (fun i _ ↦ by
    apply excludes_of_block_envelope (sample := sample) (k := 2) (L := compare e c)
      (truth := none) (by decide : 0 < 2) ht (truth_integrable hc) (hm i) (hi i)
    · filter_upwards [hb i] with x hx q hq
      obtain ⟨p, hp, rfl⟩ := hq
      exact hx p hp
    · simpa [compare, t] using hg i)
  refine ⟨δ, hδ, hE.mono ?_ le_rfl⟩
  intro q hq
  obtain ⟨p, hp, rfl, hpU⟩ := hq
  have hmem := hF (show compactify p ∈ A from hpU)
  simp only [mem_iUnion] at hmem
  obtain ⟨i, hiF, hiV⟩ := hmem
  exact mem_iUnion.mpr ⟨i, mem_iUnion.mpr ⟨hiF, p, ⟨hp, hiV⟩, rfl⟩⟩

#print axioms excludes_outside

end Asymptotics.LeftEMGEdgeConfine

end
