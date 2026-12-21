module

public import UnivariateML.Family.TL3AllFree
public import UnivariateML.Family.TL3HeldMu
public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Generic.AE3AnalyticIncidence

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey lambda with shape free: almost sure uniqueness

For every fixed vector of positive counts and almost every sample of levels, the
global maximizer of the Tukey lambda likelihood is unique when

* shape in `[-1, 1]`, location and scale are free, at seven or more levels;
* location is held, with every shape up to one, at five or more levels;
* scale is held, with shape in `[-1, 1]`, at five or more levels, unless a
  uniform fits. In that case the maximizers are exactly the feasible uniforms.

The maximum is over the whole fitted domain and uses the graph and likelihood of
`TL3AllFree.all_free_criterion`, `TL3HeldMu.held_mu_criterion` and
`TLHeldScale.fittedGraph`. Repeated observations enter through `AE5Lomax.expanded`.

A subuniform maximizer has every observation inside the open support, where the
log density is analytic. The parameter space is only locally closed (it contains
the shape floor `-1`). `ae_heights` compares all subuniform fits and the tight
uniform heights together. Two subuniform densities with equal
scores on their common support are equal: their distribution functions are
affinely related, the relation extends to all probabilities and is therefore the
identity (`identify`). A tight uniform height does not depend on the inner
levels, while a subuniform score vanishes only at the location.

## Deviations

The levels are the coordinates of `x : Fin n → ℝ`, which are distinct for almost
every `x`, so the level count is `n`. Existence is not claimed with all parameters
free: `all_free_ae_attains_iff_existsUnique` keeps the attainment predicate of the
criterion, which can fail if one level has at least half of the observations.
-/

@[expose] public section

namespace UnivariateML.AE17TukeyShape

open Set Filter Real MeasureTheory
open scoped Topology
open AE4TukeyLambda LocScaleTukeyLambda TLHeldScale AE10TukeyLambda

noncomputable section

/-- Shape, location and scale. -/
abbrev Parameter := ℝ × ℝ × ℝ

/-- The observation lies in the open support of the fitted density. -/
private def Supp (θ : Parameter) (t : ℝ) : Prop :=
  ∃ p ∈ Ioo (0 : ℝ) 1, quantileExtended θ.1 p = (t - θ.2.1) / θ.2.2

private def cdf (θ : Parameter) (t : ℝ) : ℝ := interiorCDF (θ.1, (t - θ.2.1) / θ.2.2)

private def ld (θ : Parameter) (t : ℝ) : ℝ := interiorLogDensity θ.1 θ.2.1 θ.2.2 t

private def jac (l p : ℝ) : ℝ := p ^ (l - 1) + (1 - p) ^ (l - 1)

private def level (θ : Parameter) (p : ℝ) : ℝ := θ.2.1 + θ.2.2 * quantileExtended θ.1 p

private theorem jac_pos {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < jac l p :=
  add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)

private theorem quantile_deriv {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (quantileExtended l) (jac l p) p := by
  unfold jac
  by_cases h : l = 0
  · subst l
    have h₁ := (hasDerivAt_id p).log hp.1.ne'
    have h₂ := ((hasDerivAt_id p).const_sub 1).log (sub_pos.mpr hp.2).ne'
    convert h₁.sub h₂ using 1
    · funext y; simp [quantileExtended]
    · simp [rpow_neg_one]; ring
  · have h₁ := hasDerivAt_rpow_const (x := p) (p := l) (Or.inl hp.1.ne')
    have h₂ := (hasDerivAt_rpow_const (x := 1-p) (p := l)
      (Or.inl (sub_pos.mpr hp.2).ne')).comp p ((hasDerivAt_id p).const_sub 1)
    convert (h₁.sub h₂).div_const l using 1
    · funext y; simp [quantileExtended, h, LocScaleTukeyLambda.quantile]
    · field_simp [h]
      ring

private theorem quantile_injOn (l : ℝ) : InjOn (quantileExtended l) (Ioo 0 1) := by
  apply StrictMonoOn.injOn
  apply strictMonoOn_of_deriv_pos (convex_Ioo 0 1)
  · exact fun t ht ↦ (quantile_deriv ht).continuousAt.continuousWithinAt
  · intro t ht
    have hp : t ∈ Ioo (0 : ℝ) 1 := interior_subset ht
    rw [(quantile_deriv hp).deriv]
    exact jac_pos hp

private theorem cdf_spec {θ : Parameter} {t : ℝ} (h : Supp θ t) :
    cdf θ t ∈ Ioo (0 : ℝ) 1 ∧ quantileExtended θ.1 (cdf θ t) = (t - θ.2.1) / θ.2.2 := by
  classical
  have h' : ∃ p ∈ Ioo (0 : ℝ) 1, quantileExtended (θ.1, (t - θ.2.1) / θ.2.2).1 p =
    (θ.1, (t - θ.2.1) / θ.2.2).2 := h
  rw [cdf, interiorCDF, dite_eq_left h']
  exact h'.choose_spec

private theorem cdf_eq {θ : Parameter} {t p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (h : quantileExtended θ.1 p = (t - θ.2.1) / θ.2.2) : cdf θ t = p :=
  quantile_injOn θ.1 (cdf_spec ⟨p, hp, h⟩).1 hp ((cdf_spec ⟨p, hp, h⟩).2.trans h.symm)

private theorem standard_level {θ : Parameter} (hs : 0 < θ.2.2) (p : ℝ) :
    quantileExtended θ.1 p = (level θ p - θ.2.1) / θ.2.2 := by
  rw [level, add_sub_cancel_left, mul_div_cancel_left₀ _ hs.ne']

private theorem supp_level {θ : Parameter} (hs : 0 < θ.2.2) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    Supp θ (level θ p) := ⟨p, hp, standard_level hs p⟩

private theorem cdf_level {θ : Parameter} (hs : 0 < θ.2.2) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    cdf θ (level θ p) = p := cdf_eq hp (standard_level hs p)

private theorem level_cdf {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    level θ (cdf θ t) = t := by
  rw [level, (cdf_spec h).2, mul_div_cancel₀ _ hs.ne']
  ring

private theorem level_deriv {θ : Parameter} {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (level θ) (θ.2.2 * jac θ.1 p) p :=
  ((quantile_deriv hp).const_mul θ.2.2).const_add θ.2.1

/-- Nearby parameters and observations stay in the open support, and the CDF is continuous. -/
private theorem supp_near {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    (∀ᶠ z : Parameter × ℝ in 𝓝 (θ, t), Supp z.1 z.2) ∧ ContinuousAt (cdf θ) t := by
  obtain ⟨p, hp, hq⟩ := h
  obtain ⟨G, hG, -, hn⟩ := exists_analytic_joint_inverse θ.1 p hp
  rw [hq] at hG hn
  have hc : ContinuousAt (fun z : Parameter × ℝ ↦ (z.1.1, (z.2 - z.1.2.1) / z.1.2.2)) (θ, t) := by
    have : (θ, t).1.2.2 ≠ 0 := hs.ne'
    fun_prop (disch := assumption)
  have h₁ := hc.eventually hn
  refine ⟨h₁.mono fun z hz ↦ ⟨_, hz.1, hz.2⟩, ?_⟩
  have hc' : ContinuousAt (fun u : ℝ ↦ (θ.1, (u - θ.2.1) / θ.2.2)) t := by fun_prop
  have h₂ := hc'.eventually hn
  exact (hG.continuousAt.comp (f := fun u : ℝ ↦ (θ.1, (u - θ.2.1) / θ.2.2)) hc').congr
    (h₂.mono fun u hu ↦ (cdf_eq hu.1 hu.2).symm)

private theorem isOpen_supp {θ : Parameter} (hs : 0 < θ.2.2) : IsOpen {t | Supp θ t} := by
  refine isOpen_iff_mem_nhds.mpr fun t ht ↦ ?_
  have hc : ContinuousAt (fun u : ℝ ↦ (θ, u)) t := by fun_prop
  exact hc.eventually (supp_near hs ht).1

private theorem supp_eq_image {θ : Parameter} (hs : 0 < θ.2.2) :
    {t | Supp θ t} = level θ '' Ioo 0 1 := by
  ext t
  refine ⟨fun h ↦ ⟨_, (cdf_spec h).1, level_cdf hs h⟩, ?_⟩
  rintro ⟨p, hp, rfl⟩
  exact supp_level hs hp

private theorem ordConnected_supp {θ : Parameter} (hs : 0 < θ.2.2) :
    OrdConnected {t | Supp θ t} := by
  rw [supp_eq_image hs]
  exact (isPreconnected_Ioo.image _
    fun p hp ↦ (level_deriv hp).continuousAt.continuousWithinAt).ordConnected

private theorem preconnected_common {θ η : Parameter} (hs : 0 < θ.2.2) (hs' : 0 < η.2.2) :
    IsPreconnected {t | Supp θ t ∧ Supp η t} :=
  ((ordConnected_supp hs).inter (ordConnected_supp hs')).isPreconnected

private theorem cdf_deriv {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    HasDerivAt (cdf θ) (θ.2.2 * jac θ.1 (cdf θ t))⁻¹ t :=
  HasDerivAt.of_local_left_inverse (supp_near hs h).2 (level_deriv (cdf_spec h).1)
    (mul_pos hs (jac_pos (cdf_spec h).1)).ne'
    (Filter.eventually_of_mem ((isOpen_supp hs).mem_nhds h) fun _ hu ↦ level_cdf hs hu)

private theorem exp_ld {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    exp (ld θ t) = (θ.2.2 * jac θ.1 (cdf θ t))⁻¹ := by
  have hj := jac_pos (l := θ.1) (cdf_spec h).1
  change exp (-log θ.2.2 - log (jac θ.1 (cdf θ t))) = _
  rw [← neg_add', ← log_mul hs.ne' hj.ne', exp_neg, exp_log (mul_pos hs hj)]

private theorem weight_eq {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : weight l p = (jac l p)⁻¹ := by
  by_cases h : l < 1
  · have ha : 0 < p^(1-l) := rpow_pos_of_pos hp.1 _
    have hb : 0 < (1-p)^(1-l) := rpow_pos_of_pos (sub_pos.mpr hp.2) _
    rw [weight,ite_eq_left h,jac,show l-1 = -(1-l) by ring,
      rpow_neg hp.1.le,rpow_neg (sub_nonneg.mpr hp.2.le)]
    field_simp [(add_pos ha hb).ne',ha.ne',hb.ne']
    ring
  · by_cases h' : l = 1
    · subst l
      norm_num [weight,jac,hp.1.ne',(sub_pos.mpr hp.2).ne']
    · rw [weight,ite_eq_right h,ite_eq_right h',jac,one_div]

private theorem weight_end {l p : ℝ} (hl : l < 1) (hp : p ∈ Icc (0 : ℝ) 1)
    (h : 0 < weight l p) : p ∈ Ioo (0 : ℝ) 1 := by
  by_contra hn
  have he : p = 0 ∨ p = 1 := by
    by_contra! hh
    exact hn ⟨lt_of_le_of_ne hp.1 hh.1.symm, lt_of_le_of_ne hp.2 hh.2⟩
  rcases he with rfl | rfl <;> simp [weight, hl, zero_rpow (sub_pos.mpr hl).ne'] at h

/-- An affine relation between two CDFs on their common support extends to all probabilities. -/
private theorem transfer {θ η : Parameter} (hl : θ.1 < 1) (hs : 0 < θ.2.2) (hs' : 0 < η.2.2)
    {C D : ℝ} (hC : 0 < C) (hne : ∃ t, Supp θ t ∧ Supp η t)
    (hd : ∀ t, Supp θ t → Supp η t → (θ.2.2 * jac θ.1 (cdf θ t))⁻¹ =
      C * (η.2.2 * jac η.1 (cdf η t))⁻¹)
    (hA : ∀ t, Supp θ t → Supp η t → cdf θ t = C * cdf η t + D) :
    ∀ p ∈ Ioo (0 : ℝ) 1, C * p + D ∈ Ioo (0 : ℝ) 1 ∧ level θ (C * p + D) = level η p := by
  let K := {p | p ∈ Ioo (0 : ℝ) 1 ∧ Supp θ (level η p)}
  have hK {p : ℝ} (hp : p ∈ K) : C * p + D = cdf θ (level η p) := by
    rw [hA _ hp.2 (supp_level hs' hp.1), cdf_level hs' hp.1]
  have hK' {p : ℝ} (hp : p ∈ K) : C * p + D ∈ Ioo (0 : ℝ) 1 ∧ level θ (C * p + D) = level η p := by
    rw [hK hp]
    exact ⟨(cdf_spec hp.2).1, level_cdf hs hp.2⟩
  have hopen : IsOpen K := by
    refine isOpen_iff_mem_nhds.mpr fun p hp ↦ ?_
    exact Filter.inter_mem (isOpen_Ioo.mem_nhds hp.1)
      ((level_deriv hp.1).continuousAt.eventually ((isOpen_supp hs).mem_nhds hp.2))
  have hn : (Ioo (0 : ℝ) 1 ∩ K).Nonempty := by
    obtain ⟨t, h₁, h₂⟩ := hne
    exact ⟨cdf η t, (cdf_spec h₂).1, (cdf_spec h₂).1, (level_cdf hs' h₂).symm ▸ h₁⟩
  have hclosed : closure K ∩ Ioo (0 : ℝ) 1 ⊆ K := by
    rintro p ⟨hcl, hp⟩
    have : (𝓝[K] p).NeBot := mem_closure_iff_nhdsWithin_neBot.mp hcl
    have hAc : Tendsto (fun p : ℝ ↦ C * p + D) (𝓝[K] p) (𝓝 (C * p + D)) :=
      (by fun_prop : Continuous fun p : ℝ ↦ C * p + D).continuousAt.tendsto.mono_left
        nhdsWithin_le_nhds
    have hmem : ∀ᶠ r in 𝓝[K] p, r ∈ K := self_mem_nhdsWithin
    have hIcc : C * p + D ∈ Icc (0 : ℝ) 1 := isClosed_Icc.mem_of_tendsto hAc
      (hmem.mono fun r hr ↦ Ioo_subset_Icc_self (hK' hr).1)
    have h₁ : Tendsto (fun r ↦ weight θ.1 (C * r + D)) (𝓝[K] p) (𝓝 (weight θ.1 (C * p + D))) :=
      (TLHeldScale.weight_continuousOn θ.1 _ hIcc).tendsto.comp
        (tendsto_nhdsWithin_iff.mpr ⟨hAc, hmem.mono fun r hr ↦ Ioo_subset_Icc_self (hK' hr).1⟩)
    have h₂ : Tendsto (fun r ↦ θ.2.2 * (C * (weight η.1 r / η.2.2))) (𝓝[K] p)
        (𝓝 (θ.2.2 * (C * (weight η.1 p / η.2.2)))) := by
      have := ((TLHeldScale.weight_continuousOn η.1 p (Ioo_subset_Icc_self hp)).continuousAt
        (Icc_mem_nhds hp.1 hp.2)).tendsto.mono_left (nhdsWithin_le_nhds (s := K))
      exact ((this.div_const _).const_mul C).const_mul _
    have heq : weight θ.1 (C * p + D) = θ.2.2 * (C * (weight η.1 p / η.2.2)) := by
      refine tendsto_nhds_unique (h₁.congr' (hmem.mono fun r hr ↦ ?_)) h₂
      have h := hd _ hr.2 (supp_level hs' hr.1)
      rw [← hK hr, cdf_level hs' hr.1, mul_inv, mul_inv] at h
      rw [weight_eq (hK' hr).1, weight_eq hr.1, div_eq_inv_mul, ← h, mul_inv_cancel_left₀ hs.ne']
    have hpos : 0 < weight θ.1 (C * p + D) := by
      rw [heq, weight_eq hp]
      exact mul_pos hs (mul_pos hC (div_pos (inv_pos.mpr (jac_pos hp)) hs'))
    have hin := weight_end hl hIcc hpos
    have hlev : level θ (C * p + D) = level η p := by
      refine tendsto_nhds_unique (((level_deriv hin).continuousAt.tendsto.comp hAc).congr'
        (hmem.mono fun r hr ↦ (hK' hr).2))
        ((level_deriv hp).continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
    exact ⟨hp, hlev ▸ supp_level hs hin⟩
  intro p hp
  exact hK' (isPreconnected_Ioo.subset_of_closure_inter_subset hopen hn hclosed hp)

/-- The normalized weight at one off-center probability is strictly decreasing in shape. -/
private theorem shape_injOn :
    InjOn (fun l : ℝ ↦ (1/2 : ℝ) ^ (l - 1) + (3/2 : ℝ) ^ (l - 1)) (Iic 1) := by
  apply StrictAntiOn.injOn
  have hd (l : ℝ) : HasDerivAt (fun l : ℝ ↦ (1/2 : ℝ) ^ (l - 1) + (3/2 : ℝ) ^ (l - 1))
      ((1/2 : ℝ) ^ (l - 1) * log (1/2) + (3/2 : ℝ) ^ (l - 1) * log (3/2)) l := by
    have e : HasDerivAt (fun l : ℝ ↦ l - 1) 1 l := (hasDerivAt_id l).sub_const 1
    have h₁ := e.const_rpow (a := 1/2) (by norm_num)
    have h₂ := e.const_rpow (a := 3/2) (by norm_num)
    exact (h₁.add h₂).congr_deriv (by ring)
  apply strictAntiOn_of_deriv_neg (convex_Iic 1)
    (fun l _ ↦ (hd l).continuousAt.continuousWithinAt)
  intro l hl
  rw [interior_Iic] at hl
  rw [(hd l).deriv]
  have h₁ : (1 : ℝ) ≤ (1/2 : ℝ) ^ (l - 1) :=
    one_le_rpow_of_pos_of_le_one_of_nonpos (by norm_num) (by norm_num) (by linarith [mem_Iio.mp hl])
  have h₂ : (3/2 : ℝ) ^ (l - 1) ≤ 1 :=
    rpow_le_one_of_one_le_of_nonpos (by norm_num) (by linarith [mem_Iio.mp hl])
  have h₃ : 0 < log (3/2 : ℝ) := log_pos (by norm_num)
  have h₄ : log (3/2 : ℝ) + log (1/2) < 0 := by
    rw [← log_mul (by norm_num) (by norm_num)]
    exact log_neg (by norm_num) (by norm_num)
  nlinarith

private theorem quantile_center (l : ℝ) : quantileExtended l (1/2) = 0 := by
  by_cases hl : l = 0 <;>
    simp [quantileExtended, hl, LocScaleTukeyLambda.quantile, show (1 : ℝ) - 2⁻¹ = 2⁻¹ by norm_num]

private theorem level_ext {θ η : Parameter} (hl : θ.1 < 1) (hl' : η.1 < 1)
    (hs : 0 < θ.2.2) (h : ∀ p ∈ Ioo (0 : ℝ) 1, level θ p = level η p) : θ = η := by
  have hd {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : θ.2.2 * jac θ.1 p = η.2.2 * jac η.1 p :=
    (level_deriv hp).unique ((level_deriv hp).congr_of_eventuallyEq
      (Filter.eventually_of_mem (isOpen_Ioo.mem_nhds hp) h))
  have hm : θ.2.1 = η.2.1 := by
    have h := h (1/2) (by norm_num)
    simpa only [level, quantile_center, mul_zero, add_zero] using h
  have h₁ := hd (p := 1/2) (by norm_num)
  have h₂ := hd (p := 1/4) (by norm_num)
  have e₁ (l : ℝ) : jac l (1/2) = 2 * (1/2 : ℝ) ^ (l - 1) := by
    rw [jac, show (1 : ℝ) - 1/2 = 1/2 by norm_num]; ring
  have e₂ (l : ℝ) : jac l (1/4) =
      (1/2 : ℝ) ^ (l - 1) * ((1/2 : ℝ) ^ (l - 1) + (3/2 : ℝ) ^ (l - 1)) := by
    rw [jac, mul_add, ← mul_rpow (by norm_num) (by norm_num),
      ← mul_rpow (by norm_num) (by norm_num)]
    norm_num
  have hb : 0 < θ.2.2 * (1/2 : ℝ) ^ (θ.1 - 1) := by positivity
  have h₃ : θ.2.2 * (1/2 : ℝ) ^ (θ.1 - 1) = η.2.2 * (1/2 : ℝ) ^ (η.1 - 1) := by
    rw [e₁, e₁] at h₁; linarith
  rw [e₂, e₂, ← mul_assoc, ← mul_assoc, ← h₃] at h₂
  have hshape : θ.1 = η.1 := shape_injOn hl.le hl'.le (mul_left_cancel₀ hb.ne' h₂)
  rw [← hshape] at h₃
  exact Prod.ext hshape (Prod.ext hm (mul_right_cancel₀ (by positivity) h₃))

/-- Two subuniform densities with equal scores on their nonempty common
support are the same density. -/
private theorem identify {θ η : Parameter} (hl : θ.1 < 1) (hl' : η.1 < 1)
    (hs : 0 < θ.2.2) (hs' : 0 < η.2.2) (hne : ∃ t, Supp θ t ∧ Supp η t)
    (hdθ : ∀ t, Supp θ t → DifferentiableAt ℝ (ld θ) t)
    (hdη : ∀ t, Supp η t → DifferentiableAt ℝ (ld η) t)
    (h : ∀ t, Supp θ t → Supp η t → deriv (ld θ) t = deriv (ld η) t) : θ = η := by
  let I := {t | Supp θ t ∧ Supp η t}
  have hI : IsOpen I := (isOpen_supp hs).inter (isOpen_supp hs')
  have hc : IsPreconnected I := preconnected_common hs hs'
  obtain ⟨c, hc₁⟩ := hI.exists_is_const_of_deriv_eq_zero hc
    (f := fun t ↦ ld θ t - ld η t)
    (fun t ht ↦ ((hdθ t ht.1).sub (hdη t ht.2)).differentiableWithinAt)
    (fun t ht ↦ by
      rw [deriv_fun_sub (hdθ t ht.1) (hdη t ht.2), h t ht.1 ht.2, sub_self]; rfl)
  have hC := exp_pos c
  have hd (t : ℝ) (h₁ : Supp θ t) (h₂ : Supp η t) : (θ.2.2 * jac θ.1 (cdf θ t))⁻¹ =
      exp c * (η.2.2 * jac η.1 (cdf η t))⁻¹ := by
    rw [← exp_ld hs h₁, ← exp_ld hs' h₂, ← exp_add, ← hc₁ t ⟨h₁, h₂⟩]
    congr 1
    ring
  obtain ⟨D, hD⟩ := hI.exists_is_const_of_deriv_eq_zero hc
    (f := fun t ↦ cdf θ t - exp c * cdf η t)
    (fun t ht ↦ ((cdf_deriv hs ht.1).sub
      ((cdf_deriv hs' ht.2).const_mul _)).differentiableAt.differentiableWithinAt)
    (fun t ht ↦ by
      rw [((cdf_deriv hs ht.1).fun_sub ((cdf_deriv hs' ht.2).const_mul _)).deriv,
        hd t ht.1 ht.2, sub_self]; rfl)
  have hA (t : ℝ) (h₁ : Supp θ t) (h₂ : Supp η t) : cdf θ t = exp c * cdf η t + D := by
    linarith [hD t ⟨h₁, h₂⟩]
  have hf := transfer hl hs hs' hC hne hd hA
  have hg := transfer hl' hs' hs (C := (exp c)⁻¹) (D := -D / exp c) (inv_pos.mpr hC)
    (hne.imp fun _ h ↦ h.symm)
    (fun t h₂ h₁ ↦ by rw [hd t h₁ h₂, inv_mul_cancel_left₀ hC.ne'])
    (fun t h₂ h₁ ↦ by rw [hA t h₁ h₂]; field_simp; ring)
  have closure_bounds {C D : ℝ} (h : ∀ p ∈ Ioo (0 : ℝ) 1, C * p + D ∈ Ioo (0 : ℝ) 1) :
      0 ≤ D ∧ C + D ≤ 1 := by
    have hcont : Continuous fun p : ℝ ↦ C * p + D := by fun_prop
    have hm : MapsTo (fun p : ℝ ↦ C * p + D) (Icc 0 1) (Icc 0 1) := by
      have := (show MapsTo (fun p : ℝ ↦ C * p + D) (Ioo 0 1) (Icc 0 1) from
        fun p hp ↦ Ioo_subset_Icc_self (h p hp)).closure hcont
      rwa [closure_Ioo zero_ne_one, isClosed_Icc.closure_eq] at this
    have h₀ := (hm (show (0 : ℝ) ∈ Icc 0 1 by norm_num)).1
    have h₁ := (hm (show (1 : ℝ) ∈ Icc 0 1 by norm_num)).2
    constructor <;> simp at h₀ h₁ <;> linarith
  obtain ⟨b₁, b₂⟩ := closure_bounds fun p hp ↦ (hf p hp).1
  obtain ⟨b₃, b₄⟩ := closure_bounds fun p hp ↦ (hg p hp).1
  have hD₀ : D = 0 := by
    have := (div_nonneg_iff.mp b₃)
    rcases this with h | h
    · linarith [h.1]
    · linarith [h.2]
  have hC₁ : exp c = 1 := by
    rw [hD₀] at b₂ b₄
    have h : (exp c)⁻¹ ≤ 1 := by simpa using b₄
    exact le_antisymm (by simpa using b₂) ((inv_le_one₀ hC).mp h)
  apply level_ext hl hl' hs
  intro p hp
  simpa [hC₁, hD₀] using (hf p hp).2

private theorem ld_analytic {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    AnalyticAt ℝ (fun z : Parameter × ℝ ↦ ld z.1 z.2) (θ, t) := by
  obtain ⟨p, hp, hq⟩ := h
  have hF := interior_logDensity_analytic hs hp hq
  have hm : AnalyticAt ℝ (fun z : Parameter × ℝ ↦ (z.1.1, z.1.2.1, z.1.2.2, z.2)) (θ, t) :=
    have h₁ : AnalyticAt ℝ (fun z : Parameter × ℝ ↦ z.1) (θ, t) := analyticAt_fst
    have h₂ : AnalyticAt ℝ (fun z : Parameter × ℝ ↦ z.1.2) (θ, t) :=
      (ContinuousLinearMap.snd ℝ ℝ (ℝ × ℝ)).analyticAt _ |>.comp h₁
    ((ContinuousLinearMap.fst ℝ ℝ (ℝ × ℝ)).analyticAt _ |>.comp h₁).prod
      (((ContinuousLinearMap.fst ℝ ℝ ℝ).analyticAt _ |>.comp h₂).prod
        (((ContinuousLinearMap.snd ℝ ℝ ℝ).analyticAt _ |>.comp h₂).prod analyticAt_snd))
  exact hF.comp (f := fun z : Parameter × ℝ ↦ (z.1.1, z.1.2.1, z.1.2.2, z.2)) (x := (θ, t)) hm

/-- Derivative of the log density in the observation. -/
private def score (θ : Parameter) (t : ℝ) : ℝ :=
  fderiv ℝ (fun z : Parameter × ℝ ↦ ld z.1 z.2) (θ, t) (0, 1)

private theorem ld_deriv {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    HasDerivAt (ld θ) (score θ t) t :=
  (ld_analytic hs h).differentiableAt.hasFDerivAt.comp_hasDerivAt t
    ((hasDerivAt_const t θ).prodMk (hasDerivAt_id t))

private theorem score_analytic {θ : Parameter} (hs : 0 < θ.2.2) {t : ℝ} (h : Supp θ t) :
    AnalyticAt ℝ (fun z : Parameter × ℝ ↦ score z.1 z.2) (θ, t) :=
  ((ContinuousLinearMap.apply ℝ ℝ ((0, 1) : Parameter × ℝ)).analyticAt _).comp
    (ld_analytic hs h).fderiv

/-- A subuniform score vanishes only at the location. -/
private theorem score_zero {θ : Parameter} (hl : θ.1 < 1) (hs : 0 < θ.2.2) {t : ℝ}
    (h : Supp θ t) (h₀ : score θ t = 0) : t = θ.2.1 := by
  obtain ⟨p, hp, hq⟩ := h
  have hd := (ld_deriv hs ⟨p, hp, hq⟩).unique (interior_score hs hp hq)
  rw [h₀, eq_comm, div_eq_zero_iff] at hd
  have hj := jac_pos (l := θ.1) hp
  have hp' : 0 < 1 - p := sub_pos.mpr hp.2
  have hn : θ.2.2 * (p ^ (θ.1 - 1) + (1 - p) ^ (θ.1 - 1)) ^ 2 ≠ 0 :=
    (mul_pos hs (pow_pos hj 2)).ne'
  have h₁ := (mul_eq_zero.mp (neg_eq_zero.mp (hd.resolve_right hn))).resolve_left
    (by linarith)
  have h₂ := (rpow_left_inj hp.1.le hp'.le (by linarith)).mp (sub_eq_zero.mp h₁)
  have h₃ : p = 1/2 := by linarith
  rw [h₃, quantile_center, eq_comm, div_eq_zero_iff] at hq
  linarith [hq.resolve_right hs.ne']

/-- For almost every sample with more levels than pair coordinates, no two
distinct subuniform parameters in an analytic chart have equal scores. -/
private theorem ae_separated {d n : ℕ} (hdn : d + d < n) {Φ : (Fin d → ℝ) → Parameter}
    (hΦ : ∀ r, AnalyticAt ℝ Φ r) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ θ ∈ range Φ, ∀ η ∈ range Φ, θ.1 < 1 → η.1 < 1 →
      0 < θ.2.2 → 0 < η.2.2 → (∀ i, Supp θ (x i)) → (∀ i, Supp η (x i)) →
      (∀ i, score θ (x i) = score η (x i)) → θ = η := by
  let left : (Fin (d + d) → ℝ) →L[ℝ] (Fin d → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.castAdd d i))
  let right : (Fin (d + d) → ℝ) →L[ℝ] (Fin d → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.natAdd d i))
  let S : Set (Fin (d + d) → ℝ) := {r | Φ (left r) ≠ Φ (right r) ∧
    (Φ (left r)).1 < 1 ∧ (Φ (right r)).1 < 1 ∧ 0 < (Φ (left r)).2.2 ∧ 0 < (Φ (right r)).2.2 ∧
      ∃ t, Supp (Φ (left r)) t ∧ Supp (Φ (right r)) t}
  have hae := AE3AnalyticIncidence.ae_no_identified_score_ties hdn
    (fun z ↦ score (Φ (left z.1)) z.2 - score (Φ (right z.1)) z.2) S
    (fun r ↦ {t | Supp (Φ (left r)) t ∧ Supp (Φ (right r)) t})
    (fun r hr ↦ preconnected_common hr.2.2.2.1 hr.2.2.2.2.1)
    (fun r hr t ht ↦ by
      have hc (g : (Fin (d + d) → ℝ) →L[ℝ] (Fin d → ℝ)) :
          AnalyticAt ℝ (fun z : (Fin (d + d) → ℝ) × ℝ ↦ (Φ (g z.1), z.2)) (r, t) :=
        ((hΦ _).comp (f := fun z : (Fin (d + d) → ℝ) × ℝ ↦ g z.1) (x := (r, t))
          ((g.analyticAt r).comp (x := (r, t)) analyticAt_fst)).prod analyticAt_snd
      exact ((score_analytic hr.2.2.2.1 ht.1).comp (x := (r, t)) (hc left)).sub
        ((score_analytic hr.2.2.2.2.1 ht.2).comp (x := (r, t)) (hc right)))
    (fun r hr ↦ by
      obtain ⟨hne, hl, hl', hs, hs', hex⟩ := hr
      by_contra! hc
      apply hne
      refine identify hl hl' hs hs' hex (fun t ht ↦ (ld_deriv hs ht).differentiableAt)
        (fun t ht ↦ (ld_deriv hs' ht).differentiableAt) fun t ht ht' ↦ ?_
      rw [(ld_deriv hs ht).deriv, (ld_deriv hs' ht').deriv]
      exact sub_eq_zero.mp (hc t ⟨ht, ht'⟩))
  filter_upwards [hae] with x hx
  rintro _ ⟨a, rfl⟩ _ ⟨b, rfl⟩ hl hl' hs hs' ha hb he
  by_contra hne
  have hL : left (Fin.append a b) = a := funext (Fin.append_left a b)
  have hR : right (Fin.append a b) = b := funext (Fin.append_right a b)
  have i₀ : Fin n := ⟨0, by omega⟩
  refine hx (Fin.append a b) ?_ ?_ ?_
  · change _ ∧ _
    rw [hL, hR]
    exact ⟨hne, hl, hl', hs, hs', x i₀, ha i₀, hb i₀⟩
  · exact fun i ↦ ⟨hL.symm ▸ ha i, hR.symm ▸ hb i⟩
  · intro i
    rw [hL, hR, he i, sub_self]

private theorem locallyCompact_sum {X Y : Type*} [TopologicalSpace X] [TopologicalSpace Y]
    [LocallyCompactSpace X] [LocallyCompactSpace Y] : LocallyCompactSpace (X ⊕ Y) := by
  refine ⟨fun z u hu ↦ ?_⟩
  rcases z with a | b
  · obtain ⟨K, hK, hKu, hc⟩ := LocallyCompactSpace.local_compact_nhds a _
      (continuous_inl.continuousAt hu)
    exact ⟨_, Topology.IsOpenEmbedding.inl.isOpenMap.image_mem_nhds hK, image_subset_iff.mpr hKu,
      hc.image continuous_inl⟩
  · obtain ⟨K, hK, hKu, hc⟩ := LocallyCompactSpace.local_compact_nhds b _
      (continuous_inr.continuousAt hu)
    exact ⟨_, Topology.IsOpenEmbedding.inr.isOpenMap.image_mem_nhds hK, image_subset_iff.mpr hKu,
      hc.image continuous_inr⟩

/-- Log likelihood of a subuniform parameter at the levels. -/
private def interiorLog {n : ℕ} (w : Fin n → ℕ) (θ : Parameter) (x : Fin n → ℝ) : ℝ :=
  ∑ i, (w i : ℝ) * ld θ (x i)

private def interiorDeriv {n : ℕ} (w : Fin n → ℕ) (θ : Parameter) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i, ((w i : ℝ) * score θ (x i)) • ContinuousLinearMap.proj i

private theorem interior_hasFDerivAt {n : ℕ} (w : Fin n → ℕ) {θ : Parameter} (hs : 0 < θ.2.2)
    {x : Fin n → ℝ} (hx : ∀ i, Supp θ (x i)) :
    HasFDerivAt (interiorLog w θ) (interiorDeriv w θ x) x := by
  unfold interiorLog interiorDeriv
  apply HasFDerivAt.fun_sum
  intro i _
  have hd := (ld_deriv hs (hx i)).const_mul (w i : ℝ)
  have hp : HasFDerivAt (fun x : Fin n → ℝ ↦ x i)
    (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) x :=
    (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
  exact HasDerivAt.comp_hasFDerivAt (h₂ := fun t ↦ (w i : ℝ) * ld θ t)
    (f := fun x : Fin n → ℝ ↦ x i) x hd hp

private theorem interiorDeriv_single {n : ℕ} (w : Fin n → ℕ) (θ : Parameter) (x : Fin n → ℝ)
    (i : Fin n) : interiorDeriv w θ x (Pi.single i 1) = (w i : ℝ) * score θ (x i) := by
  simp only [interiorDeriv, sum_apply, smul_apply,
    ContinuousLinearMap.proj_apply, smul_eq_mul]
  rw [Finset.sum_eq_single i]
  · simp
  · intro j _ hji
    simp [Pi.single_eq_of_ne hji]
  · simp

section Winners

variable {n : ℕ} {J : Type*}

private def region (A : Set Parameter) (V : J → Set (Fin n → ℝ)) :
    Set ((A ⊕ J) × (Fin n → ℝ)) :=
  {z | Sum.elim (fun θ ↦ ∀ i, Supp θ.val (z.2 i)) (fun j ↦ z.2 ∈ V j) z.1}

private def height {A : Set Parameter} (w : Fin n → ℕ) (h : J → (Fin n → ℝ) → ℝ)
    (a : A ⊕ J) (x : Fin n → ℝ) : ℝ :=
  Sum.elim (fun θ ↦ interiorLog w θ.val x) (fun j ↦ h j x) a

private def heightDeriv {A : Set Parameter} (w : Fin n → ℕ)
    (G : J → (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ)
    (a : A ⊕ J) (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  Sum.elim (fun θ ↦ interiorDeriv w θ.val x) (fun j ↦ G j x) a

/-- Subuniform parameters and finitely many smooth heights that tie for the
maximum have equal sample derivatives, almost surely. -/
private theorem ae_heights [Finite J] {A : Set Parameter} (hA : IsLocallyClosed A)
    (hs : ∀ θ ∈ A, 0 < θ.2.2) (w : Fin n → ℕ) {V : J → Set (Fin n → ℝ)}
    (hV : ∀ j, IsOpen (V j)) {h : J → (Fin n → ℝ) → ℝ}
    {G : J → (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ} (hG : ∀ j, ContinuousOn (G j) (V j))
    (hh : ∀ j, ∀ x ∈ V j, HasFDerivAt (h j) (G j x) x) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ a b : A ⊕ J,
      UniqueAE.Winner (region A V) (height w h) x a →
      UniqueAE.Winner (region A V) (height w h) x b →
      heightDeriv w G a x = heightDeriv w G b x := by
  let _ : TopologicalSpace J := ⊥
  have _ : DiscreteTopology J := ⟨rfl⟩
  have _ : LocallyCompactSpace A := hA.locallyCompactSpace
  have _ : LocallyCompactSpace (A ⊕ J) := locallyCompact_sum
  have _ : Countable J := Finite.to_countable
  let E := Fin n → ℝ
  have e₁ : Topology.IsOpenEmbedding (Prod.map Sum.inl id : A × E → (A ⊕ J) × E) :=
    Topology.IsOpenEmbedding.inl.prodMap .id
  have e₂ : Topology.IsOpenEmbedding (Prod.map Sum.inr id : J × E → (A ⊕ J) × E) :=
    Topology.IsOpenEmbedding.inr.prodMap .id
  have cev (θ : A) (x : E) (i : Fin n) :
      ContinuousAt (fun z : A × E ↦ (z.1.val, z.2 i)) (θ, x) := by fun_prop
  have hj (j : J) (x : E) : ∀ᶠ z : J × E in 𝓝 (j, x), z.1 = j :=
    continuousAt_fst.eventually ((isOpen_discrete {j}).mem_nhds (mem_singleton j))
  have hopen : IsOpen (region A V) := by
    refine isOpen_iff_mem_nhds.mpr ?_
    rintro ⟨θ | j, x⟩ hz
    · change ∀ᶠ z in 𝓝 (Prod.map Sum.inl id (θ, x)), z ∈ region A V
      rw [← e₁.map_nhds_eq, eventually_map]
      have : ∀ᶠ z : A × E in 𝓝 (θ, x), ∀ i, Supp z.1.val (z.2 i) := eventually_all.mpr
        fun i ↦ (cev θ x i).eventually (supp_near (hs _ θ.property) (hz i)).1
      exact this
    · change ∀ᶠ z in 𝓝 (Prod.map Sum.inr id (j, x)), z ∈ region A V
      rw [← e₂.map_nhds_eq, eventually_map]
      filter_upwards [hj j x, continuousAt_snd.eventually ((hV j).mem_nhds hz)] with z h₁ h₂
      change z.2 ∈ V z.1
      rw [h₁]
      exact h₂
  refine UniqueAE.ae_winners_derivative hopen ?_ ?_ ?_
  · rintro ⟨θ | j, x⟩ hz
    · refine (e₁.continuousAt_iff.mp ?_ :
        ContinuousAt _ (Prod.map Sum.inl id (θ, x))).continuousWithinAt
      change ContinuousAt (fun z : A × E ↦ ∑ i, (w i : ℝ) * ld z.1.val (z.2 i)) (θ, x)
      refine tendsto_finsetSum _ fun i _ ↦ ContinuousAt.tendsto ?_
      exact continuousAt_const.mul
        (ContinuousAt.comp (g := fun z : Parameter × ℝ ↦ ld z.1 z.2)
          (f := fun z : A × E ↦ (z.1.val, z.2 i)) (x := (θ, x))
          (ld_analytic (hs _ θ.property) (hz i)).continuousAt (cev θ x i))
    · refine (e₂.continuousAt_iff.mp ?_ :
        ContinuousAt _ (Prod.map Sum.inr id (j, x))).continuousWithinAt
      have : ContinuousAt (fun z : J × E ↦ h j z.2) (j, x) :=
        ContinuousAt.comp (g := h j) (f := fun z : J × E ↦ z.2) (x := (j, x))
          (hh j x hz).continuousAt continuousAt_snd
      exact this.congr ((hj j x).mono fun z hz ↦ by simp [height, hz])
  · rintro ⟨θ | j, x⟩ hz
    · refine (e₁.continuousAt_iff.mp ?_ :
        ContinuousAt _ (Prod.map Sum.inl id (θ, x))).continuousWithinAt
      change ContinuousAt (fun z : A × E ↦ ∑ i, ((w i : ℝ) * score z.1.val (z.2 i)) •
        (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ)) (θ, x)
      refine tendsto_finsetSum _ fun i _ ↦ ContinuousAt.tendsto ?_
      exact (continuousAt_const.mul
        (ContinuousAt.comp (g := fun z : Parameter × ℝ ↦ score z.1 z.2)
          (f := fun z : A × E ↦ (z.1.val, z.2 i)) (x := (θ, x))
          (score_analytic (hs _ θ.property) (hz i)).continuousAt (cev θ x i))).smul
            continuousAt_const
    · refine (e₂.continuousAt_iff.mp ?_ :
        ContinuousAt _ (Prod.map Sum.inr id (j, x))).continuousWithinAt
      have : ContinuousAt (fun z : J × E ↦ G j z.2) (j, x) :=
        ContinuousAt.comp (g := G j) (f := fun z : J × E ↦ z.2) (x := (j, x))
          ((hG j).continuousAt ((hV j).mem_nhds hz)) continuousAt_snd
      exact this.congr ((hj j x).mono fun z hz ↦ by simp [heightDeriv, hz])
  · rintro (θ | j) x hz
    · exact interior_hasFDerivAt w (hs _ θ.property) hz
    · exact hh j x hz

end Winners

/-- Fits under a hold set `H`: a parameter in `H` with the probabilities of all
observations, on the graph used by the attainment criteria. -/
def fitDomain {N : ℕ} (H : Set Parameter) (y : Fin N → ℝ) : Set (Parameter × (Fin N → ℝ)) :=
  {q | q.1 ∈ H ∧ (q.1.2.1, q.2) ∈ graph y q.1.1 q.1.2.2}

/-- The product likelihood `graphLikelihood` in these coordinates. -/
def objective {N : ℕ} (q : Parameter × (Fin N → ℝ)) : ℝ :=
  graphLikelihood q.1.1 q.1.2.2 (q.1.2.1, q.2)

/-- A global maximizer of the likelihood over the whole fitted domain. -/
def IsFit {N : ℕ} (H : Set Parameter) (y : Fin N → ℝ) (q : Parameter × (Fin N → ℝ)) : Prop :=
  q ∈ fitDomain H y ∧ IsMaxOn objective (fitDomain H y) q

private theorem graph_iff {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hs : 0 < s)
    {q : ℝ × (Fin N → ℝ)} : q ∈ graph y l s ↔ ∀ i, q.2 i ∈ Icc (0 : ℝ) 1 ∧
      (l ≤ 0 → q.2 i ∈ Ioo (0 : ℝ) 1) ∧ quantileExtended l (q.2 i) = (y i - q.1) / s := by
  have hq (i : Fin N) (Z : ℝ) : q.1 + s * Z = y i ↔ Z = (y i - q.1) / s := by
    rw [eq_div_iff hs.ne']
    constructor <;> intro h <;> linarith
  by_cases h : l ≤ 0
  · rw [graph, ite_eq_left h]
    refine forall_congr' fun i ↦ ?_
    rw [show (q.1 + s * Q l (q.2 i) = y i) ↔ _ from hq i _]
    exact ⟨fun a ↦ ⟨Ioo_subset_Icc_self a.1, fun _ ↦ a.1, a.2⟩, fun a ↦ ⟨a.2.1 h, a.2.2⟩⟩
  · rw [graph, ite_eq_right h]
    refine forall_congr' fun i ↦ ?_
    rw [hq i, quantileExtended, ite_eq_right (show l ≠ 0 by linarith)]
    exact ⟨fun a ↦ ⟨a.1, fun h' ↦ (h h').elim, a.2⟩, fun a ↦ ⟨a.1, a.2.2⟩⟩

private theorem interior_of_pos {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hl : l < 1) (hs : 0 < s)
    {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) (hpos : 0 < graphLikelihood l s q) (i : Fin N) :
    q.2 i ∈ Ioo (0 : ℝ) 1 := by
  have hb := ((graph_iff hs).mp hq i).1
  by_contra hn
  have he : q.2 i = 0 ∨ q.2 i = 1 := by
    by_contra! hh
    exact hn ⟨lt_of_le_of_ne hb.1 hh.1.symm, lt_of_le_of_ne hb.2 hh.2⟩
  have hz : weight l (q.2 i) = 0 := by
    rcases he with he | he <;> simp [he, weight, hl, zero_rpow (sub_pos.mpr hl).ne']
  change 0 < ∏ j, weight l (q.2 j) / s at hpos
  rw [Finset.prod_eq_zero (Finset.mem_univ i) (by simp [hz])] at hpos
  exact lt_irrefl _ hpos

private theorem expanded_forall {n : ℕ} {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) {x : Fin n → ℝ}
    {P : ℝ → Prop} (h : ∀ j, P (AE5Lomax.expanded w x j)) (i : Fin n) : P (x i) := by
  obtain ⟨j, hj⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
  exact hj ▸ h j

/-- A positive subuniform graph point is the log likelihood of its parameter. -/
private theorem log_interior {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) {θ : Parameter}
    (hs : 0 < θ.2.2) {p : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ}
    (hq : (θ.2.1, p) ∈ graph (AE5Lomax.expanded w x) θ.1 θ.2.2) (hp : ∀ i, p i ∈ Ioo (0 : ℝ) 1) :
    0 < objective (θ, p) ∧ log (objective (θ, p)) = interiorLog w θ x := by
  have hpos (i) : 0 < weight θ.1 (p i) / θ.2.2 := by
    rw [weight_eq (hp i)]
    exact div_pos (inv_pos.mpr (jac_pos (hp i))) hs
  refine ⟨show 0 < ∏ i, weight θ.1 (p i) / θ.2.2 from Finset.prod_pos fun i _ ↦ hpos i, ?_⟩
  rw [interiorLog, ← AE6Counts.sum_expanded w x (ld θ), objective, graphLikelihood,
    Real.log_prod fun i _ ↦ (hpos i).ne']
  exact Finset.sum_congr rfl fun i _ ↦
    (interior_logDensity_eq hs (hp i) ((graph_iff hs).mp hq i).2.2).symm

private theorem exists_candidate {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) {H : Set Parameter}
    {θ : Parameter} (hθ : θ ∈ H) (hs : 0 < θ.2.2) (h : ∀ i, Supp θ (x i)) :
    ∃ q ∈ fitDomain H (AE5Lomax.expanded w x), 0 < objective q ∧
      log (objective q) = interiorLog w θ x := by
  choose p hp he using h
  let a : Fin (Fintype.card (Σ i, Fin (w i))) → Fin n :=
    fun j ↦ ((Fintype.equivFin (Σ i, Fin (w i))).symm j).1
  have hg : (θ.2.1, p ∘ a) ∈ graph (AE5Lomax.expanded w x) θ.1 θ.2.2 :=
    (graph_iff hs).mpr fun j ↦ ⟨Ioo_subset_Icc_self (hp _), fun _ ↦ hp _, he _⟩
  exact ⟨(θ, p ∘ a), ⟨hθ, hg⟩, log_interior w x hs hg fun j ↦ hp _⟩

private theorem supp_logistic {θ : Parameter} (h : θ.1 = 0) (t : ℝ) : Supp θ t := by
  obtain ⟨p, hp, hq⟩ := nonpositive_quantile_surjective h.le ((t - θ.2.1) / θ.2.2)
  exact ⟨p, hp, hq⟩

private theorem fit_pos {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) {H : Set Parameter}
    (h₀ : ∃ θ ∈ H, θ.1 = 0 ∧ 0 < θ.2.2) {q}
    (hq : IsFit H (AE5Lomax.expanded w x) q) : 0 < objective q := by
  obtain ⟨θ, hθ, hl, hs⟩ := h₀
  obtain ⟨r, hr, hp, -⟩ := exists_candidate w x hθ hs fun i ↦ supp_logistic hl (x i)
  exact hp.trans_le (hq.2 hr)

/-- Almost surely all subuniform global maximizers over a hold set agree, and
they match the sample derivative of every tied smooth height. -/
private theorem core {d n : ℕ} {J : Type*} [Finite J] (hdn : d + d < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) {H : Set Parameter} (hs : ∀ θ ∈ H, 0 < θ.2.2)
    (hA : IsLocallyClosed (H ∩ {θ | θ.1 < 1})) {Φ : (Fin d → ℝ) → Parameter}
    (hΦ : ∀ r, AnalyticAt ℝ Φ r) (hr : H ⊆ range Φ) (h₀ : ∃ θ ∈ H, θ.1 = 0)
    {V : J → Set (Fin n → ℝ)} (hV : ∀ j, IsOpen (V j)) {h : J → (Fin n → ℝ) → ℝ}
    {G : J → (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ} (hG : ∀ j, ContinuousOn (G j) (V j))
    (hh : ∀ j, ∀ x ∈ V j, HasFDerivAt (h j) (G j x) x)
    (hf : ∀ j, ∀ x ∈ V j, ∃ q ∈ fitDomain H (AE5Lomax.expanded w x), 0 < objective q ∧
      log (objective q) = h j x) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ q, IsFit H (AE5Lomax.expanded w x) q → q.1.1 < 1 →
      (∀ i, Supp q.1 (x i)) ∧
      (∀ r, IsFit H (AE5Lomax.expanded w x) r → r.1.1 < 1 → q = r) ∧
      ∀ r, IsFit H (AE5Lomax.expanded w x) r → ∀ j, x ∈ V j → log (objective r) = h j x →
        ∀ i, (w i : ℝ) * score q.1 (x i) = G j x (Pi.single i 1) := by
  have h₀' : ∃ θ ∈ H, θ.1 = 0 ∧ 0 < θ.2.2 := h₀.imp fun θ h ↦ ⟨h.1, h.2, hs θ h.1⟩
  filter_upwards [ae_heights hA (fun θ h ↦ hs θ h.1) w hV hG hh, ae_separated hdn hΦ]
    with x hx hsep
  have bound {q} (hq : IsFit H (AE5Lomax.expanded w x) q)
      (a : ↑(H ∩ {θ : Parameter | θ.1 < 1}) ⊕ J)
      (ha : (a, x) ∈ region (H ∩ {θ : Parameter | θ.1 < 1}) V) :
      height w h a x ≤ log (objective q) := by
    rcases a with θ | j
    · obtain ⟨r, hr, hp, he⟩ := exists_candidate w x θ.property.1 (hs _ θ.property.1) ha
      exact he.symm.trans_le (log_le_log hp (hq.2 hr))
    · obtain ⟨r, hr, hp, he⟩ := hf j x ha
      exact he.symm.trans_le (log_le_log hp (hq.2 hr))
  have interior {q} (hq : IsFit H (AE5Lomax.expanded w x) q) (hl : q.1.1 < 1) (i) :
      q.2 i ∈ Ioo (0 : ℝ) 1 :=
    interior_of_pos (q := (q.1.2.1, q.2)) hl (hs _ hq.1.1) hq.1.2 (fit_pos w x h₀' hq) i
  have supp {q} (hq : IsFit H (AE5Lomax.expanded w x) q) (hl : q.1.1 < 1) :
      ∀ i, Supp q.1 (x i) :=
    expanded_forall hw fun j ↦
      ⟨q.2 j, interior hq hl j, ((graph_iff (hs _ hq.1.1)).mp hq.1.2 j).2.2⟩
  have win {q} (hq : IsFit H (AE5Lomax.expanded w x) q) (hl : q.1.1 < 1) :
      UniqueAE.Winner (region (H ∩ {θ : Parameter | θ.1 < 1}) V) (height w h) x
        (Sum.inl ⟨q.1, hq.1.1, hl⟩) := by
    refine ⟨supp hq hl, fun a ha ↦ (bound hq a ha).trans_eq ?_⟩
    exact (log_interior w x (hs _ hq.1.1) hq.1.2 (interior hq hl)).2
  intro q hq hl
  refine ⟨supp hq hl, fun r hr' hl' ↦ ?_, fun r hr' j hj he i ↦ ?_⟩
  · have hd := hx _ _ (win hq hl) (win hr' hl')
    have he : q.1 = r.1 := by
      refine hsep _ (hr hq.1.1) _ (hr hr'.1.1) hl hl' (hs _ hq.1.1) (hs _ hr'.1.1)
        (supp hq hl) (supp hr' hl') fun i ↦ ?_
      have := congrArg (fun g : (Fin n → ℝ) →L[ℝ] ℝ ↦ g (Pi.single i 1)) hd
      change interiorDeriv w q.1 x (Pi.single i 1) = interiorDeriv w r.1 x (Pi.single i 1) at this
      rw [interiorDeriv_single, interiorDeriv_single] at this
      exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') this
    refine Prod.ext he (funext fun i ↦ quantile_injOn q.1.1 (interior hq hl i) ?_ ?_)
    · exact interior hr' hl' i
    · rw [((graph_iff (hs _ hq.1.1)).mp hq.1.2 i).2.2, he]
      exact (((graph_iff (hs _ hr'.1.1)).mp hr'.1.2 i).2.2).symm
  · have hw' : UniqueAE.Winner (region (H ∩ {θ : Parameter | θ.1 < 1}) V) (height w h) x
        (Sum.inr j) := ⟨hj, fun a ha ↦ (bound hr' a ha).trans_eq he⟩
    have := congrArg (fun g : (Fin n → ℝ) →L[ℝ] ℝ ↦ g (Pi.single i 1)) (hx _ _ (win hq hl) hw')
    change interiorDeriv w q.1 x (Pi.single i 1) = G j x (Pi.single i 1) at this
    rwa [interiorDeriv_single] at this

private theorem uniform_iff {N : ℕ} {y : Fin N → ℝ} {m s : ℝ} (hs : 0 < s) :
    (∃ p : Fin N → ℝ, (m, p) ∈ graph y 1 s) ↔ ∀ i, |y i - m| ≤ s := by
  have hq (p : ℝ) : quantileExtended 1 p = 2 * p - 1 := by
    simp [quantileExtended, LocScaleTukeyLambda.quantile]; ring
  constructor
  · rintro ⟨p, hp⟩ i
    obtain ⟨hb, -, he⟩ := (graph_iff hs).mp hp i
    rw [hq, eq_div_iff hs.ne'] at he
    rw [abs_le]
    constructor <;> nlinarith [hb.1, hb.2]
  · intro h
    refine ⟨fun i ↦ ((y i - m) / s + 1) / 2, (graph_iff hs).mpr fun i ↦ ?_⟩
    have h₁ : -1 ≤ (y i - m) / s := by
      rw [le_div_iff₀ hs]; linarith [(abs_le.mp (h i)).1]
    have h₂ : (y i - m) / s ≤ 1 := by
      rw [div_le_iff₀ hs]; linarith [(abs_le.mp (h i)).2]
    exact ⟨⟨by linarith, by linarith⟩, fun h ↦ by norm_num at h, by rw [hq]; ring⟩

private theorem uniform_objective {N : ℕ} {q : Parameter × (Fin N → ℝ)} (hl : q.1.1 = 1)
    (hs : 0 < q.1.2.2) : 0 < objective q ∧ log (objective q) = -(N * log (2 * q.1.2.2)) := by
  have he : objective q = ((2 * q.1.2.2)⁻¹) ^ N := by
    simp [objective, graphLikelihood, weight, hl, div_eq_mul_inv, mul_comm]
  rw [he, log_pow, log_inv]
  exact ⟨by positivity, by ring⟩

private theorem uniform_ext {N : ℕ} {H : Set Parameter} {y : Fin N → ℝ}
    {q r : Parameter × (Fin N → ℝ)} (hq : q ∈ fitDomain H y) (hr : r ∈ fitDomain H y)
    (hl : q.1.1 = 1) (hs : 0 < q.1.2.2) (he : q.1 = r.1) : q = r := by
  refine Prod.ext he (funext fun i ↦ ?_)
  have h₁ := ((graph_iff hs).mp hq.2 i).2.2
  have h₂ := ((graph_iff (he ▸ hs)).mp hr.2 i).2.2
  rw [← he] at h₂
  have h := h₁.trans h₂.symm
  simp only [hl, quantileExtended, LocScaleTukeyLambda.quantile, one_ne_zero, ite_false,
    rpow_one, div_one] at h
  linarith

/-- A nontrivial affine hyperplane is null. -/
private theorem ae_ne_hyperplane {n : ℕ} (L : (Fin n → ℝ) →L[ℝ] ℝ) {v : Fin n → ℝ} (hv : L v ≠ 0)
    (c : ℝ) : ∀ᵐ x : Fin n → ℝ ∂volume, L x ≠ c := by
  let S : AffineSubspace ℝ (Fin n → ℝ) :=
    { carrier := {x | L x = c}
      smul_vsub_vadd_mem' := by
        intro a p₁ p₂ p₃ h₁ h₂ h₃
        simp only [mem_ofPred_eq] at h₁ h₂ h₃ ⊢
        simp [h₁, h₂, h₃] }
  have hS : S ≠ ⊤ := by
    intro h
    have hm (z : Fin n → ℝ) : L z = c := (h ▸ AffineSubspace.mem_top ℝ _ z : z ∈ S)
    exact hv (by have h₁ := hm v; have h₂ := hm 0; rw [map_zero] at h₂; rw [h₁, ← h₂])
  have := Measure.addHaar_affineSubspace volume S hS
  exact measure_eq_zero_iff_ae_notMem.mp this

private theorem ae_injective (n : ℕ) : ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x := by
  have h (i j : Fin n) : ∀ᵐ x : Fin n → ℝ ∂volume, i ≠ j → x i ≠ x j := by
    by_cases hij : i = j
    · exact ae_of_all _ fun _ h ↦ (h hij).elim
    · filter_upwards [ae_ne_hyperplane (ContinuousLinearMap.proj (R := ℝ)
        (φ := fun _ : Fin n ↦ ℝ) i - ContinuousLinearMap.proj j) (v := Pi.single i 1)
        (by simp [Ne.symm hij]) 0] with x hx _ he
      exact hx (sub_eq_zero.mpr he)
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (h i)] with x hx i j he
  by_contra hij
  exact hx i j hij he

private theorem isOpen_forall_lt {n : ℕ} (P : Fin n → Prop) {f g : Fin n → (Fin n → ℝ) → ℝ}
    (hf : ∀ k, Continuous (f k)) (hg : ∀ k, Continuous (g k)) :
    IsOpen {z | ∀ k, P k → f k z < g k z} := by
  simp only [ofPred_forall]
  exact isOpen_iInter_of_finite fun k ↦ isOpen_iInter_of_finite fun _ ↦ isOpen_lt (hf k) (hg k)

/-- All three parameters free on the fitted shape interval, as in `TL3AllFree.FittedAttains`. -/
def allFree : Set Parameter := {θ | θ.1 ∈ Icc (-1 : ℝ) 1 ∧ 0 < θ.2.2}

/-- Location held at `m`, every shape up to one, as in `TL3HeldMu.held_mu_criterion`. -/
def heldLocation (m : ℝ) : Set Parameter := {θ | θ.1 ≤ 1 ∧ θ.2.1 = m ∧ 0 < θ.2.2}

/-- Scale held at `s` on the fitted shape interval, as in `TLHeldScale.fittedGraph`. -/
def heldScale (s : ℝ) : Set Parameter := {θ | θ.1 ∈ Icc (-1 : ℝ) 1 ∧ θ.2.2 = s}

private def spanChart {n : ℕ} (ij : Fin n × Fin n) : Set (Fin n → ℝ) :=
  {x | ∀ k, k ≠ ij.1 → x ij.1 < x k} ∩ {x | ∀ k, k ≠ ij.2 → x k < x ij.2}

private theorem spanChart_pos {n : ℕ} (hn : 2 ≤ n) {ij : Fin n × Fin n} {x : Fin n → ℝ}
    (hx : x ∈ spanChart ij) : 0 < x ij.2 - x ij.1 := by
  have _ : Nontrivial (Fin n) := Fin.nontrivial_iff_two_le.mpr hn
  by_cases h : ij.2 = ij.1
  · obtain ⟨k, hk⟩ := exists_ne ij.1
    have h₁ := hx.1 k hk
    have h₂ := hx.2 k (h ▸ hk)
    rw [h] at h₂
    linarith
  · exact sub_pos.mpr (hx.1 _ h)

/-- With shape, location and scale free on the fitted domain, any two global
maximizers coincide for almost every sample with at least seven levels and any
fixed positive counts. -/
theorem all_free_ae_unique {n : ℕ} (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ q r, IsFit allFree (AE5Lomax.expanded w x) q →
      IsFit allFree (AE5Lomax.expanded w x) r → q = r := by
  let N : ℝ := (Fintype.card (Σ i, Fin (w i)) : ℕ)
  let Φ (r : Fin 3 → ℝ) : Parameter := (r 0, r 1, r 2)
  have hproj (i : Fin 3) (r : Fin 3 → ℝ) : AnalyticAt ℝ (fun r : Fin 3 → ℝ ↦ r i) r :=
    (ContinuousLinearMap.proj i : (Fin 3 → ℝ) →L[ℝ] ℝ).analyticAt r
  have hA : IsLocallyClosed (allFree ∩ {θ | θ.1 < 1}) := by
    have h₁ : IsClosed {θ : Parameter | θ.1 ∈ Icc (-1 : ℝ) 1} :=
      isClosed_Icc.preimage continuous_fst
    have h₂ : IsOpen {θ : Parameter | 0 < θ.2.2} := isOpen_lt (by fun_prop) (by fun_prop)
    have h₃ : IsOpen {θ : Parameter | θ.1 < 1} := isOpen_lt (by fun_prop) (by fun_prop)
    exact (h₁.isLocallyClosed.inter h₂.isLocallyClosed).inter h₃.isLocallyClosed
  have hcore := core (J := Fin n × Fin n) (d := 3) (by omega) w hw (H := allFree)
    (fun _ h ↦ h.2) hA (Φ := Φ) (fun r ↦ (hproj 0 r).prod ((hproj 1 r).prod (hproj 2 r)))
    (fun θ _ ↦ ⟨![θ.1, θ.2.1, θ.2.2], rfl⟩)
    ⟨(0, 0, 1), ⟨by norm_num, one_pos⟩, rfl⟩ (V := spanChart)
    (fun ij ↦ (isOpen_forall_lt _ (fun _ ↦ continuous_apply _) continuous_apply).inter
      (isOpen_forall_lt _ continuous_apply (fun _ ↦ continuous_apply _)))
    (h := fun ij x ↦ -(N * log (x ij.2 - x ij.1)))
    (G := fun ij x ↦ (-(N * (x ij.2 - x ij.1)⁻¹)) •
      ((ContinuousLinearMap.proj ij.2 : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj ij.1))
    (fun ij x hx ↦ by
      have h : x ij.2 - x ij.1 ≠ 0 := (spanChart_pos (by omega) hx).ne'
      have hc : ContinuousAt (fun x : Fin n → ℝ ↦ x ij.2 - x ij.1) x := by fun_prop
      exact (((continuousAt_const.mul (hc.inv₀ h)).neg).smul continuousAt_const).continuousWithinAt)
    (fun ij x hx ↦ by
      have h : x ij.2 - x ij.1 ≠ 0 := (spanChart_pos (by omega) hx).ne'
      have hd : HasFDerivAt (fun x : Fin n → ℝ ↦ x ij.2 - x ij.1)
          ((ContinuousLinearMap.proj ij.2 : (Fin n → ℝ) →L[ℝ] ℝ) -
            ContinuousLinearMap.proj ij.1) x :=
        ((ContinuousLinearMap.proj ij.2 : (Fin n → ℝ) →L[ℝ] ℝ) -
          ContinuousLinearMap.proj ij.1).hasFDerivAt
      exact HasDerivAt.comp_hasFDerivAt (h₂ := fun t ↦ -(N * log t))
        (f := fun x : Fin n → ℝ ↦ x ij.2 - x ij.1) x
        ((hasDerivAt_log h).const_mul N).neg hd)
    (fun ij x hx ↦ by
      have hp := spanChart_pos (by omega) hx
      have hcompat : ∀ k, |AE5Lomax.expanded w x k - (x ij.1 + x ij.2) / 2| ≤
          (x ij.2 - x ij.1) / 2 := by
        intro k
        change |x _ - _| ≤ _
        generalize ((Fintype.equivFin (Σ i, Fin (w i))).symm k).1 = a
        have h₁ : x ij.1 ≤ x a := by
          rcases eq_or_ne a ij.1 with h | h
          · rw [h]
          · exact (hx.1 a h).le
        have h₂ : x a ≤ x ij.2 := by
          rcases eq_or_ne a ij.2 with h | h
          · rw [h]
          · exact (hx.2 a h).le
        rw [abs_le]
        constructor <;> linarith
      obtain ⟨p, hg⟩ := (uniform_iff (half_pos hp)).mpr hcompat
      refine ⟨((1, (x ij.1 + x ij.2) / 2, (x ij.2 - x ij.1) / 2), p),
        ⟨⟨by norm_num, half_pos hp⟩, hg⟩, ?_⟩
      have h := uniform_objective (q := ((1, (x ij.1 + x ij.2) / 2, (x ij.2 - x ij.1) / 2), p))
        rfl (half_pos hp)
      exact ⟨h.1, h.2.trans (by rw [mul_div_cancel₀ _ two_ne_zero])⟩)
  filter_upwards [hcore, ae_injective n] with x hx hinj
  have _ : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
  obtain ⟨i, hi⟩ := Finite.exists_min x
  obtain ⟨j, hj⟩ := Finite.exists_max x
  have hmem : x ∈ spanChart (i, j) :=
    ⟨fun k hk ↦ lt_of_le_of_ne (hi k) (hinj.ne hk.symm),
      fun k hk ↦ lt_of_le_of_ne (hj k) (hinj.ne hk)⟩
  have hij : x i < x j := sub_pos.mp (spanChart_pos (by omega) hmem)
  obtain ⟨i', hi'⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
  obtain ⟨j', hj'⟩ := (AE6Counts.exists_expanded_iff hw x (· = x j)).mpr ⟨j, rfl⟩
  have tight {q} (hq : IsFit allFree (AE5Lomax.expanded w x) q) (hl : q.1.1 = 1) :
      q.1.2.1 = (x i + x j) / 2 ∧ q.1.2.2 = (x j - x i) / 2 := by
    have h := all_free_uniform_tight (x := AE5Lomax.expanded w x) i' j'
      (fun k ↦ hi'.trans_le (hi _)) (fun k ↦ (hj _).trans_eq hj'.symm)
      (by rw [hi', hj']; exact hij) hq.1.1.2 (hl ▸ hq.1.2)
      (fun l t a p hl' ht hg ↦ by
        have := hq.2 (show ((l, a, t), p) ∈ fitDomain allFree _ from ⟨⟨hl', ht⟩, hg⟩)
        change graphLikelihood l t (a, p) ≤ objective q at this
        rwa [objective, hl] at this)
    rwa [hi', hj'] at h
  have mixed {q r} (hq : IsFit allFree (AE5Lomax.expanded w x) q)
      (hr : IsFit allFree (AE5Lomax.expanded w x) r) (hl : q.1.1 < 1) (hl' : r.1.1 = 1) :
      False := by
    obtain ⟨hs, -, hd⟩ := hx q hq hl
    have hd := hd r hr (i, j) hmem (by
      rw [(uniform_objective hl' hr.1.1.2).2, (tight hr hl').2, mul_div_cancel₀ _ two_ne_zero])
    have hz (k : Fin n) (h₁ : k ≠ i) (h₂ : k ≠ j) : x k = q.1.2.1 := by
      have h := hd k
      simp only [smul_apply, sub_apply, ContinuousLinearMap.proj_apply,
        Pi.single_eq_of_ne h₁.symm, Pi.single_eq_of_ne h₂.symm, sub_zero, smul_zero] at h
      exact score_zero hl hq.1.1.2 (hs k)
        ((mul_eq_zero.mp h).resolve_left (by exact_mod_cast (hw k).ne'))
    have hcard : 1 < (Finset.univ \ {i, j} : Finset (Fin n)).card := by
      have h₁ := Finset.le_card_sdiff ({i, j} : Finset (Fin n)) Finset.univ
      have h₂ := Finset.card_le_two (a := i) (b := j)
      rw [Finset.card_univ, Fintype.card_fin] at h₁
      omega
    obtain ⟨a, ha, b, hb, hab⟩ := Finset.one_lt_card.mp hcard
    simp only [Finset.mem_sdiff, Finset.mem_univ, true_and, Finset.mem_insert,
      Finset.mem_singleton, not_or] at ha hb
    exact hab (hinj ((hz a ha.1 ha.2).trans (hz b hb.1 hb.2).symm))
  intro q r hq hr
  rcases (show q.1.1 ≤ 1 from hq.1.1.1.2).eq_or_lt with h | h <;>
    rcases (show r.1.1 ≤ 1 from hr.1.1.1.2).eq_or_lt with h' | h'
  · have t₁ := tight hq h
    have t₂ := tight hr h'
    exact uniform_ext hq.1 hr.1 h hq.1.1.2 (Prod.ext (h.trans h'.symm)
      (Prod.ext (t₁.1.trans t₂.1.symm) (t₁.2.trans t₂.2.symm)))
  · exact (mixed hr hq h' h).elim
  · exact (mixed hq hr h h').elim
  · exact (hx q hq h).2.1 r hr h'

/-- Almost surely at seven levels, the attainment predicate of
`TL3AllFree.all_free_criterion` is the same as a unique global maximizer. -/
theorem all_free_ae_attains_iff_existsUnique {n : ℕ} (hn : 7 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, TL3AllFree.FittedAttains (AE5Lomax.expanded w x) ↔
      ∃! q, IsFit allFree (AE5Lomax.expanded w x) q := by
  filter_upwards [all_free_ae_unique hn w hw] with x hx
  constructor
  · rintro ⟨l, hl, s, hs, m, p, hg, -, hm⟩
    have hfit : IsFit allFree (AE5Lomax.expanded w x) ((l, m, s), p) :=
      ⟨⟨⟨hl, hs⟩, hg⟩, fun r hr ↦ hm r.1.1 hr.1.1 r.1.2.2 hr.1.2 r.1.2.1 r.2 hr.2⟩
    exact ⟨_, hfit, fun r hr ↦ hx r _ hr hfit⟩
  · rintro ⟨q, hq, -⟩
    exact ⟨q.1.1, hq.1.1.1, q.1.2.2, hq.1.1.2, q.1.2.1, q.2, hq.1.2,
      fit_pos w x (H := allFree) ⟨(0, 0, 1), ⟨by norm_num, one_pos⟩, rfl, one_pos⟩ hq,
      fun a ha t ht u v hv ↦
        hq.2 (show ((a, u, t), v) ∈ fitDomain allFree _ from ⟨⟨ha, ht⟩, hv⟩)⟩

private def radiusChart {n : ℕ} (m : ℝ) (i : Fin n) : Set (Fin n → ℝ) :=
  {x | ∀ k, k ≠ i → |x k - m| < |x i - m|}

private theorem radiusChart_ne {n : ℕ} (hn : 2 ≤ n) {m : ℝ} {i : Fin n} {x : Fin n → ℝ}
    (hx : x ∈ radiusChart m i) : x i - m ≠ 0 := by
  have _ : Nontrivial (Fin n) := Fin.nontrivial_iff_two_le.mpr hn
  obtain ⟨k, hk⟩ := exists_ne i
  exact abs_pos.mp ((abs_nonneg _).trans_lt (hx k hk))

/-- With location held and every shape up to one allowed, any two global
maximizers coincide for almost every sample with at least five levels and any
fixed positive counts. -/
theorem held_location_ae_unique {n : ℕ} (hn : 5 ≤ n) (m : ℝ) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ q r, IsFit (heldLocation m) (AE5Lomax.expanded w x) q →
      IsFit (heldLocation m) (AE5Lomax.expanded w x) r → q = r := by
  let N : ℝ := (Fintype.card (Σ i, Fin (w i)) : ℕ)
  let Φ (r : Fin 2 → ℝ) : Parameter := (r 0, m, r 1)
  have hproj (i : Fin 2) (r : Fin 2 → ℝ) : AnalyticAt ℝ (fun r : Fin 2 → ℝ ↦ r i) r :=
    (ContinuousLinearMap.proj i : (Fin 2 → ℝ) →L[ℝ] ℝ).analyticAt r
  have hA : IsLocallyClosed (heldLocation m ∩ {θ | θ.1 < 1}) := by
    have h₁ : IsClosed {θ : Parameter | θ.1 ≤ 1} := isClosed_le (by fun_prop) (by fun_prop)
    have h₂ : IsClosed {θ : Parameter | θ.2.1 = m} := isClosed_eq (by fun_prop) (by fun_prop)
    have h₃ : IsOpen {θ : Parameter | 0 < θ.2.2} := isOpen_lt (by fun_prop) (by fun_prop)
    have h₄ : IsOpen {θ : Parameter | θ.1 < 1} := isOpen_lt (by fun_prop) (by fun_prop)
    exact (h₁.isLocallyClosed.inter (h₂.isLocallyClosed.inter h₃.isLocallyClosed)).inter
      h₄.isLocallyClosed
  have hlog (N : ℝ) {t : ℝ} (ht : 0 < |t|) : N * log (2 * |t|) = N * (log 2 + log t) := by
    rw [log_mul two_ne_zero ht.ne', log_abs]
  have hcore := core (J := Fin n) (d := 2) (by omega) w hw (H := heldLocation m)
    (fun _ h ↦ h.2.2) hA (Φ := Φ) (fun r ↦ (hproj 0 r).prod (analyticAt_const.prod (hproj 1 r)))
    (fun θ h ↦ ⟨![θ.1, θ.2.2], Prod.ext rfl (Prod.ext h.2.1.symm rfl)⟩)
    ⟨(0, m, 1), ⟨zero_le_one, rfl, one_pos⟩, rfl⟩ (V := radiusChart m)
    (fun i ↦ isOpen_forall_lt _ (fun _ ↦ by fun_prop) (fun _ ↦ by fun_prop))
    (h := fun i x ↦ -(N * (log 2 + log (x i - m))))
    (G := fun i x ↦ (-(N * (x i - m)⁻¹)) •
      (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ))
    (fun i x hx ↦ by
      have h := radiusChart_ne (by omega) hx
      have hc : ContinuousAt (fun x : Fin n → ℝ ↦ x i - m) x :=
        (continuous_apply i).continuousAt.sub continuousAt_const
      exact (((continuousAt_const.mul (hc.inv₀ h)).neg).smul continuousAt_const).continuousWithinAt)
    (fun i x hx ↦ by
      have h := radiusChart_ne (by omega) hx
      have hd : HasFDerivAt (fun x : Fin n → ℝ ↦ x i - m)
          (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) x :=
        (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt.sub_const m
      exact HasDerivAt.comp_hasFDerivAt (h₂ := fun t ↦ -(N * (log 2 + log t)))
        (f := fun x : Fin n → ℝ ↦ x i - m) x
        (((hasDerivAt_log h).const_add (log 2)).const_mul N).neg hd)
    (fun i x hx ↦ by
      have hp := abs_pos.mpr (radiusChart_ne (by omega) hx)
      have hcompat : ∀ k, |AE5Lomax.expanded w x k - m| ≤ |x i - m| := by
        intro k
        change |x _ - _| ≤ _
        generalize ((Fintype.equivFin (Σ i, Fin (w i))).symm k).1 = a
        rcases eq_or_ne a i with h | h
        · rw [h]
        · exact (hx a h).le
      obtain ⟨p, hg⟩ := (uniform_iff hp).mpr hcompat
      refine ⟨((1, m, |x i - m|), p), ⟨⟨le_rfl, rfl, hp⟩, hg⟩, ?_⟩
      have h := uniform_objective (q := ((1, m, |x i - m|), p)) rfl hp
      exact ⟨h.1, h.2.trans (congrArg Neg.neg (hlog _ hp))⟩)
  have hreflect : ∀ᵐ x : Fin n → ℝ ∂volume, ∀ i j : Fin n, i ≠ j → |x i - m| ≠ |x j - m| := by
    refine ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ ?_
    by_cases hij : i = j
    · exact ae_of_all _ fun _ h ↦ (h hij).elim
    · filter_upwards [ae_injective n, ae_ne_hyperplane (ContinuousLinearMap.proj (R := ℝ)
        (φ := fun _ : Fin n ↦ ℝ) i + ContinuousLinearMap.proj j) (v := Pi.single i 1)
        (by simp [Ne.symm hij]) (2 * m)] with x hx hx' _ he
      rcases abs_eq_abs.mp he with h | h
      · exact hij (hx (by linarith))
      · exact hx' (show x i + x j = 2 * m by linarith)
  filter_upwards [hcore, ae_injective n, hreflect] with x hx hinj hne
  have _ : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
  obtain ⟨i, hi⟩ := Finite.exists_max fun k ↦ |x k - m|
  have hmem : x ∈ radiusChart m i := fun k hk ↦ lt_of_le_of_ne (hi k) (hne k i hk)
  have hp : 0 < |x i - m| := abs_pos.mpr (radiusChart_ne (by omega) hmem)
  obtain ⟨i', hi'⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
  have tight {q} (hq : IsFit (heldLocation m) (AE5Lomax.expanded w x) q) (hl : q.1.1 = 1) :
      q.1.2.2 = |x i - m| := by
    have h := held_location_uniform_tight (x := AE5Lomax.expanded w x) (m := m) i'
      (fun k ↦ by rw [hi']; exact hi _) (by rw [hi']; exact hp) hq.1.1.2.2
      (hl ▸ hq.1.1.2.1 ▸ hq.1.2)
      (fun l t p hl' ht hg ↦ by
        have := hq.2 (show ((l, m, t), p) ∈ fitDomain (heldLocation m) _ from
          ⟨⟨hl', rfl, ht⟩, hg⟩)
        change graphLikelihood l t (m, p) ≤ objective q at this
        rwa [objective, hl, hq.1.1.2.1] at this)
    rwa [hi'] at h
  have mixed {q r} (hq : IsFit (heldLocation m) (AE5Lomax.expanded w x) q)
      (hr : IsFit (heldLocation m) (AE5Lomax.expanded w x) r) (hl : q.1.1 < 1)
      (hl' : r.1.1 = 1) : False := by
    obtain ⟨hs, -, hd⟩ := hx q hq hl
    have hd := hd r hr i hmem (by
      rw [(uniform_objective hl' hr.1.1.2.2).2, tight hr hl', hlog _ hp])
    have hz (k : Fin n) (h₁ : k ≠ i) : x k = q.1.2.1 := by
      have h := hd k
      simp only [smul_apply, ContinuousLinearMap.proj_apply,
        Pi.single_eq_of_ne h₁.symm, smul_zero] at h
      exact score_zero hl hq.1.1.2.2 (hs k)
        ((mul_eq_zero.mp h).resolve_left (by exact_mod_cast (hw k).ne'))
    have hcard : 1 < (Finset.univ.erase i : Finset (Fin n)).card := by
      rw [Finset.card_erase_of_mem (Finset.mem_univ i), Finset.card_univ, Fintype.card_fin]
      omega
    obtain ⟨a, ha, b, hb, hab⟩ := Finset.one_lt_card.mp hcard
    exact hab (hinj ((hz a (Finset.ne_of_mem_erase ha)).trans
      (hz b (Finset.ne_of_mem_erase hb)).symm))
  intro q r hq hr
  rcases (show q.1.1 ≤ 1 from hq.1.1.1).eq_or_lt with h | h <;>
    rcases (show r.1.1 ≤ 1 from hr.1.1.1).eq_or_lt with h' | h'
  · exact uniform_ext hq.1 hr.1 h hq.1.1.2.2 (Prod.ext (h.trans h'.symm)
      (Prod.ext (hq.1.1.2.1.trans hr.1.1.2.1.symm) ((tight hq h).trans (tight hr h').symm)))
  · exact (mixed hr hq h' h).elim
  · exact (mixed hq hr h h').elim
  · exact (hx q hq h).2.1 r hr h'

/-- For every sample, the attainment statement of `TL3HeldMu.held_mu_criterion`
is existence of a global maximizer in the sense of `IsFit`. -/
theorem held_location_attained_iff {n : ℕ} (hn : 0 < n) (m : ℝ) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) :
    (∃ q, IsFit (heldLocation m) (AE5Lomax.expanded w x) q) ↔ ∀ i, x i ≠ m := by
  rw [show (∀ i, x i ≠ m) ↔ ∀ j, AE5Lomax.expanded w x j ≠ m from
    ⟨fun h j ↦ h _, fun h ↦ expanded_forall (P := (· ≠ m)) hw h⟩,
    ← TL3HeldMu.held_mu_criterion _ m (AE6Counts.expanded_card_pos hw hn)]
  constructor
  · rintro ⟨⟨⟨l, m', s⟩, p⟩, hq⟩
    obtain rfl : m' = m := hq.1.1.2.1
    exact ⟨l, hq.1.1.1, s, hq.1.1.2.2, p, hq.1.2,
      fit_pos w x (H := heldLocation m')
        ⟨(0, m', 1), ⟨zero_le_one, rfl, one_pos⟩, rfl, one_pos⟩ hq,
      fun a ha t ht v hv ↦ hq.2 (show ((a, m', t), v) ∈ fitDomain (heldLocation m') _ from
        ⟨⟨ha, rfl, ht⟩, hv⟩)⟩
  · rintro ⟨l, hl, s, hs, p, hg, -, hm⟩
    refine ⟨((l, m, s), p), ⟨⟨hl, rfl, hs⟩, hg⟩, ?_⟩
    rintro ⟨⟨a, u, t⟩, v⟩ ⟨⟨ha, hu, ht⟩, hv⟩
    obtain rfl : u = m := hu
    exact hm a ha t ht v hv

/-- With location held, almost every sample with at least five levels has
exactly one global maximizer. -/
theorem held_location_ae_existsUnique {n : ℕ} (hn : 5 ≤ n) (m : ℝ) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∃! q, IsFit (heldLocation m) (AE5Lomax.expanded w x) q := by
  have hne : ∀ᵐ x : Fin n → ℝ ∂volume, ∀ i, x i ≠ m := ae_all_iff.mpr fun i ↦
    ae_ne_hyperplane (ContinuousLinearMap.proj i) (v := Pi.single i 1) (by simp) m
  filter_upwards [held_location_ae_unique hn m w hw, hne] with x hx hm
  obtain ⟨q, hq⟩ := (held_location_attained_iff (by omega) m w hw x).mpr hm
  exact ⟨q, hq, fun r hr ↦ hx r q hr hq⟩

/-- With scale held, any two global maximizers coincide for almost every sample
with at least five levels at which no uniform fits. -/
theorem held_scale_ae_unique {n : ℕ} (hn : 5 ≤ n) {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (¬ ∃ m : ℝ, ∀ i, |x i - m| ≤ s) →
      ∀ q ∈ fittedGraph (AE5Lomax.expanded w x) s, ∀ r ∈ fittedGraph (AE5Lomax.expanded w x) s,
        IsMaxOn (fittedLikelihood s) (fittedGraph (AE5Lomax.expanded w x) s) q →
        IsMaxOn (fittedLikelihood s) (fittedGraph (AE5Lomax.expanded w x) s) r → q = r := by
  let Φ (r : Fin 2 → ℝ) : Parameter := (r 0, r 1, s)
  have hproj (i : Fin 2) (r : Fin 2 → ℝ) : AnalyticAt ℝ (fun r : Fin 2 → ℝ ↦ r i) r :=
    (ContinuousLinearMap.proj i : (Fin 2 → ℝ) →L[ℝ] ℝ).analyticAt r
  have hA : IsLocallyClosed (heldScale s ∩ {θ | θ.1 < 1}) := by
    have h₁ : IsClosed {θ : Parameter | θ.1 ∈ Icc (-1 : ℝ) 1} :=
      isClosed_Icc.preimage continuous_fst
    have h₂ : IsClosed {θ : Parameter | θ.2.2 = s} := isClosed_eq (by fun_prop) (by fun_prop)
    have h₃ : IsOpen {θ : Parameter | θ.1 < 1} := isOpen_lt (by fun_prop) (by fun_prop)
    exact (h₁.inter h₂).isLocallyClosed.inter h₃.isLocallyClosed
  have hcore := core (J := Fin 0) (d := 2) (by omega) w hw (H := heldScale s)
    (fun _ h ↦ h.2.symm ▸ hs) hA (Φ := Φ)
    (fun r ↦ (hproj 0 r).prod ((hproj 1 r).prod analyticAt_const))
    (fun θ h ↦ ⟨![θ.1, θ.2.1], Prod.ext rfl (Prod.ext rfl h.2.symm)⟩)
    ⟨(0, 0, s), ⟨by norm_num, rfl⟩, rfl⟩ (V := fun _ ↦ ∅) (h := fun _ _ ↦ 0) (G := fun _ _ ↦ 0)
    (fun j ↦ j.elim0) (fun j ↦ j.elim0) (fun j ↦ j.elim0) (fun j ↦ j.elim0)
  filter_upwards [hcore] with x hx hwide q hq r hr hqm hrm
  have hsub := (held_scale_nonuniform (AE6Counts.expanded_card_pos hw (by omega))
    (AE5Lomax.expanded w x) hs (fun ⟨m, hm⟩ ↦ hwide
        ⟨m, expanded_forall (P := fun t ↦ |t - m| ≤ s) hw hm⟩)).2
  have fit {q : ℝ × ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)}
      (hq : q ∈ fittedGraph (AE5Lomax.expanded w x) s)
      (hm : IsMaxOn (fittedLikelihood s) (fittedGraph (AE5Lomax.expanded w x) s) q) :
      IsFit (heldScale s) (AE5Lomax.expanded w x) ((q.1, q.2.1, s), q.2.2) := by
    refine ⟨⟨⟨hq.1, rfl⟩, hq.2⟩, ?_⟩
    rintro ⟨⟨a, u, t⟩, v⟩ ⟨⟨ha, ht⟩, hv⟩
    obtain rfl : t = s := ht
    exact hm (show (a, u, v) ∈ fittedGraph (AE5Lomax.expanded w x) t from ⟨ha, hv⟩)
  have h := (hx _ (fit hq hqm) (hsub q hq hqm).1).2.1 _ (fit hr hrm) (hsub r hr hrm).1
  exact Prod.ext (congrArg (fun z ↦ z.1.1) h)
    (Prod.ext (congrArg (fun z ↦ z.1.2.1) h) (congrArg (fun z ↦ z.2) h))

/-- With scale held, the complete solution for almost every sample with at least
five levels. If a uniform fits, the maximizers are exactly the feasible uniforms.
Otherwise there is exactly one, of shape below one. -/
theorem held_scale_ae_solution {n : ℕ} (hn : 5 ≤ n) {s : ℝ} (hs : 0 < s) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, let y := AE5Lomax.expanded w x
      ((∃ m : ℝ, ∀ i, |x i - m| ≤ s) → ∀ l m : ℝ,
        (∃ p, (l, m, p) ∈ fittedGraph y s ∧
          IsMaxOn (fittedLikelihood s) (fittedGraph y s) (l, m, p)) ↔
        l = 1 ∧ ∀ i, |x i - m| ≤ s) ∧
      ((¬ ∃ m : ℝ, ∀ i, |x i - m| ≤ s) →
        ∃! q, q.1 < 1 ∧ q ∈ fittedGraph y s ∧
          IsMaxOn (fittedLikelihood s) (fittedGraph y s) q) := by
  have hN := AE6Counts.expanded_card_pos hw (show 0 < n by omega)
  filter_upwards [held_scale_ae_unique hn hs w hw] with x hx
  refine ⟨fun ⟨a, ha⟩ l m ↦ ?_, fun hwide ↦ ?_⟩
  · rw [held_scale_uniform hN (AE5Lomax.expanded w x) hs ⟨a, fun j ↦ ha _⟩ l m]
    exact and_congr_right fun _ ↦ ⟨fun h ↦ expanded_forall (P := fun t ↦ |t - m| ≤ s) hw h,
      fun h j ↦ h _⟩
  · obtain ⟨⟨q, hq, -, hm⟩, hsub⟩ := held_scale_nonuniform hN (AE5Lomax.expanded w x) hs
      (fun ⟨m, hm⟩ ↦ hwide ⟨m, expanded_forall (P := fun t ↦ |t - m| ≤ s) hw hm⟩)
    exact ⟨q, ⟨(hsub q hq hm).1, hq, hm⟩, fun r hr ↦ hx hwide r hr.2.1 q hq hr.2.2 hm⟩

end

end UnivariateML.AE17TukeyShape

end
