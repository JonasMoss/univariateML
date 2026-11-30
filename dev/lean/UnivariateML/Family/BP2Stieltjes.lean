module

public import Mathlib.Data.Set.Card
public import Mathlib.MeasureTheory.Integral.Bochner.Set
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

import Mathlib.MeasureTheory.Integral.IntegrableOn
import Mathlib.Topology.Order.Compact
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Distinct zeros of a Stieltjes transform

An a.e. sign certificate consists of real separators and a choice of overall
sign. Multiplication by the product of the corresponding linear factors
makes the density one-signed. For ordinary sign changes, the factors switch
sign at the boundaries between successive sign intervals. Repeated
separators are permitted in an upper bound.

Removing a separator and dividing by the denominator at one transform root
preserves the other roots for the modified density. When the mass is zero,
one can remove a separator without spending a root.
-/

@[expose] public section

open Set MeasureTheory Filter

namespace UnivariateML.BP2.Stieltjes

noncomputable section

def signProduct (s : List ℝ) (y : ℝ) : ℝ := (s.map (fun a ↦ y - a)).prod

def SignSeparated (f : ℝ → ℝ) (a b : ℝ) (s : List ℝ) : Prop :=
  ∃ ε : ℝ, ε ≠ 0 ∧
    ∀ᵐ y ∂volume.restrict (Icc a b), 0 ≤ ε * (signProduct s y * f y)

def transform (f : ℝ → ℝ) (a b c : ℝ) : ℝ :=
  ∫ y in Icc a b, f y / (c - y)

def zeros (f : ℝ → ℝ) (a b : ℝ) : Set ℝ :=
  {c ∈ Ioi b | transform f a b c = 0}

private theorem integrable_mul_continuous {a b : ℝ} {f q : ℝ → ℝ}
    (hf : IntegrableOn f (Icc a b)) (hq : ContinuousOn q (Icc a b)) :
    IntegrableOn (fun y ↦ q y * f y) (Icc a b) := by
  obtain ⟨C, hC⟩ := isCompact_Icc.bddAbove_image hq.norm
  exact hf.bdd_mul (hq.aestronglyMeasurable measurableSet_Icc)
    ((ae_restrict_mem measurableSet_Icc).mono fun y hy ↦ hC ⟨y, hy, rfl⟩)

private theorem integrable_div_sub {a b c : ℝ} {f : ℝ → ℝ}
    (hf : IntegrableOn f (Icc a b)) (hc : b < c) :
    IntegrableOn (fun y ↦ f y / (c - y)) (Icc a b) := by
  have h : ContinuousOn (fun y : ℝ ↦ (c - y)⁻¹) (Icc a b) :=
    (continuousOn_const.sub continuousOn_id).inv₀
      fun _ hy ↦ sub_ne_zero.mpr (hy.2.trans_lt hc).ne'
  simpa only [div_eq_mul_inv, mul_comm] using integrable_mul_continuous hf h

private theorem integral_ne_zero_of_sign_nil {a b : ℝ} {f : ℝ → ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b []) : (∫ y in Icc a b, f y) ≠ 0 := by
  obtain ⟨ε, hε, hs⟩ := hs
  have hsign : ∀ᵐ y ∂volume.restrict (Icc a b), 0 ≤ ε * f y := by
    simpa only [signProduct, List.map_nil, List.prod_nil, one_mul] using hs
  intro he
  have hz : (fun y ↦ ε * f y) =ᵐ[volume.restrict (Icc a b)] 0 :=
    (integral_eq_zero_iff_of_nonneg_ae hsign (hf.const_mul ε)).mp (by
      rw [integral_const_mul, he, mul_zero])
  apply h0
  exact hz.mono fun y hy ↦ (mul_eq_zero.mp hy).resolve_left hε

private theorem remove_separator {a b p : ℝ} {f q : ℝ → ℝ} {s : List ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b (p :: s)) (hq : ContinuousOn q (Icc a b))
    (hp : ∀ᵐ y ∂volume.restrict (Icc a b), 0 < q y) :
    let g := fun y ↦ (y - p) * q y * f y
    IntegrableOn g (Icc a b) ∧ (¬ g =ᵐ[volume.restrict (Icc a b)] 0) ∧
      SignSeparated g a b s := by
  dsimp only
  refine ⟨integrable_mul_continuous hf ((continuousOn_id.sub continuousOn_const).mul hq),
    ?_, ?_⟩
  · intro he
    apply h0
    filter_upwards [he, hp, (volume.restrict (Icc a b)).ae_ne p] with y hy hyq hyp
    exact (mul_eq_zero.mp hy).resolve_left
      (mul_ne_zero (sub_ne_zero.mpr hyp) hyq.ne')
  · obtain ⟨ε, hε, hs⟩ := hs
    refine ⟨ε, hε, ?_⟩
    filter_upwards [hs, hp] with y hy hyq
    simp only [signProduct, List.map_cons, List.prod_cons] at hy
    convert mul_nonneg hy hyq.le using 1
    simp only [signProduct]
    ring

private theorem zero_set_diff_subset {a b p c₀ : ℝ} {f : ℝ → ℝ}
    (hf : IntegrableOn f (Icc a b)) (hc₀ : c₀ ∈ zeros f a b) :
    zeros f a b \ {c₀} ⊆ zeros (fun y ↦ (y - p) * (c₀ - y)⁻¹ * f y) a b := by
  intro c hc
  have hc' : b < c := hc.1.1
  have hc₀' : b < c₀ := hc₀.1
  have hne : c ≠ c₀ := hc.2
  have he : transform f a b c = 0 := hc.1.2
  let g := fun y ↦ (y - p) * (c₀ - y)⁻¹ * f y
  refine ⟨hc', ?_⟩
  have h : (c₀ - c) * transform g a b c =
      (c - p) * transform f a b c - (c₀ - p) * transform f a b c₀ := by
    unfold transform
    rw [← integral_const_mul, ← integral_const_mul, ← integral_const_mul,
      ← integral_sub ((integrable_div_sub hf hc').const_mul _)
        ((integrable_div_sub hf hc₀').const_mul _)]
    apply setIntegral_congr_fun measurableSet_Icc
    intro y hy
    dsimp only [g]
    field_simp [(sub_pos.mpr (hy.2.trans_lt hc')).ne',
      (sub_pos.mpr (hy.2.trans_lt hc₀')).ne']
    ring
  rw [he, hc₀.2, mul_zero, mul_zero, sub_self] at h
  exact (mul_eq_zero.mp h).resolve_left (sub_ne_zero.mpr hne.symm)

/-- The number of sign separators bounds the number of distinct Stieltjes
zeros to the right of the support. -/
theorem encard_zeros_le {a b : ℝ} {f : ℝ → ℝ} {s : List ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b s) :
    (zeros f a b).encard ≤ (s.length : ℕ∞) := by
  induction s generalizing f with
  | nil =>
    have he : zeros f a b = ∅ := by
      apply eq_empty_iff_forall_notMem.mpr
      intro c hc
      have hc' : b < c := hc.1
      have ha := integrable_div_sub hf hc'
      have hne : ¬ (fun y ↦ f y / (c - y)) =ᵐ[volume.restrict (Icc a b)] 0 := by
        intro he
        apply h0
        filter_upwards [ae_restrict_mem measurableSet_Icc, he] with y hy hz
        exact (div_eq_zero_iff.mp hz).resolve_right (sub_ne_zero.mpr (hy.2.trans_lt hc').ne')
      obtain ⟨ε, hε, hεs⟩ := hs
      have hsign : SignSeparated (fun y ↦ f y / (c - y)) a b [] := by
        refine ⟨ε, hε, ?_⟩
        filter_upwards [ae_restrict_mem measurableSet_Icc, hεs] with y hy hyε
        simp only [signProduct, List.map_nil, List.prod_nil, one_mul] at hyε ⊢
        rw [← mul_div_assoc]
        exact div_nonneg hyε (sub_nonneg.mpr (hy.2.trans hc'.le))
      exact integral_ne_zero_of_sign_nil ha hne hsign hc.2
    simp [he]
  | cons p s ih =>
    rcases (zeros f a b).eq_empty_or_nonempty with he | ⟨c₀, hc₀⟩
    · simp [he]
    · have hc₀' : b < c₀ := hc₀.1
      have hq : ContinuousOn (fun y : ℝ ↦ (c₀ - y)⁻¹) (Icc a b) :=
        (continuousOn_const.sub continuousOn_id).inv₀
          fun _ hy ↦ sub_ne_zero.mpr (hy.2.trans_lt hc₀').ne'
      obtain ⟨hg, hg0, hgs⟩ := remove_separator hf h0 hs hq
        ((ae_restrict_mem measurableSet_Icc).mono fun y hy ↦
          inv_pos.mpr (sub_pos.mpr (hy.2.trans_lt hc₀')))
      calc
        _ ≤ (zeros f a b \ {c₀}).encard + ({c₀} : Set ℝ).encard :=
          encard_le_encard_sdiff_add_encard _ _
        _ ≤ (s.length : ℕ∞) + 1 :=
          add_le_add ((encard_le_encard (zero_set_diff_subset hf hc₀)).trans (ih hg hg0 hgs))
            (by rw [encard_singleton])
        _ = ((p :: s).length : ℕ∞) := by norm_cast

/-- With zero total mass, the same bound saves one distinct zero. -/
theorem encard_zeros_le_of_integral_eq_zero {a b : ℝ} {f : ℝ → ℝ} {s : List ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b s) (hm : (∫ y in Icc a b, f y) = 0) :
    (zeros f a b).encard ≤ ((s.length - 1 : ℕ) : ℕ∞) := by
  cases s with
  | nil => exact (integral_ne_zero_of_sign_nil hf h0 hs hm).elim
  | cons p s =>
    let g := fun y ↦ (y - p) * f y
    have h : IntegrableOn g (Icc a b) ∧ (¬ g =ᵐ[volume.restrict (Icc a b)] 0) ∧
        SignSeparated g a b s := by
      simpa only [mul_one, g] using
        remove_separator hf h0 hs (q := fun _ ↦ 1) continuousOn_const
          (Eventually.of_forall fun _ ↦ zero_lt_one)
    obtain ⟨hg, hg0, hgs⟩ := h
    have hsub : zeros f a b ⊆ zeros g a b := by
      intro c hc
      have hc' : b < c := hc.1
      refine ⟨hc', ?_⟩
      have he : transform g a b c = (c - p) * transform f a b c - (∫ y in Icc a b, f y) := by
        unfold transform
        rw [← integral_const_mul, ← integral_sub ((integrable_div_sub hf hc').const_mul _) hf]
        apply setIntegral_congr_fun measurableSet_Icc
        intro y hy
        dsimp only [g]
        field_simp [(sub_pos.mpr (hy.2.trans_lt hc')).ne']
        ring
      rw [he, hc.2, hm, mul_zero, sub_zero]
    exact (encard_le_encard hsub).trans (encard_zeros_le hg hg0 hgs)

end
end UnivariateML.BP2.Stieltjes
