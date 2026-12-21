module

public import UnivariateML.Generic.AE3WeightedChart
public import UnivariateML.Family.AE7Student
public import UnivariateML.Family.FinishHalfT
public import UnivariateML.Family.Student2Half

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Almost-everywhere uniqueness of the shifted half Student fit, all parameters free

The parameters are the threshold, the degrees of freedom and the scale, over the
whole fitted domain `FinishHalfT.domain`: threshold at most every observation,
degrees of freedom at least one, positive scale. The sample repeats level `x i`
exactly `w i` times, through `AE7Student.expanded`.

For every fixed vector of positive counts and Lebesgue-almost every vector of
levels with at least three distinct values, two global maximizers are equal. So
the likelihood is attained exactly when it has one maximizer, and the existence
criterion `FinishHalfT.all_free_criterion` is also a criterion for uniqueness.

Proof. Every maximizer has its threshold at the sample minimum. In the residuals
from the minimum the score is `-(ν+1) r / (ν σ² + r²)`, and its values at two
distinct positive residuals determine `ν` and `σ`. The envelope theorem applies in
the residual coordinates of each choice of the minimal index. Lebesgue-null sets
of residuals pull back to null sets of samples by Fubini.

Deviations: none. The coordinates of `x` may coincide, and no order is assumed.
-/

@[expose] public section

open Set MeasureTheory Real Filter Topology
open UnivariateML.Student2LocationScore

namespace UnivariateML.AE17HalfT

noncomputable section

/-- Log density at a residual from the threshold, without the factor two. -/
private def kernel (p : ℝ × ℝ) (r : ℝ) : ℝ := log (TDist.density 0 p.1 p.2 r)

/-- Fitted shapes and scales. -/
private def shapes : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0

/-- Weighted log likelihood of residuals, with `k` further zero residuals. -/
private def centered {n : ℕ} (w : Fin n → ℕ) (k : ℕ) (e : Fin n → ℝ) (p : ℝ × ℝ) : ℝ :=
  (∑ i, (w i : ℝ) * kernel p (e i)) + k * kernel p 0

private theorem kernel_eq (p : ℝ × ℝ) (r : ℝ) :
    kernel p r = TDist.logNormalizer p.1 - log p.2 -
      (p.1 + 1) / 2 * log (1 + r^2 / (p.1 * p.2^2)) := by
  simp [kernel, TDist.density]

private theorem kernel_continuousOn :
    ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ kernel z.1 z.2) {z | 0 < z.1.1 ∧ 0 < z.1.2} := by
  have gamma {r : (ℝ × ℝ) × ℝ → ℝ} (hr : Continuous r)
      (hp : ∀ z : (ℝ × ℝ) × ℝ, 0 < z.1.1 ∧ 0 < z.1.2 → 0 < r z) :
      ContinuousOn (fun z ↦ log (Gamma (r z))) {z | 0 < z.1.1 ∧ 0 < z.1.2} :=
    fun z hz ↦ (((differentiableAt_Gamma (fun k : ℕ ↦
      ne_of_gt ((neg_nonpos.mpr (Nat.cast_nonneg k)).trans_lt (hp z hz)))).continuousAt.log
      (Gamma_pos_of_pos (hp z hz)).ne').comp_continuousWithinAt hr.continuousAt.continuousWithinAt)
  have h1 := gamma (r := fun z ↦ (z.1.1 + 1) / 2) (by fun_prop)
    (fun z hz ↦ by have := hz.1; positivity)
  have h2 := gamma (r := fun z ↦ z.1.1 / 2) (by fun_prop)
    (fun z hz ↦ by have := hz.1; positivity)
  have h3 : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ log (z.1.1 * π)) {z | 0 < z.1.1 ∧ 0 < z.1.2} :=
    ContinuousOn.log (by fun_prop) (fun z hz ↦ (mul_pos hz.1 pi_pos).ne')
  have h4 : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ log z.1.2) {z | 0 < z.1.1 ∧ 0 < z.1.2} :=
    ContinuousOn.log (by fun_prop) (fun z hz ↦ hz.2.ne')
  have h5 : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ log (1 + z.2^2 / (z.1.1 * z.1.2^2)))
      {z | 0 < z.1.1 ∧ 0 < z.1.2} := by
    refine ContinuousOn.log (continuousOn_const.add (ContinuousOn.div (by fun_prop)
      (by fun_prop) ?_)) ?_
    · intro z hz
      have h := mul_pos hz.1 (sq_pos_of_pos hz.2)
      exact h.ne'
    · intro z hz
      have h := mul_pos hz.1 (sq_pos_of_pos hz.2)
      positivity
  have h6 : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦ (z.1.1 + 1) / 2) {z | 0 < z.1.1 ∧ 0 < z.1.2} := by
    fun_prop
  refine ((((h1.sub h2).sub (h3.div_const 2)).sub h4).sub (h6.mul h5)).congr ?_
  intro z _
  simp [kernel_eq, TDist.logNormalizer]

/-- Shape and scale, with the shape floor built into the parameter space. -/
private abbrev Chart := Ici (1 : ℝ) × ℝ

/-- Uniqueness of shape and scale in the residual coordinates. -/
private theorem centered_ae {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    ∀ᵐ e : Fin n → ℝ ∂volume, (∃ i j, e i ≠ 0 ∧ e j ≠ 0 ∧ (e i)^2 ≠ (e j)^2) →
      ∀ p ∈ shapes, ∀ q ∈ shapes, IsMaxOn (centered w k e) shapes p →
        IsMaxOn (centered w k e) shapes q → p = q := by
  let : LocallyCompactSpace (Ici (1 : ℝ)) := isClosed_Ici.locallyCompactSpace
  let v : Chart → ℝ × ℝ := fun p ↦ (p.1, p.2)
  have hv : Continuous v := by fun_prop
  let U : Set (Chart × ℝ) := {z | 0 < z.1.2}
  have hU : IsOpen U := isOpen_lt continuous_const (by fun_prop)
  let W : ℝ := ∑ i, (w i : ℝ)
  let f : Chart × ℝ → ℝ := fun z ↦ kernel (v z.1) z.2
  let d : Chart × ℝ → ℝ := fun z ↦ spatialScore ((z.1.1 : ℝ) + 1) 0 ((z.1.1 : ℝ) * z.1.2^2) z.2
  let c : Chart → ℝ := fun p ↦ k * kernel (v p) 0 / W
  have pos (a : Ici (1 : ℝ)) : 0 < (a : ℝ) := zero_lt_one.trans_le a.property
  have hf : ContinuousOn f U :=
    kernel_continuousOn.comp (f := fun z : Chart × ℝ ↦ (v z.1, z.2))
      (by fun_prop) (fun z hz ↦ ⟨pos _, hz⟩)
  have hc : ContinuousOn (fun z : Chart × ℝ ↦ c z.1) U :=
    ((continuousOn_const (c := (k : ℝ))).mul (kernel_continuousOn.comp
      (f := fun z : Chart × ℝ ↦ (v z.1, (0 : ℝ))) (by fun_prop)
      (fun z hz ↦ ⟨pos _, hz⟩))).div_const W
  have hd : ContinuousOn d U := by
    unfold d spatialScore
    refine ContinuousOn.div (by fun_prop) (by fun_prop) ?_
    intro z hz
    have h := mul_pos (pos z.1.1) (sq_pos_of_pos (show 0 < z.1.2 from hz))
    positivity
  have hfd (p : Chart) (t : ℝ) (h : (p,t) ∈ U) : HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t :=
    student_spatial_score_derivative (pos p.1) (show 0 < p.2 from h) t
  have H := AE3WeightedChart.ae_winning_class hU hf hd hc hfd w hw id
    (fun e ↦ ∃ i j, e i ≠ 0 ∧ e j ≠ 0 ∧ (e i)^2 ≠ (e j)^2) (by
      filter_upwards [] with e he p q hp hq hs
      obtain ⟨i, j, hi, hj, hij⟩ := he
      have hp2 : 0 < p.2 := hp.1 i
      have hq2 : 0 < q.2 := hq.1 i
      have hp1 := pos p.1
      have hq1 := pos q.1
      obtain ⟨hA, hB⟩ := student_common_center_score_separation
        (by positivity : 0 < (p.1 : ℝ) + 1) (by positivity : 0 < (p.1 : ℝ) * p.2^2)
        (by positivity : 0 < (q.1 : ℝ) * q.2^2) hi hj (by simpa using hij) (hs i) (hs j)
      have h1 : (p.1 : ℝ) = q.1 := add_right_cancel hA
      rw [← h1] at hB
      have h2 : p.2 = q.2 :=
        (pow_left_inj₀ hp2.le hq2.le two_ne_zero).mp (mul_left_cancel₀ hp1.ne' hB)
      exact Prod.ext (Subtype.ext h1) h2)
  filter_upwards [H] with e he hgood p hp q hq hpM hqM
  have hn : 0 < n := by
    obtain ⟨i, _⟩ := hgood
    exact i.pos
  have hW : 0 < W := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hval (u : Chart) : AE3WeightedChart.likelihood f c w u e = centered w k e (v u) := by
    have hconst : W * c u = k * kernel (v u) 0 := by dsimp only [c]; field_simp
    simp only [AE3WeightedChart.likelihood, mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    change W * c u + _ = _
    rw [hconst, add_comm]
    rfl
  have winner (a : ℝ × ℝ) (ha : a ∈ shapes) (hM : IsMaxOn (centered w k e) shapes a) :
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) e
        ((⟨a.1, ha.1⟩, a.2) : Chart) := by
    refine ⟨fun _ ↦ ha.2, fun u hu ↦ ?_⟩
    rw [hval, hval]
    exact isMaxOn_iff.mp hM (v u) ⟨u.1.property, hu ⟨0, hn⟩⟩
  have h := he hgood _ _ (winner p hp hpM) (winner q hq hqM)
  exact congrArg v h

/-- Null sets of residuals from coordinate `j` pull back to null sets of samples. -/
private theorem ae_residuals {n : ℕ} (j : Fin (n + 1)) {P : (Fin n → ℝ) → Prop}
    (h : ∀ᵐ r : Fin n → ℝ ∂volume, P r) :
    ∀ᵐ x : Fin (n + 1) → ℝ ∂volume, P (fun i ↦ x (j.succAbove i) - x j) := by
  let ρ (p : ℝ × (Fin n → ℝ)) : Fin n → ℝ := p.2 - fun _ ↦ p.1
  obtain ⟨B, hsub, hB, hnull⟩ := exists_measurable_superset_of_null (ae_iff.mp h)
  have hρ : Measurable ρ :=
    measurable_snd.sub (Measurable.of_eval (fun _ ↦ measurable_fst))
  have hpre : MeasurableSet {p | ρ p ∉ B} := hB.compl.preimage hρ
  have hp : ∀ᵐ p : ℝ × (Fin n → ℝ) ∂(volume.prod volume), ρ p ∉ B := by
    apply (Measure.ae_prod_iff_ae_ae hpre).mpr
    apply Eventually.of_forall
    intro b
    have hadd := measurePreserving_add_right (volume : Measure (Fin n → ℝ))
      (-(fun _ : Fin n ↦ b))
    have hB' : ∀ᵐ r : Fin n → ℝ ∂volume, r ∉ B := ae_iff.mpr (by simpa using hnull)
    simpa only [ρ, sub_eq_add_neg] using hadd.quasiMeasurePreserving.ae hB'
  have ht := (volume_preserving_piFinSuccAbove (fun _ : Fin (n + 1) ↦ ℝ) j)
  filter_upwards [ht.quasiMeasurePreserving.ae hp] with x hx
  by_contra hP
  exact hx (hsub hP)

private theorem sum_expanded {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE7Student.expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _ (fun j ↦ by simp [AE7Student.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem likelihood_eq {n : ℕ} (w : Fin (n + 1) → ℕ) (x : Fin (n + 1) → ℝ)
    (j : Fin (n + 1)) (p : ℝ × ℝ) :
    SkewLSHalfT.likelihood (AE7Student.expanded w x) (x j) p.1 p.2 =
      (2 : ℝ)^(Fintype.card (Σ i, Fin (w i))) *
        exp (centered (fun i ↦ w (j.succAbove i)) (w j)
          (fun i ↦ x (j.succAbove i) - x j) p) := by
  have h : TDist.logLik (AE7Student.expanded w x) (x j) p.1 p.2 =
      ∑ i, (w i : ℝ) * kernel p (x i - x j) := by
    rw [← sum_expanded w x (fun t ↦ kernel p (t - x j))]
    exact Finset.sum_congr rfl (fun i _ ↦ (kernel_eq p _).symm)
  rw [SkewLSHalfT.likelihood, TDist.likelihood, h, Fin.sum_univ_succAbove _ j]
  simp [centered, add_comm]

/-- Every level occurs in the expanded sample. -/
private theorem exists_expanded {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) (i : Fin n) : ∃ j, AE7Student.expanded w x j = x i :=
  ⟨Fintype.equivFin (Σ i, Fin (w i)) ⟨i, ⟨0, hw i⟩⟩, by simp [AE7Student.expanded]⟩

/-- A maximizer has its threshold at the sample minimum, and its shape and scale
maximize the likelihood of the residuals. -/
private theorem winner_centered {n : ℕ} (w : Fin (n + 1) → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin (n + 1) → ℝ) {j : Fin (n + 1)} (hj : ∀ i, x j ≤ x i) {p : ℝ × ℝ × ℝ}
    (hp : p ∈ FinishHalfT.domain (AE7Student.expanded w x))
    (hm : IsMaxOn (fun q : ℝ × ℝ × ℝ ↦
      SkewLSHalfT.likelihood (AE7Student.expanded w x) q.1 q.2.1 q.2.2)
      (FinishHalfT.domain (AE7Student.expanded w x)) p) :
    p.1 = x j ∧ p.2 ∈ shapes ∧ IsMaxOn (centered (fun i ↦ w (j.succAbove i)) (w j)
      (fun i ↦ x (j.succAbove i) - x j)) shapes p.2 := by
  let y := AE7Student.expanded w x
  have hy (i) : x j ≤ y i := hj _
  obtain ⟨a, ha⟩ := exists_expanded w hw x j
  have hν : 0 < p.2.1 := zero_lt_one.trans_le hp.2.1
  obtain ⟨b, hb, H⟩ := StudentHalf.held_shape_scale_endpoint y a.pos hν hp.2.2
  have he : p.1 = y b := (H _).mp ⟨hp.1, fun m hm' ↦
    isMaxOn_iff.mp hm (m, p.2.1, p.2.2) ⟨hm', hp.2.1, hp.2.2⟩⟩
  have hloc : p.1 = x j := he.trans (((hb a).trans_eq ha).antisymm (hy b))
  refine ⟨hloc, ⟨hp.2.1, hp.2.2⟩, fun q hq ↦ ?_⟩
  have h := isMaxOn_iff.mp hm (x j, q.1, q.2) ⟨hy, hq.1, hq.2⟩
  dsimp only at h
  rw [hloc, likelihood_eq w x j q, likelihood_eq w x j p.2] at h
  exact exp_le_exp.mp (le_of_mul_le_mul_left h (by positivity))

/-- Three distinct levels leave two distinct positive residuals from the minimum. -/
private theorem two_residuals {n : ℕ} {x : Fin (n + 1) → ℝ} {j : Fin (n + 1)}
    (hj : ∀ i, x j ≤ x i) (h3 : 3 ≤ (Finset.univ.image x).card) :
    ∃ a b : Fin n, x (j.succAbove a) - x j ≠ 0 ∧ x (j.succAbove b) - x j ≠ 0 ∧
      (x (j.succAbove a) - x j)^2 ≠ (x (j.succAbove b) - x j)^2 := by
  have hc : 1 < ((Finset.univ.image x).erase (x j)).card := by
    rw [Finset.card_erase_of_mem (Finset.mem_image_of_mem x (Finset.mem_univ j))]
    omega
  obtain ⟨s, hs, t, ht, hst⟩ := Finset.one_lt_card.mp hc
  have lift (s : ℝ) (hs : s ∈ (Finset.univ.image x).erase (x j)) :
      s ≠ x j ∧ ∃ a, x (j.succAbove a) = s := by
    obtain ⟨hne, hmem⟩ := Finset.mem_erase.mp hs
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hmem
    obtain ⟨a, rfl⟩ := Fin.exists_succAbove_eq (x := i) (y := j) (fun h ↦ hne (h ▸ rfl))
    exact ⟨hne, a, rfl⟩
  obtain ⟨hs', a, rfl⟩ := lift s hs
  obtain ⟨ht', b, rfl⟩ := lift t ht
  refine ⟨a, b, sub_ne_zero.mpr hs', sub_ne_zero.mpr ht', fun h ↦ hst ?_⟩
  have := (pow_left_inj₀ (sub_nonneg.mpr (hj _)) (sub_nonneg.mpr (hj _)) two_ne_zero).mp h
  linarith

/-- **Shifted half Student, all parameters free.** For every fixed vector of positive
counts and almost every vector of levels with at least three distinct values, any two
global maximizers over the whole fitted domain are equal. -/
theorem all_free_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let D := FinishHalfT.domain (AE7Student.expanded w x)
      let L := fun p : ℝ × ℝ × ℝ ↦
        SkewLSHalfT.likelihood (AE7Student.expanded w x) p.1 p.2.1 p.2.2
      ∀ p ∈ D, ∀ q ∈ D, IsMaxOn L D p → IsMaxOn L D q → p = q := by
  cases n with
  | zero =>
    filter_upwards [] with x hx
    simp at hx
  | succ n =>
    have H := ae_all_iff.mpr fun j : Fin (n + 1) ↦
      ae_residuals j (centered_ae (fun i ↦ w (j.succAbove i)) (fun i ↦ hw _) (w j))
    filter_upwards [H] with x hx h3
    dsimp only
    intro p hp q hq hpM hqM
    obtain ⟨j, hj⟩ := Finite.exists_min x
    obtain ⟨hp1, hp2, hp3⟩ := winner_centered w hw x hj hp hpM
    obtain ⟨hq1, hq2, hq3⟩ := winner_centered w hw x hj hq hqM
    exact Prod.ext (hp1.trans hq1.symm)
      (hx j (two_residuals hj h3) p.2 hp2 q.2 hq2 hp3 hq3)

/-- For almost every vector of levels with at least three distinct values, the
all-free half Student likelihood is attained if and only if it has exactly one
global maximizer. -/
theorem all_free_ae_attained_iff_existsUnique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let D := FinishHalfT.domain (AE7Student.expanded w x)
      let L := fun p : ℝ × ℝ × ℝ ↦
        SkewLSHalfT.likelihood (AE7Student.expanded w x) p.1 p.2.1 p.2.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn L D p) := by
  filter_upwards [all_free_ae_unique w hw] with x hx h3
  exact ⟨fun ⟨p, hp, hm⟩ ↦ ⟨p, ⟨hp, hm⟩, fun q hq ↦ hx h3 q hq.1 p hp hq.2 hm⟩,
    fun ⟨p, hp, _⟩ ↦ ⟨p, hp⟩⟩

/-- The existence criterion of `FinishHalfT.all_free_criterion` decides existence of a
unique fit, for almost every vector of levels with at least three distinct values.
The index `i` is any index of the smallest level. -/
theorem all_free_ae_existsUnique_criterion {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∀ i, (∀ j, x i ≤ x j) →
      let y := AE7Student.expanded w x
      let D := FinishHalfT.domain y
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2.1 p.2.2
      ((∃! p, p ∈ D ∧ IsMaxOn L D p) ↔
        2 * TDist.multiplicity y (x i) ≤ Fintype.card (Σ i, Fin (w i)) ∧
        ∃ ν ≥ (1 : ℝ), 0 < TDist.exponent y (x i) ν ∧
          (ν = 1 ∨ HasDerivAt (SkewLSHalfT.scaleProfile y (x i)) 0 ν) ∧
          max (SkewLSHalfT.normalFace y (x i)) (SkewLSHalfT.collapseFace y (x i)) ≤
            SkewLSHalfT.scaleProfile y (x i) ν) := by
  filter_upwards [all_free_ae_attained_iff_existsUnique w hw] with x hx h3 i hi
  obtain ⟨a, ha⟩ := exists_expanded w hw x i
  have h := FinishHalfT.all_free_criterion (AE7Student.expanded w x) (i := a)
    (fun b ↦ ha.trans_le (hi _))
  rw [ha] at h
  exact (hx h3).symm.trans h

/-- The finite candidate list of `Student2Half.all_free_maximizing_candidates` has at
most one winning entry, for almost every vector of levels with at least three distinct
values, and it has one exactly when the likelihood is attained. -/
theorem all_free_ae_winning_candidate {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∀ i, (∀ j, x i ≤ x j) →
      let y := AE7Student.expanded w x
      let D := FinishHalfT.domain y
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2.1 p.2.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔
        ∃! p, 2 * TDist.multiplicity y (x i) ≤ Fintype.card (Σ i, Fin (w i)) ∧
          Student2Half.Candidate y (x i) p ∧
          max (SkewLSHalfT.normalFace y (x i)) (SkewLSHalfT.collapseFace y (x i)) ≤ L p ∧
          ∀ q, Student2Half.Candidate y (x i) q → L q ≤ L p) := by
  filter_upwards [all_free_ae_attained_iff_existsUnique w hw] with x hx h3 i hi
  obtain ⟨a, ha⟩ := exists_expanded w hw x i
  have h (p : ℝ × ℝ × ℝ) := Student2Half.all_free_maximizing_candidates
    (AE7Student.expanded w x) a.pos (i := a) (fun b ↦ ha.trans_le (hi _)) p
  rw [ha] at h
  exact (hx h3).trans (existsUnique_congr h)

end

end UnivariateML.AE17HalfT

end
