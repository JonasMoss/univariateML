module

public import UnivariateML.Family.NIG2Boundary

import Mathlib.Topology.Order.IsLUB
import Mathlib.Tactic

set_option linter.style.header false

/-! The all-sample NIG attainment criterion with the strictly improvable faces removed. -/

@[expose] public section

namespace UnivariateML.NIG3Criterion

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIG2Escape UnivariateML.NIG2Criterion UnivariateML.NIG2Boundary
open UnivariateML.NIG2SequentialCompactness UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel

noncomputable section

/-- The retained faces include both orientations of positive-rate threshold IG. -/
inductive RetainedFace {n : ℕ} (x : Fin n → ℝ) : ℝ → Prop
  | zero : RetainedFace x 0
  | normal (κ c : ℝ) (hκ : 0 < κ) :
      RetainedFace x (∏ i, √(κ/(2*π))*exp (-(κ*(x i-c)^2/2)))
  | inverseGaussian (s h t z : ℝ) (hs : s = 1 ∨ s = -1) (hh : 0 < h) (ht : 0 < t) :
      RetainedFace x (∏ i, NIGFaces.igDensity h t (s*(x i-z)))
  | halfMass (z a b : ℝ) (hm : n = 2*multiplicity x z)
      (ha : 0 ≤ a) (hb : |b| ≤ a) : RetainedFace x (halfValue x z a b)
  | thirdMass (z : ℝ) (he : extreme x z) (hm : n = 3*multiplicity x z) :
      RetainedFace x (thirdValue x z)

/-- Every positive-scale closed-cone boundary value is strictly improved in the open cone. -/
theorem bounded_shape_excluded_held {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {a b d z : ℝ} (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d) :
    ∃ p ∈ feasible, (p.2.2.2 = z ∧ p.2.1 = b) ∧ likelihood x a b d z < joint x p := by
  rcases ha.eq_or_lt with rfl | ha
  · have hb' : b = 0 := abs_eq_zero.mp hb
    subst b
    obtain ⟨e,he,hi⟩ := (NIGFaces.cauchy_likelihood_improves hn x z hd).exists
    refine ⟨(e,0,d,z), ⟨hd, by simpa using he⟩, ⟨rfl,rfl⟩, ?_⟩
    unfold joint
    convert hi using 1
    unfold likelihood
    apply prod_congr rfl
    intro i _
    unfold density prefactor exponent q NIGFaces.cauchyDensity
    simp [NIGBessel.scaled_zero, Real.sq_sqrt (show 0 ≤ d^2+(x i-z)^2 by positivity)]
  · obtain ⟨s, hs, rfl⟩ : ∃ s : ℝ, (s = 1 ∨ s = -1) ∧ b = s*a := by
      rcases abs_cases b with ⟨h,_⟩ | ⟨h,_⟩
      · exact ⟨1, Or.inl rfl, by linarith⟩
      · exact ⟨-1, Or.inr rfl, by linarith⟩
    obtain ⟨e, _, ⟨he,hi⟩⟩ :=
      (NIGFaces.skew_cauchy_likelihood_improves hn x z ha hd hs).exists
    exact ⟨(a+e^2,s*a,d,z), ⟨hd,he⟩, ⟨rfl,rfl⟩, hi⟩

/-- Every positive-scale closed-cone boundary value is strictly improved in the open cone. -/
theorem bounded_shape_excluded {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {a b d z : ℝ} (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d) :
    ∃ p ∈ feasible, likelihood x a b d z < joint x p := by
  obtain ⟨p,hp,_,hi⟩ := bounded_shape_excluded_held x hn ha hb hd
  exact ⟨p,hp,hi⟩

/-- The Lévy value is strictly improved in the open cone in either orientation. -/
theorem levy_excluded_held {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {s h z : ℝ} (hs : s = 1 ∨ s = -1) (hh : 0 < h) :
    ∃ p ∈ feasible, p.2.2.2 = z ∧ (∏ i, NIGFaces.igDensity h 0 (s*(x i-z))) < joint x p := by
  rcases hs with rfl | rfl
  · obtain ⟨a,b,d,hd,hb,hi⟩ := NIGFaces.levy_likelihood_improves hn x z hh
    exact ⟨(a,b,d,z), ⟨hd,hb⟩, rfl, by simpa [joint] using hi⟩
  · obtain ⟨a,b,d,hd,hb,hi⟩ :=
      NIGFaces.levy_likelihood_improves hn (fun i ↦ -x i) (-z) hh
    refine ⟨(a,-b,d,z), ⟨hd, by simpa using hb⟩, rfl, ?_⟩
    convert hi using 1
    · simp only [neg_one_mul, neg_sub]
      congr 1
      ext i
      congr 1
      ring
    · unfold joint likelihood
      apply prod_congr rfl
      intro i _
      rw [← density_reflect a b d (-x i - -z)]
      congr 1
      ring

/-- The Lévy value is strictly improved in the open cone in either orientation. -/
theorem levy_excluded {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {s h z : ℝ} (hs : s = 1 ∨ s = -1) (hh : 0 < h) :
    ∃ p ∈ feasible, (∏ i, NIGFaces.igDensity h 0 (s*(x i-z))) < joint x p := by
  obtain ⟨p,hp,_,hi⟩ := levy_excluded_held x hn hs hh
  exact ⟨p,hp,hi⟩

private theorem retained_reachable {n : ℕ} {x : Fin n → ℝ} {v : ℝ}
    (h : RetainedFace x v) : v ∈ boundaryValues (joint x) feasible := by
  apply face_reachable
  cases h with
  | zero => exact .zero
  | normal κ c hk => exact .normal κ c hk
  | inverseGaussian s h t z hs hh ht => exact .inverseGaussian s h t z hs hh ht.le
  | halfMass z a b hm ha hb => exact .halfMass z a b hm ha hb
  | thirdMass z he hm => exact .thirdMass z he hm

private theorem trace_comparison {n : ℕ} {x : Fin n → ℝ} (hn : 0 < n)
    {u : ℕ → Param} {v : ℝ} (hv : Trace x u v) :
    (∃ r, RetainedFace x r ∧ v ≤ r) ∨ ∃ p ∈ feasible, v < joint x p := by
  cases hv with
  | normal κ c hk _ hl => exact Or.inl ⟨_, .normal κ c hk, hl.le⟩
  | boundedShape a b d z ha hb hd _ _ _ _ _ hl =>
    rw [hl]
    exact Or.inr (bounded_shape_excluded x hn ha hb hd)
  | inverseGaussian s h t z hs hh ht _ _ _ _ hl =>
    rw [hl]
    rcases ht.eq_or_lt with rfl | ht
    · exact Or.inr (levy_excluded x hn hs hh)
    · exact Or.inl ⟨_, .inverseGaussian s h t z hs hh ht, le_rfl⟩
  | halfMass z a b w hm ha hb _ _ _ _ _ _ hl =>
    exact Or.inl ⟨_, .halfMass z a b hm ha hb, hl⟩
  | thirdMass z s T hs hside hm _ _ _ _ _ _ _ hl =>
    have he : extreme x z := by
      rcases hs with rfl | rfl
      · exact Or.inl fun i ↦ sub_nonneg.mp (by simpa using hside i)
      · exact Or.inr fun i ↦ sub_nonpos.mp (by simpa using hside i)
    exact Or.inl ⟨_, .thirdMass z he hm, hl⟩

private theorem nonconstant_of_safe {n : ℕ} {x : Fin n → ℝ} (hn : 0 < n)
    (hm : massSafe x) : ∃ i j, x i < x j := by
  classical
  by_contra! h
  let z := x ⟨0,hn⟩
  have he (i : Fin n) : x i = z := le_antisymm (h ⟨0,hn⟩ i) (h i ⟨0,hn⟩)
  have hc : multiplicity x z = n := by simp [NIGCollapse.multiplicity, he]
  have hh := hm.1 z
  omega

/-- On every nonempty sample a maximum exists exactly when the strict mass tests
pass and a feasible likelihood reaches the supremum over the retained faces. -/
theorem attainment_iff_reduced_face_sup {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, sSup {v | RetainedFace x v} ≤ joint x p := by
  classical
  let F := {v | RetainedFace x v}
  have hF (hm : massSafe x) : BddAbove F :=
    (boundary_bddAbove ((nonempty_bounded_iff_massSafe x hn).2 hm)).mono
      (fun _ hv ↦ retained_reachable hv)
  constructor
  · rintro ⟨p,hp,hmax⟩
    have hB : BddAbove (joint x '' feasible) := by
      refine ⟨joint x p, ?_⟩
      rintro _ ⟨q,hq,rfl⟩
      exact hmax hq
    have hm := (nonempty_bounded_iff_massSafe x hn).1 hB
    obtain ⟨i,j,hij⟩ := nonconstant_of_safe hn hm
    obtain ⟨_,q,hq,hqL⟩ := (attainment_iff x hij).1 ⟨p,hp,hmax⟩
    refine ⟨hm,q,hq,(csSup_le_csSup (boundary_bddAbove hB)
      ⟨0, RetainedFace.zero⟩ (fun _ hv ↦ retained_reachable hv)).trans hqL⟩
  · rintro ⟨hm,p,hp,hpL⟩
    obtain ⟨i,j,hij⟩ := nonconstant_of_safe hn hm
    let A := joint x '' feasible
    let M := sSup A
    have hB : BddAbove A := (nonempty_bounded_iff_massSafe x hn).2 hm
    have hbound (q : Param) (hq : q ∈ feasible) : joint x q ≤ M :=
      le_csSup hB (mem_image_of_mem _ hq)
    by_cases he : M ≤ joint x p
    · exact ⟨p,hp,fun q hq ↦ (hbound q hq).trans he⟩
    have hM : 0 < M :=
      ((le_csSup (hF hm) (show 0 ∈ F from RetainedFace.zero)).trans hpL).trans_lt
        (lt_of_not_ge he)
    obtain ⟨v,_,hv,hmv⟩ := exists_seq_tendsto_sSup ⟨_,mem_image_of_mem _ hp⟩ hB
    choose u hu hju using hmv
    have hlim : Tendsto (joint x ∘ u) atTop (𝓝 M) := hv.congr (fun k ↦ (hju k).symm)
    by_cases hx : escaping u
    · have hf : ∀ᶠ k in atTop, M/2 ≤ joint x (u k) :=
        (hlim.eventually (eventually_gt_nhds (half_lt_self hM))).mono (fun _ hk ↦ hk.le)
      obtain ⟨φ,hφ,L,_,hL,htrace⟩ :=
        competitive_escape_subsequence x hij hm (half_pos hM) (Eventually.of_forall hu) hf hx
      have hEq := tendsto_nhds_unique hL (hlim.comp hφ.tendsto_atTop)
      rcases trace_comparison hn htrace with ⟨r,hr,hle⟩ | ⟨q,hq,hlt⟩
      · exact (he ((hEq ▸ hle).trans ((le_csSup (hF hm) hr).trans hpL))).elim
      · exact ((hEq ▸ hlt).not_ge (hbound q hq)).elim
    · obtain ⟨q,hq,φ,hφ,ht⟩ := Classical.not_not.mp hx
      have hwithin := tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ht
        (Eventually.of_forall (fun k ↦ hu (φ k)))
      have hEq := tendsto_nhds_unique ((joint_continuousOn x q hq).tendsto.comp hwithin)
        (hlim.comp hφ.tendsto_atTop)
      exact ⟨q,hq,fun r hr ↦ hEq ▸ hbound r hr⟩

/-- A competitive third-mass contact eventually has the tilt sign of its
occupied side. This recovers the orientation from the public trace. -/
theorem third_contact_tilt_sign {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {z s ε : ℝ} (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s*(x i-z))
    (hi : ∃ i, x i ≠ z) (hm : n = 3*multiplicity x z) (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) :
    ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1 := by
  by_contra h
  obtain ⟨i,hi⟩ := hi
  let A : Set ℕ := {k | 0 ≤ s*(u k).2.1}
  let l := (atTop : Filter ℕ) ⊓ 𝓟 Aᶜ
  have : l.NeBot := notMem_iff_inf_principal_compl.mp (show A ∉ (atTop : Filter ℕ) from h)
  have hl : l ≤ atTop := inf_le_left
  have hsb : s ≠ 0 := by rcases hs with rfl | rfl <;> norm_num
  have hdist : 0 < s*(x i-z) :=
    lt_of_le_of_ne (hside i) (Ne.symm (mul_ne_zero hsb (sub_ne_zero.mpr hi)))
  have hpos := ((tendsto_const_nhds.sub hμ (f := fun _ ↦ x i)).const_mul s).eventually
    (eventually_gt_nhds hdist)
  have hneg : ∀ᶠ k in l, ¬ 0 ≤ s*(u k).2.1 :=
    (show ∀ᶠ k in 𝓟 Aᶜ, k ∈ Aᶜ from eventually_principal.mpr fun _ hk ↦ hk).filter_mono inf_le_right
  have hw : ∀ᶠ k in l, (u k).2.1*(x i-(u k).2.2.2) ≤ 0 := by
    filter_upwards [hneg,hpos.filter_mono hl] with k hk hd
    have hb := mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hk) hd.le
    rcases hs with rfl | rfl <;> simpa only [one_mul,neg_one_mul,neg_mul_neg] using hb
  have hz := NIG2Contact.wrong_side_subcritical_vanishes x hi (show 2*multiplicity x z ≤ n by omega)
    (hα.mono_left hl) (hδ.mono_left hl) (hμ.mono_left hl) hw (hp.filter_mono hl)
  exact he.not_ge (ge_of_tendsto hz (hL.filter_mono hl))

/-- Exact third-contact products in the two oriented offset charts.
The eventual tilt sign is part of the chart hypotheses. -/
theorem third_contact_exact_product {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {z s T : ℝ} (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s*(x i-z))
    (hm : n = 3*multiplicity x z)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible) (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 0))
    (ht : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 T)) :
    let R := ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (s*(x i-z))
    (∀ a > 0, ∀ v : ℝ,
      Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop (𝓝 a) →
      Tendsto (fun k ↦ s*(z-(u k).2.2.2)/(u k).2.2.1) atTop (𝓝 v) →
      Tendsto (joint x ∘ u) atTop (𝓝 ((NIGContactPeak.finitePeak a v)^
        (multiplicity x z)*R))) ∧
    (∀ w > 0,
      Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop atTop →
      Tendsto (fun k ↦ s*(z-(u k).2.2.2)/((u k).1*(u k).2.2.1^2)) atTop (𝓝 w) →
      Tendsto (joint x ∘ u) atTop (𝓝 ((√(1/(2*π*w^3))*exp (-(1/(2*w))))^
        (multiplicity x z)*R))) := by
  classical
  let y i := s*x i
  let z' := s*z
  let μ k := s*(u k).2.2.2
  let t k := (u k).1-|(u k).2.1|
  have hy (i : Fin n) : y i = z' ↔ x i = z := by
    rcases hs with rfl | rfl <;> simp [y,z']
  have hm' : multiplicity y z' = multiplicity x z := by
    unfold NIGCollapse.multiplicity
    congr 1
    exact filter_congr fun i _ ↦ hy i
  have hside' (i : Fin n) : z' ≤ y i := by
    apply sub_nonneg.mp
    simpa only [y,z',← mul_sub] using hside i
  have hprod :
      (∏ i ∈ univ.filter (fun i ↦ y i ≠ z'), thirdRemote T (y i-z')) =
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (s*(x i-z)) := by
    rw [show univ.filter (fun i ↦ y i ≠ z') = univ.filter (fun i ↦ x i ≠ z) from
      filter_congr fun i _ ↦ not_congr (hy i)]
    simp only [y,z',mul_sub]
  have heq : ∀ᶠ k in atTop,
      likelihood y (u k).1 ((u k).1-t k) (u k).2.2.1 (μ k) = joint x (u k) := by
    filter_upwards [hsg] with k hk
    have hsg' : |s*(u k).2.1| = |(u k).2.1| := by
      rcases hs with rfl | rfl <;> simp
    have hb : (u k).1-t k = s*(u k).2.1 := by
      simp only [t, sub_sub_cancel, ← hsg', abs_of_nonneg hk]
    rw [hb]
    unfold joint likelihood
    apply prod_congr rfl
    intro i _
    change density (u k).1 (s*(u k).2.1) (u k).2.2.1 (s*x i-s*(u k).2.2.2) = _
    rw [← mul_sub]
    rcases hs with rfl | rfl
    · simp only [one_mul]
    · simpa only [neg_one_mul] using density_reflect (u k).1 (u k).2.1 (u k).2.2.1 (x i-(u k).2.2.2)
  have hμ' : Tendsto μ atTop (𝓝 z') := hμ.const_mul s
  have hδpos := hp.mono fun _ hk ↦ hk.1
  constructor
  · intro a ha v hA hv
    have hv' : Tendsto (fun k ↦ (z'-μ k)/(u k).2.2.1) atTop (𝓝 v) := by
      simpa only [μ,z',mul_sub] using hv
    have H := (third_finite_contact_likelihood y hside' (hm'.symm ▸ hm)
      ha hα hA hδ ht hμ' hv' hδpos).congr' heq
    simpa only [Function.comp_def,hm',hprod,NIGContactPeak.finitePeak] using H
  · intro w hw hA hw'
    have hw'' : Tendsto (fun k ↦ (z'-μ k)/((u k).1*(u k).2.2.1^2)) atTop (𝓝 w) := by
      simpa only [μ,z',mul_sub] using hw'
    have H := (third_large_contact_likelihood y hside' (hm'.symm ▸ hm)
      hw hα hA hδ ht hμ' hh hw'' hδpos).congr' heq
    simpa only [Function.comp_def,hm',hprod] using H

end
end UnivariateML.NIG3Criterion
end
