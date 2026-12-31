module

public import UnivariateML.Family.SS3VariableHalf
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false

/-! # The unrestricted skew Student boundary envelope

## Deviations

The criterion here concerns exact comparison with the boundary envelope.
The atlas also asks for three further statements, proved in later files. The
join-cell, dual shape-two and half-cell certificate is
`AF3StudentCriterion.allFree_criterion`, the prescribed twenty-point witness is
`CT1StudentWitness.exact_sample_attains`, and the two-level classification is
part of `AF3StudentFailure.allFree_failure`.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3AllFree

open SS3HeldShapeSkew SS3Collapse SS3Normal SS3FreeWidthCollapse SS3VariableHalf
open SS3HeldSkew (denominatorInverse collapse_inverse)

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ × ℝ × ℝ) := univ ×ˢ (Ioi 0 ×ˢ (Ioi 2 ×ˢ Ioo 0 1))

def objective (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ × ℝ) : ℝ :=
  SS3HeldSkew.objective x p.2.2.2 (p.1,p.2.1,p.2.2.1)

def boundaryValue (x : Fin n → ℝ) (hn : 0 < n) (B : ℝ) : Prop :=
  B = 0 ∨ (∃ c s, 0 < s ∧ ∃ w ∈ Ioo 0 1, B = normalValue x w c (1/s)) ∨
    (∃ c s, 0 < s ∧ ∃ w ∈ Ioo 0 1, B = objective x (c,s,2,w)) ∨
    (∃ s > 0, ∃ b : Option ℝ, (∀ q, b = some q → 2 ≤ q) ∧ ∃ left,
      B = halfHeight x hn s b left) ∨
    (∃ y, TDist.exponent x y 2 = 0 ∧ ∃ w ∈ Icc 0 1, B = freeMeanHeight x y 2 w)

private theorem inverse_pos {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    0 < denominatorInverse s q := one_div_pos.mpr (mul_pos (sqrt_pos.2 hq) hs)

private theorem inverse_cancel {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    1/(sqrt q*denominatorInverse s q) = s := by
  unfold denominatorInverse
  field_simp [(sqrt_pos.2 hq).ne',hs.ne']

private theorem continuous_objective (x : Fin n → ℝ) : ContinuousOn (objective x) domain := by
  intro p hp
  have hs : 0 < p.2.1 := hp.2.1
  have hq : 2 < p.2.2.1 := hp.2.2.1
  have hq₀ : 0 < p.2.2.1 := by linarith
  have hw : p.2.2.2 ∈ Ioo (0 : ℝ) 1 := hp.2.2.2
  have hSnd : DifferentiableAt ℝ Prod.snd p := differentiableAt_snd
  have hS : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ × ℝ ↦ p.2.1) p :=
    differentiableAt_fst.comp p hSnd
  have hT : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ × ℝ ↦ p.2.2) p :=
    differentiableAt_snd.comp p hSnd
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ × ℝ ↦ p.2.2.1) p :=
    differentiableAt_fst.comp p hT
  have hW : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ × ℝ ↦ p.2.2.2) p :=
    differentiableAt_snd.comp p hT
  have hSqrt := (hasDerivAt_sqrt hq₀.ne').differentiableAt.comp p hQ
  have hU : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ × ℝ ↦ denominatorInverse p.2.1 p.2.2.1) p := by
    unfold denominatorInverse
    simp only [one_div]
    change DifferentiableAt ℝ (((sqrt ∘ fun p : ℝ × ℝ × ℝ × ℝ ↦ p.2.2.1) *
      (fun p ↦ p.2.1))⁻¹) p
    exact (hSqrt.mul hS).inv (mul_ne_zero (sqrt_pos.2 hq₀).ne' hs.ne')
  exact (SS3VariableShape.value_differentiableAt x hQ differentiableAt_fst hU hW
    hq₀ (inverse_pos hs hq₀) hw).continuousAt.continuousWithinAt

private theorem n_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {c s q w : ι → ℝ} {y a b : ℝ} (ha : 0 < a) (hb : b ∈ Ioo 0 1)
    (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 b)) :
    Tendsto (fun t ↦ objective x (c t,s t,q t,w t)) l (𝓝 (normalValue x b y (1/a))) := by
  have hA : Tendsto (fun t ↦ 1/s t) l (𝓝 (1/a)) :=
    (tendsto_const_nhds (x := (1 : ℝ))).div hs ha.ne'
  apply (moving_normal_face x (one_div_pos.mpr ha) hb hq hc hA hw).congr
  intro t
  unfold objective SS3HeldSkew.objective denominatorInverse
  simp only [div_div, mul_comm (s t)]

private theorem d_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {c s q w : ι → ℝ} {y a b : ℝ} (ha : 0 < a) (hb : b ∈ Ioo 0 1)
    (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l (𝓝 2)) (hw : Tendsto w l (𝓝 b)) :
    Tendsto (fun t ↦ objective x (c t,s t,q t,w t)) l (𝓝 (objective x (y,a,2,b))) := by
  have hU : Tendsto (fun t ↦ denominatorInverse (s t) (q t)) l (𝓝 (denominatorInverse a 2)) :=
    (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul hs)
      (mul_pos (sqrt_pos.2 (by norm_num : (0 : ℝ) < 2)) ha).ne'
  exact SS3VariableShape.finite_shape_face x (by norm_num) (inverse_pos ha (by norm_num)) hb hq hc hU hw

private theorem closed_skew {w : ℕ → ℝ} {a : EReal}
    (hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 a))
    (hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1) :
    ∃ b ∈ Icc (0 : ℝ) 1, Tendsto w atTop (𝓝 b) := by
  cases a using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp hw).eventually_le_atBot 0)).exists
    exact (hj.1.not_ge hbad).elim
  | top =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_top_iff.mp hw).eventually_ge_atTop 1)).exists
    exact (hj.2.not_ge hbad).elim
  | coe b =>
    have hb := EReal.tendsto_coe.mp hw
    exact ⟨b,⟨ge_of_tendsto hb (hmem.mono fun _ h ↦ h.1.le),
      le_of_tendsto hb (hmem.mono fun _ h ↦ h.2.le)⟩,hb⟩

/-- The four-coordinate compactification exhausts the unrestricted sampled
likelihood when all floor exponents are nonnegative. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x) (boundaryValue x hn) := by
  intro p hp
  let f : ℕ → EReal × EReal × EReal × EReal :=
    fun j ↦ ((p j).1,(p j).2.1,(p j).2.2.1,(p j).2.2.2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let s := fun j ↦ (p (φ j)).2.1
  let q := fun j ↦ (p (φ j)).2.2.1
  let w := fun j ↦ (p (φ j)).2.2.2
  let u := fun j ↦ denominatorInverse (s j) (q j)
  have hS : ∀ᶠ j in atTop, 0 < s j := .of_forall fun j ↦ (hp (φ j)).2.1
  have hQ : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2.2.1
  have hW : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2.2.2
  have hU : ∀ᶠ j in atTop, 0 < u j := (hS.and hQ).mono fun _ h ↦ inverse_pos h.1 (by linarith [h.2])
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hs : Tendsto (fun j ↦ (s j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2.2.1) :=
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2.2.2) :=
    ((continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto z).comp hf
  obtain ⟨w₀,hw₀,hw'⟩ := closed_skew hw hW
  refine ⟨φ,hφ,?_⟩
  have hz (h : Tendsto (fun j ↦ objective x (c j,s j,q j,w j)) atTop (𝓝 0)) :
      ∃ B, boundaryValue x hn B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x (p (φ j)) < A :=
    ⟨0,.inl rfl,fun A hA ↦ h.eventually (gt_mem_nhds hA)⟩
  have hr (h : Tendsto (fun j ↦ 1/(sqrt (q j)*u j)) atTop atTop ∨ Tendsto c atTop (cocompact ℝ)) :=
    hz (SS3Normal.remote_ends x hn hQ hW hU h)
  have hOrd : s =ᶠ[atTop] (fun j ↦ 1/(sqrt (q j)*u j)) :=
    (hS.and hQ).mono fun _ h ↦ (inverse_cancel h.1 (by linarith [h.2])).symm
  generalize z.1 = zc at hc
  generalize z.2.1 = zs at hs
  generalize z.2.2.1 = zq at hq
  cases zc using EReal.rec with
  | bot =>
    exact .inr (hr (.inr ((EReal.tendsto_coe_nhds_bot_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left))))
  | top =>
    exact .inr (hr (.inr ((EReal.tendsto_coe_nhds_top_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right))))
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    cases zs using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hS.and ((EReal.tendsto_coe_nhds_bot_iff.mp hs).eventually_le_atBot 0)).exists
      exact (hj.not_ge hbad).elim
    | top => exact .inr (hr (.inl ((EReal.tendsto_coe_nhds_top_iff.mp hs).congr' hOrd)))
    | coe a =>
      have ha := EReal.tendsto_coe.mp hs
      have ha' := ge_of_tendsto ha (hS.mono fun _ h ↦ h.le)
      have hh (b : Option ℝ) (hb : ∀ v, b = some v → 2 ≤ v) (hql : shapeLimit q atTop b)
          (ha₀ : 0 < a) (left : Bool) (h : w₀ = (if left then 1 else 0)) :
          ∃ B, boundaryValue x hn B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x (p (φ j)) < A :=
        ⟨_,.inr (.inr (.inr (.inl ⟨a,ha₀,b,hb,left,rfl⟩))),
          (extreme_half_envelope x hn ha₀ hy ha hQ hql left
            (tendsto_nhdsWithin_iff.mpr ⟨h ▸ hw',hW⟩)).1⟩
      cases zq using EReal.rec with
      | bot =>
        obtain ⟨j,hj,hbad⟩ := (hQ.and ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
        exact (hj.not_ge hbad).elim
      | top =>
        have hq' := EReal.tendsto_coe_nhds_top_iff.mp hq
        rcases ha'.eq_or_lt with hEq | ha₀
        · subst a
          have hx : ∃ i, x i ≠ y := by
            by_contra! h
            have hE := he y
            rw [TDist.exponent_all_tied x y 2 h] at hE
            have hN : (0 : ℝ) < n := by exact_mod_cast hn
            linarith
          have hs₀ : Tendsto s atTop (𝓝[>] (0 : ℝ)) := tendsto_nhdsWithin_iff.mpr ⟨ha,hS⟩
          have hs' := hs₀.congr' hOrd
          exact .inr (hz (zero_width_normal_corner x hq' hy hs' hW hU hx))
        · have hnone (v : ℝ) (hv : (none : Option ℝ) = some v) : 2 ≤ v := by cases hv
          rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hw₀ with h | h | h
          · exact .inr (hh none hnone hq' ha₀ false h)
          · exact .inr (hh none hnone hq' ha₀ true h)
          · have hN := n_trace x ha₀ h hy ha hq' hw'
            exact .inr ⟨_,.inr (.inl ⟨y,a,ha₀,w₀,h,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
      | coe b =>
        have hb := EReal.tendsto_coe.mp hq
        have hb' := ge_of_tendsto hb (hQ.mono fun _ ht ↦ ht.le)
        rcases ha'.eq_or_lt with hEq | ha₀
        · subst a
          have hu := collapse_inverse (tendsto_nhdsWithin_iff.mpr ⟨ha,hS⟩) hb
            (hQ.mono fun _ h ↦ by linarith)
          have h := freeMean_collapse x y hb' hb hy hu hw' hQ hW
          rcases hb'.eq_or_lt with hEq | hb₀
          · subst b
            rcases (he y).eq_or_lt with he' | he'
            · exact .inr ⟨_,.inr (.inr (.inr (.inr ⟨y,he'.symm,w₀,hw₀,rfl⟩))),
                (h.2 rfl he'.symm).1⟩
            · exact .inr (hz (h.1 he'))
          · exact .inr (hz (h.1 (exponent_pos_above x hn y hb₀ (he y))))
        · have hsome (v : ℝ) (hv : some b = some v) : 2 ≤ v := Option.some.inj hv ▸ hb'
          rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hw₀ with h | h | h
          · exact .inr (hh (some b) hsome ⟨hb',hb⟩ ha₀ false h)
          · exact .inr (hh (some b) hsome ⟨hb',hb⟩ ha₀ true h)
          · rcases hb'.eq_or_lt with heq | hb₀
            · subst b
              have hT := d_trace x ha₀ h hy ha hb hw'
              exact .inr ⟨_,.inr (.inr (.inl ⟨y,a,ha₀,w₀,h,rfl⟩)),fun A hA ↦ hT.eventually (gt_mem_nhds hA)⟩
            · exact .inl ⟨(y,a,b,w₀),⟨mem_univ _,ha₀,hb₀,h⟩,
                hy.prodMk_nhds (ha.prodMk_nhds (hb.prodMk_nhds hw'))⟩

private theorem boundary_trace (x : Fin n → ℝ) (hn : 0 < n) {B M : ℝ}
    (hb : boundaryValue x hn B) (hM : ∀ p ∈ domain, objective x p ≤ M) : B ≤ M := by
  let D := Ioo (0 : ℝ) (1/4)
  let l := 𝓝[D] (0 : ℝ)
  have hl : l.NeBot := mem_closure_iff_nhdsWithin_neBot.mp
    (by change (0 : ℝ) ∈ closure (Ioo 0 (1/4))
        rw [closure_Ioo (by norm_num : (0 : ℝ) ≠ 1/4)]
        norm_num)
  have ht : ∀ᶠ t in l, t ∈ D := self_mem_nhdsWithin
  have h0 : Tendsto (fun t : ℝ ↦ t) l (𝓝 0) := nhdsWithin_le_nhds
  have h0' : Tendsto (fun t : ℝ ↦ t) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨h0,ht.mono fun _ h ↦ h.1⟩
  let skew (a t : ℝ) := (1-2*t)*a+t
  have hs₀ (a : ℝ) : Tendsto (skew a) l (𝓝 a) := by
    have hC : Continuous (skew a) := by unfold skew; fun_prop
    have h := hC.continuousAt.tendsto.comp h0
    have he : skew a 0 = a := by simp [skew]
    rw [he] at h
    exact h
  have hs₁ (a : ℝ) (ha : a ∈ Icc 0 1) : ∀ᶠ t in l, skew a t ∈ Ioo 0 1 := by
    filter_upwards [ht] with t ht
    have h₀ : 0 < t := ht.1
    have h₁ : t < 1/4 := ht.2
    unfold skew
    constructor
    · exact add_pos_of_nonneg_of_pos (mul_nonneg (by linarith) ha.1) h₀
    · have hh := mul_le_mul_of_nonneg_left ha.2 (show 0 ≤ 1-2*t by linarith)
      linarith
  let Q (t : ℝ) := 2+t
  have hQ : Tendsto Q l (𝓝 2) := by simpa only [add_zero] using h0.const_add 2
  have hQ' : ∀ᶠ t in l, 2 < Q t := ht.mono fun _ h ↦ lt_add_of_pos_right _ h.1
  rcases hb with rfl | ⟨c,s,hs,w,hw,rfl⟩ | ⟨c,s,hs,w,hw,rfl⟩ |
    ⟨s,hs,b,hb,left,rfl⟩ | ⟨y,he,w,hw,rfl⟩
  · exact (exp_pos _).le.trans (hM (0,1,3,1/2) (by norm_num [domain]))
  · have h := n_trace x hs hw (c := fun _ : ℝ ↦ c) tendsto_const_nhds
      (s := fun _ ↦ s) tendsto_const_nhds (q := id) tendsto_id (w := fun _ ↦ w) tendsto_const_nhds
    exact le_of_tendsto h ((eventually_gt_atTop 2).mono fun q hq ↦ hM (c,s,q,w) ⟨mem_univ _,hs,hq,hw⟩)
  · have h := d_trace x hs hw (c := fun _ : ℝ ↦ c) tendsto_const_nhds
      (s := fun _ ↦ s) tendsto_const_nhds hQ (w := fun _ ↦ w) tendsto_const_nhds
    exact le_of_tendsto h (hQ'.mono fun t ht ↦ hM (c,s,Q t,w) ⟨mem_univ _,hs,ht,hw⟩)
  · let a : ℝ := if left then 1 else 0
    have ha : a ∈ Icc (0 : ℝ) 1 := by cases left <;> norm_num [a]
    have hw : Tendsto (skew a) l (𝓝[Ioo 0 1] a) :=
      tendsto_nhdsWithin_iff.mpr ⟨hs₀ a,hs₁ a ha⟩
    let q (t : ℝ) : ℝ := match b with
      | none => 2+1/t
      | some q₀ => q₀+t
    have hq : ∀ᶠ t in l, 2 < q t := by
      cases b with
      | none => exact ht.mono fun t ht ↦ lt_add_of_pos_right _ (one_div_pos.mpr ht.1)
      | some b => exact ht.mono fun t ht ↦ (hb b rfl).trans_lt (lt_add_of_pos_right _ ht.1)
    have hql : shapeLimit q l b := by
      cases b with
      | none =>
        have hInv : Tendsto (fun t : ℝ ↦ 1/t) l atTop := by
          simp only [one_div]
          exact h0'.inv_tendsto_nhdsGT_zero
        exact tendsto_atTop_add_const_left _ 2 hInv
      | some b => exact ⟨hb b rfl,by simpa only [add_zero] using h0.const_add b⟩
    obtain ⟨e,_,hlim⟩ := (extreme_half_envelope x hn hs (c := fun _ ↦ 0) tendsto_const_nhds
      (s := fun _ ↦ s) tendsto_const_nhds hq hql left hw).2
    exact le_of_tendsto hlim ((hq.and (hs₁ a ha)).mono
      fun t h ↦ hM (e,s,q t,skew a t) ⟨mem_univ _,hs,h.1,h.2⟩)
  · let U (t : ℝ) := 1/t
    have hu : Tendsto U l atTop := by
      unfold U
      simp only [one_div]
      exact h0'.inv_tendsto_nhdsGT_zero
    have hr : Tendsto (fun t ↦ (Q t-2)*log (U t)) l (𝓝 0) := by
      have h : Tendsto (fun t : ℝ ↦ t*log t) l (𝓝 0) := by
        have hh := continuous_mul_log.continuousAt.tendsto.comp h0
        rw [zero_mul] at hh
        exact hh
      have hh := h.neg
      rw [neg_zero] at hh
      apply hh.congr
      intro t
      simp only [Q,U,add_sub_cancel_left,one_div,log_inv,mul_neg]
    have h := ((freeMean_collapse x y le_rfl hQ (c := fun _ ↦ y) tendsto_const_nhds
      hu (hs₀ w) hQ' (hs₁ w hw)).2 rfl he).2 hr
    let S (t : ℝ) := denominatorInverse (U t) (Q t)
    apply le_of_tendsto h
    filter_upwards [hQ',hs₁ w hw,ht] with t hq hw ht
    have hu : 0 < U t := one_div_pos.mpr ht.1
    have hq₀ : 0 < Q t := by linarith
    have hs : 0 < S t := inverse_pos hu hq₀
    have hE : denominatorInverse (S t) (Q t) = U t := inverse_cancel hu hq₀
    have hh := hM (y,S t,Q t,skew w t) ⟨mem_univ _,hs,hq,hw⟩
    simpa only [objective,SS3HeldSkew.objective,hE] using hh

private theorem negative_unbounded (x : Fin n → ℝ) (hn : 0 < n) {y : ℝ}
    (he : TDist.exponent x y 2 < 0) : ¬ BddAbove (objective x '' domain) := by
  have hw : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  intro h
  apply (SS3HeldSkew.failure x hn hw).1.mpr ⟨y,he⟩
  obtain ⟨B,hB⟩ := h
  refine ⟨B,?_⟩
  rintro _ ⟨p,hp,rfl⟩
  exact hB ⟨(p.1,p.2.1,p.2.2,1/2),⟨mem_univ _,hp.2.1,hp.2.2,hw⟩,rfl⟩

/-- The unrestricted envelope classifies unboundedness and bounded
nonattainment at the four named kinds of exclusion. -/
theorem envelope_failure (x : Fin n → ℝ) (hn : 0 < n) :
    let D := domain
    let f := objective x
    let F := {B | boundaryValue x hn B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro h
      by_contra! he
      exact h (SS3Sequence.bddAbove (continuous_objective x) (exhausts x hn he))
    · rintro ⟨y,hy⟩
      exact negative_unbounded x hn hy
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x) (exhausts x hn he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x hn hb hM)

/-- The bounded unrestricted envelope admits a fit exactly when a
finite score zero matches or beats every excluded height. -/
theorem envelope_criterion (x : Fin n → ℝ) (hn : 0 < n) :
    (∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objective x '' domain) :=
      ⟨objective x p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_univ.prod (isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioo))
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x hn hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he (y : ℝ) : 0 ≤ TDist.exponent x y 2 :=
      le_of_not_gt fun h ↦ (envelope_failure x hn).1.mpr ⟨y,h⟩ hbound
    exact SS3Sequence.max_of_witness (continuous_objective x) (exhausts x hn he) hp hb


/-- Under strict subcritical mass, a finite witness above supplied
bounds for the normal, shape-two and both half profiles proves
attainment. Establishing those bounds for a particular sample is
a separate mathematical obligation. -/
theorem strict_mass_witness (x : Fin n → ℝ) (hn : 0 < n)
    (he : ∀ y, 0 < TDist.exponent x y 2) {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain)
    {N D H : ℝ} (hw : max N (max D H) < objective x p)
    (hN : ∀ c s w, 0 < s → w ∈ Ioo 0 1 → normalValue x w c (1/s) ≤ N)
    (hD : ∀ c s w, 0 < s → w ∈ Ioo 0 1 → objective x (c,s,2,w) ≤ D)
    (hH : ∀ s > 0, ∀ b : Option ℝ, (∀ q, b = some q → 2 ≤ q) → ∀ left,
      halfHeight x hn s b left ≤ H) :
    ∃ z ∈ domain, IsMaxOn (objective x) domain z := by
  apply SS3Sequence.max_of_witness (continuous_objective x) (exhausts x hn fun y ↦ (he y).le) hp
  rintro B (rfl | ⟨c,s,hs,w,hsk,rfl⟩ | ⟨c,s,hs,w,hsk,rfl⟩ |
    ⟨s,hs,b,hb,left,rfl⟩ | ⟨y,hy,_,_,_⟩)
  · exact exp_nonneg _
  · exact ((hN c s w hs hsk).trans (le_max_left _ _)).trans hw.le
  · exact (((hD c s w hs hsk).trans (le_max_left _ _)).trans (le_max_right _ _)).trans hw.le
  · exact (((hH s hs b hb left).trans (le_max_right _ _)).trans (le_max_right _ _)).trans hw.le
  · exact ((he y).ne' hy).elim

/-- On support of size at most two, divergence occurs exactly when
the smaller of the two level counts is below one third of the sample.
A zero count covers the constant-sample branch. -/
theorem two_level_divergence (x : Fin n → ℝ) (hn : 0 < n) {a b : ℝ} (hab : a ≠ b)
    (hs : ∀ i, x i = a ∨ x i = b) :
    (¬ BddAbove (objective x '' domain)) ↔
      3 * min (TDist.multiplicity x a) (TDist.multiplicity x b) < n := by
  classical
  have hset : (Finset.univ.filter fun i ↦ x i ≠ a) =
      (Finset.univ.filter fun i ↦ x i = b) := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_univ,true_and]
    exact ⟨fun h ↦ (hs i).resolve_left h,fun h ↦ by rw [h]; exact hab.symm⟩
  have hcount : TDist.multiplicity x a + TDist.multiplicity x b = n := by
    unfold TDist.multiplicity
    rw [← hset,Finset.card_filter_add_card_filter_not]
    simp
  have hmass (y : ℝ) : TDist.exponent x y 2 < 0 ↔ 2*n < 3*TDist.multiplicity x y := by
    have h : TDist.exponent x y 2 < 0 ↔ (2 : ℝ)*n < 3*TDist.multiplicity x y := by
      unfold TDist.exponent
      constructor <;> intro ht <;> linarith
    exact h.trans (by exact_mod_cast Iff.rfl)
  rw [(envelope_failure x hn).1]
  constructor
  · rintro ⟨y,hy⟩
    have hy' := (hmass y).mp hy
    by_cases ha : y = a
    · subst y
      have hm : min (TDist.multiplicity x a) (TDist.multiplicity x b) ≤ TDist.multiplicity x b :=
        min_le_right _ _
      omega
    by_cases hb : y = b
    · subst y
      have hm : min (TDist.multiplicity x a) (TDist.multiplicity x b) ≤ TDist.multiplicity x a :=
        min_le_left _ _
      omega
    have hz : TDist.multiplicity x y = 0 := by
      unfold TDist.multiplicity
      simp [show ∀ i, x i ≠ y from fun i h ↦ (hs i).elim
        (fun h' ↦ ha (h.symm.trans h')) (fun h' ↦ hb (h.symm.trans h'))]
    omega
  · intro h
    rcases le_total (TDist.multiplicity x a) (TDist.multiplicity x b) with hle | hle
    · rw [min_eq_left hle] at h
      exact ⟨b,(hmass b).mpr (by omega)⟩
    · rw [min_eq_right hle] at h
      exact ⟨a,(hmass a).mpr (by omega)⟩

end
end UnivariateML.SS3AllFree

end
