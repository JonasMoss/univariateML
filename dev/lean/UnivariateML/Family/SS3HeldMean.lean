module

public import UnivariateML.Family.SS3VariableHalf
public import UnivariateML.Family.SS3HeldMeanSkew
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false

/-! # Skew Student with only mean held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMean

open SS3HeldShapeSkew SS3Collapse SS3Normal SS3FreeWidthCollapse SS3VariableHalf TwoPieceStudent

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 2 ×ˢ Ioo 0 1)

def objective (x : Fin n → ℝ) (μ : ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  SS3HeldMeanSkew.objective x μ p.2.2 (p.1,p.2.1)

def halfMomentAt : Option ℝ → ℝ
  | some q => sqrt q * halfMoment q
  | none => normalHalfMoment

def halfFace (x : Fin n → ℝ) (μ s : ℝ) (b : Option ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  let m := if left then -μ else μ
  let c := m - halfMomentAt b*s
  if ∀ i, c ≤ y i then broadAt y c s b else 0

private theorem moment_tendsto {ι : Type*} {l : Filter ι} {q : ι → ℝ} {b : Option ℝ}
    (hb : shapeLimit q l b) :
    Tendsto (fun t ↦ sqrt (q t)*halfMoment (q t)) l (𝓝 (halfMomentAt b)) := by
  cases b with
  | none => exact halfMoment_limit.comp hb
  | some q₀ =>
    have h : Tendsto q l (𝓝 q₀) := hb.2
    exact h.sqrt.mul ((halfMoment_continuousAt (by linarith [hb.1])).tendsto.comp h)

private theorem moment_pos {b : Option ℝ} (hb : ∀ q, b = some q → 2 ≤ q) :
    0 < halfMomentAt b := by
  cases b with
  | none => exact sqrt_pos.2 (by positivity)
  | some q =>
    have hq : 2 ≤ q := hb q rfl
    exact mul_pos (sqrt_pos.2 (by linarith))
      (div_pos (Gamma_pos_of_pos (by linarith))
        (mul_pos (sqrt_pos.2 pi_pos) (Gamma_pos_of_pos (by linarith))))

private theorem objective_reflect (x : Fin n → ℝ) (μ s q w : ℝ) :
    objective (fun i ↦ -x i) (-μ) (s,q,1-w) = objective x μ (s,q,w) := by
  have h : SS3HeldMeanSkew.join (-μ) (1-w) s q = -SS3HeldMeanSkew.join μ w s q := by
    unfold SS3HeldMeanSkew.join
    ring
  simp only [objective,SS3HeldMeanSkew.objective,SS3HeldSkew.objective,h]
  exact SS3HeldShapeSd.value_reflect x q w _ _

/-- At any finite positive width, the held-mean half profile has full
contact height for finite shape, at shape two, and at the normal end.
Adjusting width keeps all tied contacts on the broad side. -/
theorem half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {s q w : ι → ℝ} {a : ℝ} {b : Option ℝ} (ha : 0 < a)
    (hs : Tendsto s l (𝓝 a)) (hq : ∀ᶠ t in l, 2 < q t) (hb : shapeLimit q l b)
    (left : Bool) (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    (∀ B > halfFace x μ a b left, ∀ᶠ t in l, objective x μ (s t,q t,w t) < B) ∧
    ∃ S : ι → ℝ, Tendsto S l (𝓝 a) ∧
      Tendsto (fun t ↦ objective x μ (S t,q t,w t)) l (𝓝 (halfFace x μ a b left)) := by
  have hM := moment_tendsto hb
  have hM₀ : 0 < halfMomentAt b :=
    moment_pos (by intro q h; subst b; exact hb.1)
  have right (y : Fin n → ℝ) (m : ℝ) {w : ι → ℝ}
      (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
      (∀ B > halfFace y m a b false, ∀ᶠ t in l, objective y m (s t,q t,w t) < B) ∧
      ∃ S : ι → ℝ, Tendsto S l (𝓝 a) ∧
        Tendsto (fun t ↦ objective y m (S t,q t,w t)) l (𝓝 (halfFace y m a b false)) := by
    let c := m-halfMomentAt b*a
    let M (t : ι) := sqrt (q t)*halfMoment (q t)*(1-2*w t)
    have hW := (tendsto_nhdsWithin_iff.mp hw).1
    have hML : Tendsto M l (𝓝 (halfMomentAt b)) := by
      simpa only [mul_zero,sub_zero,mul_one] using hM.mul ((hW.const_mul 2).const_sub 1)
    have common {S : ι → ℝ} (hS : Tendsto S l (𝓝 a)) :
        (∀ B > halfFace y m a b false, ∀ᶠ t in l, objective y m (S t,q t,w t) < B) ∧
        ((∀ᶠ t in l, ∀ i, SS3HeldMeanSkew.join m (w t) (S t) (q t) ≤ y i) →
          Tendsto (fun t ↦ objective y m (S t,q t,w t)) l (𝓝 (halfFace y m a b false))) := by
      have hc : Tendsto (fun t ↦ SS3HeldMeanSkew.join m (w t) (S t) (q t)) l (𝓝 c) :=
        (hML.mul hS).const_sub m
      have hSW : Tendsto (fun t ↦ S t*(1-w t)) l (𝓝 a) := by
        have h := hS.mul (hW.const_sub 1)
        rwa [sub_zero,mul_one] at h
      have h := right_half_envelope y ha hc hS hq hw (broadAt_limit y ha hc hSW hb)
      change _ at h
      by_cases ht : ∀ i, c ≤ y i
      · have h0 : halfFace y m a b false = broadAt y c a b := by
          change (if ∀ i, c ≤ y i then broadAt y c a b else 0) = _
          rw [ite_eq_left ht]
        rw [h0]
        exact ⟨h.1,h.2.1⟩
      · have h0 : halfFace y m a b false = 0 := by
          change (if ∀ i, c ≤ y i then broadAt y c a b else 0) = _
          rw [ite_eq_right ht]
        rw [h0]
        push Not at ht
        have hz := h.2.2 ht
        exact ⟨fun B hB ↦ hz.eventually (gt_mem_nhds hB), fun _ ↦ hz⟩
    constructor
    · exact (common hs).1
    · let S (t : ι) := halfMomentAt b*a/M t
      have hS : Tendsto S l (𝓝 a) := by
        have h := (tendsto_const_nhds (x := halfMomentAt b*a)).div hML hM₀.ne'
        rw [mul_div_cancel_left₀ _ hM₀.ne'] at h
        exact h
      have he : ∀ᶠ t in l, SS3HeldMeanSkew.join m (w t) (S t) (q t) = c := by
        filter_upwards [hML.eventually (lt_mem_nhds hM₀)] with t ht
        change m-M t*(halfMomentAt b*a/M t) = c
        rw [mul_div_cancel₀ _ (ne_of_gt ht)]
      refine ⟨S,hS,?_⟩
      by_cases ht : ∀ i, c ≤ y i
      · exact (common hS).2 (he.mono fun t h i ↦ h.symm ▸ ht i)
      · have h0 : halfFace y m a b false = 0 := by
          change (if ∀ i, c ≤ y i then broadAt y c a b else 0) = _
          rw [ite_eq_right ht]
        rw [h0]
        apply tendsto_order.2
        refine ⟨fun r hr ↦ .of_forall fun t ↦ hr.trans (exp_pos _),?_⟩
        intro r hr
        exact (common hS).1 r (h0 ▸ hr)
  cases left
  · exact right x μ hw
  · let y := fun i ↦ -x i
    obtain ⟨h,S,hS,ht⟩ := right y (-μ) (reflect_filter hw)
    refine ⟨?_, S,hS,?_⟩
    · intro B hB
      filter_upwards [h B hB] with t ht
      rwa [objective_reflect] at ht
    · exact ht.congr fun t ↦ objective_reflect x μ (S t) (q t) (w t)


def boundaryValue (x : Fin n → ℝ) (μ B : ℝ) : Prop :=
  B = 0 ∨ (∃ s > 0, ∃ w ∈ Ioo 0 1,
    B = normalValue x w (μ-normalHalfMoment*(1-2*w)*s) (1/s)) ∨
    (∃ s > 0, ∃ w ∈ Ioo 0 1, B = objective x μ (s,2,w)) ∨
    (∃ s > 0, ∃ b : Option ℝ, (∀ q, b = some q → 2 ≤ q) ∧ ∃ left,
      B = halfFace x μ s b left) ∨
    (TDist.exponent x μ 2 = 0 ∧ ∃ w ∈ Icc 0 1, B = heldMeanHeight x μ 2 w)

private theorem continuous_objective (x : Fin n → ℝ) (μ : ℝ) :
    ContinuousOn (objective x μ) domain := by
  intro p hp
  have hs : 0 < p.1 := hp.1
  have hq : 2 < p.2.1 := hp.2.1
  have hq₀ : 0 < p.2.1 := by linarith
  have hw : p.2.2 ∈ Ioo (0 : ℝ) 1 := hp.2.2
  have hS : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.1) p := by fun_prop
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.1) p := by fun_prop
  have hW : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.2) p := by fun_prop
  have hSqrt := (hasDerivAt_sqrt hq₀.ne').differentiableAt.comp p hQ
  have hM := (SS3VariableShape.halfMoment_differentiableAt (by linarith : 1 < p.2.1)).comp p hQ
  have hU : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ SS3HeldSkew.denominatorInverse p.1 p.2.1) p := by
    unfold SS3HeldSkew.denominatorInverse
    simp only [one_div]
    change DifferentiableAt ℝ (((sqrt ∘ fun p : ℝ × ℝ × ℝ ↦ p.2.1) * Prod.fst)⁻¹) p
    exact (hSqrt.mul hS).inv (mul_ne_zero (sqrt_pos.2 hq₀).ne' hs.ne')
  have hC : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ SS3HeldMeanSkew.join μ p.2.2 p.1 p.2.1) p := by
    unfold SS3HeldMeanSkew.join
    exact (((hSqrt.mul hM).mul ((hW.const_mul 2).const_sub 1)).mul hS).const_sub μ
  have hu : 0 < SS3HeldSkew.denominatorInverse p.1 p.2.1 := by
    unfold SS3HeldSkew.denominatorInverse
    positivity
  exact (SS3VariableShape.value_differentiableAt x hQ hC hU hW hq₀ hu hw).continuousAt.continuousWithinAt

private theorem normal_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {s q w : ι → ℝ} {a w₀ : ℝ} (ha : 0 < a) (hw₀ : w₀ ∈ Ioo 0 1)
    (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ objective x μ (s t,q t,w t)) l
      (𝓝 (normalValue x w₀ (μ-normalHalfMoment*(1-2*w₀)*a) (1/a))) := by
  have hC : Tendsto (fun t ↦ SS3HeldMeanSkew.join μ (w t) (s t) (q t)) l
      (𝓝 (μ-normalHalfMoment*(1-2*w₀)*a)) :=
    ((((halfMoment_limit.comp hq).mul ((hw.const_mul 2).const_sub 1)).mul hs).const_sub μ)
  have hA : Tendsto (fun t ↦ 1/s t) l (𝓝 (1/a)) :=
    (tendsto_const_nhds (x := (1 : ℝ))).div hs ha.ne'
  apply (moving_normal_face x (one_div_pos.mpr ha) hw₀ hq hC hA hw).congr
  intro t
  unfold objective SS3HeldMeanSkew.objective SS3HeldSkew.objective SS3HeldSkew.denominatorInverse
  simp only [div_div, mul_comm (s t)]

private theorem t2_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {s q w : ι → ℝ} {a w₀ : ℝ} (ha : 0 < a) (hw₀ : w₀ ∈ Ioo 0 1)
    (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l (𝓝 2)) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ objective x μ (s t,q t,w t)) l (𝓝 (objective x μ (a,2,w₀))) := by
  have hm := moment_tendsto (b := some (2 : ℝ)) ⟨le_rfl,hq⟩
  have hJ := (((hm.mul ((hw.const_mul 2).const_sub 1)).mul hs).const_sub μ)
  have hu : 0 < SS3HeldSkew.denominatorInverse a 2 := by
    unfold SS3HeldSkew.denominatorInverse
    positivity
  have hU : Tendsto (fun t ↦ SS3HeldSkew.denominatorInverse (s t) (q t)) l
      (𝓝 (SS3HeldSkew.denominatorInverse a 2)) :=
    (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul hs)
      (mul_pos (sqrt_pos.2 (by norm_num : (0 : ℝ) < 2)) ha).ne'
  exact SS3VariableShape.finite_shape_face x (by norm_num) hu hw₀ hq hJ hU hw

private theorem collapse_eq (x : Fin n → ℝ) (μ s q w : ℝ) :
    objective x μ (s,q,w) = value x q w
      (heldMeanJoin μ q (SS3HeldSkew.denominatorInverse s q) w, SS3HeldSkew.denominatorInverse s q) := by
  unfold objective SS3HeldMeanSkew.objective SS3HeldSkew.objective SS3HeldMeanSkew.join
    heldMeanJoin meanOffset SS3HeldSkew.denominatorInverse
  simp only [one_div,div_inv_eq_mul]
  congr 2
  ring

private theorem width_ends {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ)
    {s q w : ι → ℝ} (hs : Tendsto s l atTop)
    (hq : ∀ᶠ t in l, 2 < q t) (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
    Tendsto (fun t ↦ objective x μ (s t,q t,w t)) l (𝓝 0) := by
  let u (t : ι) := SS3HeldSkew.denominatorInverse (s t) (q t)
  have hpos := hs.eventually_gt_atTop 0
  have hu : ∀ᶠ t in l, 0 < u t := (hpos.and hq).mono fun t h ↦ by
    unfold u SS3HeldSkew.denominatorInverse
    have hp : 0 < q t := by linarith [h.2]
    exact one_div_pos.mpr (mul_pos (sqrt_pos.2 hp) h.1)
  apply SS3Normal.remote_ends x hn hq hw hu
  refine .inl (hs.congr' ?_)
  filter_upwards [hpos,hq] with t hs hq
  unfold u SS3HeldSkew.denominatorInverse
  field_simp [hs.ne',(sqrt_pos.2 (by linarith : 0 < q t)).ne']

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

/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objective x μ) (boundaryValue x μ) := by
  intro p hp
  let f : ℕ → EReal × EReal × EReal := fun j ↦ ((p j).1,(p j).2.1,(p j).2.2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let s := fun j ↦ (p (φ j)).1
  let q := fun j ↦ (p (φ j)).2.1
  let w := fun j ↦ (p (φ j)).2.2
  let u := fun j ↦ SS3HeldSkew.denominatorInverse (s j) (q j)
  have hS : ∀ᶠ j in atTop, 0 < s j := .of_forall fun j ↦ (hp (φ j)).1
  have hQ : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2.1
  have hW : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2.2
  have hs : Tendsto (fun j ↦ (s j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2.2) :=
    ((continuous_snd.comp continuous_snd).tendsto z).comp hf
  obtain ⟨w₀,hw₀,hw'⟩ := closed_skew hw hW
  refine ⟨φ,hφ,?_⟩
  have hz (h : Tendsto (fun j ↦ objective x μ (s j,q j,w j)) atTop (𝓝 0)) :
      ∃ B, boundaryValue x μ B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x μ (p (φ j)) < A :=
    ⟨0,.inl rfl,fun A hA ↦ h.eventually (gt_mem_nhds hA)⟩
  generalize z.1 = zs at hs
  generalize z.2.1 = zq at hq
  cases zs using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hS.and ((EReal.tendsto_coe_nhds_bot_iff.mp hs).eventually_le_atBot 0)).exists
    exact (hj.not_ge hbad).elim
  | top =>
    exact .inr (hz (width_ends x hn μ (EReal.tendsto_coe_nhds_top_iff.mp hs) hQ hW))
  | coe a =>
    have ha := EReal.tendsto_coe.mp hs
    have ha' := ge_of_tendsto ha (hS.mono fun _ h ↦ h.le)
    have hh (b : Option ℝ) (hb : ∀ v, b = some v → 2 ≤ v) (hql : shapeLimit q atTop b)
        (ha₀ : 0 < a) (left : Bool) (h : w₀ = (if left then 1 else 0)) :
        ∃ B, boundaryValue x μ B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x μ (p (φ j)) < A :=
      ⟨_,.inr (.inr (.inr (.inl ⟨a,ha₀,b,hb,left,rfl⟩))),
        (half_envelope x μ ha₀ ha hQ hql left (tendsto_nhdsWithin_iff.mpr ⟨h ▸ hw',hW⟩)).1⟩
    cases zq using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hQ.and ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      have hq' := EReal.tendsto_coe_nhds_top_iff.mp hq
      rcases ha'.eq_or_lt with hEq | ha₀
      · subst a
        have hJ : Tendsto (fun j ↦ SS3HeldMeanSkew.join μ (w j) (s j) (q j)) atTop (𝓝 μ) := by
          have h := ((((halfMoment_limit.comp hq').mul ((hw'.const_mul 2).const_sub 1)).mul ha).const_sub μ)
          simpa only [SS3HeldMeanSkew.join, Function.comp_apply, mul_zero,sub_zero] using h
        have hu : ∀ᶠ j in atTop, 0 < u j := (hQ.and hS).mono fun j h ↦ by
          unfold u SS3HeldSkew.denominatorInverse
          have hp : 0 < q j := by linarith [h.1]
          exact one_div_pos.mpr (mul_pos (sqrt_pos.2 hp) h.2)
        have hs' : Tendsto (fun j ↦ 1/(sqrt (q j)*u j)) atTop (𝓝[>] 0) := by
          apply (tendsto_nhdsWithin_iff.mpr ⟨ha,hS⟩).congr'
          filter_upwards [hQ,hS] with j hq hs
          unfold u SS3HeldSkew.denominatorInverse
          field_simp [hs.ne',(sqrt_pos.2 (by linarith : 0 < q j)).ne']
        have hx : ∃ i, x i ≠ μ := by
          by_contra! h
          rw [TDist.exponent_all_tied x μ 2 h] at he
          have hN : (0 : ℝ) < n := by exact_mod_cast hn
          linarith
        exact .inr (hz (zero_width_normal_corner x hq' hJ hs' hW hu hx))
      · have hnone (v : ℝ) (hv : (none : Option ℝ) = some v) : 2 ≤ v := by cases hv
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hw₀ with h | h | h
        · exact .inr (hh none hnone hq' ha₀ false h)
        · exact .inr (hh none hnone hq' ha₀ true h)
        · have hN := normal_trace x μ ha₀ h ha hq' hw'
          exact .inr ⟨_,.inr (.inl ⟨a,ha₀,w₀,h,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
    | coe b =>
      have hb := EReal.tendsto_coe.mp hq
      have hb' := ge_of_tendsto hb (hQ.mono fun _ ht ↦ ht.le)
      rcases ha'.eq_or_lt with hEq | ha₀
      · subst a
        have hu := SS3HeldSkew.collapse_inverse (tendsto_nhdsWithin_iff.mpr ⟨ha,hS⟩) hb
          (hQ.mono fun _ h ↦ by linarith)
        have hh := heldMean_collapse x μ hb' hb hu hw' hQ hW
        have hl (h : 0 < TDist.exponent x μ b) :
            Tendsto (fun j ↦ objective x μ (s j,q j,w j)) atTop (𝓝 0) :=
          (hh.1 h).congr fun j ↦ (collapse_eq x μ (s j) (q j) (w j)).symm
        rcases hb'.eq_or_lt with hEq | hb₀
        · subst b
          rcases he.eq_or_lt with he | he
          · exact .inr ⟨_,.inr (.inr (.inr (.inr ⟨he.symm,w₀,hw₀,rfl⟩))),fun A hA ↦
              ((hh.2 rfl he.symm).1 A hA).mono fun j h ↦ by rwa [collapse_eq]⟩
          · exact .inr (hz (hl he))
        · exact .inr (hz (hl (exponent_pos_above x hn μ hb₀ he)))
      · have hsome (v : ℝ) (hv : some b = some v) : 2 ≤ v := Option.some.inj hv ▸ hb'
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hw₀ with h | h | h
        · exact .inr (hh (some b) hsome ⟨hb',hb⟩ ha₀ false h)
        · exact .inr (hh (some b) hsome ⟨hb',hb⟩ ha₀ true h)
        · rcases hb'.eq_or_lt with hEq | hb₀
          · subst b
            have hT := t2_trace x μ ha₀ h ha hb hw'
            exact .inr ⟨_,.inr (.inr (.inl ⟨a,ha₀,w₀,h,rfl⟩)),fun A hA ↦ hT.eventually (gt_mem_nhds hA)⟩
          · exact .inl ⟨(a,b,w₀),⟨ha₀,hb₀,h⟩,ha.prodMk_nhds (hb.prodMk_nhds hw')⟩


private theorem boundary_trace (x : Fin n → ℝ) (μ : ℝ) {B M : ℝ}
    (hb : boundaryValue x μ B) (hM : ∀ p ∈ domain, objective x μ p ≤ M) : B ≤ M := by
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
  rcases hb with rfl | ⟨s,hs,w,hw,rfl⟩ | ⟨s,hs,w,hw,rfl⟩ | ⟨s,hs,b,hb,left,rfl⟩ | ⟨he,w,hw,rfl⟩
  · exact (exp_pos _).le.trans (hM (1,3,1/2) (by norm_num [domain]))
  · have h := normal_trace x μ hs hw (s := fun _ : ℝ ↦ s) tendsto_const_nhds
      (q := id) tendsto_id (w := fun _ ↦ w) tendsto_const_nhds
    exact le_of_tendsto h ((eventually_gt_atTop 2).mono fun q hq ↦ hM (s,q,w) ⟨hs,hq,hw⟩)
  · have h := t2_trace x μ hs hw (s := fun _ ↦ s) tendsto_const_nhds hQ (w := fun _ ↦ w) tendsto_const_nhds
    exact le_of_tendsto h (hQ'.mono fun t ht ↦ hM (s,Q t,w) ⟨hs,ht,hw⟩)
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
    obtain ⟨S,hS,hlim⟩ := (half_envelope x μ hs (s := fun _ ↦ s)
      tendsto_const_nhds hq hql left hw).2
    exact le_of_tendsto hlim ((hS.eventually (lt_mem_nhds hs)).and (hq.and (hs₁ a ha)) |>.mono
      fun t h ↦ hM (S t,q t,skew a t) ⟨h.1,h.2.1,h.2.2⟩)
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
    have h := ((heldMean_collapse x μ le_rfl hQ hu (hs₀ w) hQ' (hs₁ w hw)).2 rfl he).2 hr
    let S (t : ℝ) := SS3HeldSkew.denominatorInverse (U t) (Q t)
    apply le_of_tendsto h
    filter_upwards [hQ',hs₁ w hw,ht] with t hq hw ht
    have hu : 0 < U t := one_div_pos.mpr ht.1
    have hq₀ : 0 < Q t := by linarith
    have hs : 0 < S t := by unfold S SS3HeldSkew.denominatorInverse; positivity
    have hE : SS3HeldSkew.denominatorInverse (S t) (Q t) = U t := by
      unfold S SS3HeldSkew.denominatorInverse
      field_simp [(sqrt_pos.2 hq₀).ne',hu.ne']
    have hh := hM (S t,Q t,skew w t) ⟨hs,hq,hw⟩
    rwa [collapse_eq,hE] at hh

private theorem negative_unbounded (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ)
    (he : TDist.exponent x μ 2 < 0) : ¬ BddAbove (objective x μ '' domain) := by
  have hw : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  intro h
  apply (SS3HeldMeanSkew.failure x hn μ hw).1.mpr he
  obtain ⟨B,hB⟩ := h
  refine ⟨B,?_⟩
  rintro _ ⟨p,hp,rfl⟩
  exact hB ⟨(p.1,p.2,1/2),⟨hp.1,hp.2,hw⟩,rfl⟩

/-- At held mean, the normal and shape-two profiles, the two
full-contact half profiles, and point collapse exhaust the envelope. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) :
    let D := domain
    let f := objective x μ
    let F := {B | boundaryValue x μ B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro h
      by_contra! he
      exact h (SS3Sequence.bddAbove (continuous_objective x μ) (exhausts x hn μ he))
    · exact negative_unbounded x hn μ
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x μ) (exhausts x hn μ he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x μ hb hM)

/-- A finite held-mean score zero reaching the entire bounded envelope
is equivalent to attainment, including exact face ties. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) :
    (∃ p ∈ domain, IsMaxOn (objective x μ) domain p) ↔
      BddAbove (objective x μ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ) p = 0 ∧ ∀ B, boundaryValue x μ B → B ≤ objective x μ p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objective x μ '' domain) :=
      ⟨objective x μ p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioo)
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x μ hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he : 0 ≤ TDist.exponent x μ 2 :=
      le_of_not_gt fun h ↦ (failure x hn μ).1.mpr h hbound
    exact SS3Sequence.max_of_witness (continuous_objective x μ) (exhausts x hn μ he) hp hb

end
end UnivariateML.SS3HeldMean

end
