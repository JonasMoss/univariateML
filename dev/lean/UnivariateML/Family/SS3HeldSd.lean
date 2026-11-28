module

public import UnivariateML.Family.SS3VariableHalf
public import UnivariateML.Family.SS3LowerShape
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Skew Student with only standard deviation held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldSd

open SS3HeldShapeSkew SS3HeldMomentsShape SS3Collapse SS3Normal SS3VariableHalf
open TwoPieceStudent

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ × ℝ) := univ ×ˢ (Ioi 2 ×ˢ Ioo 0 1)

def objective (x : Fin n → ℝ) (σ : ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  value x p.2.1 p.2.2 (p.1,inverseWidth p.2.1 σ p.2.2)

def ordinaryWidth (σ q w : ℝ) : ℝ := 1/(sqrt q*inverseWidth q σ w)

def halfWidth (σ : ℝ) (b : Option ℝ) (left : Bool) : ℝ :=
  let a := if left then 1 else 0
  match b with
  | some q => ordinaryWidth σ q a
  | none => 1/normalInverseWidth σ a

def boundaryValue (x : Fin n → ℝ) (hn : 0 < n) (σ B : ℝ) : Prop :=
  B = 0 ∨ (∃ c w, w ∈ Ioo 0 1 ∧ B = normalValue x w c (normalInverseWidth σ w)) ∨
    (∃ b : Option ℝ, (∀ q, b = some q → 2 < q) ∧ ∃ left,
      B = halfHeight x hn (halfWidth σ b left) b left) ∨
    (∃ y, TDist.exponent x y 2 = 0 ∧ ∃ w ∈ Icc 0 1, B = freeMeanHeight x y 2 w)

private theorem inverse_pos {σ q w : ℝ} (hσ : 0 < σ) (hq : 2 < q) (hw : w ∈ Icc 0 1) :
    0 < inverseWidth q σ w := div_pos (sqrt_pos.2 (varianceFraction_pos hq hw)) hσ

private theorem normal_inv_pos {σ a : ℝ} (hσ : 0 < σ) (ha : a ∈ Icc 0 1) :
    0 < normalInverseWidth σ a := div_pos (sqrt_pos.2 (normalVariance_pos ha)) hσ

private theorem width_pos {σ q w : ℝ} (hσ : 0 < σ) (hq : 2 < q) (hw : w ∈ Icc 0 1) :
    0 < ordinaryWidth σ q w :=
  one_div_pos.mpr (mul_pos (sqrt_pos.2 (by linarith)) (inverse_pos hσ hq hw))

private theorem objective_eq (x : Fin n → ℝ) {σ q w c : ℝ}
    (hσ : 0 < σ) (hq : 2 < q) (hw : w ∈ Icc 0 1) :
    objective x σ (c,q,w) = SS3HeldSkew.objective x w (c,ordinaryWidth σ q w,q) := by
  have h := inverse_pos hσ hq hw
  have hq₀ := (sqrt_pos.2 (by linarith : 0 < q)).ne'
  unfold SS3HeldSkew.objective objective
  congr 2
  unfold SS3HeldSkew.denominatorInverse ordinaryWidth
  field_simp [hq₀,h.ne']

private theorem continuous_objective (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ContinuousOn (objective x σ) domain := by
  intro p hp
  have hq : 2 < p.2.1 := hp.2.1
  have hw : p.2.2 ∈ Ioo (0 : ℝ) 1 := hp.2.2
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.1) p := by fun_prop
  have hW : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.2) p := by fun_prop
  have hU := SS3VariableShape.inverseWidth_differentiableAt (σ := σ) hQ hW hq ⟨hw.1.le,hw.2.le⟩
  exact (SS3VariableShape.value_differentiableAt x hQ differentiableAt_fst hU hW
    (by linarith) (inverse_pos hσ hq ⟨hw.1.le,hw.2.le⟩) hw).continuousAt.continuousWithinAt

private theorem finite_width_limit {ι : Type*} {l : Filter ι} {σ b a : ℝ}
    (hσ : 0 < σ) (hb : 2 < b) (ha : a ∈ Icc 0 1) {q w : ι → ℝ}
    (hq : Tendsto q l (𝓝 b)) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ ordinaryWidth σ (q t) (w t)) l (𝓝 (ordinaryWidth σ b a)) := by
  have hM := ((halfMoment_continuousAt (by linarith : 1 < b)).tendsto.comp hq).pow 2
  have hD := hq.sub_const 2
  have hR := (tendsto_const_nhds (x := (1 : ℝ))).div hD (sub_pos.mpr hb).ne'
  have hZ := ((hw.const_mul 2).const_sub 1).pow 2
  have hV := ((hR.sub hM).mul hZ).add ((hw.mul (hw.const_sub 1)).div hD (sub_pos.mpr hb).ne')
  have hU := hV.sqrt.div_const σ
  unfold ordinaryWidth
  exact (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul hU)
    (mul_pos (sqrt_pos.2 (by linarith)) (inverse_pos hσ hb ha)).ne'

private theorem normal_width_limit {ι : Type*} {l : Filter ι} {σ a : ℝ}
    (hσ : 0 < σ) (ha : a ∈ Icc 0 1) {q w : ι → ℝ}
    (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ ordinaryWidth σ (q t) (w t)) l (𝓝 (1/normalInverseWidth σ a)) :=
  (tendsto_const_nhds (x := (1 : ℝ))).div (heldSd_width_limit hq hw) (normal_inv_pos hσ ha).ne'

private theorem normal_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {σ a y : ℝ}
    (hσ : 0 < σ) (ha : a ∈ Ioo 0 1) {q c w : ι → ℝ}
    (hq : Tendsto q l atTop) (hc : Tendsto c l (𝓝 y)) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ objective x σ (c t,q t,w t)) l
      (𝓝 (normalValue x a y (normalInverseWidth σ a))) := by
  have hA := heldSd_width_limit (σ := σ) hq hw
  have h := moving_normal_face x (normal_inv_pos hσ ⟨ha.1.le,ha.2.le⟩) ha hq hc hA hw
  apply h.congr'
  filter_upwards [hq.eventually_gt_atTop 2] with t ht
  simp only [objective, mul_div_cancel_left₀ _ (sqrt_pos.2 (by linarith : 0 < q t)).ne']

/-- With standard deviation held, both finite-shape half profiles and
the normal half corners use the compatible width and supporting extreme. -/
theorem half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ}
    (hσ : 0 < σ) {q c w : ι → ℝ} {y : ℝ} {b : Option ℝ}
    (hb : ∀ v, b = some v → 2 < v) (hql : shapeLimit q l b)
    (hq : ∀ᶠ t in l, 2 < q t) (hc : Tendsto c l (𝓝 y)) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    let B := halfHeight x hn (halfWidth σ b left) b left
    (∀ M > B, ∀ᶠ t in l, objective x σ (c t,q t,w t) < M) ∧
    ∃ e : ℝ, (∃ i, x i = e) ∧ Tendsto (fun t ↦ objective x σ (e,q t,w t)) l (𝓝 B) := by
  intro B
  let a : ℝ := if left then 1 else 0
  have ha : a ∈ Icc (0 : ℝ) 1 := by cases left <;> norm_num [a]
  have hW := tendsto_nhdsWithin_iff.mp hw
  have hs : Tendsto (fun t ↦ ordinaryWidth σ (q t) (w t)) l (𝓝 (halfWidth σ b left)) := by
    cases b with
    | none => exact normal_width_limit hσ ha hql hW.1
    | some q₀ => exact finite_width_limit hσ (hb q₀ rfl) ha hql.2 hW.1
  have hs₀ : 0 < halfWidth σ b left := by
    cases b with
    | none => exact one_div_pos.mpr (normal_inv_pos hσ ha)
    | some q₀ => exact width_pos hσ (hb q₀ rfl) ha
  have ht := extreme_half_envelope x hn hs₀ hc hs hq hql left hw
  have hEq (c : ι → ℝ) : (fun t ↦ SS3HeldSkew.objective x (w t)
      (c t,ordinaryWidth σ (q t) (w t),q t)) =ᶠ[l] (fun t ↦ objective x σ (c t,q t,w t)) := by
    filter_upwards [hq,hW.2] with t ht ht'
    exact (objective_eq x hσ ht ⟨ht'.1.le,ht'.2.le⟩).symm
  obtain ⟨e,he,he'⟩ := ht.2
  refine ⟨?_,e,he,he'.congr' (hEq (fun _ ↦ e))⟩
  intro M hM
  filter_upwards [ht.1 M hM,hEq c] with t ht hEq
  rwa [hEq] at ht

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
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ)
    (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x σ) (boundaryValue x hn σ) := by
  intro p hp
  let f : ℕ → EReal × EReal × EReal := fun j ↦ ((p j).1, (p j).2.1, (p j).2.2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let q := fun j ↦ (p (φ j)).2.1
  let w := fun j ↦ (p (φ j)).2.2
  have hQ : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2.1
  have hW : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2.2
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2.2) :=
    ((continuous_snd.comp continuous_snd).tendsto z).comp hf
  obtain ⟨a,ha,hw'⟩ := closed_skew hw hW
  refine ⟨φ,hφ,?_⟩
  have remote (ht : Tendsto c atTop (cocompact ℝ)) :
      ∃ B, boundaryValue x hn σ B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x σ (p (φ j)) < A := by
    have hu := (hQ.and hW).mono fun _ h ↦ inverse_pos hσ h.1 ⟨h.2.1.le,h.2.2.le⟩
    have h := SS3Normal.remote_ends x hn hQ hW hu (.inr ht)
    exact ⟨0,.inl rfl,fun A hA ↦ h.eventually (gt_mem_nhds hA)⟩
  generalize z.1 = zc at hc
  generalize z.2.1 = zq at hq
  cases zc using EReal.rec with
  | bot =>
    exact .inr (remote ((EReal.tendsto_coe_nhds_bot_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left)))
  | top =>
    exact .inr (remote ((EReal.tendsto_coe_nhds_top_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right)))
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    have hh (b : Option ℝ) (hb : ∀ v, b = some v → 2 < v) (hql : shapeLimit q atTop b)
        (left : Bool) (ha' : a = (if left then 1 else 0)) :
        ∃ B, boundaryValue x hn σ B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x σ (p (φ j)) < A :=
      ⟨_,.inr (.inr (.inl ⟨b,hb,left,rfl⟩)),
        (half_envelope x hn hσ hb hql hQ hy left (tendsto_nhdsWithin_iff.mpr ⟨ha' ▸ hw',hW⟩)).1⟩
    cases zq using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hQ.and ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      have hq' := EReal.tendsto_coe_nhds_top_iff.mp hq
      have hnone (v : ℝ) (hv : (none : Option ℝ) = some v) : 2 < v := by cases hv
      rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with h | h | h
      · exact .inr (hh none hnone hq' false h)
      · exact .inr (hh none hnone hq' true h)
      · have hN := normal_trace x hσ h hq' hy hw'
        exact .inr ⟨_,.inr (.inl ⟨y,a,h,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
    | coe b =>
      have hb := EReal.tendsto_coe.mp hq
      have hb' := ge_of_tendsto hb (hQ.mono fun _ ht ↦ ht.le)
      rcases hb'.eq_or_lt with hEq | hb₀
      · subst b
        have h := SS3LowerShape.freeMean_lower_shape x y hσ ha
          (tendsto_nhdsWithin_iff.mpr ⟨hb,hQ⟩) hw' hW hy
        rcases (he y).eq_or_lt with he | he
        · exact .inr ⟨_,.inr (.inr (.inr ⟨y,he.symm,a,ha,rfl⟩)),(h.2.1 he.symm).2⟩
        · exact .inr ⟨0,.inl rfl,fun A hA ↦ (h.1 he).eventually (gt_mem_nhds hA)⟩
      · have hsome (v : ℝ) (hv : some b = some v) : 2 < v := Option.some.inj hv ▸ hb₀
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with h | h | h
        · exact .inr (hh (some b) hsome ⟨hb₀.le,hb⟩ false h)
        · exact .inr (hh (some b) hsome ⟨hb₀.le,hb⟩ true h)
        · exact .inl ⟨(y,b,a),⟨mem_univ _,hb₀,h⟩,hy.prodMk_nhds (hb.prodMk_nhds hw')⟩


private theorem boundary_trace (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ)
    {B M : ℝ} (hb : boundaryValue x hn σ B) (hM : ∀ p ∈ domain, objective x σ p ≤ M) : B ≤ M := by
  let D := Ioo (0 : ℝ) (1/4)
  let l := 𝓝[D] (0 : ℝ)
  have hl : l.NeBot := mem_closure_iff_nhdsWithin_neBot.mp
    (by change (0 : ℝ) ∈ closure (Ioo 0 (1/4))
        rw [closure_Ioo (by norm_num : (0 : ℝ) ≠ 1/4)]
        norm_num)
  have ht : ∀ᶠ t in l, t ∈ D := self_mem_nhdsWithin
  have h0 : Tendsto (fun t : ℝ ↦ t) l (𝓝 0) := nhdsWithin_le_nhds
  let skew (a t : ℝ) := (1-2*t)*a+t
  have hs₀ (a : ℝ) : Tendsto (skew a) l (𝓝 a) := by
    have hC : Continuous (skew a) := by unfold skew; fun_prop
    have h := hC.continuousAt.tendsto.comp h0
    have he : skew a 0 = a := by simp [skew]
    rw [he] at h
    exact h
  have hs₁ (a : ℝ) (ha : a ∈ Icc 0 1) : ∀ᶠ t in l, skew a t ∈ Ioo 0 1 := by
    filter_upwards [ht] with t ht
    have ht₀ : 0 < t := ht.1
    have ht₁ : t < 1/4 := ht.2
    unfold skew
    constructor
    · exact add_pos_of_nonneg_of_pos (mul_nonneg (by linarith) ha.1) ht₀
    · have hh := mul_le_mul_of_nonneg_left ha.2 (show 0 ≤ 1-2*t by linarith)
      linarith
  rcases hb with rfl | ⟨c,w,hw,rfl⟩ | ⟨b,hb,left,rfl⟩ | ⟨y,hy,a,ha,rfl⟩
  · exact (exp_pos _).le.trans (hM (0,3,1/2) (by norm_num [domain]))
  · have h := normal_trace x hσ hw (q := id) tendsto_id (c := fun _ ↦ c) tendsto_const_nhds
      (w := fun _ ↦ w) tendsto_const_nhds
    exact le_of_tendsto h ((eventually_gt_atTop 2).mono fun q hq ↦ hM (c,q,w) ⟨mem_univ _,hq,hw⟩)
  · let a : ℝ := if left then 1 else 0
    have ha : a ∈ Icc (0 : ℝ) 1 := by cases left <;> norm_num [a]
    have hw : Tendsto (skew a) l (𝓝[Ioo 0 1] a) :=
      tendsto_nhdsWithin_iff.mpr ⟨hs₀ a,hs₁ a ha⟩
    let q (t : ℝ) : ℝ := match b with
      | none => 2+1/t
      | some q₀ => q₀
    have hq : ∀ᶠ t in l, 2 < q t := by
      cases b with
      | none => exact ht.mono fun t ht ↦ lt_add_of_pos_right _ (one_div_pos.mpr ht.1)
      | some q₀ => exact .of_forall fun _ ↦ hb q₀ rfl
    have hql : shapeLimit q l b := by
      cases b with
      | none =>
        have h0' : Tendsto (fun t : ℝ ↦ t) l (𝓝[>] 0) :=
          tendsto_nhdsWithin_iff.mpr ⟨h0,ht.mono fun _ h ↦ h.1⟩
        have hInv : Tendsto (fun t : ℝ ↦ 1/t) l atTop := by
          simp only [one_div]
          exact h0'.inv_tendsto_nhdsGT_zero
        exact tendsto_atTop_add_const_left _ 2 hInv
      | some q₀ => exact ⟨(hb q₀ rfl).le,tendsto_const_nhds⟩
    obtain ⟨e,_,he⟩ := (half_envelope x hn hσ hb hql hq
      (c := fun _ ↦ 0) tendsto_const_nhds left hw).2
    exact le_of_tendsto he ((hq.and (hs₁ a ha)).mono
      fun t h ↦ hM (e,q t,skew a t) ⟨mem_univ _,h.1,h.2⟩)
  · let q (t : ℝ) := 2+t
    have hqc : Tendsto q l (𝓝 2) := by
      simpa only [add_zero] using h0.const_add 2
    have hqp : ∀ᶠ t in l, 2 < q t := ht.mono fun t ht ↦ lt_add_of_pos_right _ ht.1
    have hq : Tendsto q l (𝓝[>] 2) := tendsto_nhdsWithin_iff.mpr ⟨hqc,hqp⟩
    have ht := (SS3LowerShape.freeMean_lower_shape x y hσ ha hq (hs₀ a)
      (hs₁ a ha) (c := fun _ ↦ y) tendsto_const_nhds).2.1 hy
    exact le_of_tendsto ht.1 ((hqp.and (hs₁ a ha)).mono
      fun t h ↦ hM (y,q t,skew a t) ⟨mem_univ _,h.1,h.2⟩)

private theorem negative_unbounded (x : Fin n → ℝ) {σ y : ℝ} (hσ : 0 < σ)
    (hy : TDist.exponent x y 2 < 0) : ¬ BddAbove (objective x σ '' domain) := by
  have hw : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  have ha : (1/2 : ℝ) ∈ Icc 0 1 := ⟨hw.1.le,hw.2.le⟩
  have h := (SS3LowerShape.freeMean_lower_shape x y hσ ha (q := id)
    (w := fun _ : ℝ ↦ 1/2) tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ hw)
    (c := fun _ ↦ y) tendsto_const_nhds).2.2 hy hw
  rintro ⟨M,hM⟩
  have hQ : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
  obtain ⟨q,hq,hq'⟩ := (hQ.and (h.eventually_gt_atTop M)).exists
  exact hq'.not_ge (hM ⟨(y,q,1/2),⟨mem_univ _,hq,hw⟩,rfl⟩)

/-- The joint held-sd envelope consists of the matched Gaussian,
the two half profiles with their normal corners, and lower-shape
atom collapse. Negative floor exponent is exactly unboundedness. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ) :
    let D := domain
    let f := objective x σ
    let F := {B | boundaryValue x hn σ B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro h
      by_contra! he
      exact h (SS3Sequence.bddAbove (continuous_objective x hσ) (exhausts x hn hσ he))
    · rintro ⟨y,hy⟩
      exact negative_unbounded x hσ hy
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x hσ) (exhausts x hn hσ he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x hn hσ hb hM)

/-- The held-sd fit attains exactly when a finite score zero matches or
exceeds all admitted heights and the total envelope is bounded. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {σ : ℝ} (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objective x σ) domain p) ↔
      BddAbove (objective x σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x σ) p = 0 ∧ ∀ B, boundaryValue x hn σ B → B ≤ objective x σ p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objective x σ '' domain) :=
      ⟨objective x σ p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioo)
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x hn hσ hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he (y : ℝ) : 0 ≤ TDist.exponent x y 2 :=
      le_of_not_gt fun h ↦ (failure x hn hσ).1.mpr ⟨y,h⟩ hbound
    exact SS3Sequence.max_of_witness (continuous_objective x hσ) (exhausts x hn hσ he) hp hb

end
end UnivariateML.SS3HeldSd

end
