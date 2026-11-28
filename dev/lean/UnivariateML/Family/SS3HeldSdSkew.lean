module

public import UnivariateML.Family.SS3Normal
public import UnivariateML.Family.SS3LowerShape
public import UnivariateML.Family.SS3VariableShape
public import UnivariateML.Generic.SS3Sequence
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Skew Student with standard deviation and skew held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldSdSkew

open SS3HeldShapeSkew SS3HeldMomentsShape SS3Collapse SS3Normal

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ) := univ ×ˢ Ioi 2

def objective (x : Fin n → ℝ) (σ w : ℝ) (p : ℝ × ℝ) : ℝ :=
  value x p.2 w (p.1,inverseWidth p.2 σ w)

def boundaryValue (x : Fin n → ℝ) (σ w B : ℝ) : Prop :=
  B = 0 ∨ (∃ c, B = normalValue x w c (normalInverseWidth σ w)) ∨
    (∃ y, TDist.exponent x y 2 = 0 ∧ B = freeMeanHeight x y 2 w)

private theorem width_pos {q σ w : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Ioo (0 : ℝ) 1) : 0 < inverseWidth q σ w :=
  div_pos (sqrt_pos.2 (varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩)) hσ

private theorem continuous_objective (x : Fin n → ℝ) {σ w : ℝ}
    (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) :
    ContinuousOn (objective x σ w) domain := by
  intro p hp
  have hq : 2 < p.2 := hp.2
  have hU : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ inverseWidth p.2 σ w) p :=
    SS3VariableShape.inverseWidth_differentiableAt differentiableAt_snd
      (differentiableAt_const _) hq ⟨hw.1.le,hw.2.le⟩
  exact (SS3VariableShape.value_differentiableAt x differentiableAt_snd differentiableAt_fst
    hU (differentiableAt_const _) (by linarith) (width_pos hq hσ hw) hw).continuousAt.continuousWithinAt

/-- At held sd and skew, any finite join has the corresponding
Gaussian trace as shape tends to infinity. -/
theorem normal_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {σ w y : ℝ}
    (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) {c q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hq : Tendsto q l atTop) :
    Tendsto (fun t ↦ objective x σ w (c t,q t)) l
      (𝓝 (normalValue x w y (normalInverseWidth σ w))) := by
  let A (t : ι) := sqrt (q t) * inverseWidth (q t) σ w
  have hA := heldSd_width_limit (σ := σ) (w := fun _ ↦ w) hq tendsto_const_nhds
  have ha : 0 < normalInverseWidth σ w :=
    div_pos (sqrt_pos.2 (normalVariance_pos ⟨hw.1.le,hw.2.le⟩)) hσ
  apply (moving_normal_face x ha hw hq hc hA tendsto_const_nhds).congr'
  filter_upwards [hq.eventually_gt_atTop 2] with t ht
  simp only [objective, mul_div_cancel_left₀ _ (sqrt_pos.2 (by linarith : 0 < q t)).ne']

private theorem locations_remote {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) {c q : ι → ℝ}
    (hq : ∀ᶠ t in l, 2 < q t) (hc : Tendsto c l (cocompact ℝ)) :
    Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0) :=
  SS3Normal.remote_ends x hn hq (.of_forall fun _ ↦ hw)
    (hq.mono fun _ ht ↦ width_pos ht hσ hw) (.inr hc)

/-- At held sd, the shape-two collapse has the exact signed exponent
and sharp critical likelihood. This assertion permits a moving join. -/
theorem lower_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {σ w y : ℝ}
    (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) {c q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hq : Tendsto q l (𝓝[>] 2)) :
    let E := TDist.exponent x y 2
    (0 < E → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
    (E = 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l (𝓝 (freeMeanHeight x y 2 w)) ∧
      ∀ B > freeMeanHeight x y 2 w, ∀ᶠ t in l, objective x σ w (c t,q t) < B) ∧
    (E < 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l atTop) := by
  have h := SS3LowerShape.freeMean_lower_shape x y (w := fun _ ↦ w) hσ ⟨hw.1.le,hw.2.le⟩ hq
    tendsto_const_nhds (.of_forall fun _ ↦ hw) hc
  exact ⟨h.1,h.2.1,fun he ↦ h.2.2 he hw⟩

/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ)
    (hw : w ∈ Ioo (0 : ℝ) 1) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x σ w) (boundaryValue x σ w) := by
  intro p hp
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1, (p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let q := fun j ↦ (p (φ j)).2
  have hpos : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  refine ⟨φ,hφ,?_⟩
  have hremote (h : Tendsto c atTop (cocompact ℝ)) :
      ∃ B, boundaryValue x σ w B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x σ w (p (φ j)) < A :=
    ⟨0,.inl rfl, fun A hA ↦ (locations_remote x hn hσ hw hpos h).eventually (gt_mem_nhds hA)⟩
  generalize z.1 = zc at hc
  generalize z.2 = zq at hq
  cases zc using EReal.rec with
  | bot =>
    exact .inr (hremote ((EReal.tendsto_coe_nhds_bot_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left)))
  | top =>
    exact .inr (hremote ((EReal.tendsto_coe_nhds_top_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right)))
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    cases zq using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hpos.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      have hn := normal_trace x hσ hw hy (EReal.tendsto_coe_nhds_top_iff.mp hq)
      exact .inr ⟨_,.inr (.inl ⟨y,rfl⟩),fun A hA ↦ hn.eventually (gt_mem_nhds hA)⟩
    | coe b =>
      have hb := EReal.tendsto_coe.mp hq
      have hb' := ge_of_tendsto hb (hpos.mono fun _ h ↦ h.le)
      rcases hb'.eq_or_lt with hEq | hb₀
      · subst b
        have hh := lower_trace x hσ hw hy (tendsto_nhdsWithin_iff.mpr ⟨hb,hpos⟩)
        rcases (he y).eq_or_lt with he | he
        · exact .inr ⟨_,.inr (.inr ⟨y,he.symm,rfl⟩),(hh.2.1 he.symm).2⟩
        · exact .inr ⟨0,.inl rfl,fun A hA ↦ (hh.1 he).eventually (gt_mem_nhds hA)⟩
      · exact .inl ⟨(y,b),⟨mem_univ _,hb₀⟩,hy.prodMk_nhds hb⟩

private theorem boundary_trace (x : Fin n → ℝ) {σ w : ℝ} (hσ : 0 < σ)
    (hw : w ∈ Ioo (0 : ℝ) 1) {B M : ℝ} (hb : boundaryValue x σ w B)
    (hM : ∀ p ∈ domain, objective x σ w p ≤ M) : B ≤ M := by
  rcases hb with rfl | ⟨c,rfl⟩ | ⟨y,hy,rfl⟩
  · exact (exp_pos _).le.trans (hM (0,3) (by norm_num [domain]))
  · exact le_of_tendsto (normal_trace x hσ hw (c := fun _ ↦ c) tendsto_const_nhds tendsto_id)
      ((eventually_gt_atTop 2).mono fun q hq ↦ hM (c,q) ⟨mem_univ _,hq⟩)
  · have h := (lower_trace x hσ hw (c := fun _ ↦ y) tendsto_const_nhds tendsto_id).2.1 hy
    have hp : ∀ᶠ q in 𝓝[>] (2 : ℝ), q ∈ Ioi 2 := self_mem_nhdsWithin
    exact le_of_tendsto h.1 (hp.mono fun q hq ↦ hM (y,q) ⟨mem_univ _,hq⟩)

/-- The held-sd, held-skew failure alternatives are the positive-width
Gaussian profile and lower-shape collapse at atoms. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    ((¬ BddAbove (objective x σ w '' domain)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {c q : ι → ℝ}, (∀ᶠ t in l, 2 < q t) →
      Tendsto c l (cocompact ℝ) → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
    (∀ B, boundaryValue x σ w B → ∀ M, (∀ p ∈ domain, objective x σ w p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {c q : ι → ℝ} {y : ℝ},
      Tendsto c l (𝓝 y) →
      (Tendsto q l atTop → Tendsto (fun t ↦ objective x σ w (c t,q t)) l
        (𝓝 (normalValue x w y (normalInverseWidth σ w)))) ∧
      (Tendsto q l (𝓝[>] 2) →
        (0 < TDist.exponent x y 2 → Tendsto (fun t ↦ objective x σ w (c t,q t)) l (𝓝 0)) ∧
        (TDist.exponent x y 2 = 0 →
          Tendsto (fun t ↦ objective x σ w (y,q t)) l (𝓝 (freeMeanHeight x y 2 w)) ∧
          ∀ B > freeMeanHeight x y 2 w, ∀ᶠ t in l, objective x σ w (c t,q t) < B) ∧
        (TDist.exponent x y 2 < 0 → Tendsto (fun t ↦ objective x σ w (y,q t)) l atTop))) := by
  refine ⟨?_,locations_remote x hn hσ hw,fun _ hb _ hM ↦ boundary_trace x hσ hw hb hM,
    fun hc ↦ ⟨normal_trace x hσ hw hc,lower_trace x hσ hw hc⟩⟩
  constructor
  · intro h
    by_contra! he
    exact h (SS3Sequence.bddAbove (continuous_objective x hσ hw) (exhausts x hn hσ hw he))
  · rintro ⟨y,hy⟩ ⟨M,hM⟩
    have h := (lower_trace x hσ hw (c := fun _ ↦ y) tendsto_const_nhds tendsto_id).2.2 hy
    have hp : ∀ᶠ q in 𝓝[>] (2 : ℝ), q ∈ Ioi 2 := self_mem_nhdsWithin
    obtain ⟨q,hq,hbad⟩ := (hp.and (h.eventually_gt_atTop M)).exists
    exact hbad.not_ge (hM ⟨(y,q),⟨mem_univ _,hq⟩,rfl⟩)

/-- A finite score zero tying or beating every compatible Gaussian and
collapse height gives the exact held-sd, held-skew criterion. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x σ w) domain p) ↔
      BddAbove (objective x σ w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x σ w) p = 0 ∧ ∀ B, boundaryValue x σ w B → B ≤ objective x σ w p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hbound : BddAbove (objective x σ w '' domain) :=
      ⟨objective x σ w p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_univ.prod isOpen_Ioi
    exact ⟨hbound,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x hσ hw hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he (y : ℝ) : 0 ≤ TDist.exponent x y 2 :=
      le_of_not_gt fun h ↦ (failure x hn hσ hw).1.mpr ⟨y,h⟩ hbound
    exact SS3Sequence.max_of_witness (continuous_objective x hσ hw) (exhausts x hn hσ hw he) hp hb

end
end UnivariateML.SS3HeldSdSkew

end
