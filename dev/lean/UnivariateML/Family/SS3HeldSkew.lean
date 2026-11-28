module

public import UnivariateML.Family.SS3HeldShapeSkew
public import UnivariateML.Family.SS3Normal
public import UnivariateML.Family.SS3VariableShape
public import UnivariateML.Family.SS3FreeWidthCollapse
public import UnivariateML.Generic.SS3Sequence
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Skew Student with skew held and both moments free -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldSkew

open SS3HeldShapeSkew SS3Normal SS3Collapse SS3FreeWidthCollapse

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ × ℝ) := univ ×ˢ (Ioi 0 ×ˢ Ioi 2)

def denominatorInverse (s q : ℝ) : ℝ := 1/(sqrt q*s)

def objective (x : Fin n → ℝ) (w : ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  value x p.2.2 w (p.1,denominatorInverse p.2.1 p.2.2)

def boundaryValue (x : Fin n → ℝ) (w B : ℝ) : Prop :=
  B = 0 ∨ (∃ c s, 0 < s ∧ B = normalValue x w c (1/s)) ∨
    (∃ c s, 0 < s ∧ B = objective x w (c,s,2)) ∨
      ∃ y, TDist.exponent x y 2 = 0 ∧ B = freeMeanHeight x y 2 w

private theorem inverse_pos {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    0 < denominatorInverse s q := one_div_pos.mpr (mul_pos (sqrt_pos.2 hq) hs)

private theorem inverse_cancel {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    1/(sqrt q * denominatorInverse s q) = s := by
  unfold denominatorInverse
  field_simp [(sqrt_pos.2 hq).ne',hs.ne']

private theorem continuous_objective (x : Fin n → ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    ContinuousOn (objective x w) domain := by
  intro p hp
  have hs : 0 < p.2.1 := hp.2.1
  have hq : 0 < p.2.2 := by have h : 2 < p.2.2 := hp.2.2; linarith
  have hS : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.1) p := by fun_prop
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ p.2.2) p := by fun_prop
  have hSqrt := (hasDerivAt_sqrt hq.ne').differentiableAt.comp p hQ
  have hU : DifferentiableAt ℝ (fun p : ℝ × ℝ × ℝ ↦ denominatorInverse p.2.1 p.2.2) p := by
    unfold denominatorInverse
    simp only [one_div]
    change DifferentiableAt ℝ (((sqrt ∘ fun p : ℝ × ℝ × ℝ ↦ p.2.2) *
      (fun p ↦ p.2.1))⁻¹) p
    exact (hSqrt.mul hS).inv (mul_ne_zero (sqrt_pos.2 hq).ne' hs.ne')
  exact (SS3VariableShape.value_differentiableAt x hQ differentiableAt_fst hU
    (differentiableAt_const _) hq (inverse_pos hs hq) hw).continuousAt.continuousWithinAt

private theorem tendsto_inv {ι : Type*} {l : Filter ι} {s q : ι → ℝ} {a b : ℝ}
    (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) (ha : 0 < a) (hb : 0 < b) :
    Tendsto (fun t ↦ denominatorInverse (s t) (q t)) l (𝓝 (denominatorInverse a b)) := by
  exact (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul hs) (mul_pos (sqrt_pos.2 hb) ha).ne'

/-- At positive ordinary width the two endpoints are the held-skew
Gaussian and shape-two Student profiles. -/
theorem positive_width_faces {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {w y a : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (ha : 0 < a) {c s q : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) :
    (Tendsto q l (𝓝 2) → Tendsto (fun t ↦ objective x w (c t,s t,q t)) l
      (𝓝 (objective x w (y,a,2)))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ objective x w (c t,s t,q t)) l
      (𝓝 (normalValue x w y (1/a)))) := by
  constructor
  · intro hq
    exact SS3VariableShape.finite_shape_face x (by norm_num) (inverse_pos ha (by norm_num)) hw
      hq hc (tendsto_inv hs hq ha (by norm_num)) tendsto_const_nhds
  · intro hq
    have hA : Tendsto (fun t ↦ 1/s t) l (𝓝 (1/a)) :=
      (tendsto_const_nhds (x := (1 : ℝ))).div hs ha.ne'
    apply (moving_normal_face x (one_div_pos.mpr ha) hw hq hc hA tendsto_const_nhds).congr
    intro t
    unfold objective denominatorInverse
    rw [div_div, mul_comm (s t)]

private theorem remote {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {w : ℝ} (hw : w ∈ Ioo 0 1) {c s q : ι → ℝ}
    (hpos : ∀ᶠ t in l, 0 < s t) (hq : ∀ᶠ t in l, 2 < q t)
    (he : Tendsto s l atTop ∨ Tendsto c l (cocompact ℝ)) :
    Tendsto (fun t ↦ objective x w (c t,s t,q t)) l (𝓝 0) := by
  apply SS3Normal.remote_ends x hn hq (.of_forall fun _ ↦ hw)
    ((hpos.and hq).mono fun _ h ↦ inverse_pos h.1 (by linarith [h.2]))
  rcases he with he | he
  · exact .inl (he.congr' ((hpos.and hq).mono fun _ h ↦
      (inverse_cancel h.1 (by linarith [h.2])).symm))
  · exact .inr he

theorem collapse_inverse {ι : Type*} {l : Filter ι} {s q : ι → ℝ} {b : ℝ}
    (hs : Tendsto s l (𝓝[>] 0)) (hq : Tendsto q l (𝓝 b))
    (hq' : ∀ᶠ t in l, 0 < q t) :
    Tendsto (fun t ↦ denominatorInverse (s t) (q t)) l atTop := by
  obtain ⟨h,hpos⟩ := tendsto_nhdsWithin_iff.mp hs
  have h₀ := hq.sqrt.mul h
  rw [mul_zero] at h₀
  have hpos' := (hq'.and hpos).mono fun _ h' ↦ mul_pos (sqrt_pos.2 h'.1) h'.2
  have h : Tendsto (fun t ↦ sqrt (q t)*s t) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨h₀,hpos'⟩
  change Tendsto (fun t ↦ 1/(sqrt (q t)*s t)) l atTop
  simp only [one_div]
  exact h.inv_tendsto_nhdsGT_zero

private theorem finite_collapse {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {w y b : ℝ} (hw : w ∈ Ioo 0 1) (hb : 2 ≤ b) (he : 0 ≤ TDist.exponent x y 2)
    {c s q : ι → ℝ} (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝[>] 0))
    (hq : Tendsto q l (𝓝 b)) (hq' : ∀ᶠ t in l, 2 < q t) :
    (b = 2 ∧ TDist.exponent x y 2 = 0 →
      ∀ B > freeMeanHeight x y 2 w, ∀ᶠ t in l, objective x w (c t,s t,q t) < B) ∧
    (b ≠ 2 ∨ 0 < TDist.exponent x y 2 →
      Tendsto (fun t ↦ objective x w (c t,s t,q t)) l (𝓝 0)) := by
  have hu := collapse_inverse hs hq (hq'.mono fun _ h ↦ by linarith)
  have h := freeMean_collapse x y hb hq hc hu (w := fun _ ↦ w)
    (a := w) tendsto_const_nhds hq' (.of_forall fun _ ↦ hw)
  refine ⟨fun he ↦ (h.2 he.1 he.2).1,?_⟩
  rintro (hneq | hpos)
  · exact h.1 (exponent_pos_above x hn y (lt_of_le_of_ne hb (Ne.symm hneq)) he)
  · apply h.1
    have hk : (TDist.multiplicity x y : ℝ) ≤ n := by
      exact_mod_cast (Finset.card_filter_le (s := Finset.univ) (fun i ↦ x i = y)).trans_eq
        (by simp : (Finset.univ : Finset (Fin n)).card = n)
    have hplus := mul_nonneg (sub_nonneg.mpr hb) (sub_nonneg.mpr hk)
    unfold TDist.exponent at *
    nlinarith only [hpos,hplus]

private theorem critical_trace (x : Fin n → ℝ) {w y : ℝ} (hw : w ∈ Ioo 0 1)
    (he : TDist.exponent x y 2 = 0) :
    Tendsto (fun u : ℝ ↦ objective x w (y,denominatorInverse u (2+1/u),2+1/u)) atTop
      (𝓝 (freeMeanHeight x y 2 w)) := by
  let q (u : ℝ) := 2+1/u
  obtain ⟨hq,hr⟩ := critical_shape_path
  have hq' := tendsto_nhdsWithin_iff.mp hq
  have h := ((freeMean_collapse x y le_rfl hq'.1 (c := fun _ ↦ y) tendsto_const_nhds
    (u := id) tendsto_id (w := fun _ ↦ w) tendsto_const_nhds hq'.2
      (.of_forall fun _ ↦ hw)).2 rfl he).2 hr
  apply h.congr'
  filter_upwards [hq'.2,eventually_gt_atTop (0 : ℝ)] with u hq hu
  unfold objective
  have hn : 0 < q u := by change 2 < q u at hq; linarith
  have hz : denominatorInverse (denominatorInverse u (q u)) (q u) = u := by
    unfold denominatorInverse
    field_simp [(sqrt_pos.2 hn).ne',hu.ne']
  rw [show (2+1/u) = q u by rfl,hz,id_eq]

private theorem negative_unbounded (x : Fin n → ℝ) (hn : 0 < n) {w y : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (he : TDist.exponent x y 2 < 0) :
    ¬ BddAbove (objective x w '' domain) := by
  have hc : Continuous (TDist.exponent x y) := by unfold TDist.exponent; fun_prop
  have hh := hc.continuousAt.continuousWithinAt (s := Ioi 2) (x := 2)
  have hmem : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
  obtain ⟨q,hq,hq'⟩ := (hmem.and (hh.tendsto.eventually (gt_mem_nhds he))).exists
  intro h
  apply (SS3HeldShapeSkew.failure x hn hq hw).1.mpr ⟨y,hq'⟩
  obtain ⟨B,hB⟩ := h
  refine ⟨B,?_⟩
  rintro _ ⟨⟨c,u⟩,hp,rfl⟩
  have hu : 0 < u := hp.2
  have hq₀ : 0 < q := by linarith
  have hle := hB ⟨(c,denominatorInverse u q,q),⟨mem_univ _,inverse_pos hu hq₀,hq⟩,rfl⟩
  have hz : denominatorInverse (denominatorInverse u q) q = u := by
    unfold denominatorInverse
    field_simp [(sqrt_pos.2 hq₀).ne',hu.ne']
  simpa only [objective,hz] using hle


/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ}
    (hw : w ∈ Ioo 0 1) (he : ∀ y, 0 ≤ TDist.exponent x y 2) :
    SS3Sequence.Exhausts domain (objective x w) (boundaryValue x w) := by
  intro p hp
  let f : ℕ → EReal × EReal × EReal := fun j ↦ ((p j).1, (p j).2.1, (p j).2.2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let s := fun j ↦ (p (φ j)).2.1
  let q := fun j ↦ (p (φ j)).2.2
  have hpos : ∀ᶠ j in atTop, 0 < s j := .of_forall fun j ↦ (hp (φ j)).2.1
  have hmem : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2.2
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hs : Tendsto (fun j ↦ (s j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2.2) :=
    ((continuous_snd.comp continuous_snd).tendsto z).comp hf
  refine ⟨φ,hφ,?_⟩
  have hz (h : Tendsto (fun j ↦ objective x w (c j,s j,q j)) atTop (𝓝 0)) :
      ∃ B, boundaryValue x w B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x w (p (φ j)) < A :=
    ⟨0,.inl rfl, fun A hA ↦ h.eventually (gt_mem_nhds hA)⟩
  have hremote (h : Tendsto s atTop atTop ∨ Tendsto c atTop (cocompact ℝ)) :=
    hz (remote x hn hw hpos hmem h)
  generalize z.1 = zc at hc
  generalize z.2.1 = zs at hs
  generalize z.2.2 = zq at hq
  cases zc using EReal.rec with
  | bot =>
    exact .inr (hremote (.inr ((EReal.tendsto_coe_nhds_bot_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left))))
  | top =>
    exact .inr (hremote (.inr ((EReal.tendsto_coe_nhds_top_iff.mp hc).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right))))
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    cases zs using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hpos.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hs).eventually_le_atBot 0)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      exact .inr (hremote (.inl (EReal.tendsto_coe_nhds_top_iff.mp hs)))
    | coe a =>
      have ha := EReal.tendsto_coe.mp hs
      have ha' := ge_of_tendsto ha (hpos.mono fun _ h ↦ h.le)
      cases zq using EReal.rec with
      | bot =>
        obtain ⟨j,hj,hbad⟩ := (hmem.and
          ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
        exact (hj.not_ge hbad).elim
      | top =>
        have hq' := EReal.tendsto_coe_nhds_top_iff.mp hq
        rcases ha'.eq_or_lt with heq | ha₀
        · subst a
          have hx : ∃ i, x i ≠ y := by
            by_contra! ht
            have h := he y
            rw [TDist.exponent_all_tied x y 2 ht] at h
            have hN : (0 : ℝ) < n := by exact_mod_cast hn
            linarith
          have hsa : Tendsto (fun j ↦ 1/(sqrt (q j)*denominatorInverse (s j) (q j))) atTop
              (𝓝[>] 0) :=
            (tendsto_nhdsWithin_iff.mpr ⟨ha,hpos⟩).congr' ((hpos.and hmem).mono
              fun _ h ↦ (inverse_cancel h.1 (by linarith [h.2])).symm)
          exact .inr (hz (zero_width_normal_corner x hq' hy hsa (.of_forall fun _ ↦ hw)
            ((hpos.and hmem).mono fun _ h ↦ inverse_pos h.1 (by linarith [h.2])) hx))
        · have hN := (positive_width_faces x hw ha₀ hy ha).2 hq'
          exact .inr ⟨_,.inr (.inl ⟨y,a,ha₀,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
      | coe b =>
        have hb := EReal.tendsto_coe.mp hq
        have hb' := ge_of_tendsto hb (hmem.mono fun _ h ↦ h.le)
        rcases ha'.eq_or_lt with hEq | ha₀
        · subst a
          have h := finite_collapse x hn hw hb' (he y) hy (tendsto_nhdsWithin_iff.mpr ⟨ha,hpos⟩) hb hmem
          by_cases hh : b = 2 ∧ TDist.exponent x y 2 = 0
          · exact .inr ⟨_, .inr (.inr (.inr ⟨y,hh.2,rfl⟩)),h.1 hh⟩
          · push Not at hh
            have ht : b ≠ 2 ∨ 0 < TDist.exponent x y 2 := by
              by_cases hB : b = 2
              · exact .inr (lt_of_le_of_ne (he y) (hh hB).symm)
              · exact .inl hB
            exact .inr (hz (h.2 ht))
        · rcases hb'.eq_or_lt with hEq | hb₀
          · subst b
            have hT := (positive_width_faces x hw ha₀ hy ha).1 hb
            exact .inr ⟨_,.inr (.inr (.inl ⟨y,a,ha₀,rfl⟩)),fun A hA ↦ hT.eventually (gt_mem_nhds hA)⟩
          · exact .inl ⟨(y,a,b),⟨mem_univ _,ha₀,hb₀⟩,hy.prodMk_nhds (ha.prodMk_nhds hb)⟩

private theorem boundary_trace (x : Fin n → ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) {B M : ℝ}
    (hb : boundaryValue x w B) (hM : ∀ p ∈ domain, objective x w p ≤ M) : B ≤ M := by
  rcases hb with rfl | ⟨c,s,hs,rfl⟩ | ⟨c,s,hs,rfl⟩ | ⟨y,hy,rfl⟩
  · exact (exp_pos _).le.trans (hM (0,1,3) (by norm_num [domain]))
  · have ht := (positive_width_faces x hw hs (c := fun _ : ℝ ↦ c) (s := fun _ ↦ s)
      tendsto_const_nhds tendsto_const_nhds).2 tendsto_id
    exact le_of_tendsto ht ((eventually_gt_atTop 2).mono fun q hq ↦ hM (c,s,q) ⟨mem_univ _,hs,hq⟩)
  · have ht := (positive_width_faces x hw hs (c := fun _ : ℝ ↦ c) (s := fun _ ↦ s)
      tendsto_const_nhds tendsto_const_nhds).1
        (show Tendsto id (𝓝[>] (2 : ℝ)) (𝓝 2) from nhdsWithin_le_nhds)
    have hmem : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
    exact le_of_tendsto ht (hmem.mono fun q hq ↦ hM (c,s,q) ⟨mem_univ _,hs,hq⟩)
  · have hq := (tendsto_nhdsWithin_iff.mp critical_shape_path.1).2
    apply le_of_tendsto (critical_trace x hw hy)
    filter_upwards [hq,eventually_gt_atTop (0 : ℝ)] with u hq hu
    have hq' : 2 < 2+1/u := hq
    exact hM _ ⟨mem_univ _,inverse_pos hu (by linarith : 0 < 2+1/u),hq⟩

/-- At held skew, divergence is equivalent to a supercritical atom.
Otherwise bounded nonattainment is strict loss to the supremum of the
held-skew normal, shape-two and critical-collapse profiles. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let D := domain
    let f := objective x w
    let F := {B | boundaryValue x w B}
    ((¬ BddAbove (f '' D)) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro hu
      by_contra! he
      exact hu (SS3Sequence.bddAbove (continuous_objective x hw) (exhausts x hn hw he))
    · rintro ⟨y,hy⟩
      exact negative_unbounded x hn hw hy
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x hw) (exhausts x hn hw he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x hw hb hM)

/-- A finite held-skew estimate exists exactly when a finite score
zero reaches all three excluded profiles and the envelope is bounded. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x w) domain p) ↔
      BddAbove (objective x w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x w) p = 0 ∧ ∀ B, boundaryValue x w B → B ≤ objective x w p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objective x w '' domain) :=
      ⟨objective x w p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioi)
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x hw hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he (y : ℝ) : 0 ≤ TDist.exponent x y 2 :=
      le_of_not_gt fun h ↦ (failure x hn hw).1.mpr ⟨y,h⟩ hbound
    exact SS3Sequence.max_of_witness (continuous_objective x hw) (exhausts x hn hw he) hp hb

end
end UnivariateML.SS3HeldSkew

end
