module

public import UnivariateML.Family.SS3Collapse
public import UnivariateML.Family.SS3HeldShapeSd
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Skew Student at held mean and shape -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMeanShape

open TwoPieceStudent SS3HeldShapeSkew SS3Collapse

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioo 0 1

def objective (x : Fin n → ℝ) (μ q : ℝ) (p : ℝ × ℝ) : ℝ :=
  value x q p.2 (heldMeanJoin μ q p.1 p.2,p.1)

def halfProfile (x : Fin n → ℝ) (μ q u : ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  let m := if left then -μ else μ
  SS3HeldShapeSd.rightHalf y q (heldMeanJoin m q u 0) u

private theorem objective_reflect (x : Fin n → ℝ) (μ q u w : ℝ) :
    objective (fun i ↦ -x i) (-μ) q (u,1-w) = objective x μ q (u,w) := by
  have he : heldMeanJoin (-μ) q u (1-w) = -heldMeanJoin μ q u w := by
    unfold heldMeanJoin meanOffset
    rw [show 1-2*(1-w) = -(1-2*w) by ring, mul_neg, neg_div]
    ring
  unfold objective
  simp only [he]
  exact SS3HeldShapeSd.value_reflect x q w _ _

/-- A finite-width held-mean half face has the full supported height.
Changing the inverse width proportionally to the skew displacement
keeps the join fixed, including at any number of contacts. -/
theorem half_envelope (x : Fin n → ℝ) (μ q s : ℝ) (hq : 2 < q) (hs : 0 < s) (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ}, Tendsto u l (𝓝 s) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x μ q s left, ∀ᶠ t in l, objective x μ q (u t,w t) < B) ∧
    ∃ u w : ℝ → ℝ, (∀ᶠ t in 𝓝[Ioo (0 : ℝ) (1/4)] 0, (u t,w t) ∈ domain) ∧
      Tendsto (fun t ↦ objective x μ q (u t,w t)) (𝓝[Ioo (0 : ℝ) (1/4)] 0)
        (𝓝 (halfProfile x μ q s left)) := by
  let F := 𝓝[Ioo (0 : ℝ) (1/4)] 0
  have hF : ∀ᶠ t : ℝ in F, t ∈ Ioo (0 : ℝ) (1/4) := self_mem_nhdsWithin
  let U (t : ℝ) := s*(1-2*t)
  have hU : Tendsto U F (𝓝 s) := by
    have hcont : Continuous U := by unfold U; fun_prop
    have h : Tendsto U F (𝓝 (U 0)) := hcont.continuousAt.continuousWithinAt.tendsto
    simpa only [U,mul_zero,sub_zero,mul_one] using h
  have hWr : Tendsto id F (𝓝[Ioo (0 : ℝ) 1] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨nhdsWithin_le_nhds,hF.mono fun _ h ↦ ⟨h.1,h.2.trans (by norm_num)⟩⟩
  have hWl {ι : Type} {l : Filter ι} {w : ι → ℝ}
      (hw : Tendsto w l (𝓝[Ioo 0 1] 1)) :
      Tendsto (fun t ↦ 1-w t) l (𝓝[Ioo 0 1] 0) := by
    obtain ⟨h,h'⟩ := tendsto_nhdsWithin_iff.mp hw
    exact tendsto_nhdsWithin_iff.mpr ⟨by
        simpa only [sub_self] using (tendsto_const_nhds (x := (1 : ℝ))).sub h,
      h'.mono fun _ ht ↦ ⟨sub_pos.mpr ht.2,sub_lt_self _ ht.1⟩⟩
  have hright (y : Fin n → ℝ) (m : ℝ) {ι : Type} {l : Filter ι} {u w : ι → ℝ}
      (hu : Tendsto u l (𝓝 s)) (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
      ∀ B > halfProfile y m q s false, ∀ᶠ t in l, objective y m q (u t,w t) < B := by
    intro B hB
    have hm : Continuous (meanOffset q) := by unfold meanOffset; fun_prop
    have hM := hm.continuousAt.tendsto.comp (tendsto_nhdsWithin_iff.mp hw).1
    have hc : Tendsto (fun t ↦ heldMeanJoin m q (u t) (w t)) l
        (𝓝 (heldMeanJoin m q s 0)) :=
      (tendsto_const_nhds (x := m)).sub (hM.div hu hs.ne')
    exact SS3HeldShapeSd.right_half_upper y hq hs hc hu hw B hB
  have hr (y : Fin n → ℝ) (m : ℝ) :
      Tendsto (fun t ↦ objective y m q (U t,t)) F (𝓝 (halfProfile y m q s false)) := by
    let a := heldMeanJoin m q s 0
    by_cases h : ∀ i, a ≤ y i
    · have ht := SS3HeldShapeSd.right_half_trace (q := q) y h hs hU hWr
      have hB : halfProfile y m q s false = SS3HeldShapeSd.broadValue y q a s := by
        change SS3HeldShapeSd.rightHalf y q a s = _
        rw [SS3HeldShapeSd.rightHalf, ite_eq_left h]
      rw [hB]
      apply ht.congr'
      filter_upwards [hF] with t ht
      have hM : 0 < 1-2*t := by linarith [ht.2]
      have hc : heldMeanJoin m q (U t) t = a := by
        unfold U a heldMeanJoin meanOffset
        simp only [mul_zero,sub_zero,mul_one]
        field_simp [hs.ne', hM.ne']
      simp only [objective, hc, id_eq]
    · have hB : halfProfile y m q s false = 0 := by
        change SS3HeldShapeSd.rightHalf y q a s = _
        rw [SS3HeldShapeSd.rightHalf, ite_eq_right h]
      rw [hB]
      apply tendsto_order.2
      refine ⟨fun b hb ↦ .of_forall fun _ ↦ hb.trans (exp_pos _), ?_⟩
      intro b hb
      exact hright y m hU hWr b (by rwa [hB])
  cases left
  · exact ⟨hright x μ,U,id,hF.mono (fun t ht ↦
      ⟨mul_pos hs (by linarith [ht.2]),ht.1,ht.2.trans (by norm_num)⟩),hr x μ⟩
  · let y := fun i ↦ -x i
    refine ⟨?_,U,fun t ↦ 1-t, ?_, ?_⟩
    · intro ι l u w hu hw B hB
      exact (hright y (-μ) hu (hWl hw) B hB).mono fun t ht ↦ by
        rwa [objective_reflect] at ht
    · exact hF.mono (fun t ht ↦ ⟨mul_pos hs (by linarith [ht.2]),
        sub_pos.mpr (ht.2.trans (by norm_num)), sub_lt_self _ ht.1⟩)
    · exact (hr y (-μ)).congr fun t ↦ by
        simpa only [sub_sub_cancel] using (objective_reflect x μ q (U t) (1-t))


/-- Joint collapse at held mean and shape has the signed exponent and
the exact critical product, even when the skew moves to a half endpoint. -/
theorem collapse_cases (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) :
    let E := TDist.exponent x μ q
    (E < 0 → Tendsto (fun u ↦ objective x μ q (u,1/2)) atTop atTop) ∧
    ∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {a : ℝ},
      Tendsto u l atTop → (∀ᶠ t in l, w t ∈ Ioo 0 1) → Tendsto w l (𝓝 a) →
      (0 < E → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
      (E = 0 → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 (heldMeanHeight x μ q a))) := by
  intro E
  have he {ι : Type} {l : Filter ι} {u w : ι → ℝ}
      (hu : Tendsto u l atTop) (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
      (fun t ↦ exp (-E * log (u t)) *
        remnant x μ q (w t) (heldMeanJoin μ q (u t) (w t)) (u t)) =ᶠ[l]
        (fun t ↦ objective x μ q (u t,w t)) := by
    filter_upwards [hu.eventually_gt_atTop 0,hw] with t ht ht'
    exact (factorization x μ q _ _ _ ht ht').symm
  constructor
  · intro h
    have hp : 0 < heldMeanHeight x μ q (1/2) := by
      unfold heldMeanHeight meanTie
      refine mul_pos (exp_pos _) (Finset.prod_pos fun i _ ↦ ?_)
      by_cases hi : x i = μ
      · simp [hi, exp_pos]
      · simp only [hi, ite_false]
        have hs : 0 < side (1/2 : ℝ) (x i-μ) := by unfold side; split <;> norm_num
        exact rpow_pos_of_pos (div_pos (sq_pos_of_pos hs) (sq_pos_of_ne_zero (sub_ne_zero.mpr hi))) _
    have hlim := heldMean_remnant_limit x μ hq tendsto_id
      (tendsto_const_nhds (x := (1/2 : ℝ)) (f := atTop))
    have hpow := tendsto_exp_atTop.comp (tendsto_log_atTop.const_mul_atTop (neg_pos.mpr h))
    exact (hlim.pos_mul_atTop hp hpow).congr' (by
      filter_upwards [he tendsto_id (.of_forall fun _ ↦ show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)]
        with t ht
      exact (mul_comm _ _).trans ht)
  · intro ι l u w a hu hw ha
    have hlim := heldMean_remnant_limit x μ hq hu ha
    constructor
    · intro h
      have hpow := tendsto_exp_atBot.comp ((tendsto_log_atTop.comp hu).const_mul_atTop_of_neg
        (neg_lt_zero.mpr h))
      have h := (hpow.mul hlim).congr' (he hu hw)
      simpa only [zero_mul] using h
    · intro h
      apply hlim.congr'
      filter_upwards [he hu hw] with t ht
      simpa only [h,neg_zero,zero_mul,exp_zero,one_mul] using ht

private theorem differentiableAt_objective (x : Fin n → ℝ) (μ q : ℝ) {p : ℝ × ℝ}
    (hp : p ∈ domain) : DifferentiableAt ℝ (objective x μ q) p := by
  have hu : 0 < p.1 := hp.1
  have hw : p.2 ∈ Ioo (0 : ℝ) 1 := hp.2
  let r (i : Fin n) (t : ℝ × ℝ) := (x i-μ)*t.1 + meanOffset q t.2
  let g (t : ℝ × ℝ) := n * (logPeak q + log t.1) - (q+1)/2 * ∑ i, loss t.2 (r i t)
  have hr (i : Fin n) : DifferentiableAt ℝ (r i) p := by unfold r meanOffset; fun_prop
  have hG : DifferentiableAt ℝ g p := by
    have hsum : DifferentiableAt ℝ (fun t : ℝ × ℝ ↦ ∑ i, loss t.2 (r i t)) p := by
      apply DifferentiableAt.fun_sum
      intro i _
      exact SS3Sides.differentiableAt_loss (hr i) differentiableAt_snd
        hw.1.ne' (sub_pos.mpr hw.2).ne'
    have hl := (hasDerivAt_log hu.ne').differentiableAt.comp p differentiableAt_fst
    exact ((hl.const_add _).const_mul _).sub (hsum.const_mul _)
  apply (differentiable_exp.differentiableAt.comp p hG).congr_of_eventuallyEq
  have hpos : {t : ℝ × ℝ | 0 < t.1} ∈ 𝓝 p :=
    (isOpen_Ioi.preimage continuous_fst).mem_nhds hu
  filter_upwards [hpos] with t ht
  unfold objective value logLik g Function.comp
  congr 1
  apply congrArg ((n : ℝ)*(logPeak q + log t.1) - ·)
  apply congrArg (((q+1)/2) * ·)
  apply Finset.sum_congr rfl
  intro i _
  congr 1
  unfold heldMeanJoin r
  have ht' : t.1 ≠ 0 := ne_of_gt (show 0 < t.1 from ht)
  field_simp
  ring

def boundaryValue (x : Fin n → ℝ) (μ q B : ℝ) : Prop :=
  B = 0 ∨ (∃ s > 0, ∃ left, B = halfProfile x μ q s left) ∨
    (TDist.exponent x μ q = 0 ∧ ∃ a ∈ Icc 0 1, B = heldMeanHeight x μ q a)

private theorem boundary_trace (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (_hn : 0 < n) {B : ℝ}
    (hb : boundaryValue x μ q B) {M : ℝ}
    (hM : ∀ p ∈ domain, objective x μ q p ≤ M) : B ≤ M := by
  rcases hb with rfl | ⟨s,hs,left,rfl⟩ | ⟨he,a,ha,rfl⟩
  · exact (exp_pos _).le.trans (hM (1,1/2) (by norm_num [domain]))
  · obtain ⟨u,w,hdom,hlim⟩ := (half_envelope x μ q s hq hs left).2
    have : (𝓝[Ioo (0 : ℝ) (1/4)] 0).NeBot := mem_closure_iff_nhdsWithin_neBot.mp
      (by rw [closure_Ioo (by norm_num : (0 : ℝ) ≠ 1/4)]; norm_num)
    exact le_of_tendsto hlim (hdom.mono fun t h ↦ hM (u t,w t) h)
  · let w (u : ℝ) := (a*u+1/2)/(u+1)
    have hw : ∀ᶠ u : ℝ in atTop, w u ∈ Ioo 0 1 := by
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with u hu
      have hpos : 0 < u+1 := by positivity
      refine ⟨div_pos (by nlinarith [mul_nonneg ha.1 hu.le]) hpos,
        (div_lt_one hpos).mpr ?_⟩
      nlinarith [mul_le_mul_of_nonneg_right ha.2 hu.le]
    have hlim : Tendsto w atTop (𝓝 a) := by
      have hh := tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right (atTop : Filter ℝ) 1 tendsto_id)
      have hh' := (hh.const_mul ((1/2 : ℝ)-a)).const_add a
      rw [mul_zero,add_zero] at hh'
      apply hh'.congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with u hu
      dsimp [w, Function.comp_apply]
      have hpos : (u+1) ≠ 0 := by positivity
      field_simp
      ring
    have hlim' := ((collapse_cases x μ q hq).2 tendsto_id hw hlim).2 he
    exact le_of_tendsto hlim' ((hw.and (eventually_gt_atTop 0)).mono fun u h ↦ hM (u,w u) ⟨h.2,h.1⟩)

/-- The joint width and skew subsequence decomposition exposes all
admitted held-mean boundary heights. -/
theorem subseq_or_boundary (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n)
    (he : 0 ≤ TDist.exponent x μ q) {p : ℕ → ℝ × ℝ} (hp : ∀ j, p j ∈ domain) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ z ∈ domain, Tendsto (p ∘ φ) atTop (𝓝 z)) ∨
        ∃ B, boundaryValue x μ q B ∧
          ∀ A > B, ∀ᶠ j in atTop, objective x μ q (p (φ j)) < A) := by
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1, (p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let u := fun j ↦ (p (φ j)).1
  let w := fun j ↦ (p (φ j)).2
  have hpos : ∀ᶠ j in atTop, 0 < u j := .of_forall fun j ↦ (hp (φ j)).1
  have hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2
  have hu : Tendsto (fun j ↦ (u j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  refine ⟨φ,hφ,?_⟩
  generalize z.1 = zu at hu
  generalize z.2 = zw at hw
  cases zw using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp hw).eventually_le_atBot 0)).exists
    exact (hj.1.not_ge hbad).elim
  | top =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_top_iff.mp hw).eventually_ge_atTop 1)).exists
    exact (hj.2.not_ge hbad).elim
  | coe a =>
    have ha := EReal.tendsto_coe.mp hw
    have ha' : a ∈ Icc (0 : ℝ) 1 :=
      ⟨ge_of_tendsto ha (hmem.mono fun _ h ↦ h.1.le),le_of_tendsto ha (hmem.mono fun _ h ↦ h.2.le)⟩
    cases zu using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hpos.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hu).eventually_le_atBot 0)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      have hh := (collapse_cases x μ q hq).2 (EReal.tendsto_coe_nhds_top_iff.mp hu) hmem ha
      rcases he.eq_or_lt with hEq | hlt
      · exact .inr ⟨_,.inr (.inr ⟨hEq.symm,a,ha',rfl⟩),
          fun A hA ↦ (hh.2 hEq.symm).eventually (gt_mem_nhds hA)⟩
      · exact .inr ⟨0,.inl rfl,fun A hA ↦ (hh.1 hlt).eventually (gt_mem_nhds hA)⟩
    | coe s =>
      have hs := EReal.tendsto_coe.mp hu
      have hs' := ge_of_tendsto hs (hpos.mono fun _ h ↦ h.le)
      rcases hs'.eq_or_lt with hEq | hs₀
      · subst s
        have hz := remote_ends x hn hq hmem hpos (c := fun j ↦ heldMeanJoin μ q (u j) (w j)) (.inl hs)
        exact .inr ⟨0,.inl rfl,fun A hA ↦ hz.eventually (gt_mem_nhds hA)⟩
      · have hhalf (left : Bool) (h : a = (if left then 1 else 0)) :
            ∃ B, boundaryValue x μ q B ∧
              ∀ A > B, ∀ᶠ j in atTop, objective x μ q (p (φ j)) < A := by
          have hw' := tendsto_nhdsWithin_iff.mpr ⟨h ▸ ha,hmem⟩
          exact ⟨_,.inr (.inl ⟨s,hs₀,left,rfl⟩),(half_envelope x μ q s hq hs₀ left).1 hs hw'⟩
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha' with h | h | h
        · exact .inr (hhalf false h)
        · exact .inr (hhalf true h)
        · exact .inl ⟨(s,a),⟨hs₀,h⟩,hs.prodMk_nhds ha⟩

/-- Superlevels strictly above every admitted held-mean boundary height
are compact. Both width and skew may move along the sequence. -/
theorem superlevel_compact (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) {M : ℝ}
    (he : 0 ≤ TDist.exponent x μ q) (hM : ∀ B, boundaryValue x μ q B → B < M) :
    IsCompact {p ∈ domain | M ≤ objective x μ q p} := by
  apply IsSeqCompact.isCompact
  intro p hp
  obtain ⟨φ,hφ,⟨z,hz,hlim⟩ | ⟨B,hB,ht⟩⟩ := subseq_or_boundary x μ q hq hn he (fun j ↦ (hp j).1)
  · have h := (differentiableAt_objective x μ q hz).continuousAt.tendsto.comp hlim
    exact ⟨z,⟨hz,ge_of_tendsto h (.of_forall fun j ↦ (hp (φ j)).2)⟩,φ,hφ,hlim⟩
  · obtain ⟨j,hj⟩ := (ht M (hM B hB)).exists
    exact (hj.not_ge (hp (φ j)).2).elim

/-- Under held mean and shape the only potentially positive excluded
profiles are the two full-contact halves and collapse at the held mean. -/
theorem failure (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) :
    ((¬ BddAbove (objective x μ q '' domain)) ↔ TDist.exponent x μ q < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ},
      (∀ᶠ t in l, (u t,w t) ∈ domain) → Tendsto u l (𝓝 0) →
        Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {s : ℝ} (left : Bool), 0 < s →
      Tendsto u l (𝓝 s) → Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
        ∀ B > halfProfile x μ q s left, ∀ᶠ t in l, objective x μ q (u t,w t) < B) ∧
    (∀ B, boundaryValue x μ q B → ∀ M, (∀ p ∈ domain, objective x μ q p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {u w : ι → ℝ} {a : ℝ},
      Tendsto u l atTop → (∀ᶠ t in l, w t ∈ Ioo 0 1) → Tendsto w l (𝓝 a) →
      (0 < TDist.exponent x μ q → Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 0)) ∧
      (TDist.exponent x μ q = 0 →
        Tendsto (fun t ↦ objective x μ q (u t,w t)) l (𝓝 (heldMeanHeight x μ q a)))) := by
  refine ⟨?_,fun hp hu ↦ remote_ends x hn hq (hp.mono fun _ h ↦ h.2)
    (hp.mono fun _ h ↦ h.1) (.inl hu),
    fun left hs ↦ (half_envelope x μ q _ hq hs left).1,
    fun _ hb _ hM ↦ boundary_trace x μ q hq hn hb hM,(collapse_cases x μ q hq).2⟩
  constructor
  · intro hub
    by_contra! he
    have h (j : ℕ) : ∃ p ∈ domain, (j : ℝ) < objective x μ q p := by
      obtain ⟨_,⟨p,hp,rfl⟩,hlt⟩ := not_bddAbove_iff.mp hub j
      exact ⟨p,hp,hlt⟩
    choose p hp hl using h
    obtain ⟨φ,hφ,⟨z,hz,ht⟩ | ⟨B,hB,ht⟩⟩ := subseq_or_boundary x μ q hq hn he hp
    · have hlim := (differentiableAt_objective x μ q hz).continuousAt.tendsto.comp ht
      have he' := (hlim.eventually (gt_mem_nhds (lt_add_one (objective x μ q z))))
      have hm := (tendsto_natCast_atTop_atTop.comp hφ.tendsto_atTop).eventually_ge_atTop
        (objective x μ q z+1)
      obtain ⟨j,hj,hj'⟩ := (he'.and hm).exists
      exact hj.not_ge (hj'.trans (hl (φ j)).le)
    · have hm := (tendsto_natCast_atTop_atTop.comp hφ.tendsto_atTop).eventually_ge_atTop (B+1)
      obtain ⟨j,hj,hj'⟩ := ((ht (B+1) (lt_add_one B)).and hm).exists
      exact hj.not_ge (hj'.trans (hl (φ j)).le)
  · intro he hbound
    obtain ⟨M,hM⟩ := hbound
    obtain ⟨u,hu,hu'⟩ := ((eventually_gt_atTop 0).and
      (((collapse_cases x μ q hq).1 he).eventually_gt_atTop M)).exists
    exact hu'.not_ge (hM ⟨(u,1/2),⟨hu,by norm_num⟩,rfl⟩)

/-- A finite score zero tying or exceeding all the held-mean half and
collapse heights characterizes attainment. -/
theorem criterion (x : Fin n → ℝ) (μ q : ℝ) (hq : 2 < q) (hn : 0 < n) :
    (∃ p ∈ domain, IsMaxOn (objective x μ q) domain p) ↔
      BddAbove (objective x μ q '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ q) p = 0 ∧
        ∀ B, boundaryValue x μ q B → B ≤ objective x μ q p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hbound : BddAbove (objective x μ q '' domain) :=
      ⟨objective x μ q p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_Ioi.prod isOpen_Ioo
    exact ⟨hbound,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x μ q hq hn hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hB⟩
    have he : 0 ≤ TDist.exponent x μ q :=
      le_of_not_gt fun h ↦ (failure x μ q hq hn).1.mpr h hbound
    by_cases hm : IsMaxOn (objective x μ q) domain p
    · exact ⟨p,hp,hm⟩
    · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
      push Not at hm
      obtain ⟨a,ha,hpa⟩ := hm
      let K := {z ∈ domain | objective x μ q a ≤ objective x μ q z}
      have hK : IsCompact K := superlevel_compact x μ q hq hn he
        (fun B h ↦ (hB B h).trans_lt hpa)
      have hc : ContinuousOn (objective x μ q) K :=
        fun _ hz ↦ (differentiableAt_objective x μ q hz.1).continuousAt.continuousWithinAt
      obtain ⟨z,hz,hzm⟩ := hK.exists_isMaxOn ⟨a,ha,le_rfl⟩ hc
      exact ⟨z,hz.1,fun b hb ↦ if h : objective x μ q a ≤ objective x μ q b then hzm ⟨hb,h⟩
        else (le_of_not_ge h).trans hz.2⟩

end
end UnivariateML.SS3HeldMeanShape

end
