module

public import UnivariateML.Family.SS3Collapse
public import UnivariateML.Family.SS3HeldShapeSd
public import UnivariateML.Family.TwoPiece2StudentExtreme
public import UnivariateML.Generic.SS3Sequence
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Joint join, width and skew at held Student shape -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldShape

open TwoPieceStudent SS3HeldShapeSkew SS3Collapse SS3HeldShapeSd

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ × ℝ) := univ ×ˢ (Ioi 0 ×ˢ Ioo 0 1)

def objective (x : Fin n → ℝ) (q : ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  value x q p.2.2 (p.1,p.2.1)

def halfProfile (x : Fin n → ℝ) (hn : 0 < n) (q u : ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  broadValue y q (low y hn) u

private theorem critical_height_pos (x : Fin n → ℝ) (y q : ℝ) {w : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) : 0 < freeMeanHeight x y q w := by
  unfold freeMeanHeight
  refine mul_pos (exp_pos _) (Finset.prod_pos fun i _ ↦ ?_)
  by_cases hi : x i = y
  · simp [hi]
  · simp only [hi,ite_false]
    have hs : 0 < side w (x i-y) := by
      unfold side
      split
      · exact hw.1
      · exact sub_pos.mpr hw.2
    exact rpow_pos_of_pos (div_pos (sq_pos_of_pos hs) (sq_pos_of_ne_zero (sub_ne_zero.mpr hi))) _

/-- Fixed-shape collapse is zero when the atom exponent is positive,
has a sharp joint upper height when critical, and has an exactly
factorized diverging vertical path when the exponent is negative. -/
theorem collapse_cases (x : Fin n → ℝ) (y q : ℝ) (hq : 2 < q) :
    let E := TDist.exponent x y q
    (E < 0 → Tendsto (fun u ↦ objective x q (y,u,1/2)) atTop atTop) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ},
      Tendsto c l (𝓝 y) → Tendsto u l atTop → Tendsto w l (𝓝 a) →
      (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      (0 < E → Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
      (E = 0 →
        Tendsto (fun t ↦ objective x q (y,u t,w t)) l (𝓝 (freeMeanHeight x y q a)) ∧
        ∀ B > freeMeanHeight x y q a, ∀ᶠ t in l, objective x q (c t,u t,w t) < B)) := by
  intro E
  have hfac {ι : Type} {l : Filter ι} {c u w : ι → ℝ}
      (hu : Tendsto u l atTop) (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) :
      (fun t ↦ exp (-E * log (u t)) * remnant x y q (w t) (c t) (u t)) =ᶠ[l]
        (fun t ↦ objective x q (c t,u t,w t)) := by
    filter_upwards [hu.eventually_gt_atTop 0,hw] with t hu hw
    exact (factorization x y q _ _ _ hu hw).symm
  have hj {ι : Type} {l : Filter ι} {u w : ι → ℝ} {a : ℝ}
      (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a)) :
      Tendsto (fun t ↦ remnant x y q (w t) y (u t)) l (𝓝 (freeMeanHeight x y q a)) := by
    obtain ⟨g,hg,hg'⟩ := freeMean_remnant_upper x y (by linarith : 0 < q)
      tendsto_const_nhds hu hw (q := fun _ ↦ q) tendsto_const_nhds
    exact hg.congr' (hg'.mono fun _ h ↦ (h.2 rfl).symm)
  constructor
  · intro h
    have hw : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
    have hlim := hj (u := id) tendsto_id (tendsto_const_nhds (x := (1/2 : ℝ)) (f := atTop))
    have hpow := tendsto_exp_atTop.comp (tendsto_log_atTop.const_mul_atTop (neg_pos.mpr h))
    exact (hlim.pos_mul_atTop (critical_height_pos x y q hw) hpow).congr' (by
      filter_upwards [hfac (c := fun _ ↦ y) tendsto_id (.of_forall fun _ ↦ hw)] with t ht
      exact (mul_comm _ _).trans ht)
  · intro ι l c u w a hc hu ha hw
    obtain ⟨g,hg,hg'⟩ := freeMean_remnant_upper x y (by linarith : 0 < q)
      hc hu ha (q := fun _ ↦ q) tendsto_const_nhds
    constructor
    · intro h
      have hpow := tendsto_exp_atBot.comp ((tendsto_log_atTop.comp hu).const_mul_atTop_of_neg
        (neg_lt_zero.mpr h))
      have htop : Tendsto (fun t ↦ exp (-E*log (u t))*g t) l (𝓝 0) := by
        simpa only [zero_mul, Function.comp_apply] using hpow.mul hg
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htop
        (.of_forall fun _ ↦ exp_nonneg _) ?_
      filter_upwards [hfac (c := c) hu hw,hg'] with t ht ht'
      rw [← ht]
      exact mul_le_mul_of_nonneg_left ht'.1 (exp_nonneg _)
    · intro he
      have hz (t : ι) : exp (-E*log (u t)) = 1 := by rw [he,neg_zero,zero_mul,exp_zero]
      refine ⟨(hj hu ha).congr' ((hfac (c := fun _ ↦ y) hu hw).mono
        fun t ht ↦ by simpa only [hz,one_mul] using ht), ?_⟩
      intro B hB
      filter_upwards [hfac (c := c) hu hw,hg',hg.eventually (gt_mem_nhds hB)] with t ht ht' hlt
      rw [← ht,hz,one_mul]
      exact ht'.1.trans_lt hlt

private theorem low_supported (x : Fin n → ℝ) (hn : 0 < n) :
    (∀ i, low x hn ≤ x i) ∧ ∃ i, x i = low x hn := by
  refine ⟨fun i ↦ Finset.min'_le _ _ (Finset.mem_image_of_mem x (Finset.mem_univ i)), ?_⟩
  have h := Finset.min'_mem (Finset.univ.image x)
    ⟨x ⟨0,hn⟩, Finset.mem_image_of_mem x (Finset.mem_univ _)⟩
  obtain ⟨i,_,hi⟩ := Finset.mem_image.mp h
  exact ⟨i,hi⟩

private theorem half_le_profile (x : Fin n → ℝ) (hn : 0 < n) {q c u : ℝ}
    (hq : 2 < q) (hu : 0 < u) :
    rightHalf x q c u ≤ halfProfile x hn q u false := by
  rcases low_supported x hn with ⟨hlow,i,hi⟩
  by_cases h : ∀ j, c ≤ x j
  · have hc : c ≤ low x hn := hi ▸ h i
    unfold rightHalf
    rw [ite_eq_left h]
    change broadValue x q c u ≤ broadValue x q (low x hn) u
    unfold broadValue
    apply exp_le_exp.mpr
    apply sub_le_sub_left
    apply mul_le_mul_of_nonneg_left _ (by linarith)
    apply Finset.sum_le_sum
    intro j _
    apply log_le_log (by positivity)
    apply add_le_add_right
    exact pow_le_pow_left₀ (mul_nonneg (sub_nonneg.mpr (hlow j)) hu.le)
      (mul_le_mul_of_nonneg_right (sub_le_sub_left hc _) hu.le) 2
  · rw [rightHalf,ite_eq_right h]
    exact exp_nonneg _

/-- At either positive-width half boundary, the largest supported value
uses the corresponding sample extreme. It is attained as an exact-join trace. -/
theorem half_envelope (x : Fin n → ℝ) (hn : 0 < n) {q s : ℝ} (hq : 2 < q) (hs : 0 < s)
    (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
      Tendsto u l (𝓝 s) → Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x hn q s left, ∀ᶠ t in l, objective x q (c t,u t,w t) < B) ∧
    ∃ a : ℝ, (∃ i, x i = a) ∧
      Tendsto (fun w ↦ objective x q (a,s,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfProfile x hn q s left)) := by
  have hreflect {ι : Type} {l : Filter ι} {w : ι → ℝ}
      (hw : Tendsto w l (𝓝[Ioo 0 1] 1)) :
      Tendsto (fun t ↦ 1-w t) l (𝓝[Ioo 0 1] 0) := by
    obtain ⟨h,h'⟩ := tendsto_nhdsWithin_iff.mp hw
    exact tendsto_nhdsWithin_iff.mpr ⟨by
        simpa only [sub_self] using (tendsto_const_nhds (x := (1 : ℝ))).sub h,
      h'.mono fun _ ht ↦ ⟨sub_pos.mpr ht.2,sub_lt_self _ ht.1⟩⟩
  cases left
  · refine ⟨?_,low x hn,(low_supported x hn).2,?_⟩
    · intro ι l c u w a hc hu hw B hB
      exact right_half_upper x hq hs hc hu hw B ((half_le_profile x hn hq hs).trans_lt hB)
    · exact right_half_trace x (low_supported x hn).1 hs tendsto_const_nhds tendsto_id
  · let y := fun i ↦ -x i
    refine ⟨?_, -low y hn, ?_, ?_⟩
    · intro ι l c u w a hc hu hw B hB
      have h := right_half_upper y hq hs hc.neg hu (hreflect hw) B
        ((half_le_profile y hn hq hs).trans_lt hB)
      filter_upwards [h] with t ht
      rwa [value_reflect] at ht
    · obtain ⟨i,hi⟩ := (low_supported y hn).2
      exact ⟨i,by have h : -x i = low y hn := hi; linarith⟩
    · have h := right_half_trace (q := q) y (low_supported y hn).1 hs
        (u := fun _ : ℝ ↦ s) tendsto_const_nhds tendsto_id
      refine (h.comp (hreflect tendsto_id)).congr fun w ↦ ?_
      simpa only [Function.comp_apply,id_eq,neg_neg,y,objective] using value_reflect x q w (-low y hn) s

def boundaryValue (x : Fin n → ℝ) (hn : 0 < n) (q B : ℝ) : Prop :=
  B = 0 ∨ (∃ s > 0, ∃ left, B = halfProfile x hn q s left) ∨
    (∃ y, TDist.exponent x y q = 0 ∧ ∃ a ∈ Icc 0 1, B = freeMeanHeight x y q a)

private theorem differentiableAt_objective (x : Fin n → ℝ) (q : ℝ)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ domain) : DifferentiableAt ℝ (objective x q) p := by
  have hu : 0 < p.2.1 := hp.2.1
  have hw : p.2.2 ∈ Ioo (0 : ℝ) 1 := hp.2.2
  let r (i : Fin n) (t : ℝ × ℝ × ℝ) := (x i-t.1)*t.2.1
  change DifferentiableAt ℝ (fun t ↦ exp
    (n * (logPeak q + log t.2.1) - (q+1)/2 * ∑ i, loss t.2.2 (r i t))) p
  apply differentiable_exp.differentiableAt.comp p
  have hs : DifferentiableAt ℝ (fun t : ℝ × ℝ × ℝ ↦ ∑ i, loss t.2.2 (r i t)) p := by
    apply DifferentiableAt.fun_sum
    intro i _
    have hr : DifferentiableAt ℝ (r i) p := by unfold r; fun_prop
    have hv : DifferentiableAt ℝ (fun t : ℝ × ℝ × ℝ ↦ t.2.2) p := by fun_prop
    exact SS3Sides.differentiableAt_loss hr hv hw.1.ne' (sub_pos.mpr hw.2).ne'
  have hlog : DifferentiableAt ℝ (fun t : ℝ × ℝ × ℝ ↦ log t.2.1) p := by
    change DifferentiableAt ℝ (log ∘ fun t : ℝ × ℝ × ℝ ↦ t.2.1) p
    exact (hasDerivAt_log hu.ne').differentiableAt.comp p (by fun_prop)
  exact ((hlog.const_add _).const_mul _).sub (hs.const_mul _)

private theorem continuous_objective (x : Fin n → ℝ) (q : ℝ) :
    ContinuousOn (objective x q) domain :=
  fun _ hp ↦ (differentiableAt_objective x q hp).continuousAt.continuousWithinAt


private theorem closed_skew_limit {w : ℕ → ℝ} {z : EReal}
    (hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z))
    (hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1) :
    ∃ a ∈ Icc (0 : ℝ) 1, Tendsto w atTop (𝓝 a) := by
  cases z using EReal.rec with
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
    exact ⟨a,⟨ge_of_tendsto ha (hmem.mono fun _ h ↦ h.1.le),
      le_of_tendsto ha (hmem.mono fun _ h ↦ h.2.le)⟩,ha⟩

/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q)
    (he : ∀ y, 0 ≤ TDist.exponent x y q) :
    SS3Sequence.Exhausts domain (objective x q) (boundaryValue x hn q) := by
  intro p hp
  let f : ℕ → EReal × EReal × EReal := fun j ↦ ((p j).1, (p j).2.1, (p j).2.2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let u := fun j ↦ (p (φ j)).2.1
  let w := fun j ↦ (p (φ j)).2.2
  have hpos : ∀ᶠ j in atTop, 0 < u j := .of_forall fun j ↦ (hp (φ j)).2.1
  have hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2.2
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hu : Tendsto (fun j ↦ (u j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2.2) :=
    ((continuous_snd.comp continuous_snd).tendsto z).comp hf
  obtain ⟨a,ha,hw'⟩ := closed_skew_limit hw hmem
  refine ⟨φ,hφ,?_⟩
  have hremote (h : Tendsto u atTop (𝓝 0) ∨ Tendsto (fun j ↦ |c j|) atTop atTop) :
      ∃ B, boundaryValue x hn q B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x q (p (φ j)) < A :=
    ⟨0,.inl rfl, fun A hA ↦ (remote_ends x hn hq hmem hpos h).eventually (gt_mem_nhds hA)⟩
  generalize z.1 = zc at hc
  generalize z.2.1 = zu at hu
  cases zc using EReal.rec with
  | bot =>
    have ht := EReal.tendsto_coe_nhds_bot_iff.mp hc
    exact .inr (hremote (.inr (tendsto_atTop.mpr fun A ↦
      (ht.eventually_le_atBot (-A)).mono fun _ h ↦ (neg_le_abs _).trans' (by linarith))))
  | top =>
    have ht := EReal.tendsto_coe_nhds_top_iff.mp hc
    exact .inr (hremote (.inr (tendsto_atTop.mpr fun A ↦
      (ht.eventually_ge_atTop A).mono fun _ h ↦ h.trans (le_abs_self _))))
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    cases zu using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hbad⟩ := (hpos.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hu).eventually_le_atBot 0)).exists
      exact (hj.not_ge hbad).elim
    | top =>
      have hh := (collapse_cases x y q hq).2 hy (EReal.tendsto_coe_nhds_top_iff.mp hu) hw' hmem
      rcases (he y).eq_or_lt with hEq | hlt
      · exact .inr ⟨_,.inr (.inr ⟨y,hEq.symm,a,ha,rfl⟩),(hh.2 hEq.symm).2⟩
      · exact .inr ⟨0,.inl rfl,fun A hA ↦ (hh.1 hlt).eventually (gt_mem_nhds hA)⟩
    | coe s =>
      have hs := EReal.tendsto_coe.mp hu
      have hs' := ge_of_tendsto hs (hpos.mono fun _ h ↦ h.le)
      rcases hs'.eq_or_lt with hEq | hs₀
      · subst s
        exact .inr (hremote (.inl hs))
      · have hhalf (left : Bool) (h : a = (if left then 1 else 0)) :
            ∃ B, boundaryValue x hn q B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x q (p (φ j)) < A :=
          ⟨_,.inr (.inl ⟨s,hs₀,left,rfl⟩),(half_envelope x hn hq hs₀ left).1 hy hs
            (tendsto_nhdsWithin_iff.mpr ⟨h ▸ hw',hmem⟩)⟩
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with h | h | h
        · exact .inr (hhalf false h)
        · exact .inr (hhalf true h)
        · exact .inl ⟨(y,s,a),⟨mem_univ _,hs₀,h⟩,hy.prodMk_nhds (hs.prodMk_nhds hw')⟩

private theorem boundary_trace (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q) {B M : ℝ}
    (hb : boundaryValue x hn q B) (hM : ∀ p ∈ domain, objective x q p ≤ M) : B ≤ M := by
  rcases hb with rfl | ⟨s,hs,left,rfl⟩ | ⟨y,he,a,ha,rfl⟩
  · exact (exp_pos _).le.trans (hM (0,1,1/2) (by norm_num [domain]))
  · obtain ⟨c,_,ht⟩ := (half_envelope x hn hq hs left).2
    have : (𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0)).NeBot :=
      mem_closure_iff_nhdsWithin_neBot.mp (by
        rw [closure_Ioo zero_ne_one]
        cases left <;> norm_num)
    have hmem : ∀ᶠ w in 𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0), w ∈ Ioo 0 1 :=
      self_mem_nhdsWithin
    exact le_of_tendsto ht (hmem.mono fun w hw ↦ hM (c,s,w) ⟨mem_univ _,hs,hw⟩)
  · let w (u : ℝ) := (a*u+1/2)/(u+1)
    have hw : ∀ᶠ u : ℝ in atTop, w u ∈ Ioo 0 1 := by
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with u hu
      have hpos : 0 < u+1 := by positivity
      refine ⟨div_pos (by nlinarith [mul_nonneg ha.1 hu.le]) hpos,(div_lt_one hpos).mpr ?_⟩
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
    have ht := (((collapse_cases x y q hq).2 (c := fun _ ↦ y) tendsto_const_nhds
      tendsto_id hlim hw).2 he).1
    exact le_of_tendsto ht ((hw.and (eventually_gt_atTop 0)).mono
      fun u h ↦ hM (y,u,w u) ⟨mem_univ _,h.2,h.1⟩)

/-- Joint superlevels above all fixed-shape boundary heights are compact. -/
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q)
    (he : ∀ y, 0 ≤ TDist.exponent x y q) {M : ℝ}
    (hM : ∀ B, boundaryValue x hn q B → B < M) :
    IsCompact {p ∈ domain | M ≤ objective x q p} :=
  SS3Sequence.superlevel_compact (continuous_objective x q) (exhausts x hn hq he) hM

/-- Fixed-shape failure is classified by the signed atom exponents,
the two supporting half profiles, and the sharp critical collapse values. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q) :
    ((¬ BddAbove (objective x q '' domain)) ↔ ∃ y, TDist.exponent x y q < 0) ∧
    (∀ B, boundaryValue x hn q B → ∀ M, (∀ p ∈ domain, objective x q p ≤ M) → B ≤ M) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ},
      (∀ᶠ t in l, (c t,u t,w t) ∈ domain) →
      (Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) →
      Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
    (∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a s : ℝ} (left : Bool), 0 < s →
      Tendsto c l (𝓝 a) → Tendsto u l (𝓝 s) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfProfile x hn q s left, ∀ᶠ t in l, objective x q (c t,u t,w t) < B) ∧
    (∀ y, (TDist.exponent x y q < 0 → Tendsto (fun u ↦ objective x q (y,u,1/2)) atTop atTop) ∧
      ∀ {ι : Type} {l : Filter ι} {c u w : ι → ℝ} {a : ℝ},
      Tendsto c l (𝓝 y) → Tendsto u l atTop → Tendsto w l (𝓝 a) →
      (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      (0 < TDist.exponent x y q → Tendsto (fun t ↦ objective x q (c t,u t,w t)) l (𝓝 0)) ∧
      (TDist.exponent x y q = 0 →
        Tendsto (fun t ↦ objective x q (y,u t,w t)) l (𝓝 (freeMeanHeight x y q a)) ∧
        ∀ B > freeMeanHeight x y q a, ∀ᶠ t in l, objective x q (c t,u t,w t) < B)) := by
  refine ⟨?_,fun _ hb _ hM ↦ boundary_trace x hn hq hb hM,fun hp he ↦
    remote_ends x hn hq (hp.mono fun _ h ↦ h.2.2) (hp.mono fun _ h ↦ h.2.1) he,
    fun left hs ↦ (half_envelope x hn hq hs left).1,fun y ↦ collapse_cases x y q hq⟩
  constructor
  · intro h
    by_contra! he
    exact h (SS3Sequence.bddAbove (continuous_objective x q) (exhausts x hn hq he))
  · rintro ⟨y,hy⟩ ⟨M,hM⟩
    obtain ⟨u,hu,hu'⟩ := ((eventually_gt_atTop 0).and
      (((collapse_cases x y q hq).1 hy).eventually_gt_atTop M)).exists
    exact hu'.not_ge (hM ⟨(y,u,1/2),⟨mem_univ _,hu,by norm_num⟩,rfl⟩)

/-- The full fixed-shape criterion compares stationary products with
all admitted half and atom boundary heights and retains equality ties. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 2 < q) :
    (∃ p ∈ domain, IsMaxOn (objective x q) domain p) ↔
      BddAbove (objective x q '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x q) p = 0 ∧ ∀ B, boundaryValue x hn q B → B ≤ objective x q p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hbound : BddAbove (objective x q '' domain) :=
      ⟨objective x q p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioo)
    exact ⟨hbound,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x hn hq hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he (y : ℝ) : 0 ≤ TDist.exponent x y q :=
      le_of_not_gt fun h ↦ (failure x hn hq).1.mpr ⟨y,h⟩ hbound
    exact SS3Sequence.max_of_witness (continuous_objective x q) (exhausts x hn hq he) hp hb

/-- A critical atom at a supporting extreme yields an unattained
supremum at the corresponding joint half-collapse. -/
theorem critical_extreme (x : Fin n → ℝ) (hn : 0 < n) {q y : ℝ} (hq : 2 < q)
    (he : TDist.exponent x y q = 0) (left : Bool)
    (hs : if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i) :
    let B := exp (TDist.collapseLogValue x y q + n * log 2)
    IsLUB (objective x q '' domain) B ∧ ∀ p ∈ domain, objective x q p < B := by
  intro B
  obtain ⟨hub,hlt⟩ := TwoPiece2StudentExtreme.criticalExtreme_freeSkew hn x y q hq he left hs
  have eq (c u w : ℝ) : logLik x q w (c,u) = logAlongAtom x y q w ((y-c)*u) u := by
    simp only [logLik,logAlongAtom,loss,show ∀ a : ℝ, (a-y)*u+(y-c)*u = (a-c)*u by intro; ring]
  have hstrict (p : ℝ × ℝ × ℝ) (hp : p ∈ domain) : objective x q p < B := by
    apply exp_lt_exp.mpr
    exact hlt _ ⟨p.1,p.2.1,p.2.2,hp.2.1,hp.2.2,eq _ _ _⟩
  refine ⟨⟨?_,?_⟩,hstrict⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hstrict p hp).le
  · intro M hM
    have hpos : 0 < M := (exp_pos _).trans_le
      (hM ⟨(0,1,1/2),by norm_num [domain],rfl⟩)
    have h := hub.2 (show log M ∈ _ from by
      rintro _ ⟨c,u,w,hu,hw,rfl⟩
      have hle : objective x q (c,u,w) ≤ M :=
        hM ⟨(c,u,w),⟨mem_univ _,hu,hw⟩,rfl⟩
      rw [← eq]
      exact (le_log_iff_exp_le hpos).mpr hle)
    exact (exp_le_exp.mpr h).trans_eq (exp_log hpos)

end
end UnivariateML.SS3HeldShape

end
