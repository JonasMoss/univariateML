module

public import UnivariateML.Family.SS3HeldSkew
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Skew Student with mean and skew held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMeanSkew

open TwoPieceStudent SS3HeldShapeSkew SS3Collapse SS3Normal SS3FreeWidthCollapse
open SS3HeldSkew (denominatorInverse positive_width_faces collapse_inverse)

noncomputable section

variable {n : ℕ}

def domain : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 2

def join (μ w s q : ℝ) : ℝ := μ - (sqrt q * halfMoment q) * (1-2*w) * s

def objective (x : Fin n → ℝ) (μ w : ℝ) (p : ℝ × ℝ) : ℝ :=
  SS3HeldSkew.objective x w (join μ w p.1 p.2,p.1,p.2)

def boundaryValue (x : Fin n → ℝ) (μ w B : ℝ) : Prop :=
  B = 0 ∨ (∃ s > 0, B = normalValue x w (μ-normalHalfMoment*(1-2*w)*s) (1/s)) ∨
    (∃ s > 0, B = objective x μ w (s,2)) ∨
      (TDist.exponent x μ 2 = 0 ∧ B = heldMeanHeight x μ 2 w)

private theorem join_eq (μ w s q : ℝ) :
    join μ w s q = heldMeanJoin μ q (denominatorInverse s q) w := by
  unfold join heldMeanJoin denominatorInverse meanOffset
  rw [one_div,div_inv_eq_mul]
  ring

private theorem inverse_pos {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    0 < denominatorInverse s q := one_div_pos.mpr (mul_pos (sqrt_pos.2 hq) hs)

private theorem inverse_cancel {s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
    1/(sqrt q * denominatorInverse s q) = s := by
  unfold denominatorInverse
  field_simp [(sqrt_pos.2 hq).ne',hs.ne']

private theorem objective_eq (x : Fin n → ℝ) (μ w q u : ℝ) (hq : 0 < q) (hu : 0 < u) :
    objective x μ w (denominatorInverse u q,q) = exp (logAlongAtom x μ q w (meanOffset q w) u) := by
  have h : denominatorInverse (denominatorInverse u q) q = u := inverse_cancel hu hq
  unfold objective SS3HeldSkew.objective
  simp only [join_eq,h]
  unfold value logLik logAlongAtom loss
  congr 3
  apply Finset.sum_congr rfl
  intro i _
  have he : (x i-heldMeanJoin μ q u w)*u = (x i-μ)*u+meanOffset q w := by
    unfold heldMeanJoin
    field_simp
    ring
  rw [he]

private theorem continuous_objective (x : Fin n → ℝ) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    ContinuousOn (objective x μ w) domain := by
  intro p hp
  have hs : 0 < p.1 := hp.1
  have hq₂ : 2 < p.2 := hp.2
  have hq : 0 < p.2 := by linarith
  have hS : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ p.1) p := differentiableAt_fst
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ p.2) p := differentiableAt_snd
  have hSqrt := (hasDerivAt_sqrt hq.ne').differentiableAt.comp p hQ
  have hM := (SS3VariableShape.halfMoment_differentiableAt (by linarith : 1 < p.2)).comp p hQ
  have hU : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ denominatorInverse p.1 p.2) p := by
    unfold denominatorInverse
    simp only [one_div]
    change DifferentiableAt ℝ (((sqrt ∘ Prod.snd) * Prod.fst)⁻¹) p
    exact (hSqrt.mul hS).inv (mul_ne_zero (sqrt_pos.2 hq).ne' hs.ne')
  have hc : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ join μ w p.1 p.2) p := by
    unfold join
    exact (((hSqrt.mul hM).mul_const (1-2*w)).mul hS).const_sub μ
  exact (SS3VariableShape.value_differentiableAt x hQ hc hU
    (differentiableAt_const _) hq (inverse_pos hs hq) hw).continuousAt.continuousWithinAt

private theorem join_finite_limit {ι : Type*} {l : Filter ι} (μ w : ℝ)
    {s q : ι → ℝ} {a b : ℝ} (hB : 1 < b) (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ join μ w (s t) (q t)) l (𝓝 (join μ w a b)) := by
  have hM := ((halfMoment_continuousAt hB).tendsto.comp hq)
  exact ((((hq.sqrt.mul hM).mul_const (1-2*w)).mul hs).const_sub μ)

private theorem join_normal_limit {ι : Type*} {l : Filter ι} (μ w : ℝ)
    {s q : ι → ℝ} {a : ℝ} (hs : Tendsto s l (𝓝 a)) (hq : Tendsto q l atTop) :
    Tendsto (fun t ↦ join μ w (s t) (q t)) l (𝓝 (μ-normalHalfMoment*(1-2*w)*a)) :=
  ((((halfMoment_limit.comp hq).mul_const (1-2*w)).mul hs).const_sub μ)

/-- With mean and skew fixed, the positive-width endpoints retain the
moving join dictated by the held mean. -/
theorem positive_faces {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {w a : ℝ} (hw : w ∈ Ioo 0 1) (ha : 0 < a) {s q : ι → ℝ} (hs : Tendsto s l (𝓝 a)) :
    (Tendsto q l (𝓝 2) → Tendsto (fun t ↦ objective x μ w (s t,q t)) l
      (𝓝 (objective x μ w (a,2)))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ objective x μ w (s t,q t)) l
      (𝓝 (normalValue x w (μ-normalHalfMoment*(1-2*w)*a) (1/a)))) := by
  exact ⟨fun hq ↦ (positive_width_faces x hw ha (join_finite_limit μ w (by norm_num) hs hq) hs).1 hq,
    fun hq ↦ (positive_width_faces x hw ha (join_normal_limit μ w hs hq) hs).2 hq⟩

private theorem infinite_width {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) {s q : ι → ℝ}
    (hs : Tendsto s l atTop) (hq : ∀ᶠ t in l, 2 < q t) :
    Tendsto (fun t ↦ objective x μ w (s t,q t)) l (𝓝 0) := by
  have hpos := hs.eventually_gt_atTop 0
  apply SS3Normal.remote_ends x hn hq (.of_forall fun _ ↦ hw)
    ((hpos.and hq).mono fun _ h ↦ inverse_pos h.1 (by linarith [h.2]))
  exact .inl (hs.congr' ((hpos.and hq).mono fun _ h ↦
    (inverse_cancel h.1 (by linarith [h.2])).symm))

private theorem sharp_collapse (x : Fin n → ℝ) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1)
    (he : TDist.exponent x μ 2 = 0) :
    Tendsto (fun u : ℝ ↦ objective x μ w (denominatorInverse u (2+1/u),2+1/u)) atTop
      (𝓝 (heldMeanHeight x μ 2 w)) := by
  let q (u : ℝ) := 2+1/u
  obtain ⟨hq,hr⟩ := critical_shape_path
  have hd := tendsto_nhdsWithin_iff.mp hq
  have h := ((heldMean_collapse x μ le_rfl hd.1 (u := id) tendsto_id (w := fun _ ↦ w)
    tendsto_const_nhds hd.2 (.of_forall fun _ ↦ hw)).2 rfl he).2 hr
  apply h.congr'
  filter_upwards [hd.2,eventually_gt_atTop (0 : ℝ)] with u huq hu
  have hq₀ : 0 < q u := by change 2 < q u at huq; linarith
  have heq : denominatorInverse (denominatorInverse u (q u)) (q u) = u :=
    inverse_cancel hu hq₀
  simp only [show (2+1/u) = q u by rfl,objective,SS3HeldSkew.objective,join_eq,heq,id_eq]

private theorem negative_unbounded (x : Fin n → ℝ) (μ : ℝ) {w : ℝ}
    (hw : w ∈ Ioo 0 1) (he : TDist.exponent x μ 2 < 0) :
    ¬ BddAbove (objective x μ w '' domain) := by
  have hc : Continuous (TDist.exponent x μ) := by unfold TDist.exponent; fun_prop
  have hh := hc.continuousAt.continuousWithinAt (s := Ioi 2) (x := 2)
  have hmem : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
  obtain ⟨q,hq,hq'⟩ := (hmem.and (hh.tendsto.eventually (gt_mem_nhds he))).exists
  have ht := tendsto_exp_atTop.comp ((TwoPieceStudent.collapse_cases x μ q w (meanOffset q w) hw).1 hq')
  intro h
  obtain ⟨B,hB⟩ := h
  obtain ⟨u,hu,hu'⟩ := ((eventually_gt_atTop (0 : ℝ)).and (ht.eventually_gt_atTop B)).exists
  have hle := hB ⟨(denominatorInverse u q,q),⟨inverse_pos hu (by linarith),hq⟩,rfl⟩
  rw [objective_eq x μ w q u (by linarith) hu] at hle
  exact hu'.not_ge hle


/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ}
    (hw : w ∈ Ioo 0 1) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objective x μ w) (boundaryValue x μ w) := by
  intro p hp
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1, (p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let s := fun j ↦ (p (φ j)).1
  let q := fun j ↦ (p (φ j)).2
  let u := fun j ↦ denominatorInverse (s j) (q j)
  have hpos : ∀ᶠ j in atTop, 0 < s j := .of_forall fun j ↦ (hp (φ j)).1
  have hmem : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).2
  have hs : Tendsto (fun j ↦ (s j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  refine ⟨φ,hφ,?_⟩
  have hzero (h : Tendsto (fun j ↦ objective x μ w (s j,q j)) atTop (𝓝 0)) :
      ∃ B, boundaryValue x μ w B ∧ ∀ A > B, ∀ᶠ j in atTop, objective x μ w (p (φ j)) < A :=
    ⟨0,.inl rfl, fun A hA ↦ h.eventually (gt_mem_nhds hA)⟩
  generalize z.1 = zs at hs
  generalize z.2 = zq at hq
  cases zs using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hpos.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp hs).eventually_le_atBot 0)).exists
    exact (hj.not_ge hbad).elim
  | top =>
    exact .inr (hzero (infinite_width x hn μ hw (EReal.tendsto_coe_nhds_top_iff.mp hs) hmem))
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
        have hx : ∃ i, x i ≠ μ := by
          by_contra! ht
          rw [TDist.exponent_all_tied x μ 2 ht] at he
          have hN : (0 : ℝ) < n := by exact_mod_cast hn
          linarith
        have hsa : Tendsto (fun j ↦ 1/(sqrt (q j)*u j)) atTop (𝓝[>] 0) :=
          (tendsto_nhdsWithin_iff.mpr ⟨ha,hpos⟩).congr' ((hpos.and hmem).mono
            fun _ h ↦ (inverse_cancel h.1 (by linarith [h.2])).symm)
        have hc : Tendsto (fun j ↦ join μ w (s j) (q j)) atTop (𝓝 μ) := by
          simpa only [mul_zero,sub_zero] using join_normal_limit μ w ha hq'
        exact .inr (hzero (zero_width_normal_corner x hq' hc hsa (.of_forall fun _ ↦ hw)
          ((hpos.and hmem).mono fun _ h ↦ inverse_pos h.1 (by linarith [h.2])) hx))
      · have hN := (positive_faces x μ hw ha₀ ha).2 hq'
        exact .inr ⟨_,.inr (.inl ⟨a,ha₀,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
    | coe b =>
      have hb := EReal.tendsto_coe.mp hq
      have hb' := ge_of_tendsto hb (hmem.mono fun _ h ↦ h.le)
      rcases ha'.eq_or_lt with hEq | ha₀
      · subst a
        have hu := collapse_inverse (tendsto_nhdsWithin_iff.mpr ⟨ha,hpos⟩) hb
          (hmem.mono fun _ h ↦ by linarith)
        have h := heldMean_collapse x μ hb' hb hu (w := fun _ ↦ w) tendsto_const_nhds
          hmem (.of_forall fun _ ↦ hw)
        have hEq (j : ℕ) : objective x μ w (s j,q j) =
            value x (q j) w (heldMeanJoin μ (q j) (u j) w,u j) := by
          unfold objective SS3HeldSkew.objective
          rw [join_eq]
        have hlt (hpos : 0 < TDist.exponent x μ b) :
            Tendsto (fun j ↦ objective x μ w (s j,q j)) atTop (𝓝 0) :=
          (h.1 hpos).congr fun _ ↦ (hEq _).symm
        rcases hb'.eq_or_lt with hbEq | hb₀
        · subst b
          rcases he.eq_or_lt with he | he
          · exact .inr ⟨_, .inr (.inr (.inr ⟨he.symm,rfl⟩)),fun A hA ↦
              ((h.2 rfl he.symm).1 A hA).mono fun j h ↦ by rwa [hEq]⟩
          · exact .inr (hzero (hlt he))
        · exact .inr (hzero (hlt (exponent_pos_above x hn μ hb₀ he)))
      · rcases hb'.eq_or_lt with hEq | hb₀
        · subst b
          have hT := (positive_faces x μ hw ha₀ ha).1 hb
          exact .inr ⟨_,.inr (.inr (.inl ⟨a,ha₀,rfl⟩)),fun A hA ↦ hT.eventually (gt_mem_nhds hA)⟩
        · exact .inl ⟨(a,b),⟨ha₀,hb₀⟩,ha.prodMk_nhds hb⟩

private theorem boundary_trace (x : Fin n → ℝ) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) {B M : ℝ}
    (hb : boundaryValue x μ w B) (hM : ∀ p ∈ domain, objective x μ w p ≤ M) : B ≤ M := by
  rcases hb with rfl | ⟨s,hs,rfl⟩ | ⟨s,hs,rfl⟩ | ⟨he,rfl⟩
  · exact (exp_pos _).le.trans (hM (1,3) (by norm_num [domain]))
  · have ht := (positive_faces x μ hw hs (s := fun _ : ℝ ↦ s) tendsto_const_nhds).2 tendsto_id
    exact le_of_tendsto ht ((eventually_gt_atTop 2).mono fun q hq ↦ hM (s,q) ⟨hs,hq⟩)
  · have ht := (positive_faces x μ hw hs (s := fun _ : ℝ ↦ s) tendsto_const_nhds).1
      (show Tendsto id (𝓝[>] (2 : ℝ)) (𝓝 2) from nhdsWithin_le_nhds)
    have hmem : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
    exact le_of_tendsto ht (hmem.mono fun q hq ↦ hM (s,q) ⟨hs,hq⟩)
  · have hq := (tendsto_nhdsWithin_iff.mp critical_shape_path.1).2
    apply le_of_tendsto (sharp_collapse x μ hw he)
    filter_upwards [hq,eventually_gt_atTop (0 : ℝ)] with u hq hu
    have hq' : 2 < 2+1/u := hq
    exact hM _ ⟨inverse_pos hu (by linarith : 0 < 2+1/u),hq⟩

/-- With mean and skew held, the divergence test uses only the held
mean. The bounded failure alternatives are the matched normal and
shape-two profiles and sharp collapse at that mean. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let D := domain
    let f := objective x μ w
    let F := {B | boundaryValue x μ w B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro hu
      by_contra! he
      exact hu (SS3Sequence.bddAbove (continuous_objective x μ hw) (exhausts x hn μ hw he))
    · exact negative_unbounded x μ hw
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x μ hw) (exhausts x hn μ hw he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x μ hw hb hM)

/-- Joint shape and width attain a maximum exactly when the envelope
is bounded and a finite score zero reaches every admitted face. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ) {w : ℝ} (hw : w ∈ Ioo 0 1) :
    (∃ p ∈ domain, IsMaxOn (objective x μ w) domain p) ↔
      BddAbove (objective x μ w '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x μ w) p = 0 ∧ ∀ B, boundaryValue x μ w B → B ≤ objective x μ w p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objective x μ w '' domain) :=
      ⟨objective x μ w p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_Ioi.prod isOpen_Ioi
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x μ hw hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he : 0 ≤ TDist.exponent x μ 2 :=
      le_of_not_gt fun h ↦ (failure x hn μ hw).1.mpr h hbound
    exact SS3Sequence.max_of_witness (continuous_objective x μ hw) (exhausts x hn μ hw he) hp hb

end
end UnivariateML.SS3HeldMeanSkew

end
