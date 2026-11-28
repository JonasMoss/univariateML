module

public import UnivariateML.Family.SS3Normal
public import UnivariateML.Family.SS3LowerShape
public import UnivariateML.Generic.SS3Sequence
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv

set_option linter.style.header false

/-! # Shape-only skew Student with both moments and skew held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMomentsSkew

open TwoPieceStudent SS3Collapse SS3Normal SS3HeldMomentsShape SS3HeldShapeSkew

noncomputable section

variable {n : ℕ}

def shapeDomain : Set ℝ := Ioi 2

def normalFace (x : Fin n → ℝ) (μ σ w : ℝ) : ℝ :=
  normalValue x w (μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w) (normalInverseWidth σ w)

def lowerFace (x : Fin n → ℝ) (μ w : ℝ) : ℝ :=
  if TDist.exponent x μ 2 = 0 then heldMeanHeight x μ 2 w else 0

private theorem differentiable_Gamma_pos {s : ℝ} (hs : 0 < s) :
    DifferentiableAt ℝ Gamma s :=
  differentiableAt_Gamma fun k ↦ by
    have h : 0 ≤ (k : ℝ) := by positivity
    linarith

private theorem differentiable_shape (x : Fin n → ℝ) (μ : ℝ) {q σ w : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w) q := by
  have hpos : 0 < q := by linarith
  have dGamma (a : ℝ) (ha : 0 < (q+a)/2) :
      DifferentiableAt ℝ (fun t : ℝ ↦ Gamma ((t+a)/2)) q := by
    change DifferentiableAt ℝ (Gamma ∘ fun t : ℝ ↦ (t+a)/2) q
    exact (differentiable_Gamma_pos ha).comp q (by fun_prop)
  have dG (a : ℝ) (ha : 0 < (q+a)/2) :
      DifferentiableAt ℝ (fun t : ℝ ↦ log (Gamma ((t+a)/2))) q :=
    (dGamma a ha).log (Gamma_pos_of_pos ha).ne'
  have ha : 0 < (q+0)/2 := by positivity
  have hb : 0 < (q+1)/2 := by positivity
  have hc : 0 < (q+(-1))/2 := by linarith
  have hlogq : DifferentiableAt ℝ log q := (hasDerivAt_log hpos.ne').differentiableAt
  have hM : DifferentiableAt ℝ halfMoment q := by
    unfold halfMoment
    have h₁ := dGamma (-1) hc
    have h₂ := dGamma 0 ha
    simp only [add_zero, ← sub_eq_add_neg] at h₁ h₂
    exact h₁.div (h₂.const_mul _) (mul_pos (sqrt_pos.2 pi_pos)
      (Gamma_pos_of_pos (by positivity : 0 < q/2))).ne'
  have hP : DifferentiableAt ℝ logPeak q := by
    unfold logPeak TDist.logNormalizer
    have h := dG 0 ha
    simp only [add_zero] at h
    have hπ : DifferentiableAt ℝ (fun t : ℝ ↦ log (t*π)) q :=
      (differentiableAt_id.mul_const _).log (mul_pos hpos pi_pos).ne'
    exact (((dG 1 hb).sub h).sub (hπ.div_const 2)).const_add _ |>.add (hlogq.div_const 2)
  let u (t : ℝ) := inverseWidth t σ w
  have hV := varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩
  have hU : DifferentiableAt ℝ u q := by
    have hinv : DifferentiableAt ℝ (fun t : ℝ ↦ 1/(t-2)) q :=
      (differentiableAt_const _).div (differentiableAt_id.sub_const _) (sub_pos.mpr hq).ne'
    have hfrac : DifferentiableAt ℝ (fun t ↦ varianceFraction t w) q := by
      unfold varianceFraction
      exact ((hinv.sub (hM.pow 2)).mul_const _).add
        ((differentiableAt_const _).div (differentiableAt_id.sub_const _) (sub_pos.mpr hq).ne')
    exact (hfrac.sqrt hV.ne').div_const _
  have hu : 0 < u q := div_pos (sqrt_pos.2 hV) hσ
  have hC : DifferentiableAt ℝ (fun t ↦ join μ t σ w) q :=
    ((hM.mul_const _).div hU hu.ne').const_sub _
  let r (i : Fin n) (t : ℝ) := (x i-join μ t σ w)*u t
  have hr (i) : DifferentiableAt ℝ (r i) q := (hC.const_sub _).mul hU
  change DifferentiableAt ℝ (fun t ↦ exp
    (n * (logPeak t+log (u t)) - (t+1)/2 * ∑ i, loss w (r i t))) q
  apply DifferentiableAt.exp
  have hsum : DifferentiableAt ℝ (fun t ↦ ∑ i, loss w (r i t)) q := by
    apply DifferentiableAt.fun_sum
    intro i _
    exact SS3Sides.differentiableAt_loss (hr i) (differentiableAt_const _)
      hw.1.ne' (sub_pos.mpr hw.2).ne'
  exact ((hP.add (hU.log hu.ne')).const_mul _).sub
    (((differentiableAt_id.add_const 1).div_const 2).mul hsum)

private theorem positive_objective (x : Fin n → ℝ) (μ σ w q : ℝ) :
    0 < SS3HeldMomentsShape.objective x μ q σ w := exp_pos _

private theorem lower_trace (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) :
    let f (q : ℝ) := SS3HeldMomentsShape.objective x μ q σ w
    let E := TDist.exponent x μ 2
    (E < 0 → Tendsto f (𝓝[>] 2) atTop) ∧
      (0 ≤ E → Tendsto f (𝓝[>] 2) (𝓝 (lowerFace x μ w))) := by
  intro f E
  obtain ⟨h₁,h₂,h₃⟩ := SS3LowerShape.heldMean_lower_shape x μ hσ ⟨hw.1.le,hw.2.le⟩
    (q := id) (w := fun _ ↦ w) tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ hw)
  refine ⟨fun he ↦ h₃ he hw, ?_⟩
  intro he
  rcases he.eq_or_lt with he | he
  · change 0 = TDist.exponent x μ 2 at he
    simpa only [lowerFace,he.symm,ite_true,id_eq,f] using h₂ he.symm
  · change 0 < TDist.exponent x μ 2 at he
    simpa only [lowerFace,he.ne',ite_false,id_eq,f] using h₁ he

/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts shapeDomain (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w)
      (fun B ↦ B = lowerFace x μ w ∨ B = normalFace x μ σ w) := by
  intro p hp
  let u : ℕ → EReal := fun j ↦ p j
  obtain ⟨z,φ,hφ,ht⟩ := CompactSpace.tendsto_subseq u
  have hpos : ∀ᶠ j in atTop, 2 < p (φ j) := .of_forall fun j ↦ hp (φ j)
  refine ⟨φ,hφ,?_⟩
  cases z using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hpos.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp ht).eventually_le_atBot 2)).exists
    exact (hj.not_ge hbad).elim
  | top =>
    have hn := (heldMomentsSkew_normal_face x μ σ w hσ hw).comp
      (EReal.tendsto_coe_nhds_top_iff.mp ht)
    exact .inr ⟨_,.inr rfl,fun A hA ↦ hn.eventually (gt_mem_nhds hA)⟩
  | coe q =>
    have h := EReal.tendsto_coe.mp ht
    have hq := ge_of_tendsto h (hpos.mono fun _ h ↦ h.le)
    rcases hq.eq_or_lt with hq | hq
    · subst q
      have hl := ((lower_trace x μ σ w hσ hw).2 he).comp (tendsto_nhdsWithin_iff.mpr ⟨h,hpos⟩)
      exact .inr ⟨_,.inl rfl,fun A hA ↦ hl.eventually (gt_mem_nhds hA)⟩
    · exact .inl ⟨q,hq,h⟩

private theorem continuous_shape (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) :
    ContinuousOn (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w) shapeDomain :=
  fun _ hq ↦ (differentiable_shape x μ hq hσ hw).continuousAt.continuousWithinAt

/-- The two excluded shape ends are the matched Gaussian product and
the shape-two collapse. Unboundedness is equivalent to negative floor exponent. -/
theorem failure (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    let f (q : ℝ) := SS3HeldMomentsShape.objective x μ q σ w
    let E := TDist.exponent x μ 2
    ((¬ BddAbove (f '' shapeDomain)) ↔ E < 0) ∧
      Tendsto f atTop (𝓝 (normalFace x μ σ w)) ∧
      (E < 0 → Tendsto f (𝓝[>] 2) atTop) ∧
      (0 ≤ E → Tendsto f (𝓝[>] 2) (𝓝 (lowerFace x μ w))) := by
  intro f E
  obtain ⟨hn,hb⟩ := lower_trace x μ σ w hσ hw
  refine ⟨?_,heldMomentsSkew_normal_face x μ σ w hσ hw,hn,hb⟩
  constructor
  · intro hu
    by_contra! he
    exact hu (SS3Sequence.bddAbove (continuous_shape x μ σ w hσ hw) (exhausts x μ σ w hσ hw he))
  · rintro he ⟨B,hB⟩
    have hm : ∀ᶠ q in 𝓝[>] (2 : ℝ), q ∈ shapeDomain := self_mem_nhdsWithin
    obtain ⟨q,hq,hbad⟩ := (hm.and ((hn he).eventually_gt_atTop B)).exists
    exact hbad.not_ge (hB ⟨q,hq,rfl⟩)

/-- At held mean, standard deviation and skew, a finite shape score
zero tying or beating both explicit traces characterizes attainment. -/
theorem criterion (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    let f (q : ℝ) := SS3HeldMomentsShape.objective x μ q σ w
    (∃ q ∈ shapeDomain, IsMaxOn f shapeDomain q) ↔
      BddAbove (f '' shapeDomain) ∧ ∃ q ∈ shapeDomain, deriv f q = 0 ∧
        max (lowerFace x μ w) (normalFace x μ σ w) ≤ f q := by
  intro f
  have hf := failure x μ σ w hσ hw
  constructor
  · rintro ⟨q,hq,hm⟩
    have hB : BddAbove (f '' shapeDomain) := ⟨f q,by rintro _ ⟨p,hp,rfl⟩; exact hm hp⟩
    have he := le_of_not_gt fun h ↦ hf.1.mpr h hB
    have hN := le_of_tendsto hf.2.1 ((eventually_gt_atTop 2).mono fun _ hp ↦ hm hp)
    have hmem : ∀ᶠ t in 𝓝[>] (2 : ℝ), t ∈ shapeDomain := self_mem_nhdsWithin
    have hL := le_of_tendsto (hf.2.2.2 he) (hmem.mono fun _ hp ↦ hm hp)
    refine ⟨hB,q,hq,(hm.isLocalMax (isOpen_Ioi.mem_nhds hq)).deriv_eq_zero,max_le hL hN⟩
  · rintro ⟨hB,q,hq,_,hm⟩
    have he := le_of_not_gt fun h ↦ hf.1.mpr h hB
    apply SS3Sequence.max_of_witness (continuous_shape x μ σ w hσ hw) (exhausts x μ σ w hσ hw he) hq
    rintro B (rfl | rfl)
    · exact (le_max_left _ _).trans hm
    · exact (le_max_right _ _).trans hm

end
end UnivariateML.SS3HeldMomentsSkew

end
