module

public import Mathlib.Topology.Semicontinuity.Basic
public import Mathlib.Topology.Order.Lattice
public import Mathlib.Algebra.Order.BigOperators.GroupWithZero.Finset
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
public import Mathlib.Analysis.SpecialFunctions.Pow.Continuity

/-!
# Upper envelopes of disappearing sides of power kernels

Clipping a side width below by a positive number gives continuous upper
bounds on the kernel. Their infimum permits full contact at zero width.
-/

@[expose] public section

open Set Filter Topology Real

namespace UnivariateML.SG3HalfTrace

/-- One side's likelihood factor, with the upper contact value at zero width. -/
noncomputable def side (p r w : ℝ) : ℝ :=
  if 0 < w then exp (-((max r 0 / w) ^ p)) else if 0 < r then 0 else 1

private noncomputable def clipped (p r w ε : ℝ) : ℝ :=
  exp (-((max r 0 / max w ε) ^ p))

private theorem side_le_clipped {p r w ε : ℝ} (hp : 0 < p) (_hε : 0 < ε) :
    side p r w ≤ clipped p r w ε := by
  unfold side clipped
  by_cases hw : 0 < w
  · rw [ite_eq_left hw]
    apply exp_le_exp.mpr
    apply neg_le_neg
    apply rpow_le_rpow (by positivity) _ hp.le
    exact div_le_div_of_nonneg_left (le_max_right _ _) hw (le_max_left _ _)
  · rw [ite_eq_right hw]
    by_cases hr : 0 < r
    · rw [ite_eq_left hr]
      exact (exp_pos _).le
    · simp [hr, max_eq_right (le_of_not_gt hr), hp.ne']

private theorem clipped_tendsto {p r w : ℝ} (hp : 0 < p) :
    Tendsto (clipped p r w) (𝓝[>] 0) (𝓝 (side p r w)) := by
  by_cases hw : 0 < w
  · rw [side, ite_eq_left hw]
    apply tendsto_const_nhds.congr'
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hw)] with ε hε
    simp [clipped, max_eq_left hε.le]
  · rw [side, ite_eq_right hw]
    by_cases hr : 0 < r
    · rw [ite_eq_left hr]
      have hi : Tendsto (fun ε : ℝ ↦ r / ε) (𝓝[>] 0) atTop := by
        simpa only [div_eq_mul_inv] using tendsto_inv_nhdsGT_zero.const_mul_atTop hr
      apply (tendsto_exp_atBot.comp
        (tendsto_neg_atTop_atBot.comp ((tendsto_rpow_atTop hp).comp hi))).congr'
      filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with ε hε
      simp [Function.comp_def, clipped, max_eq_left hr.le,
        max_eq_right ((le_of_not_gt hw).trans (le_of_lt hε))]
    · rw [ite_eq_right hr]
      apply tendsto_const_nhds.congr'
      exact Eventually.of_forall fun ε ↦ by
        simp [clipped, max_eq_right (le_of_not_gt hr), hp.ne']

theorem side_nonneg (p r w : ℝ) : 0 ≤ side p r w := by
  unfold side
  split_ifs <;> positivity

/-- Moving farther onto a side cannot increase its kernel factor. -/
theorem side_antitone {p : ℝ} (hp : 0 < p) (w : ℝ) : Antitone (fun r ↦ side p r w) := by
  intro r s hrs
  unfold side
  by_cases hw : 0 < w
  · simp only [ite_eq_left hw]
    exact exp_le_exp.mpr (neg_le_neg
      (rpow_le_rpow (div_nonneg (le_max_right _ _) hw.le)
        (div_le_div_of_nonneg_right (max_le_max_right 0 hrs) hw.le) hp.le))
  · simp only [ite_eq_right hw]
    split_ifs <;> linarith

/-- An observation staying on or outside the join on the opposite side
contributes a factor of one, including at zero width. -/
theorem side_eq_one {p r w : ℝ} (hp : 0 < p) (hr : r ≤ 0) : side p r w = 1 := by
  by_cases hw : 0 < w <;> simp [side, hw, hr.not_gt, max_eq_right hr, hp.ne']

theorem side_le_one (p r w : ℝ) : side p r w ≤ 1 := by
  unfold side
  split_ifs with hw hr
  · exact exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (by positivity) _))
  · exact zero_le_one
  · exact le_rfl

/-- The unscaled power bound holds at any side weight at most one. -/
theorem side_le_power {p r w : ℝ} (hp : 0 < p) (hr : 0 ≤ r) (hw : w ≤ 1) :
    side p r w ≤ exp (-(r ^ p)) := by
  by_cases hw' : 0 < w
  · rw [side, ite_eq_left hw', max_eq_left hr]
    apply exp_le_exp.mpr
    apply neg_le_neg
    apply rpow_le_rpow hr _ hp.le
    exact (le_div_iff₀ hw').mpr (by simpa using mul_le_mul_of_nonneg_left hw hr)
  · rw [side, ite_eq_right hw']
    rcases hr.eq_or_lt with h | h
    · simp [← h, hp.ne']
    · rw [ite_eq_left h]
      exact (exp_pos _).le

/-- The finite product of the pointwise zero-width envelopes has an upper
semicontinuous extension whenever residuals and widths move continuously. -/
theorem upperSemicontinuousOn_product {X : Type*} [TopologicalSpace X]
    {I : Type*} [Fintype I] {S : Set X} {p : ℝ} (hp : 0 < p) {A : X → ℝ}
    {r w : I → X → ℝ} (hA : ContinuousOn A S) (hA₀ : ∀ x ∈ S, 0 ≤ A x)
    (hr : ∀ i, ContinuousOn (r i) S) (hw : ∀ i, ContinuousOn (w i) S) :
    UpperSemicontinuousOn (fun x ↦ A x * ∏ i, side p (r i x) (w i x)) S := by
  let g (e : Ioi (0 : ℝ)) (x : X) := A x * ∏ i, clipped p (r i x) (w i x) e
  have hcont (e : Ioi (0 : ℝ)) : ContinuousOn (g e) S := by
    apply hA.mul
    apply continuousOn_finsetProd
    intro i _
    unfold clipped
    apply continuous_exp.comp_continuousOn
    apply ContinuousOn.neg
    exact (((hr i).sup continuousOn_const).div ((hw i).sup continuousOn_const)
      (fun x _ ↦ (e.property.trans_le (le_max_right (w i x) e)).ne')).rpow_const
        (fun _ _ ↦ Or.inr hp.le)
  let f (x : X) : ℝ := A x * ∏ i, side p (r i x) (w i x)
  have hle (x : X) (hx : x ∈ S) (e : Ioi (0 : ℝ)) : f x ≤ g e x := by
    apply mul_le_mul_of_nonneg_left _ (hA₀ x hx)
    apply Finset.prod_le_prod₀
    · intro i _
      unfold side
      split_ifs <;> positivity
    · intro i _
      exact side_le_clipped hp e.property
  have hb (x : X) (hx : x ∈ S) : BddBelow (range fun e ↦ g e x) := by
    exact ⟨f x, by rintro _ ⟨e, rfl⟩; exact hle x hx e⟩
  let : Nonempty (Ioi (0 : ℝ)) := ⟨⟨1, one_pos⟩⟩
  have heq (x : X) (hx : x ∈ S) : (⨅ e, g e x) = f x := by
    apply le_antisymm _ (le_ciInf (hle x hx))
    have ht : Tendsto (fun e ↦ A x * ∏ i, clipped p (r i x) (w i x) e) (𝓝[>] 0) (𝓝 (f x)) :=
      (tendsto_finsetProd Finset.univ fun i _ ↦
        clipped_tendsto (r := r i x) (w := w i x) hp).const_mul (A x)
    apply ge_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with e he
    exact ciInf_le (hb x hx) ⟨e, he⟩
  have hu := upperSemicontinuousOn_ciInf hb fun e ↦ (hcont e).upperSemicontinuousOn
  intro x hx
  change UpperSemicontinuousWithinAt f S x
  rw [upperSemicontinuousWithinAt_iff]
  intro b hb'
  have h := (upperSemicontinuousWithinAt_iff.mp (hu x hx)) b (by rwa [heq x hx])
  filter_upwards [h, self_mem_nhdsWithin (s := S)] with y hy hyS
  exact heq y hyS ▸ hy

end UnivariateML.SG3HalfTrace

end
