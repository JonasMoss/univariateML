module

public import Asymptotics.Families.EdgeInteriorWindow
import all Asymptotics.Families.EdgeClockReportCore

set_option linter.style.header false

/-! # Deterministic maximizing report for the free-shape experiment

The same information quadratic appears on the hard and soft branches.
Comparing any maximizing trial with the covered edge winner paired with
the inverse information score forces both components to agree.

## Deviations

The true shape is interior in this comparison. The window must contain
the unconstrained regular solution and the unique edge winner.
-/

public section

open Filter Set RealInnerProductSpace
namespace Asymptotics.ThinEdge

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private theorem score_solution {d : ℕ} {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (z : EuclideanSpace ℝ (Fin d)) : op J (op J⁻¹ z) = z := by
  rw [← mul_apply_eq_comp, ← map_mul,
    Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
  rfl

/-- At a joint maximum, equality in the edge comparison and stationarity
of the unconstrained regular coordinates follow from the same inequality. -/
theorem joint_optimal_components {d : ℕ} {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    {z r s : EuclideanSpace ℝ (Fin d)} (hs : op J s = z) {a b : ℝ} (hab : a ≤ b)
    (hrev : b + ⟪z, s⟫ - ⟪op J s, s⟫ / 2 ≤ a + ⟪z, r⟫ - ⟪op J r, r⟫ / 2) :
    b ≤ a ∧ r = s := by
  have hr : r = s := by
    by_contra hn
    have hp : 0 < ⟪op J (r - s), r - s⟫ := by
      rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
      simpa using hJ.dotProduct_mulVec_pos (show WithLp.ofLp (r - s) ≠ 0 from
        fun he ↦ sub_ne_zero.mpr hn (WithLp.ofLp_injective 2 he))
    have hsym := (information_inner_comm hJ.isHermitian r s).trans (real_inner_comm _ _)
    rw [map_sub, inner_sub_left, inner_sub_right, inner_sub_right, hsym, hs] at hp
    rw [hs] at hrev
    linarith only [hab, hrev, hp]
  subst r
  exact ⟨by linarith only [hrev], rfl⟩

variable {B δ : ℝ}

private noncomputable def trialBranch : SoftBox B δ ⊕ RegBox B → Option (ℝ × ℝ) :=
  Sum.elim (fun t ↦ some (t.1.val, t.2.1.val)) (fun _ ↦ none)

private noncomputable def trialRegular : SoftBox B δ ⊕ RegBox B → JointParam :=
  Sum.elim (fun t ↦ t.2.2.val) (fun t ↦ t.val)

private theorem trial_feasible (hd : 0 < δ) (t : SoftBox B δ ⊕ RegBox B) :
    trialBranch t ∈ feasible := by
  cases t with
  | inl t => simpa [trialBranch, feasible] using hd.trans_le t.2.1.property.1
  | inr t => simp [trialBranch, feasible]

private theorem covered_trial {Y : ℕ → ℝ} {i : Option (ℝ × ℝ)} (hi : i ∈ feasible)
    (hD : |edgeJoin Y i| ≤ B) (hA : edgeWidth i = 0 ∨ δ ≤ edgeWidth i)
    (hA' : edgeWidth i ≤ B) {r : JointParam} (hr : ‖r‖ ≤ B) :
    ∃ t : SoftBox B δ ⊕ RegBox B, trialBranch t = i ∧ trialRegular t = r := by
  let b : RegBox B := ⟨r, by simpa [Metric.mem_closedBall] using hr⟩
  cases i with
  | none => exact ⟨.inr b, rfl, rfl⟩
  | some x =>
    have hδ : δ ≤ x.2 := hA.resolve_left (hi x rfl).ne'
    exact ⟨.inl (⟨x.1, abs_le.mp hD⟩, ⟨x.2, hδ, hA'⟩, b), rfl, rfl⟩

variable {L : ℝ → ℝ → ℝ} {c v : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
  (h : Family L c v) (hB : 0 < B) (hd : 0 < δ) {Y : ℕ → ℝ}

private theorem arrival_parts (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ B) (z : JointParam) :
    let p := freeArrival h J hB hd Y z
    p.1 = Y 0 ∧ ∀ t, p.2 t = criterion (L v) Y (trialBranch t) +
      ⟪z, trialRegular t⟫ - ⟪op J (trialRegular t), trialRegular t⟫ / 2 := by
  intro p
  let q := freeBox h.peak hB hd
  have hcut : Y 0 ≤ c * q.R := hcap.trans_eq (mul_div_cancel₀ _ h.peak.ne').symm
  have hy : p.1 = Y 0 := q.arrival_depth h hm ht hp hcut 0 0
  refine ⟨hy, ?_⟩
  rintro (t | t)
  · change q.D t - q.A t - markPart (∑' j, augment c q.R (q.mark h) (Y j / c)) t +
      ⟪z, t.2.2.val⟫ - ⟪op J t.2.2.val, t.2.2.val⟫ / 2 = _
    rw [q.arrival_cost h ht]
    rfl
  · change p.1 - 0 - 0 + ⟪z, t.val⟫ - ⟪op J t.val, t.val⟫ / 2 = _
    rw [hy, sub_zero, sub_zero]
    rfl

theorem freeArrival_report (h : Family L c v) (hJ : J.PosDef) (hB : 0 < B) (hd : 0 < δ)
    (hm : Monotone Y) (ht : Tendsto Y atTop atTop) (hp : 0 < Y 0) (hcap : Y 0 ≤ B)
    (z : JointParam) {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) Y)
    (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hD : |edgeJoin Y i| ≤ B) (hA : edgeWidth i = 0 ∨ δ ≤ edgeWidth i)
    (hA' : edgeWidth i ≤ B) (hr : ‖freeOpt J z‖ ≤ B) :
    let p := freeArrival h J hB hd Y z
    ∀ t, IsMaxOn p.2 univ t → freeReport (p, t) =
      ((edgeJoin Y i, edgeWidth i, freeOpt J z, if edgeWidth i = 0 then 1 else 0),
        Y 0, criterion (L v) Y i + ⟪z, freeOpt J z⟫ / 2) := by
  intro p t htmax
  obtain ⟨hy, hval⟩ := arrival_parts (J := J) h hB hd hm ht hp hcap z
  obtain ⟨u, hu', hz⟩ := covered_trial hi.1 hD hA hA' hr
  have hrev : (freeArrival h J hB hd Y z).2 u ≤ (freeArrival h J hB hd Y z).2 t :=
    htmax (mem_univ _)
  rw [hval, hval, hu', hz] at hrev
  have hs : op J (freeOpt J z) = z := score_solution hJ z
  have hf := trial_feasible hd t
  obtain ⟨he, heq⟩ := joint_optimal_components hJ hs (hi.2 hf) hrev
  have hb := hu (trialBranch t) ⟨hf, fun _ hj ↦ (hi.2 hj).trans he⟩
  refine Prod.ext ?_ (Prod.ext hy ?_)
  · rw [← hb, ← heq]
    cases t with
    | inl t => simp [freeReport, trialBranch, trialRegular, edgeJoin, edgeWidth,
        (hd.trans_le t.2.1.property.1).ne']
    | inr t => simp [freeReport, trialBranch, trialRegular, edgeJoin, edgeWidth, p, hy]
  · change (freeArrival h J hB hd Y z).2 t = _
    rw [hval, hb, heq, hs]
    ring

end Asymptotics.ThinEdge
