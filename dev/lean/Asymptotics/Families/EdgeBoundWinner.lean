module

public import Asymptotics.Families.EdgeBoundWindow
import all Asymptotics.Families.EdgeInteriorWinner

set_option linter.style.header false

/-! # Exact lower shape contact in the limiting joint report

The constrained optimum separates into the Poisson winner and the
information projection. Holding the edge coordinates fixed cancels
the Poisson term in comparisons along the inward shape direction.

## Deviations

The window contains the limiting winner. The shape decision requires a
nonzero unconstrained shape coordinate, excluding the indifference case.
-/

public section

open Filter Set
namespace Asymptotics.ThinEdge

variable {B δ : ℝ} {L : ℝ → ℝ → ℝ} {c v : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
  {Y : ℕ → ℝ}

private theorem same_branch (hd : 0 < δ) {s t : BoundTrial B δ}
    (he : boundEdge s = boundEdge t) : trialBranch s = trialBranch t := by
  cases s with
  | inl s =>
    cases t with
    | inl t => exact congrArg some he
    | inr t => exact ((hd.trans_le s.2.1.property.1).ne' (congrArg Prod.snd he)).elim
  | inr s =>
    cases t with
    | inl t => exact ((hd.trans_le t.2.1.property.1).ne (congrArg Prod.snd he)).elim
    | inr t => rfl

theorem boundArrival_report (h : Family L c v) (hJ : J.PosDef) (hB : 0 < B) (hd : 0 < δ)
    (hm : Monotone Y) (ht : Tendsto Y atTop atTop) (hp : 0 < Y 0) (hcap : Y 0 ≤ B)
    (z : JointParam) {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) Y)
    (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hD : |edgeJoin Y i| ≤ B) (hA : edgeWidth i = 0 ∨ δ ≤ edgeWidth i)
    (hA' : edgeWidth i ≤ B) (hr : ‖boundOpt J z‖ ≤ B) (hne : freeOpt J z 1 ≠ 0) (C : ℝ) :
    let p := freeArrival h J hB hd Y z
    ∀ t : BoundTrial B δ × unitInterval, BoundGood C p t.1 t.2 →
      (freeReport (p, t.1), t.2.val) =
        (((edgeJoin Y i, edgeWidth i, boundOpt J z, if edgeWidth i = 0 then 1 else 0),
          Y 0, criterion (L v) Y i + jointQuad J z (boundOpt J z)),
          if freeOpt J z 1 ≤ 0 then (1 : ℝ) else 0) := by
  intro p
  rintro ⟨t, k⟩ ⟨ht', hmax, hflag⟩
  obtain ⟨hy, hval⟩ := arrival_parts (J := J) h hB hd hm ht hp hcap z
  have hv (j : BoundTrial B δ) : p.2 j = criterion (L v) Y (trialBranch j) +
      jointQuad J z (boundReg j) := by
    rw [jointQuad, ← add_sub_assoc]
    exact hval j
  obtain ⟨u, hu', hz⟩ := covered_trial hi.1 hD hA hA' hr
  change boundReg u = boundOpt J z at hz
  have hrev : p.2 u ≤ p.2 t := hmax u (by rw [hz]; exact boundOpt_feasible hJ z)
  rw [hv, hv, hu', hz] at hrev
  have hf := trial_feasible hd t
  obtain ⟨he, heq⟩ := boundOpt_components hJ ht' (hi.2 hf) hrev
  have hb := hu (trialBranch t) ⟨hf, fun _ hj ↦ (hi.2 hj).trans he⟩
  change boundReg t = boundOpt J z at heq
  refine Prod.ext (Prod.ext ?_ (Prod.ext hy ?_)) ?_
  · rw [← hb, ← heq]
    cases t with
    | inl t => simp [freeReport, trialBranch, boundReg, edgeJoin, edgeWidth,
        (hd.trans_le t.2.1.property.1).ne']
    | inr t => simp [freeReport, trialBranch, boundReg, edgeJoin, edgeWidth, p, hy]
  · change p.2 t = _
    rw [hv, hb, heq]
  · change k.val = _
    rcases hflag with ⟨hk, hz⟩ | ⟨hk, hnear⟩
    · change boundReg t 1 = 0 at hz
      rw [heq] at hz
      rw [ite_eq_left ((boundOpt_zero hJ z).mp hz)]
      exact hk
    · have hs : 0 ≤ freeOpt J z 1 := by
        apply boundOpt_interior hJ (C := C)
        intro a ha
        obtain ⟨j, hj, hjr, hjv⟩ := hnear a ha
        change p.2 t - C * a ^ 2 ≤ p.2 j at hjv
        change boundReg j = boundReg t + a • shapeAxis at hjr
        change boundEdge j = boundEdge t at hj
        rw [hv, hv, same_branch hd hj, hjr, heq, add_sub_assoc] at hjv
        exact le_of_add_le_add_left hjv
      rw [ite_eq_right (lt_of_le_of_ne hs hne.symm).not_ge]
      exact hk

end Asymptotics.ThinEdge
