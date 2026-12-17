module

public import Asymptotics.Families.EdgeLineGraph
public import Asymptotics.Families.EdgeLineOpt
import all Asymptotics.Families.EdgeBoundWinner
import all Asymptotics.Families.EdgeInteriorWinner

set_option linter.style.header false

/-! # Identifying the winner on a tangent line or ray

At zero approximation error the comparison at the optimal shape step
can use the winning edge branch. This forces equality in both parts
of the objective. For a trial reporting no contact at a lower bound,
the comparison at small positive increments also forces a nonnegative
directional score.

## Deviations

The window covers the edge winner and the optimal scalar step. At a shape
bound the score must be nonzero to resolve exact contact. At interior
shape the tangent space can also consist of zero alone.
-/

public section

open Filter Set RealInnerProductSpace
namespace Asymptotics.ThinEdge

variable {B δ R : ℝ} {L : ℝ → ℝ → ℝ} {c v m : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
  {Y : ℕ → ℝ} {q : JointParam}

theorem lineArrival_report (h : Family L c v) (hJ : J.PosDef)
    (hq : q 1 = 1 ∨ (q = 0 ∧ v ≠ m))
    (hB : 0 < B) (hd : 0 < δ) (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ B) (z : JointParam) {i : Option (ℝ × ℝ)}
    (hi : i ∈ winners (L v) Y) (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hD : |edgeJoin Y i| ≤ B) (hA : edgeWidth i = 0 ∨ δ ≤ edgeWidth i)
    (hA' : edgeWidth i ≤ B) (hr : |lineStep v m J q z| ≤ R)
    (hne : v = m → ⟪z, q⟫ ≠ 0) (C : ℝ) :
    let p := freeArrival h J hB hd Y z
    let r := lineStep v m J q z • q
    ∀ t : BoundTrial B δ × unitInterval, LineGood v m q R C 0 p t.1 t.2 →
      (freeReport (p, t.1), t.2.val) =
        (((edgeJoin Y i, edgeWidth i, r, if edgeWidth i = 0 then 1 else 0),
          Y 0, criterion (L v) Y i + jointQuad J z r),
          if v = m ∧ ⟪z, q⟫ ≤ 0 then (1 : ℝ) else 0) := by
  intro p r
  rintro ⟨t, k⟩ hg
  simp only [LineGood, dist_le_zero] at hg
  obtain ⟨htan, ht', hmax, hflag⟩ := hg
  obtain ⟨hy, hval⟩ := arrival_parts (J := J) h hB hd hm ht hp hcap z
  have hv (j : BoundTrial B δ) : p.2 j = criterion (L v) Y (trialBranch j) +
      jointQuad J z (boundReg j) := by
    rw [jointQuad, ← add_sub_assoc]
    exact hval j
  obtain ⟨j, hj, _⟩ := covered_trial hi.1 hD hA hA' (r := 0) (by simpa using hB.le)
  obtain ⟨w, hw, hwr, hrev⟩ := hmax _ hr (lineStep_feasible v m J q z) j
  rw [hv, hv, same_branch hd hw, hj, hwr, htan] at hrev
  have hf := trial_feasible hd t
  have hopt : criterion (L v) Y i ≤ criterion (L v) Y (trialBranch t) ∧
      boundReg t = r := by
    rcases hq with hq | ⟨rfl, _⟩
    · obtain ⟨he, hs⟩ := lineStep_components hJ hq ht' (hi.2 hf) hrev
      exact ⟨he, by rw [htan, hs]⟩
    · simp only [smul_zero, add_le_add_iff_right] at hrev
      exact ⟨hrev, by rw [htan, smul_zero]; exact (smul_zero _).symm⟩
  obtain ⟨he, heq⟩ := hopt
  have hb := hu (trialBranch t) ⟨hf, fun _ hj ↦ (hi.2 hj).trans he⟩
  refine Prod.ext (Prod.ext ?_ (Prod.ext hy ?_)) ?_
  · rw [← hb, ← heq]
    cases t with
    | inl t => simp [freeReport, trialBranch, boundReg, edgeJoin, edgeWidth,
        (hd.trans_le t.2.1.property.1).ne']
    | inr t => simp [freeReport, trialBranch, boundReg, edgeJoin, edgeWidth, p, hy]
  · change p.2 t = _
    rw [hv, hb, heq]
  · change k.val = if v = m ∧ ⟪z, q⟫ ≤ 0 then 1 else 0
    rcases hq with hq | ⟨_, hne'⟩
    case inr =>
      simp only [hne', false_and, ite_false]
      exact (hflag.resolve_left fun hh ↦ hne' hh.2.1).1
    have hs : boundReg t 1 = lineStep v m J q z := by
      rw [heq]
      simp [r, hq]
    rcases hflag with ⟨hk, hm', hz⟩ | ⟨hk, hnear⟩
    · rw [hs] at hz
      rw [ite_eq_left ⟨hm', (lineStep_zero hJ hq hm').mp hz⟩]
      exact hk
    · suffices hn : ¬ (v = m ∧ ⟪z, q⟫ ≤ 0) by rw [ite_eq_right hn, hk]
      rintro ⟨hm', hneg⟩
      apply hne hm'
      refine hneg.antisymm (lineStep_interior hJ hq hm' (C := C) ?_)
      intro a ha
      obtain ⟨u, hu, hur, huv⟩ := hnear hm' a ha
      rw [hv, hv, same_branch hd hu, hur, hs, heq, add_sub_assoc] at huv
      exact le_of_add_le_add_left huv
end Asymptotics.ThinEdge
