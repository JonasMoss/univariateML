module

public import Asymptotics.Families.SgedFreeEdge

set_option linter.style.header false

/-! # The closed SGED chart at uniform truth

A trial consists of two outward displacements, the left fraction and
the total temperature. Keeping the fraction at zero temperature makes
the chart compact on bounded windows. All its values then describe
the same uniform law.

## Deviations

The unit uniform sample uses the marked radial coupling. At a hard
edge the chart tests the first mark of its sign. This is the sample
extreme once both signs have occurred.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion
open Twopiece4GedProfilePath (gammaTerm)

abbrev Trial := (ℝ × ℝ) × ℝ × ℝ

noncomputable def width (n : ℕ) (x : Trial) := totalWidth n x.1.1 x.1.2

def domain (w : Path) (n : ℕ) : Set Trial :=
  {x | x.2.1 ∈ Icc (0 : ℝ) 1 ∧ x.2.2 ∈ Icc (0 : ℝ) n ∧ 0 < width n x ∧
    covers w true n x.2.1 x.1.1 x.2.2 ∧ covers w false n (1-x.2.1) x.1.2 x.2.2}

def space (w : Path) : Set Trial :=
  {x | x.2.1 ∈ Icc (0 : ℝ) 1 ∧ 0 ≤ x.2.2 ∧
    (x.2.1*x.2.2 = 0 → 0 ≤ base false w true + x.1.1) ∧
    ((1-x.2.1)*x.2.2 = 0 → 0 ≤ base false w false + x.1.2)}

noncomputable def height (n : ℕ) (x : Trial) :=
  drift n 0 (-(x.1.1+x.1.2)) + gammaTerm n x.2.2

noncomputable def score (w : Path) (n : ℕ) (x : Trial) :=
  height n x - (cost w true n x.2.1 (width n x) x.1.1 x.2.2 +
    cost w false n (1-x.2.1) (width n x) x.1.2 x.2.2)

noncomputable def objective (w : Path) (x : Trial) :=
  -(x.1.1+x.1.2) + eulerMascheroniConstant*x.2.2 -
    (penalty w true x.1.1 (x.2.1*x.2.2) + penalty w false x.1.2 ((1-x.2.1)*x.2.2))

variable {w : Path} {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial}

theorem score_eq (w : Path) {n : ℕ} (hn : 0 < n) (x : Trial)
    (hr : x.2.1 ∈ Ioo (0 : ℝ) 1) (ht : 0 < x.2.2) (hW : 0 < width n x) :
    score w n x = UnivariateML.TwoPiece2SGED.freeShapeLogLik (obs (1/2) (1/2) n w)
      x.2.1 (n / x.2.2) (Rate2EndpointCriterion.join n x.1.1 x.1.2 x.2.1) (width n x) := by
  have hL (i : Fin n) : n * obs (1/2) (1/2) n w i = GedMoving.mark w true n i.val := by
    unfold obs GedMoving.mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  have hR (i : Fin n) : n * (1 - obs (1/2) (1/2) n w i) = GedMoving.mark w false n i.val := by
    unfold obs GedMoving.mark BhattDepth.depth
    cases w.1 i.val <;> simp <;> ring
  unfold width
  rw [likelihood_exact hn _ hr ht hW]
  simp only [score, cost, ite_eq_right (mul_pos hr.1 ht).ne',
    ite_eq_right (mul_pos (sub_pos.mpr hr.2) ht).ne', GedMovingGain.sample_eq, width,
    height, drift, sub_zero, neg_div, sub_neg_eq_add, totalWidth, Finset.sum_add_distrib, hL, hR]

theorem width_limit (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x)) :
    Tendsto (fun j ↦ width (u j) (z j)) atTop (𝓝 1) := by
  have hd := hz.fst_nhds.fst_nhds.add hz.fst_nhds.snd_nhds
  simpa only [add_zero] using! (hd.div_atTop (tendsto_natCast_atTop_atTop.comp hu)).const_add 1

theorem height_limit (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (ht : 0 ≤ x.2.2) (ht' : ∀ᶠ j in atTop, 0 ≤ (z j).2.2) :
    Tendsto (fun j ↦ height (u j) (z j)) atTop
      (𝓝 (-(x.1.1+x.1.2) + eulerMascheroniConstant*x.2.2)) := by
  have hd := hz.fst_nhds.fst_nhds.add hz.fst_nhds.snd_nhds
  apply (BhattMoving.drift_limit hu (tendsto_const_nhds (x := 0)) hd.neg).add
  have hg : Tendsto (fun j ↦ gammaTerm (u j) (z j).2.2 - eulerMascheroniConstant * (z j).2.2)
      atTop (𝓝 0) := by
    refine Metric.tendsto_nhds.mpr ?_
    intro ε hε
    have hG := Metric.tendstoUniformlyOn_iff.mp
      (Twopiece4GedProfilePath.gammaTerm_uniform (show 0 < x.2.2 + 1 by positivity)) ε hε
    filter_upwards [hu.eventually hG, ht',
      hz.snd_nhds.snd_nhds.eventually (gt_mem_nhds (lt_add_one x.2.2))] with j hj htj hj'
    rw [dist_zero_right, ← dist_eq_norm, dist_comm]
    exact hj _ ⟨htj,hj'.le⟩
  simpa only [zero_add, sub_add_cancel] using hg.add
    (hz.snd_nhds.snd_nhds.const_mul eulerMascheroniConstant)

/-- A converging majorant, exact whenever the limiting hard sides are already hard. -/
theorem majorant (hw : Good w) (hu : Tendsto u atTop atTop)
    (hz : Tendsto z atTop (𝓝 x)) (hr : x.2.1 ∈ Icc (0 : ℝ) 1) (ht : 0 ≤ x.2.2)
    (ht' : ∀ᶠ j in atTop, 0 ≤ (z j).2.2) :
    ∃ v : ℕ → ℝ, Tendsto v atTop (𝓝 (objective w x)) ∧
      (∀ j, score w (u j) (z j) ≤ v j) ∧
      (∀ᶠ j in atTop, (z j).2 = x.2 → score w (u j) (z j) = v j) := by
  have hW := width_limit hu hz
  have ha := hz.snd_nhds.fst_nhds
  have hb := hz.snd_nhds.snd_nhds
  obtain ⟨l,hl,hl',el⟩ := lower hw true hu ha hW hz.fst_nhds.fst_nhds hb hr.1 ht
  obtain ⟨r,hr,hr',er⟩ := lower hw false hu (ha.const_sub 1) hW hz.fst_nhds.snd_nhds hb
    (sub_nonneg.mpr hr.2) ht
  refine ⟨_, (height_limit hu hz ht ht').sub (hl.add hr),
    fun j ↦ sub_le_sub_left (add_le_add (hl' j) (hr' j)) _, ?_⟩
  filter_upwards [el,er] with j hj hk he
  unfold score
  rw [← hj (by rw [he]; exact id), ← hk (by rw [he]; exact id)]

end Asymptotics.SgedFree
