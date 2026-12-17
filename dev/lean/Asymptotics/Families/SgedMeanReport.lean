module

public import Asymptotics.Families.SgedMeanCluster
public import Asymptotics.Families.SgedDataRace
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic

set_option linter.style.header false

/-! # Joint SGED report with the mean held

The report keeps the skew fraction and total temperature alongside
the endpoint displacements, side temperatures, likelihood and moments.
The mean constraint cancels the first moment error and leaves the
common adjusted displacement as the only scale fluctuation.

## Deviations

This pathwise limit assumes the limiting skew fraction is identified.
In particular the choice at zero total temperature requires a separate
argument about the two first marks.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment Twopiece3SgedUniformChart
open SgedFree (Trial temps score row)

variable {n : ℕ} {w : Path} {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial}

/-- The centered, scaled half-width after the first moment correction. -/
noncomputable def adjusted (n : ℕ) (x : Trial) :=
  n * (2 * halfExt (x.2.2 / n) * SgedFree.width n x - 1) / 2

noncomputable def report (w : Path) (n : ℕ) (x : Trial) :=
  ((x.1, temps x), x.2, score w n x,
    SgedFreeMoments.report n x.1.1 x.1.2 x.2.1 x.2.2, adjusted n x)

noncomputable def summary (y : Fin n → ℝ) (x : Trial) :=
  ((x.1, temps x), x.2, SgedData.ll y x,
    SgedFreeMoments.report n x.1.1 x.1.2 x.2.1 x.2.2, adjusted n x)

noncomputable def result (w : Path) (a : Pt) :=
  (((a.1 + eulerMascheroniConstant*a.2.1, a.1 + eulerMascheroniConstant*a.2.2), a.2),
    (fraction w a, a.2.1 + a.2.2), criterion w a, ((0 : ℝ), 2*a.1 / sqrt 12), a.1)

theorem summary_eq (w : Path) (n : ℕ) (x : Trial) :
    summary (row w n) x = report w n x := by rw [summary,report,SgedData.ll_eq]

theorem summary_meas (n : ℕ) : Measurable (Function.uncurry (summary (n := n))) := by
  have h := SgedData.summary_meas n
  have hh : Measurable halfExt := by
    unfold halfExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have ha : Measurable (adjusted n) := by
    unfold adjusted SgedFree.width Rate2EndpointCriterion.totalWidth
    fun_prop
  exact h.fst.prodMk (measurable_snd.snd.prodMk
    (h.snd.snd.fst.prodMk (h.snd.snd.snd.prodMk (ha.comp measurable_snd))))

theorem summary_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    summary (y ∘ σ) x = summary y x := by rw [summary,summary,SgedData.ll_perm]

/-- Evaluating the mean at fraction zero gives the corrected half-width
minus the left displacement. This identity avoids a second expansion. -/
theorem adjusted_limit (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x)) :
    Tendsto (fun j ↦ adjusted (u j) (z j)) atTop
      (𝓝 ((x.1.1 + x.1.2 - eulerMascheroniConstant * x.2.2) / 2)) := by
  have h := SgedFreeMoments.mean_limit (w := fun _ ↦ 0) (t := fun j ↦ (z j).2.2)
    hu hz.fst_nhds.fst_nhds hz.fst_nhds.snd_nhds (P := 0) (Q := x.2.2)
    (by simp) (by simpa using hz.snd_nhds.snd_nhds)
  have ha := h.add hz.fst_nhds.fst_nhds
  rw [show (x.1.2 - x.1.1 - eulerMascheroniConstant * (x.2.2 - 0)) / 2 + x.1.1 =
    (x.1.1 + x.1.2 - eulerMascheroniConstant * x.2.2) / 2 by ring] at ha
  apply ha.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  unfold adjusted SgedFreeMoments.mean Rate2EndpointCriterion.join SgedFree.width
  field_simp
  ring

theorem report_limit (hw : Good w) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hf : ∀ᶠ j in atTop, fits w (u j) (z j)) (hfrac : x.2.1 = fraction w (point x)) :
    point x ∈ space w ∧ IsMaxOn (criterion w) (space w) (point x) ∧
      Tendsto (fun j ↦ report w (u j) (z j)) atTop (𝓝 (result w (point x))) := by
  obtain ⟨hx,hmax,hv⟩ := cluster hw hu hz hf
  have hl := hz.snd_nhds.fst_nhds.mul hz.snd_nhds.snd_nhds
  have hr := (hz.snd_nhds.fst_nhds.const_sub 1).mul hz.snd_nhds.snd_nhds
  have hm := SgedFreeMoments.joint hu hz.fst_nhds.fst_nhds hz.fst_nhds.snd_nhds hl hr
    (hf.mono fun _ h ↦ h.1.1.1)
  have he : x.1.1 - eulerMascheroniConstant * (temps x).1 =
      x.1.2 - eulerMascheroniConstant * (temps x).2 :=
    SgedFreeMoments.held hu hz.fst_nhds.fst_nhds hz.fst_nhds.snd_nhds hl hr
      (hf.mono fun _ h ↦ h.1.2)
  have hL : (point x).1 + eulerMascheroniConstant * (point x).2.1 = x.1.1 :=
    sub_add_cancel _ _
  have hR : (point x).1 + eulerMascheroniConstant * (point x).2.2 = x.1.2 := by
    simp only [point,he,sub_add_cancel]
  have ht : (point x).2.1 + (point x).2.2 = x.2.2 := by
    simp only [point,temps]
    ring
  have hmom : SgedFreeMoments.result x.1.1 x.1.2 (temps x).1 (temps x).2 =
      (0, 2*(point x).1 / sqrt 12) := by
    simp only [SgedFreeMoments.result,point]
    refine Prod.ext ?_ ?_
    · dsimp only
      linarith only [he]
    · dsimp only
      congr 1
      linarith only [he]
  have ha := adjusted_limit hu hz
  have heq : (x.1.1 + x.1.2 - eulerMascheroniConstant * x.2.2) / 2 = (point x).1 := by
    simp only [point,temps] at he ⊢
    linarith only [he]
  rw [heq] at ha
  refine ⟨hx,hmax,?_⟩
  rw [result,← hfrac,hL,hR,ht,← hmom]
  exact (hz.fst_nhds.prodMk_nhds (hl.prodMk_nhds hr)).prodMk_nhds
    (hz.snd_nhds.prodMk_nhds (hv.prodMk_nhds (hm.prodMk_nhds ha)))

end Asymptotics.SgedMean
