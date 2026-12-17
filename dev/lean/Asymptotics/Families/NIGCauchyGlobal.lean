module

public import Asymptotics.Families.NIGCauchyDecision
public import Asymptotics.Families.NIGCauchyDriver
public import Asymptotics.Families.NIGCauchyEvents
public import Asymptotics.Families.NIGCauchyFinite
public import Asymptotics.Families.NIGCauchyPhysical
public import Asymptotics.Families.NIGCauchyStable
public import Asymptotics.Basic.PathLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global NIG fits at Cauchy truth

The signed average, both regular estimates, the shape and tilt at
scale n, the gain over the refitted Cauchy and twice the gain over truth
converge jointly. The exponential race and its signs determine all the
tail statistics. The independent Gaussian score determines both regular
estimates. The fitted tilt fraction has the arcsine law when free.

## Deviations

Use standardized data, with the raw parameter conversion in
`NIGCauchyPhysical`. The proof covers all measurable maximizing choices
with arbitrary measurable fallbacks. It does not assert uniqueness in
finite samples or give the next-order difference of the regular fits.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
open Asymptotics.Face (criterion highProbability)
namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)

noncomputable def result (U : Submodule ℝ V) (x : TailData × V) : Report :=
  let v := best U x.2
  (x.1.1,v,v,x.1.2.1,x.1.2.2,2 * (-criterion J x.2 v + x.1.2.2))

theorem result_continuous (U : Submodule ℝ V) : Continuous (result U) := by
  have h := best_continuous U
  unfold result criterion
  fun_prop

variable {U : Submodule ℝ V} {held : Bool}

private theorem path {w : Z} {W : ℕ → Z → Param × Param} {N : ℕ → ℕ}
    (hx : w.1.2 ∈ good) (hn : Tendsto N atTop atTop)
    (hw : ∀ᶠ j in atTop, Win (obs (N j) w.1) U held false (W (N j) w).1 ∧
      Win (obs (N j) w.1) U held true (W (N j) w).2)
    (hq : Tendsto (fun j ↦ W (N j) w) atTop (𝓝 (truth, truth)))
    (hs : Tendsto (fun j ↦ mean (obs (N j) w.1)) atTop (𝓝 (signedSum w.1)))
    (he : Expansion w.1 N atTop)
    {x : TailData × V} (hz : Tendsto (fun j ↦ input held (N j) w) atTop (𝓝 x)) :
    Tendsto (fun j ↦ report (obs (N j) w.1) (W (N j) w)) atTop (𝓝 (result U x)) := by
  have hx' : x.1 = driver held w.1 := tendsto_nhds_unique hz.fst_nhds tendsto_const_nhds
  rw [tendsto_iff_ultrafilter]
  intro F hF
  have h := decision (F:=F) (p:=w.1) hx (hn.mono_left hF) (hs.mono_left hF)
    (hz.snd_nhds.mono_left hF) (he.mono hF) (hq.fst_nhds.mono_left hF)
    ((hw.mono fun _ h ↦ h.1).filter_mono hF)
  have hb := decision (F:=F) (p:=w.1) hx (hn.mono_left hF) (hs.mono_left hF)
    (hz.snd_nhds.mono_left hF) (he.mono hF) (hq.snd_nhds.mono_left hF)
    ((hw.mono fun _ h ↦ h.2).filter_mono hF)
  have hr := h.2.2.sub hb.2.2
  have h0 : objective (points w.1.2) (signedSum w.1) (0,0) = 0 := by
    simp [objective,penalty,cost_zero]
  have h0' : selected held true (w.1.2,signedSum w.1) = (0,0) := rfl
  rw [h0',h0,add_zero,add_sub_cancel_left] at hr
  unfold result
  rw [hx']
  exact (hs.mono_left hF).prodMk_nhds (h.1.prodMk_nhds (hb.1.prodMk_nhds
    (h.2.1.prodMk_nhds (hr.prodMk_nhds (h.2.2.const_mul 2)))))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {f b : ℕ → Ω → Param}

theorem global (s : IIDSample P (cauchyMeasure 0 1))
    (hf : ∀ n, Measurable (f n)) (hb : ∀ n, Measurable (b n))
    (hF : ∀ᶠ i in highProbability P, Wins s U held false i.1 i.2 (f i.1 i.2))
    (hB : ∀ᶠ i in highProbability P, Wins s U held true i.1 i.2 (b i.1 i.2)) :
    TendstoInDistribution (fun n ω ↦ report (data s n ω) (f n ω,b n ω)) atTop
      (fun x : BhattRace.Path × V ↦ result U (driver held x.1,x.2)) (fun _ ↦ P)
      (BhattRace.law.prod (multivariateGaussian 0 (CauchyLocScale.information center))) := by
  obtain ⟨W,hW⟩ := couple s (m:=fun n ω ↦ (f n ω,b n ω)) (fun n ↦ (hf n).prodMk (hb n))
  obtain ⟨D,hD,he⟩ := hW.events hF hB
  have hm (n : ℕ) : Measurable (fun w : Z ↦ report (obs n w.1) (W n w)) :=
    (report_measurable n).comp (((obs_measurable n).comp measurable_fst).prodMk (hW.meas n))
  apply hW.limit
  apply Face.path_limit (input_limit s held) (result_continuous U) (input_measurable held) hm hD
  have hg : ∀ᵐ p ∂BhattRace.law, p.2 ∈ good :=
    Measure.quasiMeasurePreserving_snd.ae (LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hg] with w hw N hn hd x hx
  obtain ⟨ha,hq,hs,hc⟩ := he w N hd
  exact path (w:=w) (W:=W) (held:=held) hw hn ha hq hs hc hx

end Asymptotics.NIGCauchy
