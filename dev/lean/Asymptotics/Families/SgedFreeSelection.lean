module

public import Asymptotics.Families.SgedFreeArgmax
public import Asymptotics.Families.SgedFreeDecision
public import Asymptotics.Families.SgedFreeCutoff
public import Asymptotics.Families.SgedFreeMoments

set_option linter.style.header false

/-! # Exact face decisions for the all-free SGED

A competitive finite fit cannot approach zero total temperature. When
only one side temperature approaches zero, stationarity and the opposite
half-power sum force the vanishing side to be exactly hard eventually.
The two indicators distinguish all four components of the closure.

## Deviations

This is a pathwise limit on compact windows. The fraction itself is
unidentified at a uniform and is omitted from the report. Compact
containment and identification of the two limiting edge maximizers
are separate from this result.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment

noncomputable def temps (x : Trial) := (x.2.1 * x.2.2, (1-x.2.1) * x.2.2)

noncomputable def flags (p : ℝ × ℝ) :=
  (if p.1 = 0 then (1 : ℝ) else 0, if p.2 = 0 then (1 : ℝ) else 0)

noncomputable def report (w : Path) (n : ℕ) (x : Trial) :=
  ((x.1, temps x), flags (temps x), score w n x,
    SgedFreeMoments.report n x.1.1 x.1.2 x.2.1 x.2.2)

noncomputable def result (w : Path) (x : Trial) :=
  ((x.1, temps x), flags (temps x), objective w x,
    SgedFreeMoments.result x.1.1 x.1.2 (temps x).1 (temps x).2)

variable {w : Path} {u : ℕ → ℕ} {z : ℕ → Trial} {x : Trial}

theorem exact_faces (hw : Good w) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hx : x ∈ space w) (hf : ∀ᶠ j in atTop, z j ∈ domain w (u j))
    (hm : ∀ᶠ j in atTop, IsMaxOn (score w (u j)) (domain w (u j)) (z j)) :
    ∀ᶠ j in atTop, flags (temps (z j)) = flags (temps x) := by
  have ht := hz.snd_nhds.snd_nhds
  have hn := hu.eventually (eventually_gt_atTop 0)
  rcases hx.2.1.eq_or_lt with h | h
  · have hR := (GedMovingGain.hard_limit hw false hu).div_atTop
      (tendsto_natCast_atTop_atTop.comp hu)
    filter_upwards [hf,hm,ht.eventually (gt_mem_nhds (h.symm.trans_lt zero_lt_one)),
      hR.eventually (gt_mem_nhds zero_lt_one),
      hu.eventually (eventually_gt_atTop (BhattSigns.first w.1 true)),
      hu.eventually (eventually_gt_atTop (BhattSigns.first w.1 false))]
      with j hj hk he hR hl hr
    have heq : (z j).2.2 = 0 := by
      by_contra hh
      exact he.not_ge (temperature_gap hw (by rintro (_|_) <;> assumption)
        (sub_pos.mpr hR) hj hk (hj.2.1.1.lt_of_ne (Ne.symm hh)))
    simp [temps,heq,← h]
  · have hd := decision hw hu hz h hf (by
      filter_upwards [hf,hm,hn] with j hj hk hn'
      intro hr ht'
      have hi := interior hn' hj hk ht'
      rw [score_eq w hn' _ hr ht' hj.2.2.1] at hi
      exact hi)
    filter_upwards [hd,ht.eventually (lt_mem_nhds h)] with j hj ht'
    simp [flags, temps, mul_eq_zero, h.ne', ht'.ne', sub_eq_zero, hj.1, eq_comm (a := (1 : ℝ)),
      hj.2]

/-- Joint convergence along a convergent sequence of global fits. -/
theorem joint (hw : Good w) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hf : ∀ᶠ j in atTop, z j ∈ domain w (u j))
    (hm : ∀ᶠ j in atTop, IsMaxOn (score w (u j)) (domain w (u j)) (z j)) :
    x ∈ space w ∧ IsMaxOn (objective w) (space w) x ∧
      Tendsto (fun j ↦ report w (u j) (z j)) atTop (𝓝 (result w x)) := by
  obtain ⟨hx,hmax,hv⟩ := cluster hw hu hz hf hm
  have hl := hz.snd_nhds.fst_nhds.mul hz.snd_nhds.snd_nhds
  have hr := (hz.snd_nhds.fst_nhds.const_sub 1).mul hz.snd_nhds.snd_nhds
  have hreport := SgedFreeMoments.joint hu hz.fst_nhds.fst_nhds hz.fst_nhds.snd_nhds hl hr
    (hf.mono fun _ h ↦ h.1)
  have hflags : Tendsto (fun j ↦ flags (temps (z j))) atTop (𝓝 (flags (temps x))) :=
    tendsto_const_nhds.congr' ((exact_faces hw hu hz hx hf hm).mono fun _ h ↦ h.symm)
  exact ⟨hx,hmax,(hz.fst_nhds.prodMk_nhds (hl.prodMk_nhds hr)).prodMk_nhds
    (hflags.prodMk_nhds (hv.prodMk_nhds hreport))⟩

/-- Uniform over all maximizing choices in a compact window, with
uniqueness required only for the reported limit. -/
theorem selection (hw : Good w) {K : Set Trial} (hK : IsCompact K)
    {a : ((ℝ × ℝ) × ℝ × ℝ) × (ℝ × ℝ) × ℝ × ℝ × ℝ}
    (hi : ∀ y ∈ space w, IsMaxOn (objective w) (space w) y → result w y = a)
    {U : Set _} (hU : U ∈ 𝓝 a) :
    ∀ᶠ n in atTop, ∀ y ∈ K, y ∈ domain w n → IsMaxOn (score w n) (domain w n) y →
      report w n y ∈ U := by
  by_contra h
  obtain ⟨a,ha,hb⟩ := extraction_of_frequently_atTop (not_eventually.mp h)
  push Not at hb
  choose y hy hf hm hbad using hb
  obtain ⟨q,_,v,hv,ht⟩ := hK.tendsto_subseq hy
  obtain ⟨hq,hq',hc⟩ := joint hw (ha.tendsto_atTop.comp hv.tendsto_atTop) ht
    (.of_forall fun j ↦ hf (v j)) (.of_forall fun j ↦ hm (v j))
  rw [hi q hq hq'] at hc
  obtain ⟨j,hj⟩ := (hc.eventually hU).exists
  exact hbad (v j) hj

end Asymptotics.SgedFree
