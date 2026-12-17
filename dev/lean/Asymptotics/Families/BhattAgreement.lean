module
public import Asymptotics.Families.BhattInverse
public import Asymptotics.Families.BhattWinner

set_option linter.style.header false

/-! # Physical coordinates and the exact hard decision

Read the three physical coordinates, the gain over the shortest cover,
the gain over truth and the indicator of an exact uniform fit from a
maximizer. The conclusion holds along every subsequence and permits
a different choice among tied global maxima at every sample size.

## Deviations

The global fit must eventually pass a fixed half-width cutoff on the
subsequence considered. The iid exclusion theorem supplies this condition
in probability.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology
namespace Asymptotics.BhattAgreement
open BhattRace BhattExperiment BhattSelector BhattChart BhattMoving

abbrev Report := (ℝ × ℝ × ℝ) × (ℝ × ℝ) × ℝ

noncomputable def readout (l r t v b h : ℝ) : Report :=
  (((l - r) / 2, -(l + r) / 2, t), (v, b + v), h)

noncomputable def target (held : Bool) (w : Path) : Report :=
  let p := winner held w
  let l := base held w true
  let r := base held w false
  readout (l + p.1.1) (r + p.1.2) p.2 (value held w) (l + r) (if p = 0 then 1 else 0)

theorem target_measurable (held : Bool) : Measurable (target held) := by
  have hl := base_measurable held true
  have hr := base_measurable held false
  have hp := measurable_winner held
  have hv := measurable_value held
  have hi : Measurable (fun w ↦ if winner held w = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun hp measurable_const) measurable_const measurable_const
  unfold target readout
  exact Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop) hi)

noncomputable def trial (held : Bool) (w : Path) (n : ℕ) (p : Point) : Report :=
  readout (offset held w n p true) (offset held w n p false) p.2 (sample held w n p)
    (drift n 0 (hard held w n)) (if p = 0 then 1 else 0)

theorem agreement (m : ℝ) {a : ℝ} (ha : 0 < a) (held : Bool) :
    ∀ᵐ w ∂law, ∀ (N : ℕ → ℕ), Tendsto N atTop atTop → ∀ q : ℕ → Bhatt.Param,
    (∀ᶠ j in atTop, BhattClosed.win held m (obs m a (N j) w) (q j) ∧
      a * (1 - 1 / 4096) < (q j).1) →
    ∃ z : ℕ → Point, (∀ᶠ j in atTop, z j ∈ insert 0 (chart held w (N j)) ∧
      physical m a held w (N j) (z j) = q j) ∧
      Tendsto (fun j ↦ trial held w (N j) (z j)) atTop (𝓝 (target held w)) := by
  filter_upwards [BhattExperiment.good_ae, BhattWinner.unique held] with w hw hu
  intro N hN q hq
  obtain ⟨_,W,_⟩ := BhattLocalization.localization hw held
  obtain ⟨ha',hm⟩ := BhattWinner.spec hw held
  have hr := hN.eventually (BhattInverse.recover m ha held hw)
  let D (j : ℕ) (p : Point) := p ∈ insert 0 (chart held w (N j)) ∧
    IsMaxOn (sample held w (N j)) (insert 0 (chart held w (N j))) p ∧
      physical m a held w (N j) p = q j
  classical
  let z (j : ℕ) := if h : ∃ p, D j p then h.choose else 0
  have hz : ∀ᶠ j in atTop, D j (z j) := by
    filter_upwards [hr,hq] with j hj h
    have he : ∃ p, D j p := hj _ h.1 h.2
    simpa only [z, dite_eq_left he] using he.choose_spec
  refine ⟨z,hz.mono (fun _ h ↦ ⟨h.1,h.2.2⟩),?_⟩
  have hv : Tendsto (fun j ↦ (z j, sample held w (N j) (z j))) atTop
      (𝓝 (winner held w, value held w)) := by
    apply tendsto_def.mpr
    intro U hU
    filter_upwards [hN.eventually (W.all_winners hu ha' hm hU),hz] with j hj h
    exact (hj _ h.1 h.2.1).1
  have hi : Tendsto (fun j ↦ if z j = 0 then (1 : ℝ) else 0) atTop
      (𝓝 (if winner held w = 0 then (1 : ℝ) else 0)) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [hN.eventually (W.all_winners hu ha' hm univ_mem),hz] with j hj h
    simp [(hj _ h.1 h.2.1).2]
  have hl := (start_limit hw held true).comp hN
  have hr' := (start_limit hw held false).comp hN
  have hb := drift_limit hN (tendsto_const_nhds (x := (0 : ℝ))) (hl.add hr')
  have L := hl.add hv.fst_nhds.fst_nhds.fst_nhds
  have R := hr'.add hv.fst_nhds.fst_nhds.snd_nhds
  exact (((L.sub R).div_const 2).prodMk_nhds
    (((L.add R).neg.div_const 2).prodMk_nhds hv.fst_nhds.snd_nhds)).prodMk_nhds
      ((hv.snd_nhds.prodMk_nhds (hb.add hv.snd_nhds)).prodMk_nhds hi)

end Asymptotics.BhattAgreement
