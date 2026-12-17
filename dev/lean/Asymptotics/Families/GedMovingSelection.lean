module

public import Asymptotics.Families.GedMovingGain
public import Asymptotics.Families.GedWinnerWindow
public import Asymptotics.Families.BhattCover
public import Asymptotics.Basic.SmoothingWinner
public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Uniform GED and fixed-skew SGED on compact windows

The reported mean and SD have the same first-order endpoint formula
on the hard and finite branches. The variance and width corrections
cancel. On the marked uniform coupling, a compactness bound on the
selected positive-temperature trials suffices for the joint pathwise
limit, including the exact uniform indicator.

## Deviations

The selection result requires exact maximization in the chart and
compact containment of the selected finite trials away from temperature
zero. Both conditions may hold in probability for measurable reports on
a coupling. This module does not supply the probability bounds, measurable
selections, or transfer of the law to the original sample space.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedMovingSelection
open BhattRace BhattExperiment GedMovingGain Twopiece3SgedUniformChart

noncomputable def ratio (r x : ℝ) :=
  sqrt (12 * varianceExt x r) / (2 * halfExt x)

noncomputable def mean (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  center r held w n p + halfExt (p.2 / n) * (1 - 2 * r) * width r held w n p

noncomputable def sd (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  width r held w n p * sqrt (varianceExt (p.2 / n) r)

noncomputable def report (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  (n * (mean r held w n p - 1/2), n * (sd r held w n p - 1 / sqrt 12))

noncomputable def result (held : Bool) (w : Path) (p : Point) :=
  let L := base held w true + p.1.1
  let R := base held w false + p.1.2
  ((L - R) / 2, -(L + R) / sqrt 12)

theorem ratio_zero (r : ℝ) : ratio r 0 = 1 := by
  norm_num [ratio, varianceExt_zero, halfExt, Gamma_one]

theorem ratio_deriv (r : ℝ) : HasDerivAt (ratio r) 0 0 := by
  have h := (((varianceExt_derivative r).const_mul 12).sqrt
    (by rw [varianceExt_zero]; norm_num)).div (halfExt_derivative.const_mul 2)
    (by norm_num [halfExt, Gamma_one])
  convert h using 1
  · rfl
  · rw [varianceExt_zero]
    norm_num [halfExt, Gamma_one]
    ring

variable {w : Path} {r : ℝ} {held : Bool} {u : ℕ → ℕ} {z : ℕ → Point} {p : Point}

theorem ratio_limit (r : ℝ) (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ u j * (ratio r ((z j).2 / u j) - 1)) atTop (𝓝 0) := by
  have h : Tendsto (dslope (ratio r) 0) (𝓝 0) (𝓝 0) := by
    have hh := (continuousAt_dslope_same.mpr (ratio_deriv r).differentiableAt).tendsto
    rwa [dslope_same, (ratio_deriv r).deriv] at hh
  have hs := (h.comp (hz.snd_nhds.div_atTop (tendsto_natCast_atTop_atTop.comp hu))).mul hz.snd_nhds
  rw [zero_mul] at hs
  apply hs.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  have he : (z j).2 / u j * dslope (ratio r) 0 ((z j).2 / u j) =
      ratio r ((z j).2 / u j) - 1 := by
    simpa only [smul_eq_mul, ratio_zero, sub_zero] using
      sub_smul_dslope (ratio r) 0 ((z j).2 / u j)
  change dslope (ratio r) 0 ((z j).2 / u j) * (z j).2 = _
  rw [← he]
  field_simp

theorem report_eq (r : ℝ) (held : Bool) (w : Path) {n : ℕ} (hn : 0 < n)
    (ht : 0 ≤ p.2) :
    report r held w n p =
      ((offset held w n p true - offset held w n p false) / 2,
        (span held w n p * (n * (ratio r (p.2 / n) - 1)) -
          (offset held w n p true + offset held w n p false)) / sqrt 12) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : 0 < halfExt (p.2 / n) := by
    unfold halfExt
    exact div_pos (Gamma_pos_of_pos (by positivity))
      (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  have hh : offset held w n p true + offset held w n p false =
      hard held w n + total p.1 := by simp [offset, side, total, hard]; ring
  unfold report mean sd ratio
  rw [center_eq r held w hn, width_eq r held w hn, sqrt_mul (by norm_num : (0 : ℝ) ≤ 12)]
  unfold span
  rw [← hh]
  apply Prod.ext <;> dsimp only <;> field_simp <;> ring

theorem report_limit (r : ℝ) (held : Bool) (hw : Good w) (hu : Tendsto u atTop atTop)
    (hz : Tendsto z atTop (𝓝 p)) (ht : ∀ᶠ j in atTop, 0 ≤ (z j).2) :
    Tendsto (fun j ↦ report r held w (u j) (z j)) atTop (𝓝 (result held w p)) := by
  have hL := ((start_limit hw held true).comp hu).add hz.fst_nhds.fst_nhds
  have hR := ((start_limit hw held false).comp hu).add hz.fst_nhds.snd_nhds
  have hsp : Tendsto (fun j ↦ span held w (u j) (z j)) atTop (𝓝 1) := by
    have h := ((hard_limit hw held hu).add (hz.fst_nhds.fst_nhds.add hz.fst_nhds.snd_nhds))
    simpa only [sub_zero] using! (h.div_atTop (tendsto_natCast_atTop_atTop.comp hu)).const_sub 1
  have hr := ((hL.sub hR).div_const 2).prodMk_nhds
    (((hsp.mul (ratio_limit r hu hz)).sub (hL.add hR)).div_const (sqrt 12))
  rw [mul_zero, zero_sub] at hr
  apply hr.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0), ht] with j hj ht'
  exact (report_eq r held w hj ht').symm

/-- The hard anchor gives the log likelihood of the shortest compatible
covering interval once both extreme ranks are present. -/
theorem hard_eq (held : Bool) (hw : Good w) :
    ∀ᶠ n in atTop, hardValue held w n =
      -(n : ℝ) * log (BhattCover.length held (1/2) (obs (1/2) (1/2) n w)) := by
  filter_upwards [BhattCover.length_eq (1/2) (by norm_num : (0 : ℝ) < 1/2) held hw] with n hn
  rw [hn, BhattChart.physical_width, hardValue, drift, sub_zero]
  congr 2
  simp only [total, Prod.fst_zero, Prod.snd_zero, add_zero]
  ring

def finite (r : ℝ) (held : Bool) (w : Path) (n : ℕ) : Set Point :=
  {q ∈ smooth held | q.2 ≤ n ∧ 0 < width r held w n q}

noncomputable def score (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (q : Point) :=
  if 0 < q.2 then gain r held w n q else 0

private theorem score_moving (hw : Good w) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 p)) (hp : 0 < p.2) :
    Tendsto (fun j ↦ score r held w (u j) (z j)) atTop
      (𝓝 (GedWinner.limit (fraction r) held w p)) := by
  apply (moving hw held hr hu hz hp).congr'
  filter_upwards [hz.snd_nhds.eventually (lt_mem_nhds hp)] with j hj
  exact (ite_eq_left hj).symm

private theorem window (hu : Tendsto u atTop atTop) (hw : Good w) (hr : r ∈ Ioo (0 : ℝ) 1)
    {K : Set Point} (hk : IsCompact K) (hs : K ⊆ smooth held) :
    SmoothingWinner.Window (0 : Point) (fun n ↦ K ∩ finite r held w (u n))
      (fun n ↦ score r held w (u n)) K (GedWinner.limit (fraction r) held w) K where
  compact := hk
  inside := Subset.rfl
  separate h := lt_irrefl (0 : ℝ) (hs h).1
  hard := by simp [GedWinner.limit]
  sample := Eventually.of_forall fun n ↦ ⟨by simp [score], fun _ h _ ↦ h.1⟩
  trial q hq := by
    refine ⟨?_, score_moving hw held hr hu tendsto_const_nhds (hs hq).1⟩
    have h := width_limit r held hw hu (tendsto_const_nhds (x := q))
    filter_upwards [h.eventually (lt_mem_nhds one_pos),
      hu.eventually (tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop q.2))]
      with n hn hq'
    exact ⟨hq, hs hq, hq', hn⟩
  moving _ hv _ _ hx hz := score_moving hw held hr (hu.comp hv) hz (hs hx).1

noncomputable def summary (r : ℝ) (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  ((p, score r held w n p), if p = 0 then (1 : ℝ) else 0, report r held w n p)

noncomputable def outcome (r : ℝ) (held : Bool) (w : Path) (p : Point) :=
  ((p, GedWinner.limit (fraction r) held w p), if p = 0 then (1 : ℝ) else 0, result held w p)

/-- Conditional only on compact containment of the chosen finite trials.
The path event is common to every such sequence of exact optimizers. -/
theorem selection (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∀ᵐ w ∂law, ∀ u : ℕ → ℕ, Tendsto u atTop atTop → ∀ z : ℕ → Point,
      (∃ K : Set Point, IsCompact K ∧ K ⊆ smooth held ∧ ∀ᶠ n in atTop, z n ∈ insert 0 K) →
      (∀ᶠ n in atTop, z n ∈ insert 0 (finite r held w (u n)) ∧
        IsMaxOn (score r held w (u n)) (insert 0 (finite r held w (u n))) (z n)) →
      Tendsto (fun n ↦ summary r held w (u n) (z n)) atTop
        (𝓝 (outcome r held w (GedWinner.winner (fraction r) held (fraction_pos hr) w))) := by
  let a := fraction r
  have ha := fraction_pos hr
  filter_upwards [good_ae, GedWinner.unique a held ha] with w hw hi
  intro u hu z hcomp hmax
  obtain ⟨K,hk,hsub,hz⟩ := hcomp
  let q := GedWinner.winner a held ha w
  let F := GedWinner.limit a held w
  obtain ⟨hq,hm⟩ := GedWinner.spec a held ha hw
  obtain ⟨L,hl,hkl,hls,hql⟩ : ∃ L : Set Point, IsCompact L ∧ K ⊆ L ∧ L ⊆ smooth held ∧
      q ∈ insert 0 L := by
    rcases hq with hq | hq
    · exact ⟨K,hk,Subset.rfl,hsub,Or.inl hq⟩
    · exact ⟨insert q K,hk.insert q,subset_insert _ _,insert_subset hq hsub,
        Or.inr (mem_insert q K)⟩
  have hf : {x | x ∈ insert 0 L ∧ IsMaxOn F (insert 0 L) x}.Subsingleton := by
    have he (x : Point) (hx : x ∈ insert 0 L ∧ IsMaxOn F (insert 0 L) x) :
        x ∈ insert 0 (smooth held) ∧ IsMaxOn F (insert 0 (smooth held)) x :=
      ⟨hx.1.imp_right (fun h ↦ hls h), fun _ hy ↦ (hm hy).trans (hx.2 hql)⟩
    exact fun x hx y hy ↦ hi (he x hx) (he y hy)
  have hs := (window hu hw hr hl hls).selection hf hql
    (fun _ hx ↦ hm (hx.imp_right fun h ↦ hls h)) (w := z) (by
      filter_upwards [hz,hmax] with n hn hn'
      refine ⟨?_, fun _ hy ↦ hn'.2 (hy.imp_right fun h ↦ h.2)⟩
      by_cases h : z n = 0
      · exact Or.inl h
      · exact Or.inr ⟨hkl (hn.resolve_left h), hn'.1.resolve_left h⟩)
  have ht : ∀ᶠ n in atTop, 0 ≤ (z n).2 := by
    filter_upwards [hmax] with n hn
    rcases hn.1 with he | he
    · simp [he]
    · exact he.1.1.le
  have hreport := report_limit r held hw hu hs.fst_nhds.fst_nhds ht
  exact hs.fst_nhds.prodMk_nhds (hs.snd_nhds.prodMk_nhds hreport)

open scoped ENNReal

/-- Joint convergence on any coupling with the marked race as marginal.
Compact containment and exact optimization need hold only in probability.
The finite choices must be tight inside the positive-temperature region,
so this hypothesis includes control near temperature zero. -/
theorem in_measure (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {W : Ω → Path} (hW : MeasurePreserving W P law) (z : ℕ → Ω → Point)
    (hY : ∀ n, Measurable (fun ω ↦ summary r held (W ω) n (z n ω)))
    (ht : ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth held ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ insert 0 K ∧
        z n ω ∈ insert 0 (finite r held (W ω) n) ∧
        IsMaxOn (score r held (W ω) n) (insert 0 (finite r held (W ω) n)) (z n ω))} < η) :
    TendstoInMeasure P (fun n ω ↦ summary r held (W ω) n (z n ω)) atTop
      (fun ω ↦ outcome r held (W ω)
        (GedWinner.winner (fraction r) held (fraction_pos hr) (W ω))) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨δ,hδ,hlt⟩ := exists_between hη
  obtain ⟨K,hk,hsub,hk'⟩ := ht δ hδ
  let bad (n : ℕ) := {ω | ¬ (z n ω ∈ insert 0 K ∧
    z n ω ∈ insert 0 (finite r held (W ω) n) ∧
    IsMaxOn (score r held (W ω) n) (insert 0 (finite r held (W ω) n)) (z n ω))}
  let Y (n : ℕ) (ω : Ω) := summary r held (W ω) n (z n ω)
  let Z (ω : Ω) := outcome r held (W ω) (GedWinner.winner (fraction r) held (fraction_pos hr) (W ω))
  have hZ : Measurable Z := by
    have hw := (GedWinner.measurable_winner (fraction r) held (fraction_pos hr)).comp hW.measurable
    have hv := (GedWinner.measurable_value (fraction r) held (fraction_pos hr)).comp hW.measurable
    have hl := (BhattSelector.base_measurable held true).comp hW.measurable
    have hr' := (BhattSelector.base_measurable held false).comp hW.measurable
    exact (hw.prodMk hv).prodMk ((Measurable.ite (measurableSet_eq_fun hw measurable_const)
      measurable_const measurable_const).prodMk
      ((((hl.add hw.fst.fst).sub (hr'.add hw.fst.snd)).div_const 2).prodMk
        (((hl.add hw.fst.fst).add (hr'.add hw.fst.snd)).neg.div_const (sqrt 12))))
  let G (n : ℕ) := toMeasurable P (bad n) ∪ {ω | dist (Y n ω) (Z ω) < ε}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (measurableSet_toMeasurable _ _).union (measurableSet_lt ((hY n).dist hZ) measurable_const)
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hW.quasiMeasurePreserving.ae (selection held hr)] with ω hω
    by_contra h
    obtain ⟨u,hu,hb⟩ := extraction_of_frequently_atTop (not_eventually.mp h)
    have hs (j : ℕ) : ω ∉ bad (u j) :=
      fun h' ↦ hb j (Or.inl (subset_toMeasurable _ _ h'))
    simp only [bad, mem_ofPred_eq, not_not] at hs
    have hc := hω u hu.tendsto_atTop (fun j ↦ z (u j) ω)
      ⟨K,hk,hsub,Eventually.of_forall fun j ↦ (hs j).1⟩ (Eventually.of_forall fun j ↦ (hs j).2)
    obtain ⟨j,hj⟩ := (Metric.tendsto_nhds.mp hc ε hε).exists
    exact hb j (Or.inr hj)
  have hlim := (tendsto_measure_compl_of_ae_eventually hm he).add_const δ
  rw [zero_add] at hlim
  filter_upwards [hlim.eventually (gt_mem_nhds hlt), hk'] with n hn hn'
  have hbound := measure_union_le (μ := P) (G n)ᶜ (toMeasurable P (bad n))
  rw [measure_toMeasurable] at hbound
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) hbound)
    ((add_le_add le_rfl hn'.le).trans_lt hn)
  intro ω hω
  by_cases hb : ω ∈ toMeasurable P (bad n)
  · exact Or.inr hb
  · change ε ≤ dist (Y n ω) (Z ω) at hω
    exact Or.inl fun h ↦ not_lt_of_ge hω (h.resolve_left hb)

end Asymptotics.GedMovingSelection
