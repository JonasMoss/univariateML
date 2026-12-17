module

public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Basic.MovingCoupling
public import Asymptotics.Families.BhattAgreement
public import Asymptotics.Families.BhattCover
public import Asymptotics.Families.BhattEntry
public import Asymptotics.Families.BhattRule

set_option linter.style.header false

/-! # The global Bhattacharjee estimator at a uniform truth

With either free or known centre, every measurable asymptotically global
choice has the same joint law in the limit. The first three coordinates
are centre, half-width and Gaussian scale in units of the full interval
length divided by sample size. The remaining entries are log gains over
the shortest hard interval and truth, and the exact hard-fit indicator.

## Deviations

The likelihood includes the hard uniform and normal faces. The fit
condition requires exact global optimality with probability tending to
one. Such selectors exist by `BhattClosed.exists_global`. The theorem
does not require uniqueness on finite samples.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.BhattUniformLaw
open BhattRace BhattExperiment BhattChart BhattMoving BhattAgreement BhattCoupling
open BhattClosed (win density)
open BhattSelector (winner)
open Threshold (uniformLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {m a : ℝ} {held : Bool} {n : ℕ} {w : Path}

noncomputable def report (m a : ℝ) (held : Bool) (n : ℕ) (x : Fin n → ℝ) (q : Bhatt.Param) :
    Report :=
  let v := log (∏ i, density (x i) q)
  let r := (n : ℝ) / (2 * a)
  ((r * (q.2.1 - m), r * (q.1 - a), r * q.2.2),
    (v + n * log (BhattCover.length held m x), v + n * log (2 * a)),
    if q.2.2 = 0 then 1 else 0)

theorem measurable_report (m a : ℝ) (held : Bool) (n : ℕ) :
    Measurable (Function.uncurry (report m a held n)) := by
  have h := (BhattClosed.product_measurable n).log
  have hl : Measurable fun z : (Fin n → ℝ) × Bhatt.Param ↦
      log (BhattCover.length held m z.1) :=
    ((BhattCover.length_measurable held m n).comp measurable_fst).log
  unfold Function.uncurry report
  refine Measurable.prodMk (by fun_prop) (Measurable.prodMk
    ((h.add (measurable_const.mul hl)).prodMk (h.add measurable_const)) ?_)
  exact Measurable.ite (measurableSet_eq_fun measurable_snd.snd.snd measurable_const)
    measurable_const measurable_const

theorem report_perm (m a : ℝ) (held : Bool) (σ : Equiv.Perm (Fin n))
    (x : Fin n → ℝ) (q : Bhatt.Param) :
    report m a held n (x ∘ σ) q = report m a held n x q := by
  have he : (∏ i, density ((x ∘ σ) i) q) = ∏ i, density (x i) q :=
    Equiv.prod_comp σ (fun i ↦ density (x i) q)
  simp only [report, he, BhattCover.length_perm]

private theorem drift_eq (m : ℝ) (ha : 0 < a) (hn : 0 < (n : ℝ))
    (hb : hard held w n < n) :
    constant m a held w n + n * log (2 * a) = drift n 0 (hard held w n) := by
  have hp : 0 < 1 - hard held w n / n := sub_pos.mpr ((div_lt_one hn).mpr hb)
  have he : 2 * (physical m a held w n 0).1 = 2 * a * (1 - hard held w n / n) := by
    rw [physical_width]
    simp [total]
    ring
  rw [constant, he, log_mul (mul_pos two_pos ha).ne' hp.ne', drift, sub_zero]
  ring

theorem report_eq (m : ℝ) (ha : 0 < a) (held : Bool) (hw : Good w) :
    ∀ᶠ n in atTop, ∀ p ∈ insert 0 (chart held w n),
      report m a held n (obs m a n w) (physical m a held w n p) = trial held w n p := by
  have ht : Tendsto (hard held w) atTop (𝓝 (base held w true + base held w false)) :=
    (start_limit hw held true).add (start_limit hw held false)
  have hh : ∀ᶠ n in atTop, hard held w n < n := by
    let b := base held w true + base held w false
    filter_upwards [ht.eventually (gt_mem_nhds (lt_add_one b)),
      (tendsto_natCast_atTop_atTop (R := ℝ)).eventually (eventually_gt_atTop (b+1))]
      with n hn he using lt_trans hn he
  filter_upwards [realize m ha held hw, BhattCover.length_eq m ha held hw,
    eventually_gt_atTop 0, hh] with n hr hl hn hb
  intro p hp
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have he : (physical m a held w n p).2.2 = 0 ↔ p = 0 := by
    rcases hp with rfl | hp
    · simp [physical]
    exact iff_of_false (mul_pos (div_pos (mul_pos two_pos ha) hn') hp.1.1).ne'
      (fun e ↦ hp.1.1.ne' (congrArg Prod.snd e))
  obtain ⟨_,hpos,hv⟩ := hr p hp
  unfold report trial readout
  rw [log_prod (fun i _ ↦ (hpos i).ne'), hv, hl]
  simp only [he]
  refine Prod.ext (Prod.ext ?_ (Prod.ext ?_ ?_)) (Prod.ext (Prod.ext ?_ ?_) rfl)
  · simp only [physical]
    field_simp
    ring
  · simp only [physical]
    field_simp
    ring
  · simp only [physical]
    field_simp
  · simp only [constant]
    ring
  · simp only
    rw [← drift_eq m ha hn' hb]
    ring

theorem coupled_limit (ha : 0 < a) (held : Bool)
    {s : IIDSample P (uniformLaw (m - a) (m + a))} {e : EstimatorSequence Ω Bhatt.Param}
    {W : ℕ → Z → Bhatt.Param} (hW : Coupled s e W)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure R (fun n z ↦ report m a held n (obs m a n z.1) (W n z))
      atTop (fun z ↦ target held z.1) := by
  have he := hW.entry held (BhattEntry.entry ha held s e hf)
  have hc : TendstoInMeasure R (fun (_ : ℕ) _ ↦ (0 : ℝ)) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  refine MovingCoupling.in_measure hc he (fun n ↦
    ((measurable_report m a held n).comp (((obs_measurable m a n).comp
      measurable_fst).prodMk (hW.meas n))).aestronglyMeasurable) ?_
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  filter_upwards [hfst.quasiMeasurePreserving.ae (agreement m ha held),
    hfst.quasiMeasurePreserving.ae BhattExperiment.good_ae] with z hz hg
  intro N hN _ hh
  obtain ⟨p,hp,ht⟩ := hz N hN (fun j ↦ W (N j) z) hh
  apply ht.congr'
  filter_upwards [hp, hN.eventually (report_eq m ha held hg)] with j hj heq
  rw [← hj.2]
  exact (heq _ hj.1).symm

/-- Joint global estimator, likelihood and exact face law for both masks. -/
theorem joint (ha : 0 < a) (held : Bool)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Bhatt.Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ report m a held n (data s n ω) (e.estimate n ω))
      atTop (target held) (fun _ ↦ P) law := by
  obtain ⟨W,hW⟩ := couple ha s e
  have h := (coupled_limit ha held hW hf).tendstoInDistribution fun n ↦
    ((measurable_report m a held n).comp (((obs_measurable m a n).comp
      measurable_fst).prodMk (hW.meas n))).aemeasurable
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  have he : R.map (fun z ↦ target held z.1) = law.map (target held) := by
    rw [← hfst.map_eq, Measure.map_map (target_measurable held) measurable_fst]
    rfl
  refine ⟨fun n ↦ (measurable_report m a held n).comp_aemeasurable
    ((aemeasurable_data s n).prodMk (e.measurable_estimate n).aemeasurable),
    (target_measurable held).aemeasurable, ?_⟩
  have ht := h.tendsto
  have hp := (Measure.isProbabilityMeasure_map_iff h.aemeasurable_limit).mpr inferInstance
  have hq := (Measure.isProbabilityMeasure_map_iff
    (μ := law) (target_measurable held).aemeasurable).mpr inferInstance
  rw [show (⟨_, hp⟩ : ProbabilityMeasure Report) = ⟨_, hq⟩
        from Subtype.ext he] at ht
  exact ht.congr fun n ↦ Subtype.ext
    (hW.map_eq (f := report m a held n) (measurable_report m a held n) (report_perm m a held))

theorem selection (ha : 0 < a) (held : Bool)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Bhatt.Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2.2 = 0}) atTop
      (𝓝 (law {w | winner held w = 0})) :=
  BinaryDecision.indicator_tendsto (fun n ω ↦ (e.estimate n ω).2.2 = 0)
    (fun w ↦ winner held w = 0) ((joint ha held s e hf).continuous_comp continuous_snd.snd)

/-- The fixed-centre selection probability is the one-edge Gaussian constant. -/
theorem pooled_selection (ha : 0 < a)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Bhatt.Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win true m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2.2 = 0}) atTop
      (𝓝 (stdExpSpace {x | LeftEMGEdgeWinner.winner x = 0})) := by
  rw [← BhattWinner.pooled_probability]
  exact selection ha true s e hf

end Asymptotics.BhattUniformLaw
