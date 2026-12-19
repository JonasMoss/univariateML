module

public import Asymptotics.Families.GB2EdgePath
public import Asymptotics.Families.GB2EdgeArrival
public import Asymptotics.Families.GB2EdgeBulk
public import Asymptotics.Families.LeftEMGEdgeJoint
import Mathlib.MeasureTheory.Constructions.Polish.StronglyMeasurable

set_option linter.style.header false

/-! # Conditional joint estimator law on a one-sided GB2 edge

The rate score is asymptotically independent of every measurable function
of the arrival path. The moving edge statistic includes a discrete hard
decision. Its limit is measurable by construction from the sample reports.

## Deviations

The observations are standardized exponential log distances. The estimator
is a measurable function of their order statistics. On the spacing coupling
the fitted rate must tend to one and the physical widths must vanish almost
surely. Comparison with each fixed local trial is assumed. Almost sure
uniqueness is used for the full report, but the gain law allows ties.
Separate open-axis indicators are omitted.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open LeftGammaJointRace
noncomputable section

abbrev Path := ℕ → ℝ
/-- Scaled minimum, contact and width report, and fitted rate. -/
abbrev Statistic := ℝ × Report × ℝ

def standardize (n : ℕ) (s : Statistic) : Statistic :=
  (s.1,s.2.1,√(n : ℝ) * (s.2.2 - 1))

def row (n : ℕ) (x : Path) : Fin n → ℝ := expSpacingVector n (fun i ↦ x i)

theorem row_measurable (n : ℕ) : Measurable (row n) := by
  apply Measurable.of_eval
  intro i
  simp only [row, expSpacingVector_apply]
  fun_prop

def CoupledFit (F : ℕ → Path → Statistic) (x : Path) : Prop :=
  ∃ (ρ : ℕ → ℝ) (p : ℕ → Option Trial),
    FreeFit (marks x) id ρ (hardRate (marks x)) p ∧
    ∀ᶠ n in atTop, F n x =
      (x 0, report (ρ n) (improvement (marks x) n (ρ n)) (p n), ρ n)

def Unique (x : Path) : Prop := ∃! q, Wins (limit (marks x)) q

variable {A : Type*} [NormedAddCommGroup A]
    {F : ℕ → Path → Statistic} {x : Path}

def observe (φ : Report → A) (n : ℕ) (s : Statistic) : ℝ × A × ℝ :=
  (s.1,φ s.2.1,√(n : ℝ) * (s.2.2 - 1))

private abbrev Data (B : Type*) := ℝ × B × ℝ × ℝ

private def driver (φ : Report → A) (F : ℕ → Path → Statistic) (n : ℕ) (x : Path) : Data A :=
  ((F n x).1, φ (F n x).2.1, hardRate (marks x) n,
    √(n : ℝ) * ((F n x).2.2 - 1) + hardRate (marks x) n * bulk n x)

private def output (d : Data A × ℝ) : ℝ × A × ℝ :=
  (d.1.1, d.1.2.1, d.1.2.2.2 + d.1.2.2.1 * d.2)

private theorem driver_limit (ha : Arrival (marks x)) (hc : CoupledFit F x)
    {φ : Report → A} {v : A} (ht : Tendsto (fun n ↦ φ (F n x).2.1) atTop (𝓝 v)) :
    Tendsto (fun n ↦ driver φ F n x) atTop (𝓝 (x 0, v, 1, 0)) := by
  obtain ⟨ρ,p,hp,hf⟩ := hc
  have h0 : Tendsto (fun n ↦ (F n x).1) atTop (𝓝 (x 0)) :=
    tendsto_const_nhds.congr' (hf.mono fun _ hn ↦ by simp only [hn])
  have hr := hardRate_limit ha.growth
  have hu : Tendsto (fun n : ℕ ↦ x 0 / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hd : Tendsto (fun n ↦ (driver φ F n x).2.2.2) atTop (𝓝 0) := by
    have hh := (hp.rate_limit ha).add (hr.mul hu)
    rw [mul_zero, add_zero] at hh
    apply hh.congr'
    filter_upwards [hf, eventually_gt_atTop 1] with n hn hn'
    have hb := hardRate_bulk x hn' ha.strict
    simp only [driver, hn, id_eq, marks] at *
    linarith only [hb]
  exact h0.prodMk_nhds (ht.prodMk_nhds (hr.prodMk_nhds hd))

variable [SecondCountableTopology A] [CompleteSpace A] [MeasurableSpace A] [BorelSpace A]

/-- Any measurable report that converges on the coupling can be carried
jointly with the fitted rate. The Gaussian fluctuation is independent of
the entire arrival path. -/
theorem coupled_law (hm : ∀ n, Measurable (F n))
    (hc : ∀ᵐ x ∂stdExpSpace, CoupledFit F x) {φ : Report → A} (hφ : Measurable φ)
    {W : Path → A} (hw : Measurable W)
    (ht : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ φ (F n x).2.1) atTop (𝓝 (W x))) :
    TendstoInDistribution (fun n x ↦ observe φ n (F n x)) atTop
      (fun z : Path × ℝ ↦ (z.1 0, W z.1, z.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have hd (n : ℕ) : Measurable (driver φ F n) := by
    have hr := hardRate_measurable n
    have hb := bulk_meas n
    unfold driver marks
    fun_prop
  have hl : Measurable (fun x : Path ↦ (x 0, W x, (1:ℝ), (0:ℝ))) :=
    (measurable_pi_apply 0).prodMk (hw.prodMk measurable_const)
  have h := LeftEMGEdgeJoint.joint_moving hl (fun n ↦ (hd n).aemeasurable)
    ((arrival_ae.and (hc.and ht)).mono fun _ h ↦ driver_limit h.1 h.2.1 h.2.2)
  apply (h.continuous_comp (show Continuous (output (A := A)) by unfold output; fun_prop)).congr
  · intro n
    filter_upwards with x
    simp [output,driver,observe]
  · filter_upwards with z
    simp [output]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)
    (hm : ∀ n, Measurable (f n)) (hc : ∀ᵐ x ∂stdExpSpace, CoupledFit (fun n ↦ f n ∘ row n) x)

include hm hc in
/-- Transfer from the common coupling to an iid sample using the exact
finite joint law of all ordered exponential observations. -/
theorem iid_observable {φ : Report → A} (hφ : Measurable φ)
    (ht : ∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q →
      Tendsto (fun n ↦ φ (f n (row n x)).2.1) atTop (𝓝 (φ (report 1 (limit (marks x)) q)))) :
    ∃ W : Path → A, Measurable W ∧
      (∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q →
        W x = φ (report 1 (limit (marks x)) q)) ∧
      TendstoInDistribution (fun n ω ↦ observe φ n (f n (OrderedArrivals.ordered s n ω))) atTop
        (fun z : Path × ℝ ↦ (z.1 0, W z.1, z.2))
        (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have hfm (n) := (hm n).comp (row_measurable n)
  let W (x : Path) := limUnder atTop (fun n ↦ φ (f n (row n x)).2.1)
  have hw : Measurable W :=
    (StronglyMeasurable.limUnder (fun n ↦ (hφ.comp (hfm n).snd.fst).stronglyMeasurable)).measurable
  have hl := coupled_law hfm hc hφ hw (by
    filter_upwards [arrival_ae,ht] with x hx htx
    obtain ⟨q,hq⟩ := attained hx
    rw [show W x = _ from (htx q hq).limUnder_eq]
    exact htx q hq)
  have hd (n) := (ordered_law s n).comp
    ((show Measurable (observe φ n) by unfold observe; fun_prop).comp (hm n))
  refine ⟨W, hw, ht.mono fun _ h q hq ↦ (h q hq).limUnder_eq,
    fun n ↦ (hd n).aemeasurable_fst,hl.aemeasurable_limit,hl.tendsto.congr fun n ↦ ?_⟩
  exact Subtype.ext (hd n).map_eq.symm

include hm hc in
/-- Joint minimum, gain and fitted rate law even if there are several winners. -/
theorem iid_gain_law :
    ∃ M : Path → ℝ, Measurable M ∧
      (∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q → M x = limit (marks x) q) ∧
      TendstoInDistribution (fun n ω ↦ observe (fun v ↦ v.2.2.2.1) n
        (f n (OrderedArrivals.ordered s n ω))) atTop
        (fun z : Path × ℝ ↦ (z.1 0, M z.1, z.2))
        (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have he (a : ℝ) (g : Option Trial → ℝ) (q : Option Trial) :
      (report a g q).2.2.2.1 = g q := by cases q <;> rfl
  have h := iid_observable s f hm hc (φ := fun v ↦ v.2.2.2.1) (by fun_prop) (by
    filter_upwards [arrival_ae,hc] with x hx hcx
    obtain ⟨ρ,p,hp,hf⟩ := hcx
    intro q hq
    rw [he]
    apply (hp.gain_limit hx hq).congr'
    filter_upwards [hf] with n hn
    rw [Function.comp_apply] at hn
    rw [hn,he]
    rfl)
  simpa only [he] using h

include hm hc in
/-- The full joint law, including the exact hard decision, under uniqueness. -/
theorem iid_law (hu : ∀ᵐ x ∂stdExpSpace, Unique x) :
    ∃ W : Path → Report, Measurable W ∧
      (∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q → W x = report 1 (limit (marks x)) q) ∧
      TendstoInDistribution (fun n ω ↦ standardize n (f n (OrderedArrivals.ordered s n ω))) atTop
        (fun z : Path × ℝ ↦ (z.1 0, W z.1, z.2))
        (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  apply iid_observable s f hm hc (φ := id) measurable_id
  filter_upwards [arrival_ae,hc,hu] with x hx hcx hux
  obtain ⟨ρ,p,hp,hf⟩ := hcx
  intro q hq
  apply (hp.selection hx (fun t h ↦ hux.unique h hq)).1.congr'
  filter_upwards [hf] with n hn
  rw [Function.comp_apply] at hn
  rw [hn]
  rfl

end
end Asymptotics.GB2Edge
end
