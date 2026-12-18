module

public import Asymptotics.Families.GB2EdgeSeries
public import Asymptotics.Families.GB2EdgeMarkChart
public import Asymptotics.Families.GB2EdgeMomentMap
public import Asymptotics.Basic.LocalGraphNull

set_option linter.style.header false

/-! # Three constrained moments on a fixed tail

The contributions from the first mark and the tail are smooth functions
of two real parameters. Subtracting them leaves three moments for the
three intervening marks, which therefore lie locally on a surface of
zero three-dimensional volume.

## Deviations

The result holds for each fixed tail satisfying the arrival law and
for arbitrary real drift constant. The intervening marks must be ordered
strictly. No conditioning statement is needed in this module.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

def targets (E : Path) (c z : ℝ) (p : Parameters) : MarkVec :=
  let a := p.1
  let t := p.2
  let b := a - z*t
  (1 / t - exp a - ∑' i, v E b t i,
    1 / t - (exp a) ^ 2 - ∑' i, (v E b t i) ^ 2,
    -c / t - exp a * a - ∑' i, v E b t i * log (v E b t i))

theorem targets_smooth {E : Path} (h : Arrival E) (c z : ℝ) (p : Parameters)
    (hp : 0 < p.2) : ContDiffAt ℝ 1 (targets E c z) p := by
  let B (q : Parameters) := (q.1 - z*q.2, q.2)
  have hb : ContDiffAt ℝ 1 B p := by unfold B; fun_prop
  have h₁ := (v_contDiffAt h (p.1 - z*p.2) hp).comp p hb
  have h₂ := (v_sq_contDiffAt h (p.1 - z*p.2) hp).comp p hb
  have h₃ := (v_log_contDiffAt h (p.1 - z*p.2) hp).comp p hb
  have f : ContDiffAt ℝ 1 (fun q : Parameters ↦ 1 / q.2 - exp q.1) p := by
    fun_prop (disch := exact hp.ne')
  have g : ContDiffAt ℝ 1 (fun q : Parameters ↦ 1 / q.2 - (exp q.1)^2) p := by
    fun_prop (disch := exact hp.ne')
  have k : ContDiffAt ℝ 1 (fun q : Parameters ↦ -c / q.2 - exp q.1 * q.1) p := by
    fun_prop (disch := exact hp.ne')
  exact (f.sub h₁).prodMk ((g.sub h₂).prodMk (k.sub h₃))

theorem targets_null {E : Path} (h : Arrival E) (c z : ℝ) :
    volume (Prod.snd '' chartSet moments (targets E c z)) = 0 :=
  local_graph_null (mark_chart @moments_inverse (targets_smooth h c z))

/-- A nonexistence criterion for a measurable choice of parameters.
The parameter pair is log height at the origin and inverse width. -/
def Matches (E : Path) (c : ℝ) (p : Parameters) : Prop :=
  0 < p.2 ∧ E 1 < E 2 ∧ E 2 < E 3 ∧
  (∑' i, v E p.1 p.2 i) = 1 / p.2 ∧
  (∑' i, (v E p.1 p.2 i) ^ 2) = 1 / p.2 ∧
  (∑' i, v E p.1 p.2 i * log (v E p.1 p.2 i)) = -c / p.2

theorem measurable_matches (c : ℝ) {p : Path → Parameters} (hp : Measurable p) :
    MeasurableSet {x | Matches (marks x) c (p x)} := by
  have hm (i : ℕ) : Measurable (fun x ↦ marks x i) :=
    (measurable_pi_apply _).comp marks_measurable
  have hv (i : ℕ) : Measurable (fun x ↦ v (marks x) (p x).1 (p x).2 i) :=
    (hp.fst.sub (((hm i).sub (hm 0)).mul hp.snd)).exp
  unfold Matches
  simp only [ofPred_and]
  refine (measurableSet_lt measurable_const hp.snd).inter ((measurableSet_lt (hm 1) (hm 2)).inter
    ((measurableSet_lt (hm 2) (hm 3)).inter (?_ : MeasurableSet _)))
  exact (measurableSet_eq_fun (Measurable.tsum hv) (by fun_prop)).inter
    ((measurableSet_eq_fun (Measurable.tsum (fun i ↦ (hv i).pow_const 2)) (by fun_prop)).inter
      (measurableSet_eq_fun (Measurable.tsum (fun i ↦ (hv i).mul (hv i).log)) (by fun_prop)))

end
end Asymptotics.GB2Edge
end
