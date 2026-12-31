module

public import Asymptotics.Families.FKMLUniformFit
import all Asymptotics.Families.FKMLUniformTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Original FKML parameter errors in the uniform limit

## Deviations
Free location and scale. Report location minus truth, scale and shapes
subtracted from truth, all multiplied by the square root of sample size.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform.Cone

def errors (m S : ℝ) (n : ℕ) (q : Chart) : ℝ × ℝ × Pair :=
  (√(n : ℝ) * (q.1.1 - m), √(n : ℝ) * (S - q.1.2), fun i ↦ √(n : ℝ) * (1 - shape i q))

def errorTarget (S : ℝ) (v : Pair) :=
  (S * (v false - v true) / 2, S * (v false + v true) / 2, v)

variable {m S : ℝ} {Q : ℕ → Chart} {N : ℕ → ℕ} {v : Pair}

private theorem slower {x : ℕ → ℝ} {e : ℝ} (hn : Tendsto N atTop atTop)
    (h : Tendsto (fun j ↦ (N j : ℝ) * x j) atTop (𝓝 e)) :
    Tendsto (fun j ↦ √(N j : ℝ) * x j) atTop (𝓝 0) := by
  refine (h.div_atTop (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hn))).congr' ?_
  filter_upwards [hn.eventually (eventually_gt_atTop 0)] with j hj
  simp only [Function.comp_apply]
  rw [div_eq_iff (by positivity), mul_right_comm, ← sq, Real.sq_sqrt (by positivity)]

theorem original {l r : ℝ} (hn : Tendsto N atTop atTop)
    (hq : Tendsto Q atTop (𝓝 (param m S)))
    (hl : Tendsto (fun j ↦ (N j : ℝ) * (Move.lo (Q j) - (m - S))) atTop (𝓝 l))
    (hr : Tendsto (fun j ↦ (N j : ℝ) * (m + S - Move.hi (Q j))) atTop (𝓝 r))
    (hv : Tendsto (fun j ↦ scaled (N j) (deficit (Q j))) atTop (𝓝 v)) :
    Tendsto (fun j ↦ errors m S (N j) (Q j)) atTop (𝓝 (errorTarget S v)) := by
  have hs : Tendsto (fun j ↦ (Q j).1.2) atTop (𝓝 S) := hq.fst_nhds.snd_nhds
  have ha := (slower hn hl).add (hs.mul (tendsto_pi_nhds.mp hv false))
  have hb := (slower hn hr).add (hs.mul (tendsto_pi_nhds.mp hv true))
  rw [zero_add] at ha hb
  rw [Prod.tendsto_iff, Prod.tendsto_iff (fun j ↦ (errors m S (N j) (Q j)).2)]
  refine ⟨?_, ?_, tendsto_pi_nhds.mpr fun i ↦ ?_⟩
  · simp only [errorTarget, mul_sub]
    refine ((ha.sub hb).div_const 2).congr fun j ↦ ?_
    simp only [errors, Move.lo, Move.hi, reach, scaled, deficit, Pi.smul_apply, smul_eq_mul,
      div_eq_mul_inv]
    ring
  · simp only [errorTarget, mul_add]
    refine ((ha.add hb).div_const 2).congr fun j ↦ ?_
    simp only [errors, Move.lo, Move.hi, reach, scaled, deficit, Pi.smul_apply, smul_eq_mul,
      div_eq_mul_inv]
    ring
  have ht : Tendsto (fun j ↦ shape i (Q j)) atTop (𝓝 1) := by
    cases i
    · exact hq.snd_nhds.fst_nhds
    · exact hq.snd_nhds.snd_nhds
  have hh := (tendsto_pi_nhds.mp hv i).mul ht
  rw [mul_one] at hh
  refine hh.congr' ?_
  filter_upwards [ht.eventually (lt_mem_nhds zero_lt_one)] with j hj
  simp only [scaled, deficit, Pi.smul_apply, smul_eq_mul, errors, mul_assoc, sub_mul,
    inv_mul_cancel₀ hj.ne', one_mul]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (y : IIDSample P (Strong.law (param m S))) (f : Bool → Bool) (q : ℕ → Ω → Chart)

def GlobalFit : Prop := ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
  IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)

theorem consistency (hs : 0 < S) (hf : GlobalFit y f q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ q n w) atTop (𝓝 (param m S)) := by
  have ht : param m S ∈ freeDomain f := by
    refine ⟨Uniform.mem m hs, ⟨trivial, trivial⟩, ?_, ?_⟩ <;>
      unfold mask <;> split <;> simp [allowed, param]
  filter_upwards [hf, Strong.consistent ht.1 y] with w hw hcons
  apply hcons _ (fun _ ↦ 0) tendsto_const_nhds
  filter_upwards [hw] with n h
  exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩

theorem original_path (hs : 0 < S) (hf : GlobalFit y f q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ errors m S (N j) (q (N j) w)) atTop
        (𝓝 (errorTarget S (solution f (pair z.2)))) := by
  filter_upwards [consistency y f q hs hf,
    report_paths y f _ hs (fit_sandwich y hs f q hf)] with w hc hw N hn z hz
  have h := (hw N hn z hz).1
  exact original (Q := fun j ↦ q (N j) w) hn.tendsto_atTop (hc.comp hn.tendsto_atTop)
    h.fst_nhds.fst_nhds h.fst_nhds.snd_nhds h.snd_nhds.fst_nhds

def truthGain (n : ℕ) (w : Ω) := 2 * Uniform.gain y S n w (safe (q n w))

def truthLimit (S : ℝ) (f : Bool → Bool) (z : Data) :=
  (z.1.1 + z.1.2) / S + (project f z).2.2

theorem truth_path (hs : 0 < S) (hf : GlobalFit y f q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ truthGain y q (N j) w) atTop (𝓝 (truthLimit S f z)) := by
  filter_upwards [report_paths y f _ hs (fit_sandwich y hs f q hf)] with w hw N hn z hz
  have h := (hw N hn z hz).1.snd_nhds.snd_nhds
  have hh := ((span_limit y hs hn.tendsto_atTop hz.fst_nhds).const_mul 2).add h
  rw [show 2 * ((z.1.1 + z.1.2) / (2 * S)) = (z.1.1 + z.1.2) / S by field_simp] at hh
  refine hh.congr fun j ↦ ?_
  simp only [truthGain, fitReport, relative]
  ring

omit [IsProbabilityMeasure P] in
theorem errors_meas (hm : ∀ n, Measurable (q n)) (n : ℕ) :
    Measurable (fun w ↦ errors m S n (q n w)) := by
  refine Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop) ?_)
  apply measurable_pi_iff.mpr
  intro b
  cases b <;> simp only [shape, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop

end Asymptotics.FKMLGlobal.Uniform.Cone
