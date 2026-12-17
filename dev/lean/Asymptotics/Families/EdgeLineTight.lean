module

public import Asymptotics.Families.EdgeLineFit

set_option linter.style.header false

/-! # Localization under a moment restriction

A constrained winner dominates truth, so the unrestricted likelihood rate
localizes its edge and regular coordinates simultaneously.

## Deviations

Consistency here concerns the unrestricted likelihood superlevel set.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}
    {S : ℝ → ℝ → JointParam → Prop} {q : JointParam} {e : ℕ → ℝ}

omit [IsProbabilityMeasure P] in
theorem LineFit.sample_meas {ν : Measure ℝ} {s : IIDSample P ν}
    (fit : LineFit s L N φ v c m S D A r)
    (hL : Measurable (Function.uncurry L)) (hN : Measurable N)
    (hφ : Measurable (Function.uncurry φ)) (n : ℕ) :
    AEMeasurable (freeSample s L N φ v c D A r n) P := by
  have hm : Measurable (fun p : ℝ × ℝ × JointParam ↦
      (p.1, p.2.1, p.2.2, if p.2.1 = 0 then (1 : ℝ) else 0)) :=
    measurable_fst.prodMk (measurable_snd.fst.prodMk (measurable_snd.snd.prodMk
      (Measurable.ite (measurableSet_eq_fun measurable_snd.fst measurable_const)
        measurable_const measurable_const)))
  have hx (i : Fin n) := (s.law i).aemeasurable
  have hD := (fit.meas n).fst
  have hA := (fit.meas n).snd.fst
  have hr := (fit.meas n).snd.snd
  refine (hm.comp_aemeasurable (fit.meas n)).prodMk (AEMeasurable.prodMk ?_ ?_)
  · exact AEMeasurable.iInf (fun i : Fin n ↦ aemeasurable_const.mul (hx i))
  have he (u x : ℝ) : L u x = Function.uncurry L (u, x) := rfl
  have hf (u x : ℝ) : φ u x = Function.uncurry φ (u, x) := rfl
  simp only [freeGain, sampleGain, jointGain, he, hf, jointTrial_one, jointTrial_zero]
  fun_prop

theorem LineFit.tight (fit : LineFit s L N φ v c m S D A r) (h : Family L c v)
    (hv : m ≤ v) (hzS : S 0 0 (jointPoint v).truth) (hc : FreeConsistent s L N φ v c m)
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) :
    FreeTight P D A r := by
  apply h.free_rate s hc hb hs fit.meas
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds fit.exact
    (fun _ ↦ bot_le) ?_
  intro n
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx
  intro hbad hf
  refine hbad ⟨hf.1, hf.2.1, ?_⟩
  have had : Admissible (depths s c n ω) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg _)) (hx i).le⟩
  have hz (i : Fin n) : max (s.obs i ω) 0 = s.obs i ω := max_eq_left (hx i).le
  have hu : m ≤ jointTrial v n 0 1 := by simpa [jointTrial_one] using hv
  have hS : S (0 / (n * c)) (0 / n) (jointTrial v n 0) := by simpa [jointTrial] using hzS
  simpa [freeGain, sampleGain, jointGain, jointTrial_one, jointTrial_zero, hz,
    h.zero _ h.shape] using hf.2.2.2 0 0 0 had hu hS


end Asymptotics.ThinEdge
