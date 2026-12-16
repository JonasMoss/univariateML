module

public import Asymptotics.Families.EdgeInteriorFit

set_option linter.style.header false

/-! # A common compact window for the two free-shape branches

The two components share a ball of regular coordinates. Keeping the
hard component separate makes its exact selection indicator continuous.
The positive component reuses the edge marks of the scalar experiment.
Its scalar score coordinates are set to zero because the joint Gaussian
field supplies the full regular term.

## Deviations

The hard join is capped at the largest join in the window. The soft
width is bounded away from zero. The window may be empty on that side.
-/

@[expose] public section

open MeasureTheory Set Filter Topology
namespace Asymptotics.ThinEdge
open HalfPoissonFiniteLaw

abbrev RegBox (B : ℝ) := ↥(Metric.closedBall (0 : JointParam) B)
abbrev SoftBox (B δ : ℝ) := ↥(Icc (-B) B) × ↥(Icc δ B) × RegBox B

noncomputable def freeOpt (J : Matrix (Fin 2) (Fin 2) ℝ) (z : JointParam) : JointParam :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹ z

noncomputable def softReg (B δ : ℝ) : C(SoftBox B δ, JointParam) :=
  ⟨fun t ↦ t.2.2.val, by fun_prop⟩

noncomputable def hardReg (B : ℝ) : C(RegBox B, JointParam) :=
  ⟨Subtype.val, continuous_subtype_val⟩

noncomputable def freeBox {c B δ : ℝ} (hc : 0 < c) (hB : 0 < B) (hd : 0 < δ) :
    Trials (SoftBox B δ) c where
  R := B / c
  pos := div_pos hB hc
  D := ⟨fun t ↦ t.1.val, by fun_prop⟩
  A := ⟨fun t ↦ t.2.1.val, by fun_prop⟩
  η := 0
  κ := 0
  widths t := hd.trans_le t.2.1.property.1
  cap t := t.1.property.2.trans_eq (mul_div_cancel₀ _ hc.ne').symm

noncomputable def freeGlue {T U : Type*} [MetricSpace T] [MetricSpace U]
    (p : ℝ × C(T, ℝ) × C(U, ℝ)) : ℝ × C(T ⊕ U, ℝ) :=
  (p.1, ⟨Sum.elim p.2.1 p.2.2, p.2.1.continuous.sumElim p.2.2.continuous⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c B δ : ℝ}

noncomputable def freeActual (h : Family L c v) (s : IIDSample P ν)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hB : 0 < B) (hd : 0 < δ) (n : ℕ) (ω : Ω) :
    ℝ × C(SoftBox B δ ⊕ RegBox B, ℝ) :=
  let q := freeBox h.peak hB hd
  freeGlue (capDepth s c q.R n ω,
    freePath s h hN hφ (softReg B δ) q.D.continuous q.A.continuous q.widths n ω,
    freeHardPath s h hN hφ q.R (hardReg B) n ω)

noncomputable def freeArrival (h : Family L c v) (J : Matrix (Fin 2) (Fin 2) ℝ)
    (hB : 0 < B) (hd : 0 < δ) (Y : ℕ → ℝ) (z : JointParam) :
    ℝ × C(SoftBox B δ ⊕ RegBox B, ℝ) :=
  let q := freeBox h.peak hB hd
  freeGlue (freeField (c * q.R) J (softReg B δ) (hardReg B) q.D.continuous q.A.continuous
    (∑' j, augment c q.R (q.mark h) (Y j / c), z))

noncomputable def freeReport
    (z : (ℝ × C(SoftBox B δ ⊕ RegBox B, ℝ)) × (SoftBox B δ ⊕ RegBox B)) : FreeReport :=
  (Sum.elim (fun t ↦ (t.1.val, t.2.1.val, t.2.2.val, 0))
    (fun t ↦ (z.1.1, 0, t.val, 1)) z.2, z.1.1, z.1.2 z.2)

end Asymptotics.ThinEdge
