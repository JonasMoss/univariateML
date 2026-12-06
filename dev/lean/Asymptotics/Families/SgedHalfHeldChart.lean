module

public import Asymptotics.Families.SgedReportedChart
public import Asymptotics.Families.SgedHalfFaceMass
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedHalfHeldChart

open SgedRegular (halfMoment secondMoment varianceFactor sdFactor moment_pos)

noncomputable def gap (v : ℝ) := secondMoment v-halfMoment v^2

theorem gap_pos {v : ℝ} (hv : 0<v) : 0<gap v :=
  sub_pos.mpr (moment_pos hv).2.2

noncomputable def total (v σ w : ℝ) := σ/sdFactor v w
noncomputable def leftWidth (v σ w : ℝ) := w*total v σ w
noncomputable def rightWidth (v σ w : ℝ) := (1-w)*total v σ w
noncomputable def join (μ v σ w : ℝ) := μ-halfMoment v*(rightWidth v σ w-leftWidth v σ w)

theorem variance_zero (v : ℝ) : varianceFactor v 0=gap v := by
  simp [varianceFactor,gap]

theorem variance_derivative (v : ℝ) :
    HasDerivAt (varianceFactor v) (secondMoment v-4*gap v) 0 := by
  have hu := hasDerivAt_id (0:ℝ)
  have h₁ := ((hu.const_mul (secondMoment v)).mul (hu.const_sub 1))
  have h₂ := (((hu.const_mul 2).const_sub 1).pow 2).const_mul (gap v)
  convert h₁.add h₂ using 1
  · funext w
    simp [varianceFactor,gap,id_eq]
  · simp [gap]
    ring

theorem total_zero (v σ : ℝ) : total v σ 0=σ/sqrt (gap v) := by
  simp [total,sdFactor,variance_zero]

theorem total_derivative {v σ : ℝ} (hv : 0<v) :
    HasDerivAt (total v σ)
      (-(total v σ 0)*(secondMoment v-4*gap v)/(2*gap v)) 0 := by
  have h := (variance_derivative v).sqrt (by rw [variance_zero]; exact (gap_pos hv).ne')
  have hs : 0<sqrt (gap v) := sqrt_pos.mpr (gap_pos hv)
  have h' := (hasDerivAt_const (0:ℝ) σ).div h (by rw [variance_zero]; exact hs.ne')
  convert h' using 1
  · rfl
  · rw [total_zero,variance_zero,sq_sqrt (gap_pos hv).le]
    field_simp [hs.ne',(gap_pos hv).ne']
    ring

theorem leftWidth_derivative {v σ : ℝ} (hv : 0<v) :
    HasDerivAt (leftWidth v σ) (total v σ 0) 0 := by
  convert (hasDerivAt_id (0:ℝ)).mul (total_derivative (σ:=σ) hv) using 1
  · rfl
  · simp

theorem rightWidth_derivative {v σ : ℝ} (hv : 0<v) :
    HasDerivAt (rightWidth v σ)
      (total v σ 0*(1-secondMoment v/(2*gap v))) 0 := by
  convert ((hasDerivAt_id (0:ℝ)).const_sub 1).mul (total_derivative (σ:=σ) hv) using 1
  · rfl
  · simp only [id_eq,sub_zero,one_mul]
    field_simp [(gap_pos hv).ne']
    ring

/-- When mean, SD and shape are held, introducing a small opposite-side
width necessarily moves the join INTO the surviving half. The derivative
is strictly positive. The analogous left-half path is its reflection. -/
theorem join_derivative {μ v σ : ℝ} (hv : 0<v) :
    HasDerivAt (join μ v σ)
      (halfMoment v*total v σ 0*secondMoment v/(2*gap v)) 0 := by
  have h := (((rightWidth_derivative (σ:=σ) hv).sub (leftWidth_derivative (σ:=σ) hv)).const_mul (halfMoment v)).const_sub μ
  convert h using 1
  · rfl
  · field_simp [(gap_pos hv).ne']
    ring

theorem join_derivative_pos {v σ : ℝ} (hv : 0<v) (hσ : 0<σ) :
    0<halfMoment v*total v σ 0*secondMoment v/(2*gap v) := by
  rw [total_zero]
  have h := moment_pos hv
  positivity [h.1,h.2.1,gap_pos hv]


theorem reported_chart_eq (μ σ v ξ : ℝ) :
    SgedRegular.chart (WithLp.toLp 2 ![μ,σ,v,ξ])=
      (v,join μ v σ (SgedRegular.fraction ξ),leftWidth v σ (SgedRegular.fraction ξ),
        rightWidth v σ (SgedRegular.fraction ξ)) := by
  simp [SgedRegular.chart,join,rightWidth,leftWidth,total,mul_comm]

theorem variance_reflect (v w : ℝ) : varianceFactor v (1-w)=varianceFactor v w := by
  unfold varianceFactor
  ring

theorem total_reflect (v σ w : ℝ) : total v σ (1-w)=total v σ w := by
  unfold total sdFactor
  rw [variance_reflect]

theorem reflected_join (μ v σ w : ℝ) : join μ v σ (1-w)=2*μ-join μ v σ w := by
  unfold join leftWidth rightWidth
  rw [total_reflect]
  ring

end Asymptotics.SgedHalfHeldChart
