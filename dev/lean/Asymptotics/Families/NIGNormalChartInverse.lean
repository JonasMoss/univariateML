module

public import Asymptotics.Families.NIGNormalConeChart
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

public section

open Real
namespace Asymptotics.NIGNormalChartInverse
open NIGNormalConeChart

/-- The moment chart is onto precisely the open upper half-plane
B>0 in shape coordinates, with any positive variance and any center.
In (A, A²+B) this is the strict parabolic epigraph. -/
theorem moment_chart_onto (c v a b : ℝ) (hv : 0<v) (hb : 0<b) :
    ∃ α β δ γ μ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b := by
  let s := sqrt v
  let z := sqrt b
  let t := sqrt (a^2+b)
  have hs : 0<s := sqrt_pos.mpr hv
  have hz : 0<z := sqrt_pos.mpr hb
  have hT : 0<a^2+b := by positivity
  have ht : 0<t := sqrt_pos.mpr hT
  have hs2 : s^2=v := sq_sqrt hv.le
  have hz2 : z^2=b := sq_sqrt hb.le
  have ht2 : t^2=a^2+b := sq_sqrt hT.le
  let α := t/(s*b)
  let β := a/(s*b)
  let γ := 1/(s*z)
  let δ := s*z/(a^2+b)
  let μ := c-s*a/(a^2+b)
  have hα : 0<α := by dsimp [α]; positivity
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hγ : 0<γ := by dsimp [γ]; positivity
  have hcone : α^2=β^2+γ^2 := by
    unfold α β γ
    field_simp [hs.ne',hz.ne',hb.ne']
    rw [ht2,hz2]
    ring
  have hvar : variance α δ γ=v := by
    unfold variance α δ γ
    field_simp [hs.ne',hz.ne',hb.ne',hT.ne']
    rw [ht2]
    have h : z^4=b^2 := by rw [show z^4=(z^2)^2 by ring,hz2]
    rw [h,hs2]
    ring
  have hc : center β δ γ μ=c := by
    unfold center β δ γ μ
    field_simp [hs.ne',hz.ne',hb.ne',hT.ne']
    rw [hz2]
    ring
  have hshape : δ*γ=1/(a^2+b) := by
    unfold δ γ
    field_simp [hs.ne',hz.ne',hT.ne']
  have hsqrt : sqrt (δ*γ)=1/t := by
    rw [hshape,one_div,sqrt_inv,one_div]
  have hA : A α β δ γ=a := by
    unfold A α β
    rw [hsqrt]
    field_simp [hs.ne',hb.ne',ht.ne']
  have hB : B α δ γ=b := by
    have hh := shape_sum hα hδ hγ hcone
    rw [hA,hshape,one_div_div] at hh
    linarith
  exact ⟨α,β,δ,γ,μ,hα,hδ,hγ,hcone,hvar,hc,hA,hB⟩

/-- Exact characterization of the held-location moment chart.
The compatibility constraint is sufficient as well as necessary. -/
theorem held_location_chart_onto (c v a b μ : ℝ) (hv : 0<v) (hb : 0<b)
    (h : (c-μ)*(a^2+b)=sqrt v*a) :
    ∃ α β δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ NIGNormalConeChart.center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b := by
  obtain ⟨α,β,δ,γ,μ',ha,hd,hg,hcone,hvar,hc,hA,hB⟩ := moment_chart_onto c v a b hv hb
  have he := held_location_relation (μ:=μ') ha hd hg hcone
  rw [hvar,hc,hA,hB] at he
  have hT : 0<a^2+b := by positivity
  have hμ : μ'=μ := by
    have hh : (μ'-μ)*(a^2+b)=0 := by linarith
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_right hT.ne')
  subst μ'
  exact ⟨α,β,δ,γ,ha,hd,hg,hcone,hvar,hc,hA,hB⟩

/-- Both original held coordinates are recovered exactly from the two
moment-chart restrictions. There is no extra hidden free shape
direction when beta and mu are fixed. -/
theorem doubly_held_chart_onto (c v a b β μ : ℝ) (hv : 0<v) (hb : 0<b)
    (hA : a=β*sqrt v*b) (hM : (c-μ)*(a^2+b)=sqrt v*a) :
    ∃ α δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ NIGNormalConeChart.center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b := by
  obtain ⟨α,β',δ,γ,ha,hd,hg,hcone,hvar,hc,hAs,hBs⟩ :=
    held_location_chart_onto c v a b μ hv hb hM
  have he := held_tilt_relation (β:=β') ha hd hg
  rw [hvar,hAs,hBs] at he
  have hs : 0<sqrt v*b := mul_pos (sqrt_pos.mpr hv) hb
  have hβ : β'=β := by
    have hh : (β'-β)*(sqrt v*b)=0 := by linarith
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_right hs.ne')
  subst β'
  exact ⟨α,δ,γ,ha,hd,hg,hcone,hvar,hc,hAs,hBs⟩

/-- Interior directions of the root-n local half-plane are accessible
by genuine physical parameters at every sufficiently large dilation. -/
theorem scaled_interior_accessible (c v a t s : ℝ) (hv : 0<v) (ht : 0<t)
    (hs : 0<s) (hlarge : a^2/t<s) :
    ∃ α β δ γ μ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      s*A α β δ γ=a ∧ s*((A α β δ γ)^2+B α δ γ)=t := by
  have hB : 0<t/s-(a/s)^2 := by
    apply sub_pos.mpr
    rw [div_pow]
    apply (div_lt_iff₀ (show 0<s^2 by positivity)).mpr
    have h := (div_lt_iff₀ ht).mp hlarge
    have he : t/s*s^2=t*s := by field_simp
    rw [he]
    linarith
  obtain ⟨α,β,δ,γ,μ,ha,hd,hg,hcone,hvar,hc,hA,hBs⟩ :=
    moment_chart_onto c v (a/s) (t/s-(a/s)^2) hv hB
  refine ⟨α,β,δ,γ,μ,ha,hd,hg,hcone,hvar,hc,?_,?_⟩
  · rw [hA]; field_simp
  · rw [hA,hBs]
    field_simp
    <;> ring

/-- At the zero second-shape direction one can still approach any
horizontal local displacement with genuinely positive B. -/
theorem scaled_axis_accessible (c v a s : ℝ) (hv : 0<v) (hs : 0<s) :
    ∃ α β δ γ μ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      s*A α β δ γ=a ∧ s*((A α β δ γ)^2+B α δ γ)=(a^2+1)/s := by
  obtain ⟨α,β,δ,γ,μ,ha,hd,hg,hcone,hvar,hc,hA,hB⟩ :=
    moment_chart_onto c v (a/s) ((s^2)⁻¹) hv (by positivity)
  refine ⟨α,β,δ,γ,μ,ha,hd,hg,hcone,hvar,hc,?_,?_⟩
  · rw [hA]; field_simp
  · rw [hA,hB]
    field_simp
    <;> ring

end Asymptotics.NIGNormalChartInverse
end
