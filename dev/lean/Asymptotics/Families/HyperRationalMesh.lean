module

public import Asymptotics.Families.HyperLargePopulationChart
import Mathlib.Topology.Instances.Int
import Mathlib.Analysis.Convex.Basic
import Mathlib.Tactic

set_option linter.style.header false

public section

open Set Filter Topology Real
namespace Asymptotics.HyperRationalMesh

/-- At rational success fraction m/q, an integer population forces the
scaled tangential displacement onto a lattice of rays. -/
theorem finite_ray (m q K N : ℕ) (hq : 0<q) (hN : 0<N) (s : ℝ) :
    ∃ j : ℤ, (q:ℝ)*(s*((K:ℝ)/N-(m:ℝ)/q)) = (j:ℝ)*(s/(N:ℝ)) := by
  refine ⟨(q:ℤ)*K-(m:ℤ)*N,?_⟩
  push_cast
  field_simp [show (q:ℝ)≠0 by positivity,show (N:ℝ)≠0 by positivity]
  <;> ring

/-- The closed candidate support of local parameter limits: the entire
zero-population-inverse axis, and integer-slope rays above it. -/
def raySet (q : ℕ) : Set (ℝ×ℝ) :=
  {z | z.2=0 ∨ (0<z.2 ∧ ∃ j : ℤ, (q:ℝ)*z.1=(j:ℝ)*z.2)}

theorem finite_mem {m q K N : ℕ} (hq : 0<q) (hN : 0<N) {s : ℝ} (hs : 0<s) :
    (s*((K:ℝ)/N-(m:ℝ)/q),s/(N:ℝ))∈raySet q :=
  Or.inr ⟨div_pos hs (by positivity),finite_ray m q K N hq hN s⟩

theorem raySet_closed (q : ℕ) : IsClosed (raySet q) := by
  rw [← isOpen_compl_iff]
  apply isOpen_iff_mem_nhds.mpr
  intro z hz
  have hne : z.2≠0 := fun hz0 ↦ hz (Or.inl hz0)
  rcases lt_or_gt_of_ne hne with hneg|hpos
  · have H : {w : ℝ×ℝ | w.2<0}∈𝓝 z :=
      (continuous_snd : Continuous (fun z : ℝ×ℝ ↦ z.2)).continuousAt (Iio_mem_nhds hneg)
    apply Filter.mem_of_superset H
    intro w hw
    change w.2<0 at hw
    intro hw'
    rcases hw' with h|⟨h,_⟩ <;> linarith
  · let f : ℝ×ℝ → ℝ := fun w ↦ (q:ℝ)*w.1/w.2
    have hf : ContinuousAt f z := by unfold f; fun_prop (disch := exact hne)
    have hr : f z ∉ Set.range ((↑):ℤ→ℝ) := by
      rintro ⟨j,hj⟩
      apply hz
      refine Or.inr ⟨hpos,j,?_⟩
      exact (div_eq_iff hne).mp hj.symm
    have H : {w | f w ∉ Set.range ((↑):ℤ→ℝ)}∈𝓝 z :=
      hf (Real.isClosed_range_intCast.isOpen_compl.mem_nhds hr)
    have H' : {w : ℝ×ℝ | 0<w.2}∈𝓝 z :=
      (continuous_snd : Continuous (fun z : ℝ×ℝ ↦ z.2)).continuousAt (Ioi_mem_nhds hpos)
    apply Filter.mem_of_superset (inter_mem H H')
    intro w hw
    have hw2 : 0<w.2 := hw.2
    have hwr : f w ∉ Set.range ((↑):ℤ→ℝ) := hw.1
    intro hw'
    rcases hw' with he|⟨_,j,hj⟩
    · linarith
    · apply hwr
      exact ⟨j,((div_eq_iff hw2.ne').mpr hj).symm⟩

theorem raySet_not_convex {q : ℕ} (hq : 0<q) : ¬ Convex ℝ (raySet q) := by
  intro h
  have hqR : 0<(q:ℝ) := by positivity
  have h0 : ((0:ℝ),(1:ℝ))∈raySet q := Or.inr ⟨by norm_num,0,by norm_num⟩
  have h1 : ((q:ℝ)⁻¹,(1:ℝ))∈raySet q := Or.inr ⟨by norm_num,1,by norm_num [hqR.ne']⟩
  have hm := h h0 h1 (a:=1/2) (b:=1/2) (by norm_num) (by norm_num) (by norm_num)
  have he : (1/2:ℝ) • ((0:ℝ),(1:ℝ))+(1/2:ℝ) • ((q:ℝ)⁻¹,(1:ℝ))= ((q:ℝ)⁻¹/2,(1:ℝ)) := by
    ext <;> simp <;> ring
  rw [he] at hm
  rcases hm with hzero|⟨_,j,hj⟩
  · norm_num at hzero
  · change (q:ℝ)*((q:ℝ)⁻¹/2)=(j:ℝ)*1 at hj
    have hj' : (j:ℝ)=1/2 := by
      rw [mul_one,← mul_div_assoc,mul_inv_cancel₀ hqR.ne'] at hj
      exact hj.symm
    have hj0 : (0:ℤ)<j := by exact_mod_cast (show (0:ℝ)<(j:ℝ) by rw [hj']; norm_num)
    have hj1 : j<1 := by exact_mod_cast (show (j:ℝ)<(1:ℝ) by rw [hj']; norm_num)
    omega

end Asymptotics.HyperRationalMesh
end
