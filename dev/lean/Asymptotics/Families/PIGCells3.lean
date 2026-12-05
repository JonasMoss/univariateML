module

public import Asymptotics.Families.PIGRegular
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.PIGRegular
open scoped Matrix NNReal

namespace Asymptotics.PIGHeldShape

noncomputable def chart (s d : ℝ) : Parameter :=
  !₂[2*s*d/(2*s-d^2),s]

/-- At fixed positive shape the zero-cell leakage is exactly invertible
near mean zero. Normalization is the proved PIG mixing identity. -/
theorem chart_mass {s d : ℝ} (hs : 0<s) (hd : 0<d) (hds : d^2<2*s) :
    chart s d ∈ domain ∧ (law (chart s d)).real {0}=Real.exp (-d) := by
  have hden : 0<2*s-d^2 := sub_pos.mpr hds
  have hp : chart s d ∈ domain := by
    constructor
    · change 0<2*s*d/(2*s-d^2)
      positivity
    · exact hs
  have ht : t (chart s d)=(2*s-d^2)/(2*d) := by
    change s/(2*s*d/(2*s-d^2))=_
    field_simp
  have hz : z (chart s d)=t (chart s d)+d := by
    have hsq := z_sq hp
    change z (chart s d)^2=t (chart s d)^2+2*s at hsq
    have htpos := t_pos hp
    have hzpos := z_pos hp
    have he : 2*t (chart s d)*d+d^2=2*s := by
      rw [ht]
      field_simp
      ring
    nlinarith
  refine ⟨hp,?_⟩
  rw [singleton hp,mass_zero,hz]
  congr 1
  ring

theorem leakage_chart {s : ℝ} (hs : 0<s) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ p : Parameter,
      p∈domain ∧ p 1=s ∧ (law p).real {0}=1-q := by
  let b := Real.sqrt s
  have hb : 0<b := Real.sqrt_pos.2 hs
  have hb2 : b^2=s := Real.sq_sqrt hs.le
  refine ⟨1-Real.exp (-b),sub_pos.mpr (Real.exp_lt_one_iff.mpr (neg_neg_of_pos hb)),?_⟩
  intro q hq
  have h1 : 0<1-q := by linarith [hq.2,Real.exp_pos (-b)]
  have h2 : 1-q<1 := by linarith [hq.1]
  let d := -Real.log (1-q)
  have hd : 0<d := neg_pos.mpr (Real.log_neg h1 h2)
  have hdb : d<b := by
    have h := Real.log_lt_log (Real.exp_pos (-b)) (show Real.exp (-b)<1-q by linarith [hq.2])
    rw [Real.log_exp] at h
    dsimp [d]
    linarith
  have hds : d^2<2*s := by nlinarith [mul_pos (sub_pos.mpr hdb) (add_pos hb hd)]
  obtain ⟨hp,hm⟩ := chart_mass hs hd hds
  refine ⟨chart s d,hp,rfl,?_⟩
  rw [hm]
  simpa [d] using Real.exp_log h1

noncomputable def laws (s : ℝ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ p ∈ domain, p 1=s ∧ (q : Measure ℕ)=law p}

/-- The closed fixed-shape model fits all-zero observations exactly. -/
theorem atom_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (Measure.dirac (0:ℕ))) {n : ℕ} (hn : 0<n)
    {s : ℝ} (hs : 0<s) :
    ∀ᵐ ω ∂P, (∀ i : ℕ, sample.obs i ω = 0) ∧
      (∀ μ ∈ closure (laws s),
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω))
          (closure (laws s)) μ ↔ μ = ⟨Measure.dirac 0,inferInstance⟩) ∧
      2 * Real.log (sSup (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω) '' closure (laws s)) /
        Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω) ⟨Measure.dirac 0,inferInstance⟩) = 0 := by
  obtain ⟨ε,hε,hchart⟩ := leakage_chart hs
  apply Lattice.atom_chart_exact 0 sample hn (laws s) ⟨Measure.dirac 0,inferInstance⟩ rfl ε hε
  intro q hq
  obtain ⟨p,hp,he,hm⟩ := hchart q hq
  exact ⟨⟨law p,inferInstance⟩,⟨p,hp,he,rfl⟩,hm⟩

/-- Every positive rare-count intensity is attained by actual positive
means at the held shape. -/
theorem held_shape_experiment {shape : ℝ} (hs : 0<shape) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈laws shape) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0}:Set ℕ) ((s n).obs i ω)) atTop id P (poissonMeasure h)) := by
  obtain ⟨ε,hε,hchart⟩ := leakage_chart hs
  let l (n : ℕ) := min (ε/2) ((h:ℝ)/((n:ℝ)+1))
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨lt_min (by positivity) (div_pos (by exact_mod_cast hh) (by positivity)),?_⟩
    exact (min_le_left _ _).trans_lt (by linarith)
  choose p hp hshape hm using fun n ↦ hchart (l n) (hl n)
  let μ (n : ℕ) : ProbabilityMeasure ℕ := ⟨law (p n),inferInstance⟩
  have ht : Tendsto (fun n : ℕ ↦ (h:ℝ)/((n:ℝ)+1)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have ht' : Tendsto (fun n : ℕ ↦ (n:ℝ)*l n) atTop (𝓝 (h:ℝ)) := by
    have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)/(1+(n:ℝ))) atTop (𝓝 1) := by
      simpa using tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) 1 1 one_ne_zero
    have h' := hr.const_mul (h:ℝ)
    simp only [mul_one] at h'
    apply h'.congr'
    filter_upwards [ht.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn
    dsimp [l]
    rw [min_eq_right hn.le]
    ring
  refine ⟨μ,fun n ↦ ⟨p n,hp n,hshape n,rfl⟩,?_⟩
  intro Ω _ P _ s
  apply Lattice.escapeCount_limit s (measurableSet_singleton 0) h
  apply ht'.congr
  intro n
  change (n:ℝ)*l n=(n:ℝ)*(law (p n)).real ({0}:Set ℕ)ᶜ
  rw [probReal_compl_eq_one_sub (measurableSet_singleton 0),hm]
  ring

end Asymptotics.PIGHeldShape
end
