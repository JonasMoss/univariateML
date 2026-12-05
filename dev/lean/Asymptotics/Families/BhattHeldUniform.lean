module

public import Asymptotics.Families.Bhatt
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
public import UnivariateML.Family.LocScaleBhatt
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.Bhatt
open Threshold UnivariateML.SkewLSBhatt

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem uniform_truth_support {m a : ℝ} :
    ∀ᵐ x ∂uniformLaw (m-a) (m+a),x∈Ioo (m-a) (m+a) := by
  rw [uniformLaw,ae_iff]
  have he : {x | x∉Ioo (m-a) (m+a)}=(Ioo (m-a) (m+a))ᶜ := rfl
  rw [he,Measure.smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,compl_inter_self,measure_empty,smul_zero]

theorem uniform_sample_strict_cover {m a : ℝ}
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    ∀ᵐ ω ∂P,∀ i,|s.obs i ω-m|<a := by
  apply ae_all_iff.mpr
  intro i
  have h := ((s.law i).ae_iff (p:=fun x ↦ x∈Ioo (m-a) (m+a)) measurableSet_Ioo.mem).mpr
    (uniform_truth_support (m:=m) (a:=a))
  exact h.mono fun ω hw ↦ abs_lt.mpr ⟨by linarith [hw.1],by linarith [hw.2]⟩

/-- At the uniform member with both width and centre held, the exact
finite-sample likelihood supremum is the uniform envelope almost surely
for every nonempty sample, and is never attained at positive noise. -/
theorem held_width_centre_uniform_nonattainment {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    ∀ᵐ ω ∂P,∀ n>0,
      let x : Fin n→ℝ := fun i ↦ s.obs i ω
      IsLUB (likelihood x a m '' Ioi 0) ((1/(2*a))^n) ∧
      (∀ σ>0,likelihood x a m σ<(1/(2*a))^n) ∧
      ¬ ∃ σ∈Ioi (0:ℝ),IsMaxOn (likelihood x a m) (Ioi 0) σ := by
  filter_upwards [uniform_sample_strict_cover s] with ω hw
  intro n hn
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  obtain ⟨hB,hlt⟩ := strict_cover_uniform hn ha (x:=x) (m:=m) (fun i ↦ hw i)
  refine ⟨hB,fun σ hσ ↦ hlt m σ hσ,?_⟩
  rintro ⟨σ,hσ,hmax⟩
  have hh : (1/(2*a))^n≤likelihood x a m σ := hB.2 (by
    rintro _ ⟨t,ht,rfl⟩
    exact hmax ht)
  exact (hlt m σ hσ).not_ge hh

/-- With width held and free centre the same uniform envelope wins the
entire positive-noise fitting domain, not just the true-centre path. -/
theorem held_width_uniform_nonattainment {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    ∀ᵐ ω ∂P,∀ n>0,
      let x : Fin n→ℝ := fun i ↦ s.obs i ω
      let L := fun p : ℝ×ℝ ↦ likelihood x a p.1 p.2
      let S : Set (ℝ×ℝ) := univ ×ˢ Ioi 0
      IsLUB (L '' S) ((1/(2*a))^n) ∧
        (∀ p∈S,L p<(1/(2*a))^n) ∧ ¬ ∃ p∈S,IsMaxOn L S p := by
  filter_upwards [uniform_sample_strict_cover s] with ω hw
  intro n hn
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  let L := fun p : ℝ×ℝ ↦ likelihood x a p.1 p.2
  let S : Set (ℝ×ℝ) := univ ×ˢ Ioi 0
  obtain ⟨hB,hlt⟩ := strict_cover_uniform hn ha (x:=x) (m:=m) (fun i ↦ hw i)
  have hlt' : ∀ p∈S,L p<(1/(2*a))^n := fun p hp ↦ hlt p.1 p.2 hp.2
  have hB' : IsLUB (L '' S) ((1/(2*a))^n) := by
    constructor
    · rintro _ ⟨p,hp,rfl⟩; exact (hlt' p hp).le
    · intro z hz
      apply hB.2
      rintro _ ⟨t,ht,rfl⟩
      exact hz ⟨(m,t),⟨mem_univ _,ht⟩,rfl⟩
  refine ⟨hB',hlt',?_⟩
  rintro ⟨p,hp,hmax⟩
  exact (hlt' p hp).not_ge (hB'.2 (by
    rintro _ ⟨q,hq,rfl⟩
    exact hmax hq))

/-- The strictly covering centres are exactly the open interval between
the two data contacts. The centre is set-valued on the uniform face. -/
theorem strict_cover_centres_iff {m a : ℝ}
    (s : IIDSample P (uniformLaw (m-a) (m+a))) {n : ℕ} (hn : 0<n)
    (ω : Ω) (c : ℝ) :
    (∀ i : Fin n,|s.obs i ω-c|<a) ↔
      c∈Ioo (sampleMax s n ω-a) (sampleMin s n ω+a) := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  rw [sampleMin_eq_fin s hn,sampleMax_eq_fin s hn]
  constructor
  · intro h
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    rw [←hi,←hj]
    exact ⟨by linarith only [(abs_lt.mp (h j)).2],by linarith only [(abs_lt.mp (h i)).1]⟩
  · intro h i
    apply abs_lt.mpr
    exact ⟨by linarith only [h.2,(UnivariateML.Endpoint.min_spec hn x).1 i],
      by linarith only [h.1,(UnivariateML.Endpoint.max_spec hn x).1 i]⟩

/-- Joint n-rate limit of the complete interval of unpenalized
uniform-envelope centres, in physical location coordinates. -/
theorem held_width_uniform_centre_interval_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*(sampleMax s n ω-a-m),(n:ℝ)*(sampleMin s n ω+a-m)))
      atTop (fun z : ℝ×ℝ ↦ (-z.2,z.1)) (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
  have hab : m-a<m+a := by linarith
  have h := uniform_joint_limit hab s
  have he : m+a-(m-a)=2*a := by ring
  have h' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-(m-a)),
      (n:ℝ)*(m+a-sampleMax s n ω))) atTop id (fun _ ↦ P) ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by
    simpa only [he] using h
  have hf : Continuous (fun z : ℝ×ℝ ↦ (-z.2,z.1)) := by fun_prop
  exact (h'.continuous_comp hf).congr
    (fun n ↦ ae_of_all _ fun ω ↦ by apply Prod.ext <;> simp <;> ring <;> tauto)
    (ae_of_all _ fun _ ↦ rfl)

end Asymptotics.Bhatt
end
