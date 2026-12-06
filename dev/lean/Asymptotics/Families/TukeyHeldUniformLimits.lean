module

public import Asymptotics.Families.TukeyUniformSingular
import all UnivariateML.Family.AE1TukeyLambda
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.LocScaleTukeyLambda UnivariateML.Endpoint

namespace Asymptotics.TukeyHeldUniformLimits

/-- In the held uniform shape, the physical parameters correspond exactly
to two endpoints, with radius scale divided by shape. -/
@[expose] noncomputable def endpoints (l : ℝ) (p : ℝ × ℝ) : ℝ × ℝ :=
  (p.1-p.2/l,p.1+p.2/l)

@[expose] noncomputable def physical (l : ℝ) (e : ℝ × ℝ) : ℝ × ℝ :=
  ((e.1+e.2)/2,l*(e.2-e.1)/2)

theorem endpoints_physical {l : ℝ} (hl : l ≠ 0) (e : ℝ × ℝ) :
    endpoints l (physical l e) = e := by
  apply Prod.ext <;> simp [endpoints,physical] <;> field_simp <;> ring

theorem physical_endpoints {l : ℝ} (hl : l ≠ 0) (p : ℝ × ℝ) :
    physical l (endpoints l p) = p := by
  apply Prod.ext <;> simp [endpoints,physical] <;> field_simp <;> ring

theorem uniform_graph_likelihood {n : ℕ} (x : Fin n → ℝ) {l : ℝ}
    (hl : l=1 ∨ l=2) (p : ℝ × ℝ) (hs : 0 < p.2) (u : Fin n → ℝ)
    (hu : (p.1,u) ∈ heldScaleGraph x l p.2) :
    graphLikelihood l p.2 (p.1,u) = Uniform.likelihood x (endpoints l p) := by
  have hL : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  have hsup : endpoints l p ∈ Uniform.support x := by
    intro i
    have h := (hu i).2
    rw [UnivariateML.AE1TukeyLambda.uniform_quantile _ hl] at h
    change p.1+p.2*((2*u i-1)/l)=x i at h
    have hi := (hu i).1
    change p.1-p.2/l ≤ x i ∧ x i ≤ p.1+p.2/l
    constructor
    · have he := mul_nonneg hs.le hi.1
      have hh := (div_le_div_iff_of_pos_right hL).mpr (show -p.2 ≤ p.2*(2*u i-1) by nlinarith)
      rw [neg_div] at hh
      rw [← mul_div_assoc] at h
      linarith
    · have he := mul_nonneg hs.le (sub_nonneg.mpr hi.2)
      have hh := (div_le_div_iff_of_pos_right hL).mpr (show p.2*(2*u i-1) ≤ p.2 by nlinarith)
      rw [← mul_div_assoc] at h
      linarith
  unfold graphLikelihood Uniform.likelihood likelihoodOn Uniform.logLik
  rw [ite_eq_left hsup]
  simp only [UnivariateML.AE1TukeyLambda.uniform_weight _ hl,Finset.prod_const,
    Finset.card_univ,Fintype.card_fin]
  have he : (endpoints l p).2-(endpoints l p).1 = 2*p.2/l := by simp [endpoints]; ring
  rw [he,show -(n:ℝ)*log (2*p.2/l) = -((n:ℝ)*log (2*p.2/l)) by ring,
    exp_neg,← Real.log_rpow (by positivity : 0 < 2*p.2/l),Real.exp_log (by positivity)]
  rw [Real.rpow_natCast,← inv_pow]
  congr 1
  field_simp

/-- For each nonconstant sample the unique held-shape location-scale fit
is the transformed tight interval; this uses the actual quantile graph. -/
theorem free_location_scale_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l : ℝ} (hl : l=1 ∨ l=2) (hspan : sampleMin hn x < sampleMax hn x)
    (p : ℝ × ℝ) (hp : 0 < p.2) (u : Fin n → ℝ)
    (hu : (p.1,u) ∈ heldScaleGraph x l p.2) :
    (∀ q : ℝ × ℝ, 0 < q.2 → ∀ v : Fin n → ℝ,
        (q.1,v) ∈ heldScaleGraph x l q.2 →
        graphLikelihood l q.2 (q.1,v) ≤ graphLikelihood l p.2 (p.1,u)) ↔
      p = physical l (sampleMin hn x,sampleMax hn x) := by
  have hL : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  let e := (sampleMin hn x,sampleMax hn x)
  let q := physical l e
  have hq : 0 < q.2 := by change 0 < l*(sampleMax hn x-sampleMin hn x)/2; positivity
  have hgraph : ∃ v, (q.1,v) ∈ heldScaleGraph x l q.2 := by
    apply ExistsUnique.exists
    apply (held_positive_shape_scale_location_graph x hL hq q.1).mpr
    intro i
    apply abs_le.mpr
    have h1 := (min_spec hn x).1 i
    have h2 := (max_spec hn x).1 i
    change -(l*(sampleMax hn x-sampleMin hn x)/2/l) ≤
      x i-(sampleMin hn x+sampleMax hn x)/2 ∧
      x i-(sampleMin hn x+sampleMax hn x)/2 ≤ l*(sampleMax hn x-sampleMin hn x)/2/l
    have he : l*(sampleMax hn x-sampleMin hn x)/2/l =
      (sampleMax hn x-sampleMin hn x)/2 := by field_simp
    rw [he]
    constructor <;> linarith
  obtain ⟨v,hv⟩ := hgraph
  have hs : e ∈ Uniform.support x := fun i ↦ ⟨(min_spec hn x).1 i,(max_spec hn x).1 i⟩
  obtain ⟨hfit,⟨w,hw,hunique⟩⟩ := Uniform.mle hn (lower := none) (upper := none)
    hspan hs
  have hpe : endpoints l p ∈ Uniform.domain none none := by
    refine ⟨?_,rfl,rfl⟩
    change p.1-p.2/l < p.1+p.2/l
    have := div_pos hp hL
    linarith
  constructor
  · intro hm
    have hc := hm q hq v hv
    rw [uniform_graph_likelihood x hl q hq v hv,
      uniform_graph_likelihood x hl p hp u hu,endpoints_physical hL.ne'] at hc
    have hmax : IsMaxOn (Uniform.likelihood x) (Uniform.domain none none) (endpoints l p) :=
      fun z hz ↦ (hfit.2 hz).trans hc
    have he := (hunique _ ⟨hpe,hmax⟩).trans (hunique _ hfit).symm
    change endpoints l p = e at he
    rw [← physical_endpoints hL.ne' p,he]
  · intro he
    intro z hz t ht
    rw [uniform_graph_likelihood x hl z hz t ht,
      uniform_graph_likelihood x hl p hp u hu,he,endpoints_physical hL.ne']
    apply hfit.2
    refine ⟨?_,rfl,rfl⟩
    change z.1-z.2/l < z.1+z.2/l
    have := div_pos hz hL
    linarith

/-- With location held, the exact fitted radius is the maximal absolute
residual. The graph comparison uses only feasible positive scales. -/
theorem held_location_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l : ℝ} (hl : l=1 ∨ l=2) (m s : ℝ) (hs : 0 < s)
    (hres : 0 < max (m-sampleMin hn x) (sampleMax hn x-m))
    (u : Fin n → ℝ) (hu : (m,u) ∈ heldScaleGraph x l s) :
    (∀ t > 0, ∀ v : Fin n → ℝ, (m,v) ∈ heldScaleGraph x l t →
      graphLikelihood l t (m,v) ≤ graphLikelihood l s (m,u)) ↔
    s = l*max (m-sampleMin hn x) (sampleMax hn x-m) := by
  have hL : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  let R := max (m-sampleMin hn x) (sampleMax hn x-m)
  let T := l*R
  have hT : 0 < T := mul_pos hL hres
  have hfeas {t : ℝ} (ht : 0 < t) (v : Fin n → ℝ) (hv : (m,v) ∈ heldScaleGraph x l t) :
      T ≤ t := by
    have hh := (UnivariateML.AE1TukeyLambda.held_uniform_shape_scale_locations x hl ht m)
    have ha : ∀ j, m ∈ Icc (x j-t/l) (x j+t/l) := by
      apply hh.mp
      refine ⟨v,hv,?_⟩
      intro z hz
      simp [graphLikelihood,UnivariateML.AE1TukeyLambda.uniform_weight _ hl]
    obtain ⟨i,hi⟩ := (min_spec hn x).2
    obtain ⟨j,hj⟩ := (max_spec hn x).2
    have h1 := (ha i).2
    have h2 := (ha j).1
    rw [hi] at h1
    rw [hj] at h2
    have hr : R ≤ t/l := max_le (by linarith) (by linarith)
    simpa [T,mul_comm] using (le_div_iff₀ hL).mp hr
  have hv : ∃ v, (m,v) ∈ heldScaleGraph x l T := by
    apply ExistsUnique.exists
    apply (held_positive_shape_scale_location_graph x hL hT m).mpr
    intro j
    have he : T/l=R := by dsimp [T]; field_simp
    rw [he]
    exact abs_le.mpr ⟨by linarith [(min_spec hn x).1 j,le_max_left (m-sampleMin hn x) (sampleMax hn x-m)],
      by linarith [(max_spec hn x).1 j,le_max_right (m-sampleMin hn x) (sampleMax hn x-m)]⟩
  obtain ⟨v,hv⟩ := hv
  have hlik (t : ℝ) (z : Fin n → ℝ) :
      graphLikelihood l t (m,z) = (l/2/t)^n := by
    simp [graphLikelihood,UnivariateML.AE1TukeyLambda.uniform_weight _ hl,div_pow]
  have hstrict {a b : ℝ} (ha : 0 < a) (hab : a < b) :
      (l/2/b)^n < (l/2/a)^n :=
    pow_lt_pow_left₀ (div_lt_div_of_pos_left (by positivity) ha hab)
      (div_nonneg (div_nonneg hL.le (by norm_num)) (ha.trans hab).le) hn.ne'
  constructor
  · intro hm
    have hle := hfeas hs u hu
    have hc := hm T hT v hv
    rw [hlik,hlik] at hc
    exact le_antisymm (not_lt.mp fun h ↦ (hstrict hT h).not_ge hc) hle
  · intro he t ht z hz
    have h := hfeas ht z hz
    rw [hlik,hlik,he]
    rcases h.eq_or_lt with he' | h'
    · simp [← he',T,R]
    · exact (hstrict hT h').le

open Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The two-coordinate physical limit is the linear image of independent
exponential endpoint errors. -/
theorem free_location_scale_limit {l m s : ℝ} (hl : 0 < l) (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*(s/l) by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((physical l (sampleMin sample n ω,sampleMax sample n ω)).1-m),
       (n:ℝ)*(s-(physical l (sampleMin sample n ω,sampleMax sample n ω)).2)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/(2*(s/l)))).prod (expMeasure (1/(2*(s/l))))).map
        (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2))) := by
  let : IsProbabilityMeasure (expMeasure (1/(2*(s/l)))) :=
    isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  have h := TukeyUniformSingular.held_scale_interval_limit (div_pos hs hl) sample
  let f : ℝ×ℝ → ℝ×ℝ := fun z ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2)
  have hf : Continuous f := by unfold f; fun_prop
  have hh := h.continuous_comp hf
  have hc : ∀ n : ℕ, (f ∘ fun ω ↦
      ((n:ℝ)*(sampleMin sample n ω+s/l-m), (n:ℝ)*(m-(sampleMax sample n ω-s/l)))) =ᵐ[P]
      (fun ω ↦ ((n:ℝ)*((physical l (sampleMin sample n ω,sampleMax sample n ω)).1-m),
        (n:ℝ)*(s-(physical l (sampleMin sample n ω,sampleMax sample n ω)).2))) := by
    intro n
    exact ae_of_all _ fun ω ↦ by
      apply Prod.ext
      · simp [f,physical]; ring
      · simp [f,physical]; field_simp; ring
  have hg := hh.congr hc (ae_of_all _ fun _ ↦ rfl)
  refine ⟨hg.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id,Function.comp_id] using hg.tendsto

/-- For held location the endpoint errors choose the nearer of the two
extreme spacings; its law is the minimum of two independent exponentials. -/
theorem held_location_scale_limit {l m s : ℝ} (hl : 0 < l) (hs : 0 < s)
    (sample : IIDSample P (uniformLaw (m-s/l) (m+s/l))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*(s/l) by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      (n:ℝ)*(s-l*max (m-sampleMin sample n ω) (sampleMax sample n ω-m)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/(2*(s/l)))).prod (expMeasure (1/(2*(s/l))))).map
        (fun z : ℝ×ℝ ↦ l*min z.1 z.2)) := by
  let : IsProbabilityMeasure (expMeasure (1/(2*(s/l)))) :=
    isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  have h := TukeyUniformSingular.held_scale_interval_limit (div_pos hs hl) sample
  let f : ℝ×ℝ → ℝ := fun z ↦ l*min z.1 z.2
  have hf : Continuous f := by unfold f; fun_prop
  have hh := h.continuous_comp hf
  have hc : ∀ n : ℕ, (f ∘ fun ω ↦
      ((n:ℝ)*(sampleMin sample n ω+s/l-m), (n:ℝ)*(m-(sampleMax sample n ω-s/l)))) =ᵐ[P]
      (fun ω ↦ (n:ℝ)*(s-l*max (m-sampleMin sample n ω) (sampleMax sample n ω-m))) := by
    intro n
    apply ae_of_all
    intro ω
    change l*min ((n:ℝ)*(sampleMin sample n ω+s/l-m))
      ((n:ℝ)*(m-(sampleMax sample n ω-s/l))) =
      (n:ℝ)*(s-l*max (m-sampleMin sample n ω) (sampleMax sample n ω-m))
    rw [← mul_min_of_nonneg _ _ (Nat.cast_nonneg n)]
    rcases le_total (m-sampleMin sample n ω) (sampleMax sample n ω-m) with hle | hle
    · rw [max_eq_right hle,min_eq_right (by linarith)]
      field_simp <;> ring
    · rw [max_eq_left hle,min_eq_left (by linarith)]
      field_simp <;> ring
  have hg := hh.congr hc (ae_of_all _ fun _ ↦ rfl)
  refine ⟨hg.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id,Function.comp_id] using hg.tendsto

end Asymptotics.TukeyHeldUniformLimits
end
