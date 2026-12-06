module
public import Asymptotics.Families.Twopiece2HeldUniformSharp
public import Asymptotics.Families.Twopiece2HeldUniformDepth

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2HeldUniformLimit
open Threshold Twopiece2HeldUniformDepth Twopiece2HeldUniformPeel

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ : ℝ}

def fitEvent (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) (w : Ω) : Prop :=
  1≤m.estimate n w ∧ ∀ z≥(1:ℝ),
    UnivariateML.Ged.logLik z (fun i : Fin n ↦ s.obs i w) (μ,σ)≤
      UnivariateML.Ged.logLik (m.estimate n w) (fun i : Fin n ↦ s.obs i w) (μ,σ)

/-- A deterministic conversion of multiplicative profile accuracy
to absolute accuracy in the reported inverse shape. -/
theorem error_bound {n u v ε R δ : ℝ} (hn : 1<n) (hu : 0<u) (hv : 0<v)
    (hε : 0<ε) (hε2 : ε≤1/2) (hR : n*u≤R) (hδ : 0<δ) (he : 2*R*ε≤δ/2)
    (hl : (1-ε)*log n<v*u) (hh : v*u<(1+ε)*log n) :
    |n*log n/v-n*u|<δ := by
  let Z := n*log n/v
  have hn0 : 0<n := by linarith
  have hZ : 0<Z := by dsimp [Z]; positivity [log_pos hn]
  have hL : (1-ε)*Z<n*u := by
    have h := mul_lt_mul_of_pos_left hl (div_pos hn0 hv)
    convert h using 1 <;> (try dsimp [Z]) <;> field_simp [hv.ne'] <;> ring
  have hU : n*u<(1+ε)*Z := by
    have h := mul_lt_mul_of_pos_left hh (div_pos hn0 hv)
    convert h using 1 <;> (try dsimp [Z]) <;> field_simp [hv.ne'] <;> ring
  have hZ' : Z≤2*R := by
    have h := mul_le_mul_of_nonneg_right hε2 hZ.le
    linarith
  have hb : ε*Z≤δ/2 := (mul_le_mul_of_nonneg_left hZ' hε.le).trans (by linarith only [he])
  change |Z-n*u|<δ
  exact abs_lt.mpr ⟨by linarith,by linarith⟩

/-- The scaled inverse shape of every measurable asymptotically
maximizing held-mean/SD fit differs from the actual extreme log-depth
by o_P(1). No hypothesis of localization or argmax uniqueness is used. -/
theorem inverse_shape_error (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (n:ℝ)*log n/(m.estimate n w)-(n:ℝ)*depth s n w)
      atTop (fun _ ↦ 0) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  rw [tendstoInMeasure_iff_dist]
  intro δ hδ
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/5
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  obtain ⟨r0,hr0,R,hR,M,hM,htight⟩ := tight_bounds hρ s e he het
  have hRp : 0<R := hr0.trans_le hR
  let ε := min (1/2) (δ/(4*R))
  have hε : 0<ε := lt_min (by norm_num) (div_pos hδ (by positivity))
  have hε2 : ε≤1/2 := min_le_left _ _
  have hε1 : ε<1 := hε2.trans_lt (by norm_num)
  have heps : 2*R*ε≤δ/2 := by
    have h := mul_le_mul_of_nonneg_left (min_le_right (1/2) (δ/(4*R))) (show 0≤2*R by positivity)
    refine h.trans_eq ?_
    field_simp [hRp.ne'] <;> norm_num
  have hsharp := Twopiece2HeldUniformSharp.sharp_profile hr0 hR hM hε hε1 hσ μ
  let B (n : ℕ) := {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/1 ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ s.obs i w) (μ,σ)+
      (n:ℝ)*log (2*(sqrt 3*σ))}
  have hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) :=
    Twopiece2HeldUniformRate.competitive_reciprocal_shape hσ s one_pos
  filter_upwards [eventually_gt_atTop (1:ℕ),hsharp,hfit.eventually (Iio_mem_nhds he),
    hB.eventually (Iio_mem_nhds he)] with n hn hnsharp hnfit hnB
  have hn0 : 0<n := zero_lt_one.trans hn
  have hn' : 1<(n:ℝ) := by exact_mod_cast hn
  obtain ⟨hlow,hhigh,hpow⟩ := htight n hn0
  let L : Set Ω := {w | (n:ℝ)*depth s n w<r0}
  let H : Set Ω := {w | R<(n:ℝ)*depth s n w}
  let S : Set Ω := {w | M<powerSum s n (n:ℝ) w}
  let F : Set Ω := {w | ¬fitEvent s m n w}
  let U := (((F∪B n)∪L)∪H)∪S
  have hsub : ∀ᵐ w ∂P, w∈{w | δ≤dist ((n:ℝ)*log n/(m.estimate n w)-(n:ℝ)*depth s n w) 0} → w∈U := by
    filter_upwards [depth_properties hρ s hn0,GedUniformHeldMoments.finite_witness_ae hσ s hn0] with w hd hw
    intro hbad
    by_contra! hnot
    have hnF : w∉F := fun h ↦ hnot (Or.inl (Or.inl (Or.inl (Or.inl h))))
    have hnB' : w∉B n := fun h ↦ hnot (Or.inl (Or.inl (Or.inl (Or.inr h))))
    have hnL : w∉L := fun h ↦ hnot (Or.inl (Or.inl (Or.inr h)))
    have hnH : w∉H := fun h ↦ hnot (Or.inl (Or.inr h))
    have hnS : w∉S := fun h ↦ hnot (Or.inr h)
    have hfitw : fitEvent s m n w := not_not.mp hnF
    let v := m.estimate n w
    have hv : (n:ℝ)≤v := by
      by_contra! hlt
      obtain ⟨z,hz,hzw⟩ := hw
      have hcomp := hfitw.2 z hz
      exact hnB' ⟨v,hfitw.1,by simpa using hlt.le,by linarith⟩
    have hl : r0≤(n:ℝ)*depth s n w := le_of_not_gt hnL
    have hH' : (n:ℝ)*depth s n w≤R := le_of_not_gt hnH
    have hpow' : (∑ i : Fin n,(|s.obs i w-μ|/ρ)^(n:ℝ))≤M := by
      have hh : powerSum s n (n:ℝ) w≤M := le_of_not_gt hnS
      rw [powerSum] at hh
      exact (Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (|s.obs i w-μ|/ρ)^(n:ℝ)) n).trans_le hh
    obtain ⟨ha,hb⟩ := hnsharp (fun i : Fin n ↦ s.obs i w) (depth s n w) v
      hl hH' hd.2.1 hd.2.2 hpow' hv hfitw.2
    have he := error_bound hn' hd.1 (by linarith [hv]) hε hε2 hH' hδ heps ha hb
    change δ≤dist ((n:ℝ)*log n/v-(n:ℝ)*depth s n w) 0 at hbad
    rw [Real.dist_eq,sub_zero] at hbad
    exact (not_lt_of_ge hbad) he
  have hU : P U<η := by
    have h0 : P (F∪B n)<e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add hnfit hnB)
    have h1 : P ((F∪B n)∪L)<e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h0 hlow)
    have h2 : P (((F∪B n)∪L)∪H)<e+e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h1 hhigh)
    have h3 : P U<e+e+e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h2 hpow)
    have heq : e+e+e+e+e=min η 1 := by
      rw [← two_mul,← add_one_mul,← add_one_mul,← add_one_mul,
        show (2:ℝ≥0∞)+1+1+1=5 by norm_num]
      exact ENNReal.mul_div_cancel (by norm_num) (by norm_num)
    exact h3.trans_le (heq ▸ min_le_left _ _)
  exact (measure_mono_ae hsub).trans_lt hU

/-- GED at the uniform face with mean and SD held: the actual maximum
likelihood shape grows at order n log n. Its scaled inverse shape
converges to a unit-rate exponential, not the soft-edge 1/n experiment. -/
theorem mle_limit (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*log n/(m.estimate n w))
      atTop id (fun _ ↦ P) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ id
    (depth_limit (show 0<sqrt 3*σ by positivity) s)
    (inverse_shape_error hσ s m hfit)
    (fun n ↦ (measurable_const.div (m.measurable_estimate n)).aemeasurable)

#print axioms mle_limit
end Asymptotics.Twopiece2HeldUniformLimit
