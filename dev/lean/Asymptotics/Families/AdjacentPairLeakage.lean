module

public import Asymptotics.Families.PairClosureInstances
public import Asymptotics.Lattice.FixedPair2
import all UnivariateML.Family.Discrete4DNorm
import all UnivariateML.Family.DiscreteWeibull
import all Asymptotics.Lattice.Leakage

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal

namespace Asymptotics.Lattice

variable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A] [Countable A]

omit [Countable A] in
/-- To realize the marginal Poisson experiment it suffices to have the
actual total pair mass; the conditional mixture is not assumed exact. -/
theorem pair_total_leakage_experiment (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure A).real {a}+(q : Measure A).real {b}=1-l) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          escapeMark ({a,b}:Set A) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  classical
  obtain ⟨ε,hε,hchart⟩ := hchart
  let l (n : ℕ) := min (ε/2) ((h:ℝ)/((n:ℝ)+1))
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨lt_min (by positivity) (div_pos (by exact_mod_cast hh) (by positivity)),?_⟩
    exact (min_le_left _ _).trans_lt (by linarith)
  choose q hq hm using fun n ↦ hchart (l n) (hl n)
  have ht : Tendsto (fun n : ℕ ↦ (h:ℝ)/((n:ℝ)+1)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R := ℝ)))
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
  refine ⟨q,hq,?_⟩
  intro Ω _ P _ s
  apply escapeCount_limit s (by simp : MeasurableSet ({a,b}:Set A)) h
  convert ht' using 1
  funext n
  change (n:ℝ)*(q n:Measure A).real (({a,b}:Set A)ᶜ) = _
  rw [probReal_compl_eq_one_sub (by simp),show ({a,b}:Set A)={a}∪{b} by ext x; simp [or_comm],
    measureReal_union (by simpa using hab) (measurableSet_singleton _),hm]
  ring

end Asymptotics.Lattice

namespace Asymptotics.DiscreteNormalAtoms
open UnivariateML.SkewLSGaussian

noncomputable def normalLaws : Set (ProbabilityMeasure ℤ) :=
  {q | ∃ θ, ∃ hθ : θ∈UnivariateML.Discrete3DNorm.workingDomain,
    q=⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩}

/-- Fix the latent Gaussian CDF at the common integer boundary. The
remaining two tails are jointly tuned to the desired small leakage. -/
theorem adjacent_pair_total_chart (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈normalLaws,
      (q:Measure ℤ).real {j}+(q:Measure ℤ).real {j+1}=1-l ∧
      |(q:Measure ℤ).real {j+1}-(p:ℝ)|≤l := by
  let F := Φ
  obtain ⟨lo,hlo⟩ := (cdf_atBot.eventually (Iio_mem_nhds (show 0<1-(p:ℝ) from sub_pos.mpr hp.2))).exists
  obtain ⟨hi,hhi⟩ := (cdf_atTop.eventually (Ioi_mem_nhds (show 1-(p:ℝ)<1 by linarith [hp.1]))).exists
  obtain ⟨t,ht⟩ := intermediate_value_univ lo hi cdf_continuous
    (show 1-(p:ℝ)∈Icc (F lo) (F hi) from ⟨hlo.le,hhi.le⟩)
  let f (B : ℝ) := F (t+B)-F (t-B)
  have hf : Continuous f := by
    unfold f F
    exact (cdf_continuous.comp (by fun_prop)).sub (cdf_continuous.comp (by fun_prop))
  have hlim : Tendsto f atTop (𝓝 1) := by
    have h1 := cdf_atTop.comp (tendsto_atTop_add_const_left atTop t tendsto_id)
    have h2 := cdf_atBot.comp (tendsto_atBot_add_const_left atTop t tendsto_neg_atTop_atBot)
    simpa [f,F,sub_eq_add_neg] using h1.sub h2
  have hlt : f 1<1 := by
    have h0 := cdf_pos (t-1)
    have h1 := cdf_lt_one (t+1)
    dsimp [f,F]
    linarith
  refine ⟨1-f 1,sub_pos.mpr hlt,?_⟩
  intro l hl
  obtain ⟨T,hT,hfT⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hlim.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  obtain ⟨B,hB,hfB⟩ := intermediate_value_Icc hT.le hf.continuousOn
    (show 1-l∈Icc (f 1) (f T) from ⟨by linarith [hl.2],hfT.le⟩)
  have hB0 : 0<B := zero_lt_one.trans_le hB.1
  let m := (j:ℝ)+1-t/B
  let θ := (m*B,B)
  let hθ : θ∈UnivariateML.Discrete3DNorm.workingDomain := ⟨mem_univ _,hB0⟩
  let q : ProbabilityMeasure ℤ := ⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩
  have ha : (q:Measure ℤ).real {j}=F t-F (t-B) := by
    change (DiscreteNormal.law (m*B,B)).real {j}=_
    rw [DiscreteNormal.law_cell_cdf hB0]
    unfold UnivariateML.Discrete4DNorm.cell
    dsimp [m,F]
    have he1 : ((j:ℝ)+1-((j:ℝ)+1-t/B))*B=t := by field_simp; ring
    have he2 : ((j:ℝ)-((j:ℝ)+1-t/B))*B=t-B := by field_simp; ring
    rw [he1,he2]
  have hb : (q:Measure ℤ).real {j+1}=F (t+B)-F t := by
    change (DiscreteNormal.law (m*B,B)).real {j+1}=_
    rw [DiscreteNormal.law_cell_cdf hB0]
    unfold UnivariateML.Discrete4DNorm.cell
    dsimp [m,F]
    push_cast
    have he1 : ((j:ℝ)+1+1-((j:ℝ)+1-t/B))*B=t+B := by field_simp; ring
    have he2 : ((j:ℝ)+1-((j:ℝ)+1-t/B))*B=t := by field_simp; ring
    rw [he1,he2]
  refine ⟨q,⟨θ,hθ,rfl⟩,?_,?_⟩
  · rw [ha,hb]
    dsimp [f] at hfB
    linarith
  · change F t=1-(p:ℝ) at ht
    rw [hb,ht]
    have hpos := (cdf_pos (t-B)).le
    have hle := (cdf_lt_one (t+B)).le
    dsimp [F] at *
    rw [abs_of_nonpos (by linarith)]
    linarith [hfB]

theorem adjacent_pair_poisson (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℤ, (∀ n, μ n∈normalLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℤ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({j,j+1}:Set ℤ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  apply Lattice.pair_total_leakage_experiment _ j (j+1) (by omega) h hh
  obtain ⟨ε,hε,hex⟩ := adjacent_pair_total_chart j p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨q,hq,hq0,_⟩ := hex l hl
  exact ⟨q,hq,hq0⟩

end Asymptotics.DiscreteNormalAtoms

namespace Asymptotics.DiscreteWeibullAtoms
open UnivariateML.DiscreteWeibull

noncomputable def weibullLaws : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ θ, ∃ hθ : θ∈domain, q=law θ hθ}

/-- The actual survival probability at the common cell boundary is
fixed, so moving off the two-cell face changes the upper-cell mass
by at most the total leakage. -/
theorem adjacent_pair_total_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈weibullLaws,
      (q:Measure ℕ).real {j}+(q:Measure ℕ).real {j+1}=1-l ∧
      |(q:Measure ℕ).real {j+1}-(p:ℝ)|≤l := by
  let θ := path (Real.log (-Real.log (p:ℝ))) (Real.log ((j+1:ℕ):ℝ))
  let f (β : ℝ) := mass j (θ β)+mass (j+1) (θ β)
  have hθ : Continuous θ := by unfold θ path; fun_prop
  have hc (k : ℕ) : Continuous (fun β ↦ mass k (θ β)) := by
    unfold mass
    exact ((DiscreteWeibull.survival_contDiff k).continuous.comp hθ).sub
      ((DiscreteWeibull.survival_contDiff (k+1)).continuous.comp hθ)
  have hf : Continuous f := (hc j).add (hc (j+1))
  have hlim : Tendsto f atTop (𝓝 1) := by
    have h := adjacent_path_mass (m:=j) hp.1 hp.2
    simpa [f,θ] using h.1.add h.2
  have hD (β : ℝ) (hβ : 0<β) : θ β∈domain := ⟨mem_univ _,hβ⟩
  have hlt : f 1<1 := by
    let μ := law (θ 1) (hD 1 one_pos)
    have hsum := measureReal_le_one (μ:=(μ:Measure ℕ))
      (s:=({j}:Set ℕ)∪{j+1}∪{j+2})
    rw [measureReal_union (by simp : Disjoint (({j}:Set ℕ)∪{j+1}) {j+2}) (measurableSet_singleton _),
      measureReal_union (by simp) (measurableSet_singleton _)] at hsum
    change (law (θ 1) (hD 1 one_pos):Measure ℕ).real {j}+
      (law (θ 1) (hD 1 one_pos):Measure ℕ).real {j+1}+
      (law (θ 1) (hD 1 one_pos):Measure ℕ).real {j+2}≤1 at hsum
    simp_rw [law_mass] at hsum
    dsimp [f]
    linarith [DiscreteWeibull.mass_pos_at (hD 1 one_pos) (j+2)]
  refine ⟨1-f 1, sub_pos.mpr hlt,?_⟩
  intro l hl
  obtain ⟨T,hT,hfT⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hlim.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  obtain ⟨β,hβ,hfβ⟩ := intermediate_value_Icc hT.le hf.continuousOn
    (show 1-l∈Icc (f 1) (f T) from ⟨by linarith [hl.2],hfT.le⟩)
  have hβ0 : 0<β := zero_lt_one.trans_le hβ.1
  have hh : survival (j+1) (θ β)=(p:ℝ) := by
    simp only [θ,path,survival,Nat.add_one_ne_zero,ite_false,endpoint]
    rw [sub_add_cancel,Real.exp_log (neg_pos.mpr (Real.log_neg hp.1 hp.2)),neg_neg,Real.exp_log hp.1]
  let q := law (θ β) (hD β hβ0)
  refine ⟨q,⟨θ β,hD β hβ0,rfl⟩,?_,?_⟩
  · change (law (θ β) (hD β hβ0):Measure ℕ).real {j}+
      (law (θ β) (hD β hβ0):Measure ℕ).real {j+1}=1-l
    rw [law_mass,law_mass]
    exact hfβ
  · change |(law (θ β) (hD β hβ0):Measure ℕ).real {j+1}-(p:ℝ)|≤l
    rw [law_mass,mass,hh]
    have hnon := (survival_pos (j+1+1) (θ β)).le
    have hle := survival_le_one j (θ β)
    dsimp [f] at hfβ
    simp only [mass] at hfβ
    rw [abs_of_nonpos (by linarith)]
    linarith

theorem adjacent_pair_poisson (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈weibullLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({j,j+1}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  apply Lattice.pair_total_leakage_experiment _ j (j+1) (by omega) h hh
  obtain ⟨ε,hε,hex⟩ := adjacent_pair_total_chart j p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨q,hq,hq0,_⟩ := hex l hl
  exact ⟨q,hq,hq0⟩

end Asymptotics.DiscreteWeibullAtoms

end
