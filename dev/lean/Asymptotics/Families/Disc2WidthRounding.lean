module

public import Asymptotics.Families.Disc2WidthPoisson
public import Asymptotics.Families.Disc2WidthArgmax
public import Asymptotics.Families.RateupGlobalWindows
import all Asymptotics.Families.Disc2WidthArgmax
import all Asymptotics.Families.TrGammaHeldLayerTight
import all Asymptotics.Families.TrGamma
import all Asymptotics.Families.RateupGlobalWindows
public import Asymptotics.Families.Disc2WidthGrid
import all Asymptotics.Families.Disc2WidthGrid
import all Asymptotics.Families.Disc2WidthPoisson
import all Asymptotics.Families.Disc2WidthPaths
import Mathlib.Tactic
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.Analysis.Normed.Group.Tannery
import all PaperLib.Probability.FunctionalLimit.PoissonLimit

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2WidthRounding
open Disc2WidthPoisson (pointPath)

theorem point_mono {z v : ℝ} (hz : 0<z) (hzv : z≤v) {w : ℝ} :
    Disc2WidthPaths.mark v w≤Disc2WidthPaths.mark z w := by
  by_cases hw : 0<w
  · rw [Disc2WidthPaths.mark,if_pos ⟨hz.trans_le hzv,hw⟩,
      Disc2WidthPaths.mark,if_pos ⟨hz,hw⟩]
    exact exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg hzv) hw.le)
  · simp [Disc2WidthPaths.mark,hw]

theorem mark_nonneg (z w : ℝ) : 0≤Disc2WidthPaths.mark z w := by
  unfold Disc2WidthPaths.mark
  split_ifs <;> positivity

/-- A uniform mark-location modulus, independent of the width, down to
width zero, as long as the mark itself is positive. -/
theorem pointPath_difference {R z v : ℝ} (hz : 0<z) (hzv : z≤v) :
    ‖pointPath R z-pointPath R v‖≤(v-z)/z := by
  rw [ContinuousMap.norm_le _ (div_nonneg (sub_nonneg.mpr hzv) hz.le)]
  intro w
  change |Disc2WidthPaths.mark z w-Disc2WidthPaths.mark v w|≤_
  rw [abs_of_nonneg (sub_nonneg.mpr (point_mono hz hzv))]
  by_cases hw : 0<(w:ℝ)
  · rw [Disc2WidthPaths.mark,if_pos ⟨hz,hw⟩,Disc2WidthPaths.mark,if_pos ⟨hz.trans_le hzv,hw⟩]
    have he : -v/(w:ℝ)= -z/(w:ℝ) + -(v-z)/(w:ℝ) := by ring
    rw [he,exp_add,← mul_one_sub]
    have hE : 1-exp (-(v-z)/(w:ℝ))≤(v-z)/(w:ℝ) := by
      have H := Real.add_one_le_exp (-(v-z)/(w:ℝ))
      rw [neg_div] at H
      rw [neg_div]
      linarith
    have hM : z/(w:ℝ)*exp (-z/(w:ℝ))≤1 := by
      have H := mul_exp_neg_le_exp_neg_one (z/(w:ℝ))
      rw [← neg_div] at H
      exact H.trans (exp_le_one_iff.mpr (by norm_num))
    calc
      _≤exp (-z/(w:ℝ))*((v-z)/(w:ℝ)) := mul_le_mul_of_nonneg_left hE (exp_pos _).le
      _=(v-z)/z*(z/(w:ℝ)*exp (-z/(w:ℝ))) := by field_simp <;> ring
      _≤(v-z)/z*1 := mul_le_mul_of_nonneg_left hM (div_nonneg (sub_nonneg.mpr hzv) hz.le)
      _=_ := mul_one _
  · simp [Disc2WidthPaths.mark,hw,div_nonneg (sub_nonneg.mpr hzv) hz.le]

noncomputable def rounded (R : ℝ) (k : ℕ) (z : ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  if 0<z ∧ z≤k then pointPath R ((Nat.ceil ((k:ℝ)*z):ℝ)/k) else 0

theorem rounded_measurable (R : ℝ) (k : ℕ) : Measurable (rounded R k) := by
  unfold rounded
  apply Measurable.ite (measurableSet_lt measurable_const measurable_id |>.inter (measurableSet_le measurable_id measurable_const))
  · exact (Disc2WidthPoisson.pointPath_measurable R).comp (by fun_prop)
  · exact measurable_const

theorem rounding_bounds {R z : ℝ} (hR : 0<R) (hz : 0<z) (k : ℕ) :
    ‖pointPath R z-rounded R k z‖≤exp (-z/R) := by
  by_cases h : z≤k
  · have hk : 0<(k:ℝ) := hz.trans_le h
    have hv : z≤(Nat.ceil ((k:ℝ)*z):ℝ)/k := by
      apply (le_div_iff₀ hk).mpr
      simpa [mul_comm] using Nat.le_ceil ((k:ℝ)*z)
    rw [rounded,if_pos ⟨hz,h⟩,ContinuousMap.norm_le _ (exp_pos _).le]
    intro w
    change |Disc2WidthPaths.mark z w-Disc2WidthPaths.mark ((Nat.ceil ((k:ℝ)*z):ℝ)/k) w|≤_
    rw [abs_of_nonneg (sub_nonneg.mpr (point_mono hz hv))]
    have H := sub_le_self (Disc2WidthPaths.mark z w) (mark_nonneg ((Nat.ceil ((k:ℝ)*z):ℝ)/k) w)
    exact H.trans ((le_abs_self _).trans ((ContinuousMap.norm_coe_le_norm (pointPath R z) w).trans (Disc2WidthPoisson.pointPath_norm hR hz)))
  · rw [rounded,if_neg (by simp [h]),sub_zero]
    exact Disc2WidthPoisson.pointPath_norm hR hz

theorem rounding_tendsto (R : ℝ) {z : ℝ} (hz : 0<z) :
    Tendsto (fun k : ℕ ↦ rounded R k z) atTop (𝓝 (pointPath R z)) := by
  rw [tendsto_iff_norm_sub_tendsto_zero]
  have H : Tendsto (fun k : ℕ ↦ 1/((k:ℝ)*z)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_natCast_atTop_atTop.atTop_mul_const hz)
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ H
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop z),
    eventually_gt_atTop (0:ℕ)] with k hk hk0
  have hkR : 0<(k:ℝ) := by exact_mod_cast hk0
  have hv : z≤(Nat.ceil ((k:ℝ)*z):ℝ)/k := by
    apply (le_div_iff₀ hkR).mpr
    simpa [mul_comm] using Nat.le_ceil ((k:ℝ)*z)
  have hv' : (Nat.ceil ((k:ℝ)*z):ℝ)/k-z≤1/k := by
    apply (le_div_iff₀ hkR).mpr
    have H := Nat.ceil_lt_add_one (mul_nonneg hkR.le hz.le)
    have H' : ((Nat.ceil ((k:ℝ)*z):ℝ)/k-z)*k=(Nat.ceil ((k:ℝ)*z):ℝ)-z*k := by field_simp
    rw [H']
    linarith [show (k:ℝ)*z=z*k by ring]
  rw [rounded,if_pos ⟨hz,hk⟩,norm_sub_rev]
  refine (pointPath_difference hz hv).trans ?_
  calc
    _≤(1/(k:ℝ))/z := div_le_div_of_nonneg_right hv' hz.le
    _=_ := by ring


noncomputable def grid (a : ℝ) (k : ℕ) (j : Fin (k*k+1)) : ℝ≥0 :=
  (a*(j.val:ℝ)/k).toNNReal

theorem grid_monotone {a : ℝ} (ha : 0<a) (k : ℕ) :
    Monotone (grid a k) := by
  intro i j h
  apply Real.toNNReal_mono
  exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left (by exact_mod_cast h) ha.le)
    (Nat.cast_nonneg _)

theorem grid_cast {a : ℝ} (ha : 0<a) (k : ℕ) (j : Fin (k*k+1)) :
    (grid a k j:ℝ)=a*(j.val:ℝ)/k := by
  unfold grid
  exact Real.coe_toNNReal _ (by positivity)

noncomputable def gridPath (R : ℝ) (k : ℕ) (x : Fin (k*k)→ℕ) :=
  ∑ j, (x j) • pointPath R (((j.val:ℝ)+1)/k)

/-- Rounding to the right grid endpoint is exactly the finite interval
indicator representation; there is no endpoint ambiguity. -/
theorem rounded_eq_sum {R z : ℝ} {k : ℕ} (hk : 0<k) :
    rounded R k z = ∑ j : Fin (k*k),
      if z∈Ioc ((j.val:ℝ)/k) (((j.val:ℝ)+1)/k) then pointPath R (((j.val:ℝ)+1)/k) else 0 := by
  classical
  have hkR : 0<(k:ℝ) := by exact_mod_cast hk
  have hiff (j : Fin (k*k)) :
      z∈Ioc ((j.val:ℝ)/k) (((j.val:ℝ)+1)/k) ↔ Nat.ceil ((k:ℝ)*z)=j.val+1 := by
    rw [Nat.ceil_eq_iff (by omega : j.val+1≠0)]
    simp only [Nat.add_sub_cancel, Nat.cast_add,Nat.cast_one,mem_Ioc]
    rw [div_lt_iff₀ hkR,le_div_iff₀ hkR]
    simp [mul_comm]
  by_cases hz : 0<z ∧ z≤k
  · let v := Nat.ceil ((k:ℝ)*z)
    have hv : 0<v := Nat.ceil_pos.mpr (mul_pos hkR hz.1)
    have hvK : v≤k*k := by
      apply Nat.ceil_le.mpr
      push_cast
      exact mul_le_mul_of_nonneg_left hz.2 hkR.le
    let j : Fin (k*k) := ⟨v-1,by omega⟩
    have hj : j.val+1=v := by change v-1+1=v; exact Nat.sub_add_cancel hv
    have he : z∈Ioc ((j.val:ℝ)/k) (((j.val:ℝ)+1)/k) := (hiff j).mpr hj.symm
    rw [rounded,if_pos hz,Finset.sum_eq_single j]
    · rw [if_pos he]
      congr 2
      exact_mod_cast hj.symm
    · intro i _ hi
      apply if_neg
      intro h
      have H := (hiff i).mp h
      apply hi
      apply Fin.ext
      omega
    · simp
  · rw [rounded,if_neg hz]
    symm
    apply Finset.sum_eq_zero
    intro j _
    apply if_neg
    intro hj
    apply hz
    have H := j.isLt
    have hJ : (j.val:ℝ)+1≤(k:ℝ)*k := by exact_mod_cast (show j.val+1≤k*k by omega)
    exact ⟨lt_of_le_of_lt (by positivity) hj.1,hj.2.trans ((div_le_iff₀ hkR).mpr (by simpa [mul_comm] using hJ))⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Actual rounded sample paths are finite linear maps of the grid
counts, so their weak limit follows from the prior Poisson count limit. -/
theorem sample_grid_eq {a R : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {k n : ℕ} (hk : 0<k) (hn : 0<n) (ω : Ω) :
    (∑ i∈Finset.range n,rounded R k ((n:ℝ)*s.obs i ω)) =
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω) := by
  classical
  have hkR : 0<(k:ℝ) := by exact_mod_cast hk
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  simp_rw [rounded_eq_sum hk]
  rw [Finset.sum_comm]
  unfold gridPath
  apply Finset.sum_congr rfl
  intro j _
  have he (i : ℕ) :
      (n:ℝ)*s.obs i ω∈Ioc ((j.val:ℝ)/k) (((j.val:ℝ)+1)/k) ↔
        s.obs i ω∈Ioc ((grid a k j.castSucc:ℝ)/(a*n)) ((grid a k j.succ:ℝ)/(a*n)) := by
    rw [grid_cast ha,grid_cast ha]
    simp only [Fin.val_castSucc,Fin.val_succ,Nat.cast_succ,mem_Ioc]
    have h1 : a*(j.val:ℝ)/k/(a*n)=(j.val:ℝ)/k/n := by field_simp
    have h2 : a*((j.val:ℝ)+1)/k/(a*n)=((j.val:ℝ)+1)/k/n := by field_simp
    rw [h1,h2,div_lt_iff₀ hnR,le_div_iff₀ hnR]
    simp [mul_comm]
  simp_rw [he]
  unfold Disc2WidthGrid.sampleCounts
  rw [← Finset.sum_filter]
  simp


theorem arrival_positive {a : ℝ} (ha : 0<a) (j : ℕ) (ω : ℕ→ℝ) :
    0<Disc2WidthPoisson.arrival a j ω := by
  unfold Disc2WidthPoisson.arrival
  apply div_pos _ ha
  rw [TauCeti.Probability.arrival_succ,NNReal.coe_add]
  exact add_pos_of_nonneg_of_pos (NNReal.coe_nonneg _) (by exact_mod_cast stdPoissonInterarrival_pos j ω)

theorem arrival_le_grid_iff {a : ℝ} (ha : 0<a) {k : ℕ} (hk : 0<k)
    (ω : ℕ→ℝ) (hω : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n ω) atTop atTop)
    (j : Fin (k*k+1)) (i : ℕ) :
    Disc2WidthPoisson.arrival a i ω≤(j.val:ℝ)/k ↔ i<stdPoissonProcess (grid a k j) ω := by
  unfold Disc2WidthPoisson.arrival
  rw [div_le_iff₀ ha,show (j.val:ℝ)/k*a=(grid a k j:ℝ) by rw [grid_cast ha]; ring,
    NNReal.coe_le_coe]
  rw [stdPoissonProcess_def,← TauCeti.Probability.le_renewalCountNat_iff hω]
  omega

/-- The finite-grid Poisson path is the series of rounded canonical
arrivals. This identifies the same Poisson process as the count limit. -/
theorem poisson_grid_eq {a R : ℝ} (ha : 0<a) {k : ℕ} (hk : 0<k)
    (ω : ℕ→ℝ) (hω : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n ω) atTop atTop) :
    (∑' i : ℕ,rounded R k (Disc2WidthPoisson.arrival a i ω)) =
      gridPath R k (Disc2WidthGrid.poissonCounts (grid a k) ω) := by
  classical
  let L := stdPoissonProcess (grid a k (Fin.last (k*k))) ω
  have hL (i : ℕ) : Disc2WidthPoisson.arrival a i ω≤k ↔ i<L := by
    have H := arrival_le_grid_iff ha hk ω hω (Fin.last (k*k)) i
    have hE : ((Fin.last (k*k)).val:ℝ)/(k:ℝ)=k := by
      simp only [Fin.val_last,Nat.cast_mul]
      field_simp [show (k:ℝ)≠0 by exact_mod_cast hk.ne']
    simpa [L,hE] using H
  rw [tsum_eq_sum (s:=Finset.range L) (fun i hi ↦ by
    unfold rounded
    rw [if_neg (fun h ↦ hi (Finset.mem_range.mpr ((hL i).mp h.2)))])]
  simp_rw [rounded_eq_sum hk]
  rw [Finset.sum_comm]
  unfold gridPath Disc2WidthGrid.poissonCounts
  apply Finset.sum_congr rfl
  intro j _
  let l := stdPoissonProcess (grid a k j.castSucc) ω
  let u := stdPoissonProcess (grid a k j.succ) ω
  have huL : u≤L := monotone_stdPoissonProcess ω (grid_monotone ha k (Fin.le_last _))
  have hiff (i : ℕ) :
      Disc2WidthPoisson.arrival a i ω∈Ioc ((j.val:ℝ)/k) (((j.val:ℝ)+1)/k) ↔ i∈Finset.Ico l u := by
    have H₁ := arrival_le_grid_iff ha hk ω hω j.castSucc i
    have H₂ := arrival_le_grid_iff ha hk ω hω j.succ i
    simp only [Fin.val_castSucc,Fin.val_succ,Nat.cast_succ] at H₁ H₂
    rw [mem_Ioc,← not_le,H₁,H₂,Finset.mem_Ico]
    simp [l,u,not_lt]
  simp_rw [hiff]
  rw [← Finset.sum_filter]
  have he : (Finset.range L).filter (fun i ↦ i∈Finset.Ico l u)=Finset.Ico l u := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_range,Finset.mem_Ico]
    omega
  rw [he,Finset.sum_const,Nat.card_Ico]

theorem canonical_grid_tendsto {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace, Tendsto (fun k : ℕ ↦ gridPath R k
      (Disc2WidthGrid.poissonCounts (grid a k) ω)) atTop (𝓝 (Disc2WidthPoisson.canonicalPath a R ω)) := by
  filter_upwards [Disc2WidthPoisson.arrival_growth ha,
    TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r:=(1:ℝ≥0)) iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival] with ω hg hω
  have hs : Summable (fun j : ℕ ↦ 2*exp (-Disc2WidthPoisson.arrival a j ω/R)) :=
    (Disc2WidthPoisson.exponential_summable hR (show 0<1/(2*a) by positivity) _
      (by simpa [div_eq_mul_inv,mul_comm] using hg)).mul_left 2
  have H : Tendsto (fun k : ℕ ↦ ∑' j,rounded R k (Disc2WidthPoisson.arrival a j ω))
      atTop (𝓝 (Disc2WidthPoisson.canonicalPath a R ω)) := by
    unfold Disc2WidthPoisson.canonicalPath
    apply tendsto_tsum_of_dominated_convergence hs
    · intro j
      exact rounding_tendsto R (arrival_positive ha j ω)
    · apply Eventually.of_forall
      intro k j
      let z := Disc2WidthPoisson.arrival a j ω
      have hz := arrival_positive ha j ω
      calc
        ‖rounded R k z‖=‖pointPath R z-(pointPath R z-rounded R k z)‖ := by rw [sub_sub_cancel]
        _≤‖pointPath R z‖+‖pointPath R z-rounded R k z‖ := norm_sub_le _ _
        _≤2*exp (-z/R) := by linarith [Disc2WidthPoisson.pointPath_norm hR hz,rounding_bounds hR hz k]
  refine H.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with k hk
  exact poisson_grid_eq ha hk ω hω


noncomputable def errorKernel (R : ℝ) (k : ℕ) (z : ℝ) :=
  ‖pointPath R z-rounded R k z‖

theorem errorKernel_nonneg (R : ℝ) (k : ℕ) (z : ℝ) : 0≤errorKernel R k z := norm_nonneg _

theorem errorKernel_measurable (R : ℝ) (k : ℕ) : Measurable (errorKernel R k) :=
  ((Disc2WidthPoisson.pointPath_measurable R).sub (rounded_measurable R k)).norm

theorem errorKernel_zero {R z : ℝ} (hz : z≤0) (k : ℕ) : errorKernel R k z=0 := by
  unfold errorKernel rounded
  rw [if_neg (by simp [not_lt.mpr hz])]
  have he : pointPath R z=0 := by
    ext w
    change Disc2WidthPaths.mark z w=0
    simp [Disc2WidthPaths.mark,not_lt.mpr hz]
  simp [he]

theorem errorKernel_bound {R z : ℝ} (hR : 0<R) (k : ℕ) :
    errorKernel R k z≤(Ici (0:ℝ)).indicator (fun x ↦ exp (-x/R)) z := by
  by_cases hz : 0<z
  · rw [indicator_of_mem hz.le]
    exact rounding_bounds hR hz k
  · rw [errorKernel_zero (le_of_not_gt hz)]
    exact indicator_nonneg (fun _ _ ↦ (exp_pos _).le) _

theorem envelope_integrable {R : ℝ} (hR : 0<R) :
    Integrable ((Ici (0:ℝ)).indicator (fun z ↦ exp (-z/R))) := by
  rw [integrable_indicator_iff measurableSet_Ici,integrableOn_Ici_iff_integrableOn_Ioi]
  convert integrableOn_exp_mul_Ioi (a:=-R⁻¹) (neg_lt_zero.mpr (inv_pos.mpr hR)) 0 using 1
  ext z
  congr 1
  ring

theorem error_integrable {R : ℝ} (hR : 0<R) (k : ℕ) :
    Integrable (errorKernel R k) :=
  (envelope_integrable hR).mono' (errorKernel_measurable R k).aestronglyMeasurable
    (ae_of_all _ (fun z ↦ by simpa [Real.norm_of_nonneg (errorKernel_nonneg R k z)] using errorKernel_bound hR (z:=z) k))

theorem error_integral_tendsto {R : ℝ} (hR : 0<R) :
    Tendsto (fun k : ℕ ↦ ∫ z,errorKernel R k z) atTop (𝓝 0) := by
  have he : (∫ _ : ℝ,(0:ℝ))=0 := by simp
  rw [← he]
  apply tendsto_integral_of_dominated_convergence ((Ici (0:ℝ)).indicator (fun z ↦ exp (-z/R)))
  · intro k
    exact (errorKernel_measurable R k).aestronglyMeasurable
  · exact envelope_integrable hR
  · intro k
    exact ae_of_all _ fun z ↦ by simpa [Real.norm_of_nonneg (errorKernel_nonneg R k z)] using errorKernel_bound hR (z:=z) k
  · apply ae_of_all
    intro z
    by_cases hz : 0<z
    · have H := ((tendsto_const_nhds (x:=pointPath R z) (f:=(atTop : Filter ℕ))).sub (rounding_tendsto R hz)).norm
      simpa [errorKernel] using H
    · simp_rw [errorKernel_zero (le_of_not_gt hz)]
      exact tendsto_const_nhds

theorem point_error_expectation {a R : ℝ} (ha : 0<a) (hR : 0<R) (k : ℕ) {n : ℕ} (hn : 0<n) :
    (n:ℝ)*(∫ y,errorKernel R k ((n:ℝ)*y) ∂expMeasure a)≤a*(∫ z,errorKernel R k z) := by
  rw [PowerLayerExperiment.scaled_integral ha hn]
  apply mul_le_mul_of_nonneg_left _ ha.le
  have hEq : (Ici (0:ℝ)).indicator (errorKernel R k)=errorKernel R k := by
    ext z
    by_cases h : 0≤z
    · simp [h]
    · simp [h,errorKernel_zero (le_of_lt (lt_of_not_ge h))]
  rw [hEq]
  have hpoint (z : ℝ) : 0≤errorKernel R k z*exp (-a*z/(n:ℝ)) ∧
      errorKernel R k z*exp (-a*z/(n:ℝ))≤errorKernel R k z := by
    constructor
    · exact mul_nonneg (norm_nonneg _) (exp_pos _).le
    · by_cases hz : 0≤z
      · exact mul_le_of_le_one_right (norm_nonneg _) (exp_le_one_iff.mpr
          (div_nonpos_of_nonpos_of_nonneg (by nlinarith) (Nat.cast_nonneg n)))
      · simp [errorKernel_zero (le_of_lt (lt_of_not_ge hz))]
  have hI := error_integrable hR k
  exact integral_mono (hI.mono' ((errorKernel_measurable R k).mul (by fun_prop)).aestronglyMeasurable
    (ae_of_all _ fun z ↦ by rw [Real.norm_of_nonneg (hpoint z).1]; exact (hpoint z).2)) hI
    (fun z ↦ (hpoint z).2)

theorem samplePath_sum {a R : ℝ} (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω) :
    Disc2WidthPaths.samplePath R s n ω=∑ i∈Finset.range n,pointPath R ((n:ℝ)*s.obs i ω) := by
  ext w
  simp only [Disc2WidthPaths.samplePath,Disc2WidthPaths.path_apply,ContinuousMap.sum_apply]
  exact Fin.sum_univ_eq_sum_range (fun i ↦ Disc2WidthPaths.mark ((n:ℝ)*s.obs i ω) w) n

/-- Uniform in sample size L1 path error for the grid approximations.
The integrable error kernel vanishes as the grid is refined. -/
theorem sample_error_integral {a R : ℝ} (ha : 0<a) (hR : 0<R) (s : IIDSample P (expMeasure a))
    {k n : ℕ} (hk : 0<k) (hn : 0<n) :
    Integrable (fun ω ↦ ‖Disc2WidthPaths.samplePath R s n ω -
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)‖) P ∧
    (∫ ω,‖Disc2WidthPaths.samplePath R s n ω -
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)‖ ∂P)≤
        a*(∫ z,errorKernel R k z) := by
  let := isProbabilityMeasure_expMeasure ha
  let g (i : ℕ) (ω : Ω) := errorKernel R k ((n:ℝ)*s.obs i ω)
  have hgi (i : ℕ) : Integrable (g i) P := by
    have hm : AEMeasurable (g i) P := (errorKernel_measurable R k).comp_aemeasurable ((s.law i).aemeasurable.const_mul _)
    apply (integrable_const (1:ℝ)).mono' hm.aestronglyMeasurable
    apply ae_of_all
    intro ω
    change ‖errorKernel R k ((n:ℝ)*s.obs i ω)‖≤1
    rw [Real.norm_of_nonneg (errorKernel_nonneg _ _ _)]
    have h := errorKernel_bound hR (z:=(n:ℝ)*s.obs i ω) k
    refine h.trans ?_
    by_cases h0 : 0≤(n:ℝ)*s.obs i ω
    · rw [indicator_of_mem h0]
      exact exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr h0) hR.le)
    · simp [h0]
  have hsum : Integrable (fun ω ↦ ∑ i∈Finset.range n,g i ω) P :=
    integrable_finsetSum _ (fun i _ ↦ hgi i)
  have hle (ω : Ω) : ‖Disc2WidthPaths.samplePath R s n ω -
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)‖≤∑ i∈Finset.range n,g i ω := by
    rw [samplePath_sum,← sample_grid_eq ha s hk hn,← Finset.sum_sub_distrib]
    exact norm_sum_le _ _
  have hm : AEMeasurable (fun ω ↦ ‖Disc2WidthPaths.samplePath R s n ω -
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)‖) P :=
    ((Disc2WidthPaths.samplePath_aemeasurable R s n).sub
      ((Measurable.of_discrete : Measurable (gridPath R k)).comp_aemeasurable
        (Disc2WidthGrid.sampleCounts_aemeasurable s (grid a k) n))).norm
  have hi : Integrable (fun ω ↦ ‖Disc2WidthPaths.samplePath R s n ω -
      gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)‖) P :=
    hsum.mono' hm.aestronglyMeasurable (ae_of_all _ fun ω ↦ by simpa [Real.norm_of_nonneg (norm_nonneg _)] using hle ω)
  refine ⟨hi,?_⟩
  apply (integral_mono hi hsum hle).trans
  rw [integral_finsetSum _ (fun i _ ↦ hgi i)]
  have he (i : ℕ) : (∫ ω,g i ω ∂P)=∫ y,errorKernel R k ((n:ℝ)*y) ∂expMeasure a :=
    (s.law i).integral_comp ((errorKernel_measurable R k).comp (measurable_const.mul measurable_id)).aestronglyMeasurable
  simp_rw [he,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  exact point_error_expectation ha hR k hn


/-- Canonical path identification: finite-grid count laws, uniform L1
approximation of sample paths, and a.s. convergence of the Poisson
grid paths prove convergence in the full uniform topology. -/
theorem path_limit {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) :
    TendstoInDistribution (Disc2WidthPaths.samplePath R s) atTop
      (Disc2WidthPoisson.canonicalPath a R) (fun _ ↦ P) stdExpSpace := by
  let X := Disc2WidthPaths.samplePath R s
  let Y := Disc2WidthPoisson.canonicalPath a R
  let Xk (k n : ℕ) (ω : Ω) := gridPath R k (Disc2WidthGrid.sampleCounts s (grid a k) n ω)
  let Yk (k : ℕ) (ω : ℕ→ℝ) := gridPath R k (Disc2WidthGrid.poissonCounts (grid a k) ω)
  have hX (n : ℕ) : AEMeasurable (X n) P := Disc2WidthPaths.samplePath_aemeasurable R s n
  have hY : AEMeasurable Y stdExpSpace := Disc2WidthPoisson.canonicalPath_aemeasurable ha hR
  have hXk (k n : ℕ) : AEMeasurable (Xk k n) P :=
    (Measurable.of_discrete : Measurable (gridPath R k)).comp_aemeasurable
      (Disc2WidthGrid.sampleCounts_aemeasurable s (grid a k) n)
  have hYk (k : ℕ) : Measurable (Yk k) :=
    (Measurable.of_discrete : Measurable (gridPath R k)).comp (Disc2WidthGrid.poissonCounts_measurable _)
  have hgrid (k : ℕ) : TendstoInDistribution (Xk k) atTop (Yk k) (fun _ ↦ P) stdExpSpace :=
    (Disc2WidthGrid.grid_distribution ha s (grid a k) (grid_monotone ha k)).continuous_comp (g:=gridPath R k)
      (continuous_of_discreteTopology : Continuous (gridPath R k))
  have hcanon : TendstoInDistribution Yk atTop Y (fun _ ↦ stdExpSpace) stdExpSpace :=
    tendstoInDistribution_of_ae_tendsto (fun k ↦ (hYk k).aemeasurable) hY (canonical_grid_tendsto ha hR)
  refine ⟨hX,hY,tendsto_iff_forall_lipschitz_integral_tendsto.mpr ?_⟩
  rintro f ⟨M,hM⟩ ⟨C,hC⟩
  have hf := hC.continuous.measurable
  have hB (x : C(Icc (0:ℝ) R,ℝ)) : ‖f x‖≤‖f 0‖+M := by
    have H := hM x 0
    rw [Real.dist_eq,← Real.norm_eq_abs] at H
    calc
      _ = ‖f x-f 0+f 0‖ := by rw [sub_add_cancel]
      _ ≤ ‖f x-f 0‖+‖f 0‖ := norm_add_le _ _
      _ ≤ _ := by linarith
  have hfint {W : Ω→C(Icc (0:ℝ) R,ℝ)} (hW : AEMeasurable W P) : Integrable (fun ω ↦ f (W ω)) P :=
    Integrable.of_bound (hf.comp_aemeasurable hW).aestronglyMeasurable _ (ae_of_all _ fun ω ↦ hB (W ω))
  have hgridI (k : ℕ) :
      Tendsto (fun n ↦ ∫ ω,f (Xk k n ω) ∂P) atTop (𝓝 (∫ ω,f (Yk k ω) ∂stdExpSpace)) := by
    have H := tendsto_iff_forall_lipschitz_integral_tendsto.mp (hgrid k).tendsto f ⟨M,hM⟩ ⟨C,hC⟩
    simpa only [ProbabilityMeasure.coe_mk,integral_map (hXk k _) hf.aestronglyMeasurable,
      integral_map (hYk k).aemeasurable hf.aestronglyMeasurable] using H
  have hcanonI :
      Tendsto (fun k ↦ ∫ ω,f (Yk k ω) ∂stdExpSpace) atTop (𝓝 (∫ ω,f (Y ω) ∂stdExpSpace)) := by
    have H := tendsto_iff_forall_lipschitz_integral_tendsto.mp hcanon.tendsto f ⟨M,hM⟩ ⟨C,hC⟩
    simpa only [ProbabilityMeasure.coe_mk,integral_map (hYk _).aemeasurable hf.aestronglyMeasurable,
      integral_map hY hf.aestronglyMeasurable] using H
  have herror (k n : ℕ) (hk : 0<k) (hn : 0<n) :
      |(∫ ω,f (X n ω) ∂P)-(∫ ω,f (Xk k n ω) ∂P)|≤
        (C:ℝ)*a*(∫ z,errorKernel R k z) := by
    obtain ⟨hi,hE⟩ := sample_error_integral ha hR s hk hn
    have hpt (ω : Ω) : ‖f (X n ω)-f (Xk k n ω)‖≤(C:ℝ)*‖X n ω-Xk k n ω‖ := by
      simpa [dist_eq_norm] using hC.dist_le_mul (X n ω) (Xk k n ω)
    rw [← integral_sub (hfint (hX n)) (hfint (hXk k n)),← Real.norm_eq_abs]
    refine (norm_integral_le_integral_norm _).trans ?_
    have hI := ((hfint (hX n)).sub (hfint (hXk k n))).norm
    have h := integral_mono hI (hi.const_mul (C:ℝ)) hpt
    rw [integral_const_mul] at h
    exact h.trans ((mul_le_mul_of_nonneg_left hE (NNReal.coe_nonneg _)).trans_eq (by ring))
  change Tendsto (fun n : ℕ ↦ ∫ x,f x ∂(P.map (X n))) atTop (𝓝 (∫ x,f x ∂(stdExpSpace.map Y)))
  simp_rw [integral_map (hX _) hf.aestronglyMeasurable,integral_map hY hf.aestronglyMeasurable]
  rw [Metric.tendsto_nhds]
  intro ε hε
  have H := (error_integral_tendsto hR).const_mul ((C:ℝ)*a)
  rw [mul_zero] at H
  obtain ⟨k,hk,herr,hcan⟩ := ((eventually_gt_atTop (0:ℕ)).and
    ((H.eventually (Iio_mem_nhds (show 0<ε/3 by positivity))).and
      (hcanonI.eventually (Metric.ball_mem_nhds _ (show 0<ε/3 by positivity))))).exists
  filter_upwards [(hgridI k).eventually (Metric.ball_mem_nhds _ (show 0<ε/3 by positivity)),
    eventually_gt_atTop (0:ℕ)] with n hn hn0
  rw [Real.dist_eq] at hn hcan ⊢
  have hE := herror k n hk hn0
  have H' := abs_sub_le (∫ ω,f (X n ω) ∂P) (∫ ω,f (Xk k n ω) ∂P) (∫ ω,f (Y ω) ∂stdExpSpace)
  have H'' := abs_sub_le (∫ ω,f (Xk k n ω) ∂P) (∫ ω,f (Yk k ω) ∂stdExpSpace) (∫ ω,f (Y ω) ∂stdExpSpace)
  linarith


local notation "K" => Metric.closedBall (0:ℝ) 1

noncomputable def windowClamp {R : ℝ} (hR : 0<R) : C(K,Icc (0:ℝ) R) :=
  ⟨fun t ↦ ⟨max (R*(t:ℝ)) 0,⟨le_max_right _ _,max_le
      (by
        have H := mul_le_mul_of_nonneg_left (abs_le.mp (RateupGlobalWindows.abs_le_unit t)).2 hR.le
        simpa using H) hR.le⟩⟩,
    ((continuous_const.mul continuous_subtype_val).max continuous_const).subtype_mk _⟩

noncomputable def signedWindow (a : ℝ) {R : ℝ} (hR : 0<R)
    (f : C(Icc (0:ℝ) R,ℝ)) : C(K,ℝ) :=
  ⟨fun t ↦ a*(R*(t:ℝ))*eulerMascheroniConstant-f (windowClamp hR t),
    ((continuous_const.mul (continuous_const.mul continuous_subtype_val)).mul continuous_const).sub
      (f.continuous.comp (windowClamp hR).continuous)⟩

theorem signedWindow_continuous (a : ℝ) {R : ℝ} (hR : 0<R) :
    Continuous (signedWindow a hR) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : C(Icc (0:ℝ) R,ℝ)×K ↦
    a*(R*(z.2:ℝ))*eulerMascheroniConstant-z.1 (windowClamp hR z.2))
  exact ((continuous_const.mul (continuous_const.mul (continuous_subtype_val.comp continuous_snd))).mul continuous_const).sub
    (continuous_eval.comp (continuous_fst.prodMk ((windowClamp hR).continuous.comp continuous_snd)))

theorem frozen_eq {a R : ℝ} (hR : 0<R) (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω) :
    Disc2WidthArgmax.frozenWindow R s n ω=signedWindow a hR (Disc2WidthPaths.samplePath R s n ω) := by
  ext w
  rfl

theorem canonical_zero {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace, Disc2WidthPoisson.canonicalPath a R ω ⟨0,⟨le_rfl,hR.le⟩⟩=0 := by
  filter_upwards [Disc2WidthPoisson.canonical_summable ha hR] with ω hω
  let z : Icc (0:ℝ) R := ⟨0,⟨le_rfl,hR.le⟩⟩
  have H := (ContinuousMap.evalCLM ℝ z).map_tsum hω
  change Disc2WidthPoisson.canonicalPath a R ω z = ∑' j,Disc2WidthPaths.mark (Disc2WidthPoisson.arrival a j ω) 0 at H
  simpa [Disc2WidthPaths.mark_zero] using H

theorem signed_unique {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace,∀ x y : K,
      IsMaxOn (signedWindow a hR (Disc2WidthPoisson.canonicalPath a R ω):K→ℝ) univ x →
      IsMaxOn (signedWindow a hR (Disc2WidthPoisson.canonicalPath a R ω):K→ℝ) univ y → x=y := by
  have hc : 0<a*eulerMascheroniConstant := mul_pos ha (by linarith [one_half_lt_eulerMascheroniConstant])
  filter_upwards [Disc2WidthPoisson.canonical_unique ha hc hR,canonical_zero ha hR] with ω hω hz x y hx hy
  let f := Disc2WidthPoisson.canonicalPath a R ω
  let G := signedWindow a hR f
  let z : K := ⟨0,Metric.mem_closedBall_self zero_le_one⟩
  have hzero : G z=0 := by
    change a*(R*(z:ℝ))*eulerMascheroniConstant-f (windowClamp hR z)=0
    have h : windowClamp hR z=⟨0,⟨le_rfl,hR.le⟩⟩ := by ext; simp [windowClamp,z]
    rw [h,hz]
    simp [z]
  have hnonneg (t : K) (ht : IsMaxOn (G:K→ℝ) univ t) : 0≤(t:ℝ) := by
    by_contra! hn
    have H := ht (mem_univ z)
    change G z≤G t at H
    rw [hzero] at H
    have h : windowClamp hR t=⟨0,⟨le_rfl,hR.le⟩⟩ := by
      ext
      change max (R*(t:ℝ)) 0=0
      exact max_eq_right (mul_nonpos_of_nonneg_of_nonpos hR.le hn.le)
    change 0≤a*(R*(t:ℝ))*eulerMascheroniConstant-f (windowClamp hR t) at H
    rw [h,hz,sub_zero] at H
    exact (not_le_of_gt (mul_neg_of_neg_of_pos (mul_neg_of_pos_of_neg ha (mul_neg_of_pos_of_neg hR hn))
      (by linarith [one_half_lt_eulerMascheroniConstant]))) H
  have hx0 := hnonneg x hx
  have hy0 := hnonneg y hy
  have hclamp (t : K) (ht : 0≤(t:ℝ)) : (windowClamp hR t:ℝ)=R*(t:ℝ) :=
    max_eq_left (mul_nonneg hR.le ht)
  have hmax (t : K) (ht : 0≤(t:ℝ)) (hm : IsMaxOn (G:K→ℝ) univ t) :
      IsMaxOn (Disc2WidthPoisson.canonicalCriterion a (a*eulerMascheroniConstant) R ω:Icc (0:ℝ) R→ℝ)
        univ (windowClamp hR t) := by
    intro w _
    let v : K := ⟨(w:ℝ)/R,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg (div_nonneg w.property.1 hR.le),div_le_one hR]
      exact w.property.2⟩
    have hv : windowClamp hR v=w := by
      ext
      rw [hclamp v (div_nonneg w.property.1 hR.le)]
      change R*((w:ℝ)/R)=w
      field_simp
    have H := hm (mem_univ v)
    change G v≤G t at H
    change a*(R*(v:ℝ))*eulerMascheroniConstant-f (windowClamp hR v)≤
      a*(R*(t:ℝ))*eulerMascheroniConstant-f (windowClamp hR t) at H
    rw [hv,show R*(v:ℝ)=(w:ℝ) by dsimp [v]; field_simp] at H
    change a*eulerMascheroniConstant*(w:ℝ)-f w≤
      a*eulerMascheroniConstant*(windowClamp hR t:ℝ)-f (windowClamp hR t)
    rw [hclamp t ht]
    linarith
  have H := hω _ _ (hmax x hx0 hx) (hmax y hy0 hy)
  have H' := congrArg Subtype.val H
  rw [hclamp x hx0,hclamp y hy0] at H'
  exact Subtype.ext (mul_left_cancel₀ hR.ne' H')

noncomputable def windowLaw (a R : ℝ) (ha : 0<a) : ProbabilityMeasure C(K,ℝ) :=
  if hR : 0<R then
    ⟨stdExpSpace.map (signedWindow a hR ∘ Disc2WidthPoisson.canonicalPath a R),
      by
        have hm := (signedWindow_continuous a hR).measurable.comp_aemeasurable
          (Disc2WidthPoisson.canonicalPath_aemeasurable ha hR)
        exact (Measure.isProbabilityMeasure_map_iff hm).mpr inferInstance⟩
  else ⟨Measure.dirac 0,inferInstance⟩

theorem windowLaw_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ R>0,TendstoInDistribution (Disc2WidthArgmax.frozenWindow R s) atTop id
      (fun _ ↦ P) (windowLaw a R ha : Measure C(K,ℝ)) := by
  intro R hR
  have H := (path_limit ha hR s).continuous_comp (g:=signedWindow a hR) (signedWindow_continuous a hR)
  refine ⟨fun n ↦ ?_,aemeasurable_id,?_⟩
  · have he : Disc2WidthArgmax.frozenWindow R s n = signedWindow a hR ∘ Disc2WidthPaths.samplePath R s n :=
      funext (frozen_eq hR s n)
    rw [he]
    exact H.forall_aemeasurable n
  · have he : Disc2WidthArgmax.frozenWindow R s = fun n ↦ signedWindow a hR ∘ Disc2WidthPaths.samplePath R s n :=
      funext (fun n ↦ funext (frozen_eq hR s n))
    have hQ : (⟨(windowLaw a R ha : Measure C(K,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ)) =
        ⟨stdExpSpace.map (signedWindow a hR ∘ Disc2WidthPoisson.canonicalPath a R),
          by let := H.aemeasurable_limit; infer_instance⟩ := by
      apply Subtype.ext
      simp [windowLaw,hR]
    rw [hQ]
    simpa only [he] using H.tendsto

theorem windowLaw_unique {a : ℝ} (ha : 0<a) :
    ∀ R>0,∀ᵐ (f : C(K,ℝ)) ∂(windowLaw a R ha : Measure C(K,ℝ)),
      ∀ x y : K,IsMaxOn (f:K→ℝ) univ x → IsMaxOn (f:K→ℝ) univ y → x=y := by
  intro R hR
  have h : AEMeasurable (signedWindow a hR ∘ Disc2WidthPoisson.canonicalPath a R) stdExpSpace :=
    (signedWindow_continuous a hR).measurable.comp_aemeasurable (Disc2WidthPoisson.canonicalPath_aemeasurable ha hR)
  have hm : MeasurableSet {f : C(K,ℝ) | ∀ x y : K,IsMaxOn (f:K→ℝ) univ x → IsMaxOn (f:K→ℝ) univ y → x=y} := by
    convert (RateupArgmaxUnique.measurable_nonunique_max (T:=K)).compl using 1
    ext f
    simp only [mem_setOf_eq,mem_compl_iff,not_exists,not_and,not_not]
    constructor
    · intro H x y hxy hx hy; exact hxy (H x y hx hy)
    · intro H x y hx hy; by_contra hxy; exact H x y hxy hx hy
  have H : ∀ᵐ (f : C(K,ℝ)) ∂stdExpSpace.map (signedWindow a hR ∘ Disc2WidthPoisson.canonicalPath a R),
      ∀ x y : K,IsMaxOn (f:K→ℝ) univ x → IsMaxOn (f:K→ℝ) univ y → x=y :=
    (ae_map_iff h hm).mpr (signed_unique ha hR)
  simpa [windowLaw,hR] using H

/-- Width distribution at the held-scale fixed-endpoint power/Pareto
face: the limiting probability is the limit of uniquely maximizing
canonical Poisson shot-noise criteria on increasing windows. -/
theorem width_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s TrGammaHeldLayerTight.criterion TrGammaHeldLayerTight.domain m) :
    ∃ (b : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ), Measurable b ∧
      (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (b f)) ∧
      TendstoInDistribution (Disc2WidthArgmax.width m) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowLaw a R ha).map (fun f ↦ R*(b f:ℝ))) atTop (𝓝 L) :=
  Disc2WidthArgmax.width_limit_of_paths ha s m hm (fun R ↦ windowLaw a R ha)
    (windowLaw_limit ha s) (windowLaw_unique ha)


open TrGammaHeldLayerTight in
/-- Both physical held-scale families (including the inverse data
transform) have the same Poisson width law for n/power and the
previous Gaussian bulk rate for shape times power. -/
theorem physical_width_limit {a s₀ : ℝ} (ha : 0<a) (hs : 0<s₀)
    (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (TrGammaHeldLayerTight.physicalLog inverse s₀)
      (TrGammaHeldLayerTight.physicalDomain s₀) m) :
    ∃ (b : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ), Measurable b ∧
      (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (b f)) ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(m.estimate n ω 1)⁻¹) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (windowLaw a R ha).map (fun f ↦ R*(b f:ℝ))) atTop (𝓝 L) ∧
      TendstoInDistribution (rootNError (fun n ω ↦ m.estimate n ω 0*m.estimate n ω 1) a)
        atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  have heMeas : Measurable effective := by
    unfold effective
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.mul
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable).prodMk
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable
  let m' : EstimatorSequence Ω (ℝ×ℝ) :=
    ⟨fun n ↦ TrGammaHeldLayerTight.effective ∘ m.estimate n,fun n ↦ heMeas.comp (m.measurable_estimate n)⟩
  have hm' : MaximizesInProbability s TrGammaHeldLayerTight.criterion TrGammaHeldLayerTight.domain m' := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change ¬(m.estimate n ω∈physicalDomain s₀ ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog inverse s₀) n ω)
        (physicalDomain s₀) (m.estimate n ω))
    intro hphys
    apply hw
    obtain ⟨hp,hfit⟩ := hphys
    have he := effective_mem hp
    refine ⟨he,?_⟩
    intro q hq
    have h := hfit (physical_mem hs hq)
    have hEq (d : ℝ) : physicalLog inverse s₀ d (m.estimate n ω)=criterion d (m'.estimate n ω) := by
      rw [← physical_effective hp]
      exact physicalLog_eq inverse hs he d
    change (∑ i∈Finset.range n,physicalLog inverse s₀ (s.obs i ω) (physical s₀ q))≤
      ∑ i∈Finset.range n,physicalLog inverse s₀ (s.obs i ω) (m.estimate n ω) at h
    unfold sampleLogLikelihood
    simp_rw [physicalLog_eq inverse hs hq,hEq] at h
    exact h
  obtain ⟨b,L,hb,hmax,hW,hL⟩ := width_limit ha s m' hm'
  refine ⟨b,L,hb,hmax,?_,hL,(TrGammaHeldLayerTight.physical_rate_and_bulk_limit ha hs inverse s m hm).2⟩
  apply limit_of_sub_tendstoInMeasure hW
  · intro n
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp (m.measurable_estimate n)).inv.const_mul _ |>.aemeasurable
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    by_contra hgood
    have hgood' : ¬¬(m.estimate n ω∈physicalDomain s₀ ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog inverse s₀) n ω) (physicalDomain s₀) (m.estimate n ω)) := hgood
    have hfit : m.estimate n ω∈TrGammaHeldLayerTight.physicalDomain s₀ ∧
      IsMaxOn (sampleLogLikelihood s (TrGammaHeldLayerTight.physicalLog inverse s₀) n ω)
        (TrGammaHeldLayerTight.physicalDomain s₀) (m.estimate n ω) := not_not.mp hgood'
    have hp : 0<m.estimate n ω 0 := hfit.1.1.1
    have hq : 0<m.estimate n ω 1 := hfit.1.1.2.1
    have he : (n:ℝ)*(m.estimate n ω 1)⁻¹=Disc2WidthArgmax.width m' n ω := by
      unfold Disc2WidthArgmax.width
      change _=(n:ℝ)*(m.estimate n ω 0/(m.estimate n ω 0*m.estimate n ω 1))
      field_simp [hp.ne',hq.ne']
    change ε≤‖(n:ℝ)*(m.estimate n ω 1)⁻¹-Disc2WidthArgmax.width m' n ω-0‖ at hw
    rw [he,sub_self,sub_zero,norm_zero] at hw
    exact hε.not_ge hw


open RateupGlobalWindows (radius radius_pos radius_mono shrink rescale nestedLaw globalValue)

theorem signed_eval {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace,∀ t : K,
      signedWindow a hR (Disc2WidthPoisson.canonicalPath a R ω) t =
        a*(R*(t:ℝ))*eulerMascheroniConstant-
          ∑' j,Disc2WidthPaths.mark (Disc2WidthPoisson.arrival a j ω) (max (R*(t:ℝ)) 0) := by
  filter_upwards [Disc2WidthPoisson.canonical_summable ha hR] with ω hω t
  have H := (ContinuousMap.evalCLM ℝ (windowClamp hR t)).map_tsum hω
  change Disc2WidthPoisson.canonicalPath a R ω (windowClamp hR t) =
    ∑' j,Disc2WidthPaths.mark (Disc2WidthPoisson.arrival a j ω) (max (R*(t:ℝ)) 0) at H
  change _-Disc2WidthPoisson.canonicalPath a R ω (windowClamp hR t)=_
  rw [H]

/-- Restricting the canonical shot-noise law to a smaller window gives
the same canonical law, not merely a law agreeing at separate widths. -/
theorem windowLaw_projective {a : ℝ} (ha : 0<a) (m n : ℕ) (hmn : m≤n) :
    (windowLaw a (radius n) ha : Measure C(K,ℝ)).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn)) =
      windowLaw a (radius m) ha := by
  let R := radius m
  let S := radius n
  have hR : 0<R := radius_pos m
  have hS : 0<S := radius_pos n
  have hRS : R≤S := radius_mono hmn
  have hQ (r : ℝ) (hr : 0<r) : (windowLaw a r ha : Measure C(K,ℝ)) =
      stdExpSpace.map (signedWindow a hr ∘ Disc2WidthPoisson.canonicalPath a r) := by simp [windowLaw,hr]
  rw [hQ _ hS,hQ _ hR]
  have hM := (signedWindow_continuous a hS).measurable.comp_aemeasurable
    (Disc2WidthPoisson.canonicalPath_aemeasurable ha hS)
  rw [AEMeasurable.map_map_of_aemeasurable
    (RateupGlobalWindows.shrink_continuous R S hR hRS).measurable.aemeasurable hM]
  apply Measure.map_congr
  filter_upwards [signed_eval ha hR,signed_eval ha hS] with ω hωR hωS
  ext t
  change signedWindow a hS (Disc2WidthPoisson.canonicalPath a S ω) (rescale R S hR hRS t)=
    signedWindow a hR (Disc2WidthPoisson.canonicalPath a R ω) t
  rw [hωS,hωR]
  have he : S*(rescale R S hR hRS t:ℝ)=R*(t:ℝ) := by
    change S*(R/S*(t:ℝ))=R*(t:ℝ)
    field_simp [hS.ne']
  rw [he]

/-- The global law is the unique argmax of the coherent canonical Poisson
window process. Its existence follows from actual MLE width tightness
and the generic global-window theorem, not an assumed coercivity claim. -/
def WidthArgmaxLaw (a : ℝ) (ha : 0<a) (L : ProbabilityMeasure ℝ) : Prop :=
  ∃ A : (ℕ→C(K,ℝ))→ℝ,
    AEMeasurable A (nestedLaw (fun n ↦ windowLaw a (radius n) ha) (windowLaw_projective ha)) ∧
    (nestedLaw (fun n ↦ windowLaw a (radius n) ha) (windowLaw_projective ha)).map A=L ∧
    ∀ᵐ f ∂nestedLaw (fun n ↦ windowLaw a (radius n) ha) (windowLaw_projective ha),
      Continuous (globalValue f) ∧ IsMaxOn (globalValue f) univ (A f) ∧
      ∀ x : ℝ,IsMaxOn (globalValue f) univ x → x=A f

theorem global_law {a : ℝ} (ha : 0<a) (b : C(K,ℝ)→K) (hb : Measurable b)
    (hmax : ∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (b f))
    (L : ProbabilityMeasure ℝ)
    (hL : Tendsto (fun R ↦ (windowLaw a R ha).map (fun f ↦ R*(b f:ℝ))) atTop (𝓝 L)) :
    WidthArgmaxLaw a ha L :=
  RateupGlobalWindows.global_argmax (fun n ↦ windowLaw a (radius n) ha) (windowLaw_projective ha)
    b hb hmax (fun n ↦ windowLaw_unique ha _ (radius_pos n)) L
    (hL.comp RateupGlobalWindows.radius_tendsto)

theorem physical_global_limit {a s₀ : ℝ} (ha : 0<a) (hs : 0<s₀)
    (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (TrGammaHeldLayerTight.physicalLog inverse s₀)
      (TrGammaHeldLayerTight.physicalDomain s₀) m) :
    ∃ L : ProbabilityMeasure ℝ,WidthArgmaxLaw a ha L ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(m.estimate n ω 1)⁻¹) atTop id
        (fun _ ↦ P) (L : Measure ℝ) ∧
      TendstoInDistribution (rootNError (fun n ω ↦ m.estimate n ω 0*m.estimate n ω 1) a)
        atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  obtain ⟨b,L,hb,hmax,hW,hL,hA⟩ := physical_width_limit ha hs inverse s m hm
  exact ⟨L,global_law ha b hb hmax L hL,hW,hA⟩


noncomputable def canonicalWindows (a : ℝ) (ω : ℕ→ℝ) (n : ℕ) : C(K,ℝ) :=
  signedWindow a (radius_pos n) (Disc2WidthPoisson.canonicalPath a (radius n) ω)

theorem canonicalWindows_aemeasurable {a : ℝ} (ha : 0<a) :
    AEMeasurable (canonicalWindows a) stdExpSpace :=
  aemeasurable_pi_iff.mpr fun n ↦ (signedWindow_continuous a (radius_pos n)).measurable.comp_aemeasurable
    (Disc2WidthPoisson.canonicalPath_aemeasurable ha (radius_pos n))

theorem canonicalWindows_eval {a : ℝ} (ha : 0<a) :
    ∀ᵐ ω ∂stdExpSpace, ∀ n : ℕ,∀ t : K, canonicalWindows a ω n t=
      a*(radius n*(t:ℝ))*eulerMascheroniConstant-
      ∑' j,Disc2WidthPaths.mark (Disc2WidthPoisson.arrival a j ω) (max (radius n*(t:ℝ)) 0) :=
  ae_all_iff.mpr fun n ↦ signed_eval ha (radius_pos n)

theorem canonicalWindows_coherent {a : ℝ} (ha : 0<a) :
    ∀ᵐ ω ∂stdExpSpace,RateupGlobalWindows.Coherent (canonicalWindows a ω) := by
  filter_upwards [canonicalWindows_eval ha] with ω hω
  intro m n hmn
  ext t
  change canonicalWindows a ω n (rescale (radius m) (radius n) (radius_pos _) (radius_mono hmn) t)=
    canonicalWindows a ω m t
  rw [hω,hω]
  have he : radius n*(rescale (radius m) (radius n) (radius_pos _) (radius_mono hmn) t:ℝ)=radius m*(t:ℝ) := by
    change radius n*(radius m/radius n*(t:ℝ))=_
    field_simp [(radius_pos n).ne']
  rw [he]

/-- The projective law used by the generic global argmax theorem is
exactly the pushforward of the canonical Poisson arrival space. -/
theorem nestedLaw_actual {a : ℝ} (ha : 0<a) :
    nestedLaw (fun n ↦ windowLaw a (radius n) ha) (windowLaw_projective ha)=
      stdExpSpace.map (canonicalWindows a) := by
  apply IsProjectiveLimit.unique (P:=RateupGlobalWindows.nestedMarginal (fun n ↦ windowLaw a (radius n) ha))
  · exact RateupGlobalWindows.nestedLaw_marginal _ _
  · intro I
    rw [AEMeasurable.map_map_of_aemeasurable (Finset.measurable_restrict I).aemeasurable
      (canonicalWindows_aemeasurable ha)]
    unfold RateupGlobalWindows.nestedMarginal
    have hQ : (windowLaw a (radius (I.sup id)) ha : Measure C(K,ℝ)) =
        stdExpSpace.map (fun ω ↦ canonicalWindows a ω (I.sup id)) := by
      simp [windowLaw,radius_pos,canonicalWindows,Function.comp_def]
    rw [hQ]
    have he : (fun ω ↦ canonicalWindows a ω (I.sup id)) = (fun f : ℕ→C(K,ℝ) ↦ f (I.sup id)) ∘ canonicalWindows a := rfl
    rw [he,AEMeasurable.map_map_of_aemeasurable (RateupGlobalWindows.nestedMarginal_map_measurable I).aemeasurable
      ((measurable_pi_apply (I.sup id) : Measurable (fun f : ℕ→C(K,ℝ) ↦ f (I.sup id))).comp_aemeasurable (canonicalWindows_aemeasurable ha))]
    apply Measure.map_congr
    filter_upwards [canonicalWindows_coherent ha] with ω hω
    funext i
    exact (hω i (I.sup id) (Finset.le_sup (f:=id) i.property)).symm

noncomputable def shotCriterion (a : ℝ) (ω : ℕ→ℝ) (w : ℝ) :=
  a*w*eulerMascheroniConstant-
    ∑' j,Disc2WidthPaths.mark (Disc2WidthPoisson.arrival a j ω) (max w 0)

theorem globalValue_actual {a : ℝ} (ha : 0<a) :
    ∀ᵐ ω ∂stdExpSpace,∀ x : ℝ,globalValue (canonicalWindows a ω) x=shotCriterion a ω x := by
  filter_upwards [canonicalWindows_eval ha] with ω hω x
  unfold globalValue
  rw [hω]
  have he : radius ⌈|x|⌉₊*(RateupGlobalWindows.unitPoint _ x
      (RateupGlobalWindows.point_exists x).le:ℝ)=x := by
    change radius ⌈|x|⌉₊*(x/radius ⌈|x|⌉₊)=x
    field_simp [(radius_pos _).ne']
  rw [he]
  rfl

theorem actual_argmax_law {a : ℝ} (ha : 0<a) {L : ProbabilityMeasure ℝ}
    (h : WidthArgmaxLaw a ha L) :
    ∃ A : (ℕ→ℝ)→ℝ,AEMeasurable A stdExpSpace ∧ stdExpSpace.map A=L ∧
      ∀ᵐ ω ∂stdExpSpace, Continuous (shotCriterion a ω) ∧
        IsMaxOn (shotCriterion a ω) (Ici 0) (A ω) ∧ 0≤A ω ∧
        ∀ x : ℝ,0≤x → IsMaxOn (shotCriterion a ω) (Ici 0) x → x=A ω := by
  obtain ⟨A,hAm,hAL,hA⟩ := h
  rw [nestedLaw_actual ha] at hAm hAL hA
  let X := A ∘ canonicalWindows a
  have hX := hAm.comp_aemeasurable (canonicalWindows_aemeasurable ha)
  refine ⟨X,hX,?_,?_⟩
  · rw [← AEMeasurable.map_map_of_aemeasurable hAm (canonicalWindows_aemeasurable ha)]
    exact hAL
  have H := ae_of_ae_map (canonicalWindows_aemeasurable ha) hA
  filter_upwards [H,globalValue_actual ha] with ω hω hG
  have he : globalValue (canonicalWindows a ω)=shotCriterion a ω := funext hG
  change Continuous (globalValue (canonicalWindows a ω)) ∧
    IsMaxOn (globalValue (canonicalWindows a ω)) univ (X ω) ∧
    (∀ x,IsMaxOn (globalValue (canonicalWindows a ω)) univ x → x=X ω) at hω
  rw [he] at hω
  have hz : shotCriterion a ω 0=0 := by simp [shotCriterion,Disc2WidthPaths.mark_zero]
  have hn (x : ℝ) (hx : x<0) : shotCriterion a ω x<0 := by
    unfold shotCriterion
    simp only [max_eq_right hx.le,Disc2WidthPaths.mark_zero,tsum_zero,sub_zero]
    exact mul_neg_of_neg_of_pos (mul_neg_of_pos_of_neg ha hx) (by linarith [one_half_lt_eulerMascheroniConstant])
  have hX0 : 0≤X ω := by
    by_contra! hneg
    have H := hω.2.1 (mem_univ (0:ℝ))
    change shotCriterion a ω 0≤shotCriterion a ω (X ω) at H
    rw [hz] at H
    exact (not_le_of_gt (hn _ hneg)) H
  refine ⟨hω.1,(fun x hx ↦ hω.2.1 (mem_univ x)),hX0,?_⟩
  intro x hx hmax
  apply hω.2.2
  intro y _
  by_cases hy : 0≤y
  · exact hmax hy
  · have H := hmax (show (0:ℝ)∈Ici 0 from le_rfl)
    change shotCriterion a ω 0≤shotCriterion a ω x at H
    rw [hz] at H
    exact (hn y (lt_of_not_ge hy)).le.trans H

#print axioms actual_argmax_law
#print axioms physical_global_limit
#print axioms physical_width_limit
#print axioms windowLaw_unique
#print axioms width_limit
#print axioms path_limit
#print axioms sample_error_integral
#print axioms error_integral_tendsto
#print axioms poisson_grid_eq
#print axioms canonical_grid_tendsto
#print axioms sample_grid_eq
#print axioms rounding_tendsto
#print axioms rounding_bounds
end Asymptotics.Disc2WidthRounding
end
