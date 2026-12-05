module

public import Asymptotics.Families.Disc2WidthPaths
public import Asymptotics.Families.Disc2WidthUnique
import all Asymptotics.Families.Disc2WidthUnique
import all Asymptotics.Families.Disc2WidthPaths
public import PaperLib.Probability.FunctionalLimit.PoissonLimit
import TauCeti.Probability.Renewal.StrongLaw
import Mathlib.Probability.StrongLaw
import Mathlib.MeasureTheory.Constructions.Polish.Basic
import TauCeti.Probability.Independence.InfinitePi
import Asymptotics.Families.RateupArgmaxUnique
import all PaperLib.Probability.FunctionalLimit.PoissonLimit
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2WidthPoisson

noncomputable def arrival (a : ℝ) (j : ℕ) (ω : ℕ → ℝ) : ℝ :=
  (TauCeti.Probability.arrival stdPoissonInterarrival (j+1) ω : ℝ)/a

/-- Canonical ordered points of the rate-a Poisson process have
asymptotically linear growth. -/
theorem arrival_growth {a : ℝ} (ha : 0<a) :
    ∀ᵐ ω ∂stdExpSpace, ∀ᶠ j : ℕ in atTop, (j:ℝ)/(2*a)≤arrival a j ω := by
  let X (j : ℕ) (ω : ℕ→ℝ) : ℝ := stdPoissonInterarrival j ω
  have hi : Pairwise fun i j ↦ IndepFun (X i) (X j) stdExpSpace := by
    intro i j hij
    exact (iIndepFun_stdPoissonInterarrival.indepFun hij).comp measurable_coe_nnreal_real measurable_coe_nnreal_real
  have hd (j : ℕ) : IdentDistrib (X j) (X 0) stdExpSpace stdExpSpace :=
    (hasLaw_stdPoissonInterarrival j).identDistrib (hasLaw_stdPoissonInterarrival 0)
  have hint : Integrable (X 0) stdExpSpace := by
    simpa [X,Function.comp_def] using (hasLaw_stdPoissonInterarrival 0).integrable_comp
      (show Integrable (fun x : ℝ ↦ x) (expMeasure 1) from by simpa using TauCeti.Probability.integrable_pow_expMeasure (by norm_num : (0:ℝ)<1) 1)
  have hmean : ∫ ω, X 0 ω ∂stdExpSpace = 1 := by
    rw [(hasLaw_stdPoissonInterarrival 0).integral_eq,TauCeti.Probability.integral_id_expMeasure (by norm_num : (0:ℝ)<1),inv_one]
  filter_upwards [strong_law_ae_real X hint hi hd] with ω hω
  rw [hmean] at hω
  have H := (hω.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds (by norm_num : (1/2:ℝ)<1))
  filter_upwards [H] with j hj
  change 1/2 < (∑ i∈Finset.range (j+1), X i ω)/(↑(j+1):ℝ) at hj
  have hh := (lt_div_iff₀ (by positivity : 0<(↑(j+1):ℝ))).mp hj
  have he : (∑ i∈Finset.range (j+1), X i ω) =
      (TauCeti.Probability.arrival stdPoissonInterarrival (j+1) ω : ℝ) := by
    simp [X,TauCeti.Probability.arrival_def]
  rw [he] at hh
  unfold arrival
  apply (div_le_div_iff₀ (by positivity) ha).mpr
  push_cast at hh
  nlinarith

noncomputable def pointPath (R z : ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  ⟨fun w ↦ Disc2WidthPaths.mark z w,
    continuousOn_iff_continuous_domRestrict.mp
      (show ContinuousOn (Disc2WidthPaths.mark z) (Icc 0 R) from
        (Disc2WidthPaths.mark_continuousOn z).mono (fun _ hw ↦ hw.1))⟩

theorem pointPath_norm {R z : ℝ} (hR : 0<R) (hz : 0<z) :
    ‖pointPath R z‖≤exp (-z/R) := by
  rw [ContinuousMap.norm_le _ (exp_pos _).le]
  intro w
  change |Disc2WidthPaths.mark z w|≤_
  by_cases hw : 0<(w:ℝ)
  · rw [Disc2WidthPaths.mark,if_pos ⟨hz,hw⟩,abs_of_pos (exp_pos _)]
    apply exp_le_exp.mpr
    rw [neg_div,neg_div]
    exact neg_le_neg (div_le_div_of_nonneg_left hz.le hw w.property.2)
  · simp [Disc2WidthPaths.mark,hw,(exp_pos _).le]

/-- The infinite shot-noise series converges in the uniform norm on
every compact width interval, including its sharp endpoint zero. -/
theorem path_summable {R c : ℝ} (hR : 0<R) (hc : 0<c) (z : ℕ→ℝ)
    (hz : ∀ᶠ j : ℕ in atTop, c*j≤z j) :
    Summable (fun j ↦ pointPath R (z j)) := by
  have H := summable_geometric_of_lt_one (exp_pos (-c/R)).le
    (exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (neg_neg_of_pos hc) hR))
  apply Summable.of_norm_bounded_eventually_nat H
  filter_upwards [hz,eventually_gt_atTop (0:ℕ)] with j hj hj0
  have hZ : 0<z j := (mul_pos hc (by exact_mod_cast hj0)).trans_le hj
  refine (pointPath_norm hR hZ).trans ?_
  rw [← exp_nat_mul]
  apply exp_le_exp.mpr
  rw [neg_div]
  have h := div_le_div_of_nonneg_right hj hR.le
  linarith [show (j:ℝ)*(-c/R)= -(c*j/R) by ring]

theorem canonical_summable {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace, Summable (fun j ↦ pointPath R (arrival a j ω)) := by
  filter_upwards [arrival_growth ha] with ω hω
  apply path_summable hR (show 0<1/(2*a) by positivity)
  simpa [div_eq_mul_inv,mul_comm] using hω


theorem arrival_measurable (a : ℝ) (j : ℕ) :
    Measurable (arrival a j) := by
  unfold arrival
  exact (measurable_coe_nnreal_real.comp
    (TauCeti.Probability.measurable_arrival measurable_stdPoissonInterarrival (j+1))).div_const a

theorem pointPath_measurable (R : ℝ) : Measurable (pointPath R) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro w
  change Measurable (fun z : ℝ ↦ Disc2WidthPaths.mark z w)
  unfold Disc2WidthPaths.mark
  by_cases hw : 0<(w:ℝ)
  · simp only [hw,and_true]
    exact Measurable.ite (measurableSet_lt measurable_const measurable_id) (by fun_prop) measurable_const
  · simp [hw]

noncomputable def canonicalPath (a R : ℝ) (ω : ℕ→ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  ∑' j : ℕ, pointPath R (arrival a j ω)

theorem canonicalPath_aemeasurable {a R : ℝ} (ha : 0<a) (hR : 0<R) :
    AEMeasurable (canonicalPath a R) stdExpSpace := by
  apply aemeasurable_of_tendsto_metrizable_ae atTop
    (f := fun n ω ↦ ∑ j∈Finset.range n, pointPath R (arrival a j ω))
  · intro n
    exact (Finset.measurable_sum _ (fun j _ ↦ (pointPath_measurable R).comp (arrival_measurable a j))).aemeasurable
  · filter_upwards [canonical_summable ha hR] with ω hω
    exact hω.hasSum.tendsto_sum_nat


theorem exponential_summable {R c : ℝ} (hR : 0<R) (hc : 0<c) (z : ℕ→ℝ)
    (hz : ∀ᶠ j : ℕ in atTop, c*j≤z j) :
    Summable (fun j ↦ exp (-z j/R)) := by
  have H := summable_geometric_of_lt_one (exp_pos (-c/R)).le
    (exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (neg_neg_of_pos hc) hR))
  apply Summable.of_norm_bounded_eventually_nat H
  filter_upwards [hz] with j hj
  rw [Real.norm_of_nonneg (exp_pos _).le,← exp_nat_mul]
  apply exp_le_exp.mpr
  rw [neg_div]
  have h := div_le_div_of_nonneg_right hj hR.le
  linarith [show (j:ℝ)*(-c/R)= -(c*j/R) by ring]

/-- Conditional uniqueness of the continuous Poisson criterion, expressed
directly as a series of points at the first arrival plus fixed relative
arrival offsets. The offsets can be any nonnegative sequence of linear growth. -/
theorem shifted_path_unique {c R b : ℝ} (hc : 0<c) (hR : 0<R) (hb : 0<b)
    (z : ℕ→ℝ) (hz : ∀ j,0≤z j) (hg : ∀ᶠ j : ℕ in atTop,b*j≤z j) :
    ∀ᵐ x : ℝ ∂volume, 0<x →
      ∀ u v : Icc (0:ℝ) R,
        IsMaxOn (fun w : Icc (0:ℝ) R ↦ c*(w:ℝ)-(∑' j,pointPath R (x+z j)) w) univ u →
        IsMaxOn (fun w : Icc (0:ℝ) R ↦ c*(w:ℝ)-(∑' j,pointPath R (x+z j)) w) univ v → u=v := by
  let S (w : ℝ) := if 0<w then ∑' j, exp (-z j/w) else 0
  let B := 1+∑' j,exp (-z j/R)
  have hB : 0<B := by
    unfold B
    have H : 0 ≤ ∑' j, exp (-z j/R) := tsum_nonneg (fun j ↦ (exp_pos (-z j/R)).le)
    linarith
  have hS : ∀ w∈Icc 0 R, 0≤S w ∧ S w≤B := by
    intro w hw
    by_cases hw0 : 0<w
    · simp only [S,hw0,ite_true]
      refine ⟨tsum_nonneg (fun _ ↦ (exp_pos _).le),?_⟩
      have hle := (exponential_summable hw0 hb z hg).tsum_le_tsum
        (fun j ↦ exp_le_exp.mpr (by
          rw [neg_div,neg_div]
          exact neg_le_neg (div_le_div_of_nonneg_left (hz j) hw0 hw.2)))
        (exponential_summable hR hb z hg)
      unfold B
      linarith
    · simp [S,hw0,hB.le]
  filter_upwards [Disc2WidthUnique.ae_unique hc hR hB hS] with x hx hx0 u v hu hv
  have hsum : Summable (fun j ↦ pointPath R (x+z j)) :=
    path_summable hR hb _ (hg.mono (fun j hj ↦ by linarith))
  have he (w : Icc (0:ℝ) R) :
      c*(w:ℝ)-(∑' j,pointPath R (x+z j)) w=Disc2WidthUnique.contrast c S x w := by
    have hE := (ContinuousMap.evalCLM ℝ w).map_tsum hsum
    change (∑' j,pointPath R (x+z j)) w = ∑' j,Disc2WidthPaths.mark (x+z j) w at hE
    rw [hE]
    by_cases hw : 0<(w:ℝ)
    · simp only [Disc2WidthUnique.contrast,hw,ite_true,S]
      congr 1
      rw [← tsum_mul_left]
      apply tsum_congr
      intro j
      rw [Disc2WidthPaths.mark,if_pos ⟨by linarith [hz j],hw⟩,← exp_add]
      congr 1
      ring
    · have hwz : (w:ℝ)=0 := le_antisymm (le_of_not_gt hw) w.property.1
      simp [Disc2WidthUnique.contrast,hw,hwz,Disc2WidthPaths.mark_zero]
  apply Subtype.ext
  apply hx hx0 u v u.property v.property
  · intro w hw
    have H := hu (show (⟨w,hw⟩ : Icc (0:ℝ) R)∈univ from mem_univ _)
    change _ ≤ _ at H
    change c*w-(∑' j,pointPath R (x+z j)) ⟨w,hw⟩ ≤ c*(u:ℝ)-(∑' j,pointPath R (x+z j)) u at H
    rw [he u,he (⟨w,hw⟩ : Icc (0:ℝ) R)] at H
    exact H
  · intro w hw
    have H := hv (show (⟨w,hw⟩ : Icc (0:ℝ) R)∈univ from mem_univ _)
    change c*w-(∑' j,pointPath R (x+z j)) ⟨w,hw⟩ ≤ c*(v:ℝ)-(∑' j,pointPath R (x+z j)) v at H
    rw [he v,he (⟨w,hw⟩ : Icc (0:ℝ) R)] at H
    exact H


noncomputable def relative (a : ℝ) (j : ℕ) (ω : ℕ→ℝ) : ℝ :=
  (TauCeti.Probability.arrival stdPoissonInterarrival j ω : ℝ)/a

theorem relative_measurable (a : ℝ) (j : ℕ) : Measurable (relative a j) :=
  (measurable_coe_nnreal_real.comp
    (TauCeti.Probability.measurable_arrival measurable_stdPoissonInterarrival j)).div_const a

theorem relative_growth {a : ℝ} (ha : 0<a) :
    ∀ᵐ ω ∂stdExpSpace, ∀ᶠ j : ℕ in atTop, (1/(4*a))*j≤relative a j ω := by
  filter_upwards [arrival_growth ha] with ω hω
  obtain ⟨N,hN⟩ := eventually_atTop.mp hω
  apply eventually_atTop.mpr
  refine ⟨N+2,?_⟩
  intro j hj
  have hj1 : 1≤j := by omega
  have H := hN (j-1) (by omega)
  have he : j-1+1=j := by omega
  unfold arrival at H
  rw [he] at H
  unfold relative
  apply le_trans _ H
  have hcast : ((j-1:ℕ):ℝ)=(j:ℝ)-1 := by simpa only [Nat.cast_one] using Nat.cast_sub (R:=ℝ) hj1
  rw [hcast]
  have HJ : (2:ℝ)≤j := by exact_mod_cast (show 2≤j by omega)
  field_simp [ha.ne']
  linarith

noncomputable def splitCriterion (a c R : ℝ) (q : (ℕ→ℝ)×ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  ⟨fun w ↦ c*(w:ℝ),continuous_const.mul continuous_subtype_val⟩ -
    ∑' j,pointPath R (q.2+relative a j q.1)

theorem splitCriterion_aemeasurable {a c R : ℝ} (ha : 0<a) (hR : 0<R) :
    AEMeasurable (splitCriterion a c R) (stdExpSpace.prod (expMeasure a)) := by
  let := isProbabilityMeasure_expMeasure ha
  unfold splitCriterion
  apply aemeasurable_const.sub
  apply aemeasurable_of_tendsto_metrizable_ae atTop
    (f := fun n q ↦ ∑ j∈Finset.range n, pointPath R (q.2+relative a j q.1))
  · intro n
    exact (Finset.measurable_sum _ (fun j _ ↦ (pointPath_measurable R).comp
      (measurable_snd.add ((relative_measurable a j).comp measurable_fst)))).aemeasurable
  · have H : ∀ᵐ q ∂stdExpSpace.prod (expMeasure a),
        (∀ᶠ j : ℕ in atTop, (1/(4*a))*j≤relative a j q.1) ∧ 0<q.2 := by
      have h1 : ∀ᵐ q ∂stdExpSpace.prod (expMeasure a),
          ∀ᶠ j : ℕ in atTop, (1/(4*a))*j≤relative a j q.1 :=
        (Measure.quasiMeasurePreserving_fst.ae (relative_growth ha))
      have h2 : ∀ᵐ q ∂stdExpSpace.prod (expMeasure a),0<q.2 :=
        (Measure.quasiMeasurePreserving_snd.ae (TauCeti.Probability.ae_pos_expMeasure a))
      exact h1.and h2
    filter_upwards [H] with q hq
    exact (path_summable hR (show 0<1/(4*a) by positivity) _
      (hq.1.mono fun j hj ↦ by linarith [hq.2])).hasSum.tendsto_sum_nat

theorem split_unique {a c R : ℝ} (ha : 0<a) (hc : 0<c) (hR : 0<R) :
    ∀ᵐ q ∂stdExpSpace.prod (expMeasure a), ∀ u v : Icc (0:ℝ) R,
      IsMaxOn (splitCriterion a c R q : Icc (0:ℝ) R→ℝ) univ u →
      IsMaxOn (splitCriterion a c R q : Icc (0:ℝ) R→ℝ) univ v → u=v := by
  let := isProbabilityMeasure_expMeasure ha
  let bad : Set C(Icc (0:ℝ) R,ℝ) :=
    {f | ∃ s t, s≠t ∧ IsMaxOn f univ s ∧ IsMaxOn f univ t}
  have hbad : MeasurableSet bad := RateupArgmaxUnique.measurable_nonunique_max
  let M := stdExpSpace.prod (expMeasure a)
  have hM := splitCriterion_aemeasurable (c:=c) ha hR
  let F := hM.mk (splitCriterion a c R)
  have hF : Measurable F := hM.measurable_mk
  have he : splitCriterion a c R =ᵐ[M] F := hM.ae_eq_mk
  have hgood' : ∀ᵐ q ∂M, F q∉bad := by
    apply (Measure.ae_prod_iff_ae_ae (hbad.compl.preimage hF)).mpr
    filter_upwards [relative_growth ha,Measure.ae_ae_eq_curry_of_prod he] with ω hω heω
    have hz : ∀ j,0≤relative a j ω := fun j ↦ div_nonneg (by exact NNReal.coe_nonneg _) ha.le
    have H := shifted_path_unique hc hR (show 0<1/(4*a) by positivity) (fun j ↦ relative a j ω) hz hω
    have H' := (show expMeasure a ≪ volume from by
      rw [TauCeti.Probability.expMeasure_eq_withDensity]; exact withDensity_absolutelyContinuous _ _).ae_le H
    filter_upwards [H',TauCeti.Probability.ae_pos_expMeasure a,heω] with x hx hx0 hex
    change splitCriterion a c R (ω,x) = F (ω,x) at hex
    rw [← hex]
    intro hbad'
    obtain ⟨u,v,huv,hu,hv⟩ := hbad'
    apply huv
    exact hx hx0 u v hu hv
  filter_upwards [hgood',he] with q hq heq u v hu hv
  rw [← heq] at hq
  by_contra h
  exact hq ⟨u,v,h,hu,hv⟩


noncomputable def split (a : ℝ) (ω : ℕ→ℝ) : (ℕ→ℝ)×ℝ :=
  (fun j ↦ ω (j+1),ω 0/a)

theorem split_measurable (a : ℝ) : Measurable (split a) :=
  (measurable_pi_iff.mpr fun j ↦ measurable_pi_apply (j+1)).prodMk
    ((measurable_pi_apply (0:ℕ) : Measurable (fun ω : ℕ→ℝ ↦ ω 0)).div_const a)

theorem split_law {a : ℝ} (ha : 0<a) :
    stdExpSpace.map (split a)=stdExpSpace.prod (expMeasure a) := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let T : Set ℕ := {j | j≠0}
  have hi : IndepFun (fun ω : ℕ→ℝ ↦ fun j ↦ ω (j+1)) (fun ω ↦ ω 0/a) stdExpSpace := by
    rw [stdExpSpace_def]
    have hd : Disjoint T ({0}:Set ℕ) := by simp [T,Set.disjoint_singleton_right]
    have H := TauCeti.Probability.indepFun_domRestrict_infinitePi (fun _ : ℕ ↦ expMeasure 1) hd
    have hT : ∀ j : ℕ,j+1∈T := fun j ↦ by simp [T]
    have h0 : (0:ℕ)∈({0}:Set ℕ) := by simp
    exact H.comp
      (measurable_pi_iff.mpr fun j ↦ measurable_pi_apply (⟨j+1,hT j⟩ : T))
      ((measurable_pi_apply (⟨0,h0⟩ : ({0}:Set ℕ))).div_const a)
  unfold split
  rw [hi.map_prod_eq_prod_map_map
    ((measurable_pi_iff.mpr fun j ↦ measurable_pi_apply (j+1)).aemeasurable)
    (((measurable_pi_apply (0:ℕ) : Measurable (fun ω : ℕ→ℝ ↦ ω 0)).div_const a).aemeasurable)]
  have hT : stdExpSpace.map (fun (ω : ℕ→ℝ) j ↦ ω (j+1))=stdExpSpace := by
    rw [stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj (show Function.Injective (fun j : ℕ ↦ j+1) from fun i j h ↦ Nat.add_right_cancel h)]
  rw [hT]
  have hX : stdExpSpace.map (fun ω : ℕ→ℝ ↦ ω 0/a)=expMeasure a := by
    have H : (fun ω : ℕ→ℝ ↦ ω 0/a) = (fun x : ℝ ↦ a⁻¹*x) ∘ (fun ω : ℕ→ℝ ↦ ω 0) := by
      funext ω; simp [div_eq_mul_inv,mul_comm]
    rw [H,← Measure.map_map (show Measurable (fun x : ℝ ↦ a⁻¹*x) by fun_prop) (measurable_pi_apply (0:ℕ) : Measurable (fun ω : ℕ→ℝ ↦ ω 0)),stdExpSpace_def,
      Measure.infinitePi_map_eval,TauCeti.Probability.expMeasure_map_const_mul (inv_pos.mpr ha)]
    simp
  rw [hX]

noncomputable def canonicalCriterion (a c R : ℝ) (ω : ℕ→ℝ) : C(Icc (0:ℝ) R,ℝ) :=
  ⟨fun w ↦ c*(w:ℝ),continuous_const.mul continuous_subtype_val⟩-canonicalPath a R ω

theorem split_eq {a c R : ℝ} (ha : 0<a) :
    canonicalCriterion a c R =ᵐ[stdExpSpace] splitCriterion a c R ∘ split a := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  have hpos : ∀ᵐ ω ∂stdExpSpace,0<ω 0 := by
    have hl : HasLaw (fun ω : ℕ→ℝ ↦ ω 0) (expMeasure 1) stdExpSpace := by
      refine ⟨(measurable_pi_apply _).aemeasurable,?_⟩
      rw [stdExpSpace_def,Measure.infinitePi_map_eval]
    exact TauCeti.Probability.ae_pos_of_hasLaw_expMeasure hl
  filter_upwards [hpos] with ω hω
  have he (j : ℕ) : arrival a j ω=(split a ω).2+relative a j (split a ω).1 := by
    unfold arrival relative split
    rw [show j+1=1+j by omega,TauCeti.Probability.arrival_add]
    simp only [NNReal.coe_add,add_div]
    have h₁ : (TauCeti.Probability.arrival stdPoissonInterarrival 1 ω:ℝ)=ω 0 := by
      rw [TauCeti.Probability.arrival_def,Finset.sum_range_one,stdPoissonInterarrival_def]
      simp [hω,Real.coe_toNNReal _ hω.le]
    have h₂ : TauCeti.Probability.arrival (fun i ↦ stdPoissonInterarrival (1+i)) j ω =
        TauCeti.Probability.arrival stdPoissonInterarrival j (fun j ↦ ω (j+1)) := by
      simp only [TauCeti.Probability.arrival_def]
      apply Finset.sum_congr rfl
      intro i _
      simp [stdPoissonInterarrival_def,Nat.add_comm]
    rw [h₁,h₂]
  unfold canonicalCriterion canonicalPath splitCriterion
  simp only [Function.comp_apply,he]

/-- Compact-window uniqueness under the actual canonical exponential
product law, obtained by splitting off the first exponential arrival. -/
theorem canonical_unique {a c R : ℝ} (ha : 0<a) (hc : 0<c) (hR : 0<R) :
    ∀ᵐ ω ∂stdExpSpace,∀ u v : Icc (0:ℝ) R,
      IsMaxOn (canonicalCriterion a c R ω : Icc (0:ℝ) R→ℝ) univ u →
      IsMaxOn (canonicalCriterion a c R ω : Icc (0:ℝ) R→ℝ) univ v → u=v := by
  have hm : MeasurePreserving (split a) stdExpSpace (stdExpSpace.prod (expMeasure a)) :=
    ⟨split_measurable a,split_law ha⟩
  have H := hm.quasiMeasurePreserving.ae (split_unique ha hc hR)
  filter_upwards [H,split_eq (c:=c) (R:=R) ha] with ω hω he
  rw [he]
  exact hω

#print axioms canonical_unique
#print axioms split_unique
#print axioms shifted_path_unique
#print axioms canonicalPath_aemeasurable
#print axioms arrival_growth
#print axioms canonical_summable
end Asymptotics.Disc2WidthPoisson
end
