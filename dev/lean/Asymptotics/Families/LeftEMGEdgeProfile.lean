module
public import Asymptotics.Families.LeftEMGEdge
public import Asymptotics.Families.EMGLocal
import Mathlib.Analysis.Calculus.DerivativeTest
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGEdgeProfile
open EMGRegular
open UnivariateML.SkewLSGaussian

theorem ratio_gt_neg (z : ℝ) : -z<R z := by
  have h : 0<z+R z := by
    unfold R
    rw [show z+φ z/Φ z=(φ z+z*Φ z)/Φ z by field_simp [(cdf_pos z).ne']; ring]
    exact div_pos (phi_add_mul_cdf_pos z) (cdf_pos z)
  linarith

theorem ratio_strictAnti : StrictAnti R := by
  apply strictAnti_of_deriv_neg
  intro z
  rw [(R_deriv z).deriv,T]
  exact mul_neg_of_neg_of_pos (neg_neg_of_pos (R_pos z)) (by linarith [ratio_gt_neg z])

noncomputable def clearance {n : ℕ} (x : Fin n→ℝ) (t : ℝ) :=
  ∑ i,R (x i-t)

theorem clearance_cont {n : ℕ} (x : Fin n→ℝ) : Continuous (clearance x) := by
  unfold clearance
  apply continuous_finsetSum
  intro i _
  exact R_continuous.comp (continuous_const.sub continuous_id)

theorem clearance_strict {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) : StrictMono (clearance x) := by
  intro t v h
  unfold clearance
  apply Finset.sum_lt_sum
  · intro i _
    exact (ratio_strictAnti (sub_lt_sub_left h _)).le
  · exact ⟨⟨0,hn⟩,Finset.mem_univ _,ratio_strictAnti (sub_lt_sub_left h _)⟩

theorem clearance_bot {n : ℕ} (x : Fin n→ℝ) :
    Tendsto (clearance x) atBot (𝓝 0) := by
  have h (i : Fin n) : Tendsto (fun t : ℝ ↦ R (x i-t)) atBot (𝓝 0) :=
    R_tendsto.comp (by
      apply tendsto_atTop.mpr
      intro b
      filter_upwards [eventually_le_atBot (x i-b)] with t ht
      change b≤x i-t
      linarith)
  unfold clearance
  simpa only [Finset.sum_const_zero] using tendsto_finsetSum Finset.univ (fun i _ ↦ h i)

theorem clearance_top {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) :
    Tendsto (clearance x) atTop atTop := by
  apply tendsto_atTop.mpr
  intro b
  let i : Fin n := ⟨0,hn⟩
  filter_upwards [eventually_ge_atTop (b+x i)] with t ht
  calc
    b ≤ t-x i := by linarith
    _ ≤ R (x i-t) := by linarith [ratio_gt_neg (x i-t)]
    _ ≤ clearance x t := Finset.single_le_sum (fun j _ ↦ (R_pos (x j-t)).le) (Finset.mem_univ i)

theorem clearance_unique {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c : ℝ} (hc : 0<c) :
    ∃! t : ℝ,clearance x t=c := by
  obtain ⟨u,hu⟩ := ((clearance_bot x).eventually (Iio_mem_nhds hc)).exists
  obtain ⟨v,hv⟩ := ((clearance_top hn x).eventually (eventually_gt_atTop c)).exists
  have huv : u≤v := by
    by_contra! h
    have H := clearance_strict hn x h
    linarith
  obtain ⟨t,_,ht⟩ := intermediate_value_Icc huv (clearance_cont x).continuousOn
    (show c∈Icc (clearance x u) (clearance x v) from ⟨hu.le,hv.le⟩)
  exact ⟨t,ht,fun r hr ↦ (clearance_strict hn x).injective (hr.trans ht.symm)⟩

/-- The exact fixed-width and fixed-rate EMG contact objective after
the shift u=(location-reference)/sigma+rate*sigma. -/
noncomputable def objective {n : ℕ} (x : Fin n→ℝ) (c t : ℝ) :=
  c*t+∑ i,log (Φ (x i-t))

theorem objective_deriv {n : ℕ} (x : Fin n→ℝ) (c t : ℝ) :
    HasDerivAt (objective x c) (c-clearance x t) t := by
  unfold objective clearance
  have h (i : Fin n) : HasDerivAt (fun u ↦ log (Φ (x i-u))) (-R (x i-t)) t := by
    have H := ((cdf_hasDerivAt (x i-t)).comp t ((hasDerivAt_const t (x i)).sub (hasDerivAt_id t))).log (cdf_pos _).ne'
    convert H using 1
    · rfl
    · unfold R
      simp only [zero_sub,id_eq,mul_neg,neg_div,Function.comp_apply,mul_one]
  have H := ((hasDerivAt_id t).const_mul c).add (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ h i))
  convert H using 1
  · rfl
  · simp only [mul_one,Finset.sum_neg_distrib,sub_eq_add_neg]

theorem objective_strictConcave {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (c : ℝ) :
    StrictConcaveOn ℝ univ (objective x c) := by
  apply StrictAnti.strictConcaveOn_univ_of_deriv (continuous_iff_continuousAt.mpr fun t ↦ (objective_deriv x c t).continuousAt)
  intro t v h
  rw [(objective_deriv x c t).deriv,(objective_deriv x c v).deriv]
  exact sub_lt_sub_left (clearance_strict hn x h) _

theorem objective_max {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c : ℝ} (hc : 0<c) :
    ∃ t,clearance x t=c ∧ IsMaxOn (objective x c) univ t ∧
      ∀ u, IsMaxOn (objective x c) univ u → u=t := by
  obtain ⟨t,ht,hu⟩ := clearance_unique hn x hc
  have hmax : IsMaxOn (objective x c) univ t := by
    apply isMaxOn_univ_of_deriv (objective_deriv x c t).continuousAt
    · intro u hu
      exact (objective_deriv x c u).differentiableAt.differentiableWithinAt
    · intro u hu
      exact (objective_deriv x c u).differentiableAt.differentiableWithinAt
    · intro u hu
      rw [(objective_deriv x c u).deriv,← ht]
      exact sub_nonneg.mpr ((clearance_strict hn x hu).le)
    · intro u hu
      rw [(objective_deriv x c u).deriv,← ht]
      exact sub_nonpos.mpr ((clearance_strict hn x hu).le)
  refine ⟨t,ht,hmax,?_⟩
  intro u hU
  apply hu
  have hder := (hU.isLocalMax (by simp : univ∈𝓝 u)).hasDerivAt_eq_zero (objective_deriv x c u)
  linarith

theorem exact_profile {n : ℕ} (y : Fin n→ℝ) {a w : ℝ} (ha : 0<a) (hw : 0<w) (m t : ℝ) :
    (∑ i,logDensity (y i) (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1))=
      (∑ i,(log a-a*(y i-m)-(a*w)^2/2))+
      objective (fun i ↦ (y i-m)/w) ((n:ℝ)*a*w) t := by
  have he (i : Fin n) :
      logDensity (y i) (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1)=
      log a-a*(y i-m)-(a*w)^2/2+a*w*t+log (Φ ((y i-m)/w-t)) := by
    rw [LeftEMGEdge.edge_split ha hw one_pos]
    have hz : (1*(y i-m)-w*(t-a*w))/w-a*w/1=(y i-m)/w-t := by
      field_simp [hw.ne']; ring
    rw [hz]
    ring
  simp_rw [he]
  unfold objective
  rw [Finset.sum_add_distrib,Finset.sum_add_distrib,Finset.sum_const]
  simp only [Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

theorem emg_location_max {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {a w : ℝ} (ha : 0<a) (hw : 0<w) (m : ℝ) :
    ∃ t,IsMaxOn (fun t ↦ ∑ i,logDensity (y i) (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1)) univ t ∧
      ∀ u,IsMaxOn (fun t ↦ ∑ i,logDensity (y i) (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1)) univ u → u=t := by
  obtain ⟨t,ht,hmax,hu⟩ := objective_max hn (fun i ↦ (y i-m)/w) (show 0<(n:ℝ)*a*w by positivity)
  refine ⟨t,?_,?_⟩
  · intro u _
    simp only [exact_profile y ha hw m]
    exact add_le_add_right (hmax (mem_univ u)) _
  · intro u hU
    apply hu
    intro v _
    have H := hU (mem_univ v)
    simp only [exact_profile y ha hw m] at H
    exact le_of_add_le_add_left H

#print axioms emg_location_max
#print axioms objective_max
end Asymptotics.LeftEMGEdgeProfile
