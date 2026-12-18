module

public import Asymptotics.Families.GenBetaConditionalHeldLower
public import Asymptotics.Families.NSBetaConditionalJointFit
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalHeldLowerMLE
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalHeldLower
open GenBetaConditionalPowerMLE (domain held_eq)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The Hessian event gives concavity on every line within the ball. -/
theorem line_concave {p : V} (hp : p∈GenBetaPowerLocal.domain) {r : ℝ}
    (hrD : Metric.closedBall p r⊆positiveDomain) {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    (H : ∀ q∈Metric.closedBall p r,‖meanH d q+op (GenBetaPowerLocal.information p)‖≤
      (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2)
    {x y : V} (hx : x∈Metric.closedBall p r) (hy : y∈Metric.closedBall p r) :
    ConcaveOn ℝ (Icc 0 1) (fun t : ℝ ↦ meanLL d (x+t•(y-x))) := by
  let a (t : ℝ) := x+t•(y-x)
  let u := y-x
  let f (t : ℝ) := meanLL d (a t)
  let g (t : ℝ) := (n:ℝ)⁻¹*⟪∑ i : Fin n,GenBetaPowerLocal.score (d i) (a t),u⟫
  let h (t : ℝ) := ⟪meanH d (a t) u,u⟫
  have hm (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : a t∈Metric.closedBall p r := by
    have he : a t=(1-t)•x+t•y := by unfold a; module
    rw [he]
    exact (convex_closedBall p r) hx hy (by linarith [ht.2]) ht.1 (by ring)
  have hd (t : ℝ) : HasDerivAt a u t := by
    simpa [a,u] using ((hasDerivAt_id t).smul_const (y-x)).const_add x
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    have hd' (i : Fin n) : HasDerivAt (fun t ↦ GenBetaPowerLocal.logDensity (d i) (a t))
        ⟪GenBetaPowerLocal.score (d i) (a t),u⟫ t := by
      simpa [Function.comp_def] using (hasFDerivAt_logDensity (hrD (hm t ht)) (d i)).comp_hasDerivAt t (hd t)
    have H' := (HasDerivAt.fun_sum (u:=Finset.univ) fun i _ ↦ hd' i).const_mul ((n:ℝ)⁻¹)
    convert H' using 1
    · rfl
    · unfold g
      rw [sum_inner]
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (h t) t := by
    have hd' (i : Fin n) : HasDerivAt (fun t ↦ GenBetaPowerLocal.score (d i) (a t)) (GenBetaPowerLocal.hessian (d i) (a t) u) t := by
      simpa [Function.comp_def] using (hasFDerivAt_score (hrD (hm t ht)) (d i)).comp_hasDerivAt t (hd t)
    have hh : HasDerivAt (fun t ↦ ∑ i : Fin n,GenBetaPowerLocal.score (d i) (a t)) (∑ i : Fin n,GenBetaPowerLocal.hessian (d i) (a t) u) t := HasDerivAt.fun_sum fun i _ ↦ hd' i
    have H' := (hh.inner ℝ (hasDerivAt_const t u)).const_mul ((n:ℝ)⁻¹)
    convert H' using 1
    simp [h,meanH,ContinuousLinearMap.smul_apply,ContinuousLinearMap.sum_apply,real_inner_smul_left,sum_inner]
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : h t≤0 := by
    let J := op (GenBetaPowerLocal.information p)
    let B := meanH d (a t)
    let I := Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef
    have H' := H (a t) (hm t ht)
    have H'' : |⟪(B+J) u,u⟫|≤I.curvature/2*‖u‖^2 := by
      calc
        _ ≤ ‖(B+J) u‖*‖u‖ := by simpa only [Real.norm_eq_abs] using (norm_inner_le_norm (𝕜:=ℝ) ((B+J) u) u)
        _ ≤ (‖B+J‖*‖u‖)*‖u‖ := mul_le_mul_of_nonneg_right (ContinuousLinearMap.le_opNorm _ _) (norm_nonneg _)
        _ ≤ I.curvature/2*‖u‖^2 := by
          rw [pow_two,← mul_assoc]
          exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right H' (norm_nonneg _)) (norm_nonneg _)
    have Hlower := I.lower u
    change I.curvature*‖u‖^2≤⟪J u,u⟫ at Hlower
    rw [ContinuousLinearMap.add_apply,inner_add_left] at H''
    change ⟪B u,u⟫≤0
    linarith [le_abs_self (⟪B u,u⟫+⟪J u,u⟫),mul_nonneg I.positive.le (sq_nonneg ‖u‖)]
  apply concaveOn_of_hasDerivWithinAt2_nonpos (convex_Icc _ _) (f':=g) (f'':=h)
  · exact fun t ht ↦ (hf t ht).continuousAt.continuousWithinAt
  · exact fun t ht ↦ (hf t (interior_subset ht)).hasDerivWithinAt
  · exact fun t ht ↦ (hg t (interior_subset ht)).hasDerivWithinAt
  · exact fun t ht ↦ hb t (interior_subset ht)

/-- An interior local fit in the curvature ball is global on any slice
`S` of the positive domain on which the complementary mean likelihood gap is
positive. Holds and caps only change `S`. -/
theorem global_of_good {p : V} (hp : p∈GenBetaPowerLocal.domain) {r δ : ℝ}
    (hr : 0<r) (hδ : 0<δ) (hrD : Metric.closedBall p r⊆positiveDomain)
    {n : ℕ} (hn : 0<n) (e : Fin k ↪ Fin 3) (d : Fin n→ℝ) (S : Set V)
    (hfar : ∀ u : F, scaledNuisance p e (n+1) u∈S → r≤dist (scaledNuisance p e (n+1) u) p →
      δ≤meanLL d p-meanLL d (scaledNuisance p e (n+1) u))
    (hH : ∀ q∈Metric.closedBall p r,‖meanH d q+op (GenBetaPowerLocal.information p)‖≤
      (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2)
    (v : F) (hv : scaledNuisance p e (n+1) v∈Metric.closedBall p r)
    (hmax : IsLocalMax (fun u : F ↦ meanLL d (scaledNuisance p e (n+1) u)) v) :
    IsMaxOn (fun u : F ↦ meanLL d (scaledNuisance p e (n+1) u))
      {u | scaledNuisance p e (n+1) u∈S} v := by
  let Q (u : F) := meanLL d (scaledNuisance p e (n+1) u)
  have hball (u : F) (hu : scaledNuisance p e (n+1) u∈Metric.closedBall p r) : Q u≤Q v := by
    let a (t : ℝ) := v+t•(u-v)
    have ha (t : ℝ) : scaledNuisance p e (n+1) (a t)=
        scaledNuisance p e (n+1) v+t•(scaledNuisance p e (n+1) u-scaledNuisance p e (n+1) v) := by
      unfold a scaledNuisance
      rw [map_add,map_smul,map_sub]
      module
    have hc : ConcaveOn ℝ (Icc 0 1) (Q ∘ a) := by
      have H := line_concave hp hrD hn d hH hv hu
      convert H using 1
      funext t
      exact congrArg (meanLL d) (ha t)
    have hlim : Tendsto a (𝓝 (0:ℝ)) (𝓝 v) := by
      have H : Continuous a := by unfold a; fun_prop
      have HH := H.continuousAt (x:=0)
      rw [ContinuousAt,show a 0=v by simp [a]] at HH
      exact HH
    have hL : IsLocalMax (Q ∘ a) 0 := by
      have H := hlim.eventually hmax
      change ∀ᶠ t in 𝓝 (0:ℝ),Q (a t)≤Q (a 0)
      rw [show a 0=v by simp [a]]
      exact H
    have h := NSBetaConditionalJointFit.local_max_global hc (by norm_num : (0:ℝ)∈Icc 0 1) hL
      (show (1:ℝ)∈Icc 0 1 by norm_num)
    simpa [Q,a,Function.comp_def] using h
  have hpball : scaledNuisance p e (n+1) (0:F)∈Metric.closedBall p r := by
    simp [scaledNuisance,hr.le]
  have hpv := hball 0 hpball
  intro u hu
  by_cases hh : scaledNuisance p e (n+1) u∈Metric.closedBall p r
  · exact hball u hh
  · have hh' : r≤dist (scaledNuisance p e (n+1) u) p := (lt_of_not_ge hh).le
    have H : δ≤meanLL d p-Q u := hfar u hu hh'
    have hpv' : meanLL d p≤Q v := by simpa [Q,scaledNuisance] using hpv
    exact (show Q u≤meanLL d p by linarith).trans hpv'



/-- Reindex the retained observations by the complement of the
deleted index. -/
theorem sum_residual {n : ℕ} (j : Fin (n+1)) (f : Fin (n+1)→ℝ) :
    ∑ i ∈ Finset.univ.erase j,f i = ∑ i : Fin n,f (j.succAbove i) := by
  have H := Fin.sum_univ_succAbove f j
  have H' := Finset.sum_erase_add (s:=Finset.univ) (f:=f) (Finset.mem_univ j)
  linarith

theorem physical_mean {p : V} (e : Fin k ↪ Fin 3) {n : ℕ} (hn : 0<n)
    (d : Fin (n+1)→ℝ) (j : Fin (n+1)) (m : ℝ)
    (hstrict : ∀ i,i≠j → m<d i) (v : F) :
    (n:ℝ)⁻¹*(∑ i ∈ Finset.univ.erase j,
      log (density m (scaledNuisance p e (n+1) v) (d i))) =
      meanLL (fun i : Fin n ↦ log (d (j.succAbove i)-m)) (scaledNuisance p e (n+1) v)-
      (n:ℝ)⁻¹*∑ i : Fin n, log (d (j.succAbove i)-m) := by
  rw [sum_residual]
  unfold meanLL
  rw [← mul_sub,← Finset.sum_sub_distrib]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  rw [density,ite_eq_left (hstrict _ (Fin.succAbove_ne j i)),log_exp]

theorem scaled_in_ball {p : V} (e : Fin k ↪ Fin 3)
    {m : ℕ→Ω→F} {L : Measure F} [IsProbabilityMeasure L]
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P) L)
    {r : ℝ} (hr : 0<r) :
    Tendsto (fun n ↦ P {w | scaledNuisance p e n (m n w)∉Metric.closedBall p r}) atTop (𝓝 0) := by
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hT,hs.eventually (eventually_gt_atTop (R/r)),eventually_gt_atTop (0:ℕ)] with n hT hS hn
  apply (measure_mono ?_).trans_lt hT
  intro w hw
  by_contra hh
  have hh' : ‖m n w‖≤R := le_of_not_gt hh
  apply hw
  rw [Metric.mem_closedBall,dist_eq_norm,GenBetaConditionalFreeContrast.scaled_norm p e hn]
  have h := (div_lt_iff₀ hr).mp hS
  exact (div_le_iff₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn))).mpr (by linarith)

/-- The global deleted conditional nuisance MLE on a slice `S` of the
positive domain, from a residual bad event whose complement gives the
far gap on `S` and the curvature bound on a ball inside `S`. -/
theorem physical_fit_of {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) (S : Set V) {r δ : ℝ}
    (hr : 0<r) (hrS : Metric.closedBall p r⊆S) (hrD : Metric.closedBall p r⊆positiveDomain)
    (hδ : 0<δ) (B : (n : ℕ) → Set (Fin n→ℝ))
    (hB : ∀ n (d : Fin n→ℝ), d∉B n →
      (∀ u : F, scaledNuisance p e (n+1) u∈S → r≤dist (scaledNuisance p e (n+1) u) p →
        δ≤meanLL d p-meanLL d (scaledNuisance p e (n+1) u)) ∧
      ∀ q∈Metric.closedBall p r,‖meanH d q+op (GenBetaPowerLocal.information p)‖≤
        (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2)
    (hgood : Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      (fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w))∈B n}) atTop (𝓝 0)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (m n w)∈S ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w)))
            {v | scaledNuisance p e n v∈S} (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax⟩ := GenBetaConditionalFreeFit.physical_fit hp ha e s
  have hball := scaled_in_ball (p:=p) e hlim hr
  refine ⟨m,hm,hlim,?_⟩
  apply (tendsto_add_atTop_iff_nat 1).mp
  have HT := ((hmax.comp (tendsto_add_atTop_nat 1)).add (hball.comp (tendsto_add_atTop_nat 1))).add hgood
  simp only [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds HT
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans (measure_mono ?_) ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hh
  have hBall : scaledNuisance p e (n+1) (m (n+1) w)∈Metric.closedBall p r :=
    not_not.mp (fun h ↦ hh (Or.inl (Or.inr h)))
  have hL : scaledNuisance p e (n+1) (m (n+1) w)∈positiveDomain ∧
      ∃ j : Fin (n+1),s.obs j w=Threshold.sampleMin s (n+1) w ∧
        (∀ i : Fin (n+1),i≠j → Threshold.sampleMin s (n+1) w<s.obs i w) ∧
        IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
          log (density (Threshold.sampleMin s (n+1) w) (scaledNuisance p e (n+1) v) (s.obs i w))) (m (n+1) w) :=
    not_not.mp (fun h ↦ hh (Or.inl (Or.inl h)))
  obtain ⟨_,j,hj,hstrict,hM⟩ := hL
  let d := fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w)
  have hG : d∉B n := fun h ↦ hh (Or.inr ⟨j,fun i ↦ hj.symm ▸ hstrict _ (Fin.succAbove_ne j i),h⟩)
  let J (v : F) := ∑ i ∈ Finset.univ.erase j,
    log (density (Threshold.sampleMin s (n+1) w) (scaledNuisance p e (n+1) v) (s.obs i w))
  let Q (v : F) := meanLL d (scaledNuisance p e (n+1) v)
  have he (v : F) : (n:ℝ)⁻¹*J v = Q v-(n:ℝ)⁻¹*∑ i,d i := by
    have H := physical_mean (p:=p) e hn (fun i : Fin (n+1) ↦ s.obs i w) j
      (Threshold.sampleMin s (n+1) w) hstrict v
    unfold J Q d
    rw [← hj] at H ⊢
    exact H
  have hn0 : 0<(n:ℝ)⁻¹ := inv_pos.mpr (Nat.cast_pos.mpr hn)
  have hQ : IsLocalMax Q (m (n+1) w) := by
    filter_upwards [hM] with v hv
    change J v≤J (m (n+1) w) at hv
    change Q v≤Q (m (n+1) w)
    have H := mul_le_mul_of_nonneg_left hv hn0.le
    rw [he,he] at H
    exact (sub_le_sub_iff_right _).mp H
  have H := global_of_good hp hr hδ hrD hn e d S (hB n d hG).1 (hB n d hG).2 (m (n+1) w) hBall hQ
  apply hw
  refine ⟨hrS hBall,j,hj,hstrict,?_⟩
  intro v hv
  have H' := H hv
  change Q v≤Q (m (n+1) w) at H'
  change J v≤J (m (n+1) w)
  apply (mul_le_mul_iff_right₀ hn0).mp
  rw [he,he]
  exact sub_le_sub_right H' _

/-- First-shape-held GenBeta: the genuine global
conditional nuisance MLE on the full positive held/free slice,
after deletion of the unique minimum. No compact cap is imposed
on the candidate and no iid assumption is made on the residual sample. -/
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he1 : (1:Fin 3)∉range e) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := residual_good hp ha s
    (half_pos (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).positive)
  exact physical_fit_of hp ha e s positiveDomain hr hrD hrD hδ
    (fun n ↦ bad p r δ ((Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2) n)
    (fun n d hd ↦
    ⟨fun u hu hr' ↦ le_of_not_gt fun h ↦ hd (Or.inl ⟨_,hu,held_eq p e (n+1) u he1,hr',h⟩),
      fun q hq ↦ le_of_not_gt fun h ↦ hd (Or.inr ⟨q,hq,h⟩)⟩) hgood

end Asymptotics.GenBetaConditionalHeldLowerMLE
