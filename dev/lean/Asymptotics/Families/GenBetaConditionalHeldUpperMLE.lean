module

public import Asymptotics.Families.GenBetaConditionalHeldUpperConfine
public import Asymptotics.Families.GenBetaConditionalHeldLowerMLE

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalHeldUpperMLE
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalHeldUpperConfine
open GenBetaConditionalHeldLower (meanLL meanH meanLL_eq meanH_eq meanLL_continuous meanH_continuous compact_excludes_positive shift_dominated)
open GenBetaConditionalPowerMLE (domain held_eq)
open GenBetaConditionalHeldLowerMLE (line_concave physical_mean scaled_in_ball)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Strict violations of the two deterministic regular fit conditions
are measurable even when the parameter set is uncountable. -/
def bad (p : V) (r δ c : ℝ) (n : ℕ) : Set (Fin n→ℝ) :=
  {d | (∃ q∈positiveDomain, q 2=p 2 ∧ r≤dist q p ∧ meanLL d p-meanLL d q<δ) ∨
    (∃ q∈Metric.closedBall p r, c<‖meanH d q+op (information p)‖)}

theorem bad_open (p : V) (r δ c : ℝ) (n : ℕ) : IsOpen (bad p r δ c n) := by
  have heq : bad p r δ c n =
    (⋃ q ∈ {q : V | q∈positiveDomain ∧ q 2=p 2 ∧ r≤dist q p}, {d : Fin n→ℝ | meanLL d p-meanLL d q<δ}) ∪
      (⋃ q ∈ Metric.closedBall p r, {d : Fin n→ℝ | c<‖meanH d q+op (information p)‖}) := by
    ext d
    simp only [bad,mem_setOf_eq,mem_union,mem_iUnion,exists_prop]
    constructor
    · rintro (⟨q,hq,h2,hr,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,⟨hq,h2,hr⟩,h⟩
      · exact Or.inr ⟨q,hq,h⟩
    · rintro (⟨q,⟨hq,h2,hr⟩,h⟩|⟨q,hq,h⟩)
      · exact Or.inl ⟨q,hq,h2,hr,h⟩
      · exact Or.inr ⟨q,hq,h⟩
  rw [heq]
  apply IsOpen.union
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt ((meanLL_continuous p).sub (meanLL_continuous q)) continuous_const
  · exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦
      isOpen_lt continuous_const ((meanH_continuous q).add continuous_const).norm

/-- Ordinary GenBetaPowerLocal confinement and uniform Hessian control jointly,
on a fixed ball within the positive parameter domain. -/
theorem iid_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1) (s : IIDSample P (law p))
    {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
      Tendsto (fun n ↦ P {w | (fun i : Fin n ↦ s.obs i w)∈bad p r δ c n}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hrh,hH⟩ := (GenBetaPowerLocal.localLikelihood hp).uniform_hessian_near_truth s
    (op (information p)) (GenBetaPowerLocal.mean_hessian hp) hc
  obtain ⟨K,hK,hKD,hpK,d,hd,hE⟩ := confines_held_upper hp ha s
  let A := K∩{q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh := h.2
    change r≤dist p p at hh
    rw [dist_self] at hh
    exact hr.not_ge hh
  obtain ⟨d',hd',hE'⟩ := compact_excludes_positive hp s hK hKD hpK hA inter_subset_left hpA
  obtain ⟨G,hG,hGap⟩ := hE.union hE'
  let δ := min d d'
  refine ⟨r,hr,(fun q hq ↦ ((GenBetaPowerLocal.localLikelihood hp).ball_subset (Metric.closedBall_subset_closedBall hrh hq)).1),
    δ,lt_min hd hd',?_⟩
  have HT := hG.add hH
  rw [zero_add] at HT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds HT (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  rcases hw with ⟨q,hq,hq2,hrq,hlt⟩|⟨q,hq,hlt⟩
  · left
    intro hgood
    have hmem : q∈{q | q∈positiveDomain ∧ q 2=p 2 ∧ q∉K}∪A := by
      by_cases hqK : q∈K
      · exact Or.inr ⟨hqK,hrq⟩
      · exact Or.inl ⟨hq,hq2,hqK⟩
    have H := hGap n w hgood q hmem
    rw [meanLL_eq,meanLL_eq] at hlt
    exact hlt.not_ge H.le
  · right
    refine ⟨q,hq,?_⟩
    rw [meanH_eq] at hlt
    exact hlt.le


/-- Whole-domain confinement and curvature hold after deleting the
minimum and shifting. The ordinary iid proof is transferred through
the subunit density domination, not by pretending the residuals iid. -/
theorem residual_good {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (s : IIDSample P (physicalLaw 0 p)) {c : ℝ} (hc : 0<c) :
    ∃ r>0,Metric.closedBall p r⊆positiveDomain ∧ ∃ δ>0,
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      (fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w))∈bad p r δ c n}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (physicalLaw 0 p) := physicalLaw_probability hp.1 0
  let ss := logSample p s
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := iid_good hp ha ss hc
  refine ⟨r,hr,hrD,δ,hδ,?_⟩
  let A (n : ℕ) := (fun d : Fin n→ℝ ↦ fun i ↦ log (d i)) ⁻¹' bad p r δ c n
  have hA (n : ℕ) : MeasurableSet (A n) :=
    (bad_open p r δ c n).measurableSet.preimage (Measurable.of_eval fun i ↦ measurable_log.comp (measurable_pi_apply i))
  have hT : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ physicalLaw 0 p)) (A n)) atTop (𝓝 0) := by
    apply hgood.congr'
    filter_upwards with n
    rw [← SupportDeletedDomination.data_law s n,Measure.map_apply_of_aemeasurable (SupportDeletedDomination.data_aemeasurable s n) (hA n)]
    congr 1
    ext w
    change (fun i : Fin n ↦ ss.obs i w)∈bad p r δ c n ↔ (fun i : Fin n ↦ s.obs i w)∈A n
    simp only [A,mem_preimage]
    simp_rw [show ∀ i : ℕ,ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
  exact SupportDeletedDomination.transfer_events ((GenBetaEdge.edge hp.1).1) (shift_dominated hp.1 ha) s A hT


/-- An interior local fit in the curvature ball is global on the entire
held slice if the complementary mean likelihood gap is positive. -/
theorem global_of_good {p : V} (hp : p∈GenBetaPowerLocal.domain) {r δ : ℝ}
    (hr : 0<r) (hδ : 0<δ) (hrD : Metric.closedBall p r⊆positiveDomain)
    {n : ℕ} (hn : 0<n) (e : Fin k ↪ Fin 3) (d : Fin n→ℝ) (he2 : (2:Fin 3)∉range e)
    (hgood : d∉bad p r δ ((Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2) n)
    (v : F) (hv : scaledNuisance p e (n+1) v∈Metric.closedBall p r)
    (hmax : IsLocalMax (fun u : F ↦ meanLL d (scaledNuisance p e (n+1) u)) v) :
    IsMaxOn (fun u : F ↦ meanLL d (scaledNuisance p e (n+1) u))
      (domain p e (n+1)) v := by
  let Q (u : F) := meanLL d (scaledNuisance p e (n+1) u)
  have hH (q : V) (hq : q∈Metric.closedBall p r) :
      ‖meanH d q+op (GenBetaPowerLocal.information p)‖≤(Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2 :=
    le_of_not_gt fun h ↦ hgood (Or.inr ⟨q,hq,h⟩)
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
    have H : δ≤meanLL d p-Q u := le_of_not_gt fun h ↦ hgood (Or.inl ⟨_,hu,held_eq p e (n+1) u he2,hh',h⟩)
    have hpv' : meanLL d p≤Q v := by simpa [Q,scaledNuisance] using hpv
    exact (show Q u≤meanLL d p by linarith).trans hpv'



/-- Upper-shape-held GenBeta: the genuine global
conditional nuisance MLE on the full positive held/free slice,
after deletion of the unique minimum. No compact cap is imposed
on the candidate and no iid assumption is made on the residual sample. -/
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he2 : (2:Fin 3)∉range e) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax⟩ := GenBetaConditionalFreeFit.physical_fit hp ha e s
  let c := (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2
  have hc : 0<c := half_pos (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).positive
  obtain ⟨r,hr,hrD,δ,hδ,hgood⟩ := residual_good hp ha s hc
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
  have hB : scaledNuisance p e (n+1) (m (n+1) w)∈Metric.closedBall p r :=
    not_not.mp (fun h ↦ hh (Or.inl (Or.inr h)))
  have hL : scaledNuisance p e (n+1) (m (n+1) w)∈positiveDomain ∧
      ∃ j : Fin (n+1),s.obs j w=Threshold.sampleMin s (n+1) w ∧
        (∀ i : Fin (n+1),i≠j → Threshold.sampleMin s (n+1) w<s.obs i w) ∧
        IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
          log (density (Threshold.sampleMin s (n+1) w) (scaledNuisance p e (n+1) v) (s.obs i w))) (m (n+1) w) :=
    not_not.mp (fun h ↦ hh (Or.inl (Or.inl h)))
  obtain ⟨hD,j,hj,hstrict,hM⟩ := hL
  let d := fun i : Fin n ↦ log (s.obs (j.succAbove i) w-s.obs j w)
  have hG : d∉bad p r δ c n := fun h ↦ hh (Or.inr ⟨j,fun i ↦ hj.symm ▸ hstrict _ (Fin.succAbove_ne j i),h⟩)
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
  have H := global_of_good hp hr hδ hrD hn e d he2 hG (m (n+1) w) hB hQ
  apply hw
  refine ⟨hD,j,hj,hstrict,?_⟩
  intro v hv
  have H' := H hv
  change Q v≤Q (m (n+1) w) at H'
  change J v≤J (m (n+1) w)
  apply (mul_le_mul_iff_right₀ hn0).mp
  rw [he,he]
  exact sub_le_sub_right H' _


end Asymptotics.GenBetaConditionalHeldUpperMLE
