module

public import Asymptotics.Families.ParetoClanConditionalScore
public import Asymptotics.Families.ParetoClanCriticalJoint
public import Asymptotics.Families.SupportConditionalLog
public import Asymptotics.Families.NSBetaConditionalStatistics
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.ParetoClanConditionalUnitContrast

open ParetoClanEdgeScore ParetoClanMixed ParetoClanCriticalJoint ParetoClanConditionalScore
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def kernel (p q : V) (d : ℝ) :=
  GB2.logDensity (log d) q-GB2.logDensity (log d) p

noncomputable def fixedContrast (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) (v : F) :=
  ∑ i : Fin n,kernel p (scaledNuisance p e n v) (s.obs i w)

noncomputable def conditionalContrast (p : V) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) (v : F) :=
  let q := scaledNuisance p e n v
  (∑ i : Fin n,kernel p q (s.obs i w-Threshold.sampleMin s n w))-
    (GB2.logDensity 0 q-GB2.logDensity 0 p)

theorem no_ties {p : V} (s : IIDSample P (distanceLaw p)) :
    ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w) := by
  let ν := distanceLaw p
  have hpair (i j : ℕ) (hij : i≠j) : ∀ᵐ w ∂P,s.obs i w≠s.obs j w := by
    let D := {z : ℝ × ℝ | z.1=z.2}
    have hD : MeasurableSet D := (isClosed_eq continuous_fst continuous_snd).measurableSet
    have hnull : (ν.prod ν) D=0 := by
      apply Measure.measure_prod_null_of_ae_null hD
      apply ae_of_all
      intro x
      have he : Prod.mk x ⁻¹' D={x} := by ext y; simp [D,eq_comm]
      change ν (Prod.mk x ⁻¹' D)=0
      rw [he]
      exact withDensity_absolutelyContinuous _ _ (measure_singleton x)
    have hi := (s.independent.indepFun hij).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hi
    rw [ae_iff]
    simp only [not_not]
    rw [← hnull,← hi,Measure.map_apply_of_aemeasurable
      ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD]
    rfl
  have hall : ∀ᵐ w ∂P,∀ i j : ℕ,i≠j → s.obs i w≠s.obs j w := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    by_cases h : i=j
    · exact ae_of_all _ fun _ hh ↦ False.elim (hh h)
    · exact (hpair i j h).mono fun _ hw _ ↦ hw
  exact hall.mono fun w hw i j h ↦ by by_contra h'; exact hw i j h' h

theorem sample_good {p : V} (hp : p∈GB2.domain) (s : IIDSample P (distanceLaw p))
    {n : ℕ} (hn : 0<n) : ∀ᵐ w ∂P,∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,0<s.obs i w) ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr (ParetoClanFractionalScore.edge_law hp).distance_pos
  filter_upwards [hpos,no_ties s] with w hw ht
  have hm := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
  rw [← Threshold.sampleMin_eq_fin s hn] at hm
  obtain ⟨j,hj⟩ := hm.2
  refine ⟨j,hj,fun i ↦ hw i,fun i hi ↦ lt_of_le_of_ne (hm.1 i) ?_⟩
  rw [← hj]
  exact fun h ↦ hi (Fin.ext (ht h.symm))

theorem scaled_norm (p : V) (e : Fin k ↪ Fin 4) {n : ℕ} (hn : 0<n) (v : F) :
    ‖scaledNuisance p e n v-p‖=‖v‖/sqrt (n:ℝ) := by
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  unfold scaledNuisance
  rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs),
    (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v]
  ring


/-- Compact parameter segment around the truth. -/
theorem scaled_near {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    {r : ℝ} (hr : 0<r) (M ε : ℝ) (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∀ v : F,‖v‖≤M →
      scaledNuisance p e n v∈Metric.closedBall p r ∧
      |GB2.logDensity 0 (scaledNuisance p e n v)-GB2.logDensity 0 p|<ε := by
  have hcont := (GB2.hasFDerivAt_logDensity hp 0).continuousAt
  have H : {q : V | q∈Metric.closedBall p r ∧
      |GB2.logDensity 0 q-GB2.logDensity 0 p|<ε}∈𝓝 p := by
    have H2 := Metric.closedBall_mem_nhds p hr
    have H3 := hcont.tendsto (Metric.ball_mem_nhds (GB2.logDensity 0 p) hε)
    apply mem_of_superset (inter_mem H2 H3)
    intro q hq
    exact ⟨hq.1,by simpa [Metric.mem_ball,Real.dist_eq] using hq.2⟩
  obtain ⟨r',hr',hsub⟩ := Metric.mem_nhds_iff.mp H
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/r')),eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro v hv
  apply hsub
  rw [Metric.mem_ball,dist_eq_norm,scaled_norm p e hn0]
  apply (div_lt_iff₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn0))).mpr
  have hh := (div_lt_iff₀ hr').mp hn
  linarith

theorem mixed_bound {S : Set V} (hSD : S⊆GB2.domain) {C : ℝ} (hC : 0≤C)
    (H : ∀ i q, q∈S → ∀ x y : ℝ,
      |GB2.score (log x) q i-GB2.score (log y) q i|≤C*|log x-log y|)
    {p q : V} (hseg : ∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S) (x y : ℝ) :
    |kernel p q x-kernel p q y|≤4*C*‖q-p‖ *|log x-log y| := by
  have HH := ParetoClanMixedUniform.mixedContrast_bound (n:=1) (fun _ ↦ y) p q (x-y)
    hSD hseg (mul_nonneg hC (abs_nonneg (log x-log y)))
    (by intro v hv i; simpa using H i v hv x y)
  unfold ParetoClanMixedUniform.mixedContrast at HH
  simp only [Fin.sum_univ_one,add_sub_cancel] at HH
  unfold kernel
  convert HH using 1 <;> ring

/-- On data with a unique positive minimum, the difference is exactly
the retained mixed shifts minus the deleted original log contrast. -/
theorem conditional_difference {p q : V} {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hj : d j=m) :
    ((∑ i,kernel p q (d i-m))-(GB2.logDensity 0 q-GB2.logDensity 0 p))-
      (∑ i,kernel p q (d i)) =
      (∑ i ∈ Finset.univ.erase j,(kernel p q (d i-m)-kernel p q (d i)))-kernel p q m := by
  have h1 := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ kernel p q (d i-m)) (Finset.mem_univ j)
  have h2 := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ kernel p q (d i)) (Finset.mem_univ j)
  rw [← h1,← h2,Finset.sum_sub_distrib,hj,sub_self]
  simp [kernel]
  ring


theorem difference_bound {S : Set V} (hSD : S⊆GB2.domain) {C : ℝ} (hC : 0≤C)
    (H : ∀ i q, q∈S → ∀ x y : ℝ,
      |GB2.score (log x) q i-GB2.score (log y) q i|≤C*|log x-log y|)
    {p q : V} (hseg : ∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hm : 0<m) (hj : d j=m) (hd : ∀ i,i≠j → m<d i) :
    |((∑ i,kernel p q (d i-m))-(GB2.logDensity 0 q-GB2.logDensity 0 p))-
      (∑ i,kernel p q (d i))|≤
      4*C*‖q-p‖ * (|∑ i ∈ Finset.univ.erase j,(log (d i-m)-log (d i))| + |log m|)+
      |GB2.logDensity 0 q-GB2.logDensity 0 p| := by
  rw [conditional_difference d j hj]
  have hsum := (Finset.abs_sum_le_sum_abs (fun i : Fin n ↦ kernel p q (d i-m)-kernel p q (d i)) (Finset.univ.erase j)).trans
    (Finset.sum_le_sum (fun i _ ↦ mixed_bound hSD hC H hseg (d i-m) (d i)))
  rw [← Finset.mul_sum] at hsum
  have hlogs (i : Fin n) (hi : i∈Finset.univ.erase j) : log (d i-m)-log (d i)≤0 := by
    apply sub_nonpos.mpr
    exact Real.log_le_log (sub_pos.mpr (hd i (Finset.mem_erase.mp hi).1)) (by linarith)
  have hL : (∑ i ∈ Finset.univ.erase j, |log (d i-m)-log (d i)|)=
      |∑ i ∈ Finset.univ.erase j,(log (d i-m)-log (d i))| := by
    rw [abs_of_nonpos (Finset.sum_nonpos hlogs),← Finset.sum_neg_distrib]
    exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonpos (hlogs i hi)
  rw [hL] at hsum
  have hmK := mixed_bound hSD hC H hseg m 1
  have hbase : kernel p q 1=GB2.logDensity 0 q-GB2.logDensity 0 p := by simp [kernel]
  rw [hbase,log_one,sub_zero] at hmK
  have hK := abs_add_le (kernel p q m-(GB2.logDensity 0 q-GB2.logDensity 0 p))
    (GB2.logDensity 0 q-GB2.logDensity 0 p)
  rw [sub_add_cancel] at hK
  apply (abs_sub _ _).trans
  rw [mul_add]
  linarith



/-- Uniform root-n contrast equivalence after deleting the extreme.
All four nuisance coordinates may be free, with the same proof. -/
theorem uniform_difference {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1≤1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-fixedContrast p e s n w v|})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  have he := ParetoClanFractionalScore.edge_law hp
  have hd := ParetoClanFractionalScore.edge_density hp
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let S := Metric.closedBall p (r/2)
  have hSD : S⊆GB2.domain := fun q hq ↦ hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  obtain ⟨C,hC,H⟩ := score_log_lipschitz (isCompact_closedBall p (r/2)) hSD
  let δ := ε/(16*(C+1)*M)
  have hδ : 0<δ := by dsimp [δ]; positivity
  have ha' : ParetoClanFractionalScore.exponent p≤1 := ha
  have hLog := tendstoInMeasure_iff_norm.mp
    (SupportConditionalLog.deleted_min_log_negligible_unbounded he (by linarith) s) δ hδ
  have hShift := SupportConditionalLog.deleted_change_negligible he hd (by linarith) s (no_ties s) δ hδ
  have hT := hLog.add hShift
  rw [zero_add] at hT
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hT
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [scaled_near hp e (r:=r/2) (by positivity) M (ε/2) (by positivity),
    eventually_gt_atTop (0:ℕ)] with n hN hn
  let B := {w | δ≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖}
  let D := {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      δ≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|}
  have hsub : {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-fixedContrast p e s n w v|} ≤ᵐ[P] B∪D := by
    filter_upwards [sample_good hp s hn] with w hw
    rintro ⟨v,hv,herr⟩
    by_contra hbad
    obtain ⟨j,hj,hpos,hstrict⟩ := hw
    let m := Threshold.sampleMin s n w
    have hm : 0<m := by dsimp [m]; rw [← hj]; exact hpos j
    let U := ∑ i ∈ Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w))
    have hB : (sqrt (n:ℝ))⁻¹*|log m|<δ := by
      have HH : ¬δ≤‖(sqrt (n:ℝ))⁻¹*log m-0‖ := fun h ↦ hbad (Or.inl h)
      rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _))] at HH
      exact lt_of_not_ge HH
    have hD : (sqrt (n:ℝ))⁻¹*|U|<δ := by
      have HH : ¬δ≤|(sqrt (n:ℝ))⁻¹*U| := fun h ↦ hbad (Or.inr ⟨j,hj,h⟩)
      rw [abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _))] at HH
      exact lt_of_not_ge HH
    have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    let q := scaledNuisance p e n v
    obtain ⟨hq,hcont⟩ := hN v hv
    have hseg : ∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S := by
      intro t ht
      change dist (p+t•(q-p)) p≤r/2
      rw [dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_nonneg ht.1]
      have hq' : ‖q-p‖≤r/2 := by simpa [Metric.mem_closedBall,dist_eq_norm] using hq
      exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hq'
    have HH := difference_bound hSD hC H hseg (d:=fun i : Fin n ↦ s.obs i w) (j:=j) hm hj hstrict
    change |conditionalContrast p e s n w v-fixedContrast p e s n w v|≤
      4*C*‖q-p‖ *(|U| + |log m|)+|GB2.logDensity 0 q-GB2.logDensity 0 p| at HH
    have hnorm : ‖q-p‖≤M/sqrt (n:ℝ) := by rw [scaled_norm p e hn]; gcongr
    have hbound := (herr.trans HH).trans (add_le_add_left
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hnorm (by positivity : 0≤4*C))
        (add_nonneg (abs_nonneg _) (abs_nonneg _))) _)
    have hEq : 4*C*(M/sqrt (n:ℝ))*(|U| + |log m|)=
      4*C*M*((sqrt (n:ℝ))⁻¹*|U| + (sqrt (n:ℝ))⁻¹*|log m|) := by ring
    rw [hEq] at hbound
    have hsum := mul_le_mul_of_nonneg_left (add_le_add hD.le hB.le) (by positivity : 0≤4*C*M)
    have hδeq : 4*(C+1)*M*(δ+δ)=ε/2 := by
      dsimp [δ]
      field_simp [hM.ne',show C+1≠0 by positivity]
      <;> ring
    have hle := mul_le_mul_of_nonneg_right (show 4*C*M≤4*(C+1)*M by nlinarith) (by positivity : 0≤δ+δ)
    linarith [hsum,hle,hδeq,hcont]
  exact (measure_mono_ae hsub).trans (measure_union_le _ _)

end Asymptotics.ParetoClanConditionalUnitContrast
