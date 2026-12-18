module

public import Asymptotics.Families.GenBetaFreeNuisance
public import Asymptotics.Families.SupportConditionalLog
public import Asymptotics.Families.NSBetaConditionalStatistics
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaConditionalFreeContrast

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaGapCurvature
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def kernel (p q : V) (d : ℝ) :=
  logDensity (log d) q-logDensity (log d) p

noncomputable def fixedContrast (p : V) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (v : F) :=
  ∑ i : Fin n,kernel p (scaledNuisance p e n v) (s.obs i w)

noncomputable def conditionalContrast (p : V) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (v : F) :=
  let q := scaledNuisance p e n v
  (∑ i : Fin n,kernel p q (s.obs i w-Threshold.sampleMin s n w))-
    (logDensity 0 q-logDensity 0 p)

theorem no_ties {p : V} (hp : p∈positiveDomain) (s : IIDSample P (physicalLaw 0 p)) :
    ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w) := by
  filter_upwards [NSBetaConditionalStatistics.no_ties (GenBetaEdge.poweredSample hp s)] with w hw
  intro i j h
  apply hw
  dsimp only at h ⊢
  rw [GenBetaEdge.poweredSample_obs hp s i w,GenBetaEdge.poweredSample_obs hp s j w,h]

theorem sample_good {p : V} (hp : p∈positiveDomain) (s : IIDSample P (physicalLaw 0 p))
    {n : ℕ} (hn : 0<n) : ∀ᵐ w ∂P,∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,0<s.obs i w) ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) := by
  let := physicalLaw_probability hp 0
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr (GenBetaEdge.edge hp).1.distance_pos
  filter_upwards [hpos,no_ties hp s] with w hw ht
  have hm := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
  rw [← Threshold.sampleMin_eq_fin s hn] at hm
  obtain ⟨j,hj⟩ := hm.2
  refine ⟨j,hj,fun i ↦ hw i,fun i hi ↦ lt_of_le_of_ne (hm.1 i) ?_⟩
  rw [← hj]
  exact fun h ↦ hi (Fin.ext (ht h.symm))

theorem scaled_norm (p : V) (e : Fin k ↪ Fin 3) {n : ℕ} (hn : 0<n) (v : F) :
    ‖scaledNuisance p e n v-p‖=‖v‖/sqrt (n:ℝ) := by
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  unfold scaledNuisance
  rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs),
    (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v]
  ring

/-- Uniform parameter-domain and continuity bounds on every bounded
root-n window, using the original three nuisance coordinates. -/
theorem scaled_near {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 3)
    (M ε : ℝ) (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∀ v : F,‖v‖≤M →
      scaledNuisance p e n v∈positiveDomain ∧
      ‖scaledNuisance p e n v-p‖≤1 ∧
      |logDensity 0 (scaledNuisance p e n v)-logDensity 0 p|<ε := by
  have hcont := (hasFDerivAt_logDensity hp 0).continuousAt
  have H : {q : V | q∈positiveDomain ∧ ‖q-p‖≤1 ∧
      |logDensity 0 q-logDensity 0 p|<ε}∈𝓝 p := by
    have H1 := isOpen_positiveDomain.mem_nhds hp
    have H2 := Metric.closedBall_mem_nhds p (by norm_num : (0:ℝ)<1)
    have H3 := hcont.tendsto (Metric.ball_mem_nhds (logDensity 0 p) hε)
    apply mem_of_superset (inter_mem H1 (inter_mem H2 H3))
    intro q hq
    exact ⟨hq.1,by simpa [Metric.mem_closedBall,dist_eq_norm] using hq.2.1,
      by simpa [Metric.mem_ball,Real.dist_eq] using hq.2.2⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp H
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/r)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro v hv
  apply hsub
  rw [Metric.mem_ball,dist_eq_norm,scaled_norm p e hn0]
  apply (div_lt_iff₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn0))).mpr
  have hh := (div_lt_iff₀ hr).mp hn
  linarith

noncomputable def C (p : V) := p 1+2*p 0+|p 2-1|+2

theorem C_pos {p : V} (hp : p∈positiveDomain) : 0<C p := by
  unfold C
  linarith [hp.1,hp.2.1,abs_nonneg (p 2-1)]

theorem mixed_bound {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain)
    (hclose : ‖q-p‖≤1) {x y : ℝ} (hx : 0<x) (hy : 0<y) :
    |kernel p q x-kernel p q y|≤‖q-p‖*(C p* |x-y|+|log x-log y|) := by
  have h (i : Fin 3) : |q i-p i|≤‖q-p‖ := by
    simpa only [PiLp.sub_apply,Real.norm_eq_abs] using PiLp.norm_apply_le (q-p) i
  have h0 : q 0≤p 0+1 := by linarith [(abs_le.mp ((h 0).trans hclose)).2]
  have h1 : q 1≤p 1+1 := by linarith [(abs_le.mp ((h 1).trans hclose)).2]
  have H := mixed_log_contrast hp hq hx hy
  rw [show kernel p q x-kernel p q y=
    (logDensity (log x) q-logDensity (log y) q)-
      (logDensity (log x) p-logDensity (log y) p) by unfold kernel; ring]
  apply H.trans
  have hA := mul_le_mul (h 0) h1 hq.2.1.le (norm_nonneg _)
  have hB := mul_le_mul_of_nonneg_left (h 1) hp.1.le
  have hC := mul_le_mul (h 2) h0 hq.1.le (norm_nonneg _)
  have hD := mul_le_mul_of_nonneg_left (h 0) (abs_nonneg (p 2-1))
  have hc : |q 0-p 0| *q 1+p 0* |q 1-p 1|+|q 2-p 2| *q 0+|p 2-1| * |q 0-p 0|≤‖q-p‖*C p := by
    unfold C
    linarith
  have he := add_le_add (mul_le_mul_of_nonneg_right hc (abs_nonneg (x-y)))
    (mul_le_mul_of_nonneg_right (h 2) (abs_nonneg (log x-log y)))
  convert he using 1
  ring

/-- On data with a unique positive minimum, the difference is exactly
the retained mixed shifts minus the deleted original log contrast. -/
theorem conditional_difference {p q : V} {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hj : d j=m) :
    ((∑ i,kernel p q (d i-m))-(logDensity 0 q-logDensity 0 p))-
      (∑ i,kernel p q (d i)) =
      (∑ i ∈ Finset.univ.erase j,(kernel p q (d i-m)-kernel p q (d i)))-kernel p q m := by
  have h1 := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ kernel p q (d i-m)) (Finset.mem_univ j)
  have h2 := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ kernel p q (d i)) (Finset.mem_univ j)
  rw [← h1,← h2,Finset.sum_sub_distrib,hj,sub_self]
  simp [kernel]
  ring

theorem difference_bound {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain)
    (hclose : ‖q-p‖≤1) {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hm : 0<m) (hm1 : m≤1) (hj : d j=m) (hd : ∀ i,i≠j → m<d i) :
    |((∑ i,kernel p q (d i-m))-(logDensity 0 q-logDensity 0 p))-
      (∑ i,kernel p q (d i))|≤
      ‖q-p‖*(C p*((n:ℝ)*m+1)+
        |∑ i ∈ Finset.univ.erase j,(log (d i-m)-log (d i))|+|log m|)+
      |logDensity 0 q-logDensity 0 p| := by
  rw [conditional_difference d j hj]
  have hsum := (Finset.abs_sum_le_sum_abs (fun i : Fin n ↦ kernel p q (d i-m)-kernel p q (d i)) (Finset.univ.erase j)).trans
    (Finset.sum_le_sum (fun i hi ↦ mixed_bound hp hq hclose
      (sub_pos.mpr (hd i (Finset.mem_erase.mp hi).1))
      (hm.trans (hd i (Finset.mem_erase.mp hi).1))))
  have he (i : Fin n) : d i-m-d i = -m := by ring
  simp_rw [he,abs_neg,abs_of_pos hm] at hsum
  rw [← Finset.mul_sum,Finset.sum_add_distrib] at hsum
  have hlogs (i : Fin n) (hi : i∈Finset.univ.erase j) : log (d i-m)-log (d i)≤0 := by
    apply sub_nonpos.mpr
    exact Real.log_le_log (sub_pos.mpr (hd i (Finset.mem_erase.mp hi).1)) (by linarith)
  have hL : (∑ i ∈ Finset.univ.erase j, |log (d i-m)-log (d i)|)=
      |∑ i ∈ Finset.univ.erase j,(log (d i-m)-log (d i))| := by
    rw [abs_of_nonpos (Finset.sum_nonpos hlogs),← Finset.sum_neg_distrib]
    exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonpos (hlogs i hi)
  rw [hL,Finset.sum_const,
    Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hsum
  have hcard : ((n-1:ℕ):ℝ)≤n := by exact_mod_cast Nat.sub_le n 1
  have hs : |∑ i ∈ Finset.univ.erase j,(kernel p q (d i-m)-kernel p q (d i))|≤
      ‖q-p‖*(C p*((n:ℝ)*m)+
        |∑ i ∈ Finset.univ.erase j,(log (d i-m)-log (d i))|) := by
    apply hsum.trans
    have hh := mul_le_mul_of_nonneg_right hcard (mul_nonneg (C_pos hp).le hm.le)
    nlinarith [mul_le_mul_of_nonneg_left hh (norm_nonneg (q-p))]
  have hmK := mixed_bound hp hq hclose hm one_pos
  have hmK' : |kernel p q m|≤‖q-p‖*(C p+|log m|)+|logDensity 0 q-logDensity 0 p| := by
    have h := (abs_add_le (kernel p q m-kernel p q 1) (kernel p q 1))
    rw [sub_add_cancel] at h
    apply h.trans
    have hh : |m-1|≤1 := by rw [abs_of_nonpos (sub_nonpos.mpr hm1)]; linarith
    simp only [log_one,sub_zero] at hmK
    have hh' := mul_le_mul_of_nonneg_left
      (add_le_add_left (mul_le_mul_of_nonneg_left hh (C_pos hp).le) |log m|)
      (norm_nonneg (q-p))
    -- The remaining arithmetic is just the bound at data value one.
    have h1 : kernel p q 1=logDensity 0 q-logDensity 0 p := by simp [kernel]
    rw [h1] at hmK ⊢
    linarith [hmK.trans hh']
  exact (abs_sub _ _).trans (by linarith [hs,hmK'])


/-- Uniform deleted-extreme contrast equivalence for all nuisance
coordinates, including the free power. -/
theorem uniform_difference {p : V} (hp : p∈positiveDomain) (ha : p 2≤1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-fixedContrast p e s n w v|})
      atTop (𝓝 0) := by
  let := physicalLaw_probability hp 0
  have he := GenBetaEdge.edge hp
  let δ := min 1 (ε/(8*M*(C p+2)))
  have hδ : 0<δ := lt_min one_pos (by positivity [C_pos hp])
  have hδ1 : δ≤1 := min_le_left _ _
  have hδ2 : M*(C p+2)*δ≤ε/8 := by
    have H := mul_le_mul_of_nonneg_left (min_le_right (1:ℝ) (ε/(8*M*(C p+2))))
      (show 0≤M*(C p+2) by positivity [C_pos hp])
    dsimp [δ]
    convert H using 1
    field_simp [hM.ne',show C p+2≠0 by positivity [C_pos hp]]
  have hMin := tendstoInMeasure_iff_norm.mp
    (SupportExtremePlugIn.minimum_rootN_negligible he.1 (by linarith) s) δ hδ
  have hLog := tendstoInMeasure_iff_norm.mp
    (SupportConditionalLog.deleted_min_log_negligible_unbounded he.1 (by linarith) s) δ hδ
  have hShift := SupportConditionalLog.deleted_change_negligible he.1 he.2 (by linarith) s (no_ties hp s) δ hδ
  have H := (hMin.add hLog).add hShift
  simp only [add_zero] at H
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [scaled_near hp e M (ε/4) (by positivity),
    hs.eventually (eventually_gt_atTop (max 1 (4*M*C p/ε))),
    eventually_gt_atTop (0:ℕ)] with n hN hS hn
  let A := {w | δ≤‖sqrt (n:ℝ)*Threshold.sampleMin s n w-0‖}
  let B := {w | δ≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖}
  let D := {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      δ≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|}
  have hsub : {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-fixedContrast p e s n w v|} ≤ᵐ[P] A∪B∪D := by
    filter_upwards [sample_good hp s hn] with w hw
    rintro ⟨v,hv,herr⟩
    by_contra hbad
    obtain ⟨j,hj,hpos,hstrict⟩ := hw
    let m := Threshold.sampleMin s n w
    have hm : 0<m := by dsimp [m]; rw [← hj]; exact hpos j
    let U := ∑ i ∈ Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w))
    have hA : sqrt (n:ℝ)*m<δ := by
      have HH : ¬δ≤‖sqrt (n:ℝ)*m-0‖ := fun h ↦ hbad (Or.inl (Or.inl h))
      rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hm.le)] at HH
      exact lt_of_not_ge HH
    have hB : (sqrt (n:ℝ))⁻¹*|log m|<δ := by
      have HH : ¬δ≤‖(sqrt (n:ℝ))⁻¹*log m-0‖ := fun h ↦ hbad (Or.inl (Or.inr h))
      rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _))] at HH
      exact lt_of_not_ge HH
    have hD : (sqrt (n:ℝ))⁻¹*|U|<δ := by
      have HH : ¬δ≤|(sqrt (n:ℝ))⁻¹*U| := fun h ↦ hbad (Or.inr ⟨j,hj,h⟩)
      rw [abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _))] at HH
      exact lt_of_not_ge HH
    have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hs1 : 1<sqrt (n:ℝ) := (le_max_left _ _).trans_lt hS
    have hm1 : m≤1 := by nlinarith [mul_le_mul_of_nonneg_right hs1.le hm.le]
    let q := scaledNuisance p e n v
    obtain ⟨hq,hclose,hcont⟩ := hN v hv
    have HH := difference_bound hp hq hclose (d:=fun i : Fin n ↦ s.obs i w) (j:=j) hm hm1 hj hstrict
    change |conditionalContrast p e s n w v-fixedContrast p e s n w v|≤
      ‖q-p‖*(C p*((n:ℝ)*m+1)+|U|+|log m|)+|logDensity 0 q-logDensity 0 p| at HH
    have hnorm : ‖q-p‖≤M/sqrt (n:ℝ) := by rw [scaled_norm p e hn]; gcongr
    have hbound := (herr.trans HH).trans (add_le_add_left (mul_le_mul_of_nonneg_right hnorm
      (by positivity [C_pos hp,hm])) _)
    have hEq : M/sqrt (n:ℝ)*(C p*((n:ℝ)*m+1)+|U|+|log m|)=
      M*(C p*(sqrt (n:ℝ)*m)+C p/sqrt (n:ℝ)+
        (sqrt (n:ℝ))⁻¹*|U|+(sqrt (n:ℝ))⁻¹*|log m|) := by
      field_simp [hs'.ne']
      ring_nf
      rw [sq_sqrt (Nat.cast_nonneg n)]
      ring
    rw [hEq] at hbound
    have hsmall : M*(C p/sqrt (n:ℝ))<ε/4 := by
      have hh := (div_lt_iff₀ hε).mp ((le_max_right _ _).trans_lt hS)
      have heq : M*(C p/sqrt (n:ℝ))=M*C p/sqrt (n:ℝ) := by ring
      rw [heq]
      apply (div_lt_iff₀ hs').mpr
      linarith
    have hsum : M*(C p*(sqrt (n:ℝ)*m)+(sqrt (n:ℝ))⁻¹*|U|+
        (sqrt (n:ℝ))⁻¹*|log m|)≤ε/8 := by
      have hh := add_le_add (add_le_add (mul_le_mul_of_nonneg_left hA.le (C_pos hp).le) hD.le) hB.le
      exact (mul_le_mul_of_nonneg_left hh hM.le).trans (by
        have heq : M*(C p*δ+δ+δ)=M*(C p+2)*δ := by ring
        rw [heq]
        exact hδ2)
    linarith [hcont,hsum,hsmall]
  exact (measure_mono_ae hsub).trans ((measure_union_le _ _).trans
    (add_le_add_left (measure_union_le _ _) _))

end Asymptotics.GenBetaConditionalFreeContrast
