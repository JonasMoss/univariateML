module

public import Asymptotics.Families.ParetoClanUnitJointContrast
public import Asymptotics.Families.ParetoClanConditionalUnitFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.ParetoClanUnitJointSelection
open ParetoClanUnitJointContrast ParetoClanUnitEndpointProfile
local notation "V" => GB2.Parameter

variable {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F] [FiniteDimensional ℝ F]

theorem profile_joint_continuousOn {q : F→V} (hq : Continuous q) {K : Set F}
    (hD : ∀ v∈K,q v∈GB2.domain) (hA : ∀ v∈K,1<q v 0*q v 1)
    {n : ℕ} (d : Fin n→ℝ) (hd : ∀ i,0≤d i) {T : ℝ} :
    ContinuousOn (fun z : F×ℝ ↦ ∏ i,profDensity (q z.1) (d i+z.2)) (K×ˢ Icc 0 T) := by
  apply continuousOn_finsetProd
  intro i _
  intro z hz
  have hpos := hD _ hz.1
  have hα := hA _ hz.1
  let Q (i : Fin 4) (z : F×ℝ) := q z.1 i
  have hQ (i : Fin 4) : ContinuousAt (Q i) z :=
    ((PiLp.continuous_apply 2 _ i).comp (hq.comp continuous_fst)).continuousAt
  have hgap : ContinuousAt (fun z : F×ℝ ↦ d i+z.2) z :=
    (continuous_const.add continuous_snd).continuousAt
  have hpow : ContinuousAt (fun z : F×ℝ ↦ (d i+z.2)^(Q 0 z)) z :=
    (Real.continuousAt_rpow (d i+z.2,Q 0 z) (Or.inr hpos.1)).comp₂ hgap (hQ 0)
  have hpow' : ContinuousAt (fun z : F×ℝ ↦ (d i+z.2)^(Q 1 z*Q 0 z-1)) z :=
    (Real.continuousAt_rpow (d i+z.2,Q 1 z*Q 0 z-1) (Or.inr (by dsimp [Q]; linarith))).comp₂
      hgap (((hQ 1).mul (hQ 0)).sub continuousAt_const)
  have hs : ContinuousAt (fun z : F×ℝ ↦ (Q 3 z)^(-(Q 0 z))) z :=
    (Real.continuousAt_rpow (Q 3 z,-(Q 0 z)) (Or.inl hpos.2.2.2.ne')).comp₂ (hQ 3) (hQ 0).neg
  have hbase : 0<1+(Q 3 z)^(-(Q 0 z))*(d i+z.2)^(Q 0 z) := by
    have H : 0≤d i+z.2 := add_nonneg (hd i) hz.2.1
    positivity [hpos.2.2.2]
  have hbaseC : ContinuousAt (fun z : F×ℝ ↦ 1+(Q 3 z)^(-(Q 0 z))*(d i+z.2)^(Q 0 z)) z :=
    continuousAt_const.add (hs.mul hpow)
  have hden : ContinuousAt (fun z : F×ℝ ↦
      (1+(Q 3 z)^(-(Q 0 z))*(d i+z.2)^(Q 0 z))^(Q 1 z+Q 2 z)) z :=
    (Real.continuousAt_rpow _ (Or.inl hbase.ne')).comp₂ hbaseC ((hQ 1).add (hQ 2))
  have hb : ContinuousAt (fun z : F×ℝ ↦ UnivariateML.Beta.logBeta (Q 1 z,Q 2 z)) z :=
    (GB2.continuousOn_logBeta.continuousAt (GB2.isOpen_domain.mem_nhds hpos)).comp (f:=fun z : F×ℝ ↦ q z.1)
      (hq.comp continuous_fst).continuousAt
  have hC : ContinuousAt (fun z : F×ℝ ↦ ParetoClanEdge.coefficient (Q 3 z) (Q 0 z) (Q 1 z) (Q 2 z)) z := by
    unfold ParetoClanEdge.coefficient
    exact continuous_exp.continuousAt.comp ((((hQ 0).log hpos.1.ne').sub hb).sub
      (((hQ 1).mul (hQ 0)).mul ((hQ 3).log hpos.2.2.2.ne')))
  exact ((hC.mul hpow').div hden (rpow_pos_of_pos hbase _).ne').continuousWithinAt

/-- Deterministic joint local-root selection from explicitly separated
nuisance and endpoint boundaries. Unlike the held-nuisance profile result,
this gives a genuine local maximum in all free coordinates. -/
theorem joint_of_separated {q : F→V} (hq : Continuous q) {v₀ : F} {r : ℝ} (hr : 0<r)
    (hD : ∀ v∈Metric.closedBall v₀ r,q v∈GB2.domain)
    (hA : ∀ v∈Metric.closedBall v₀ r,1<q v 0*q v 1)
    {n : ℕ} (d : Fin n→ℝ) (j : Fin n) (hj : d j=0)
    (hd : ∀ i,i≠j→0<d i) {t₀ T : ℝ} (ht₀ : 0<t₀) (htT : t₀<T)
    (hside : ∀ v∈Metric.closedBall v₀ r,r≤dist v v₀ → ∀ t∈Ioc 0 T,
      full (q v) d t<full (q v₀) d t₀)
    (htop : ∀ v∈Metric.closedBall v₀ r,full (q v) d T<full (q v₀) d t₀) :
    ∃ v∈Metric.ball v₀ r,∃ t∈Ioo 0 T,
      IsLocalMax (fun z : F×ℝ ↦ full (q z.1) d z.2) (v,t) := by
  let K := Metric.closedBall v₀ r
  let L (z : F×ℝ) := ∏ i,profDensity (q z.1) (d i+z.2)
  have hd0 (i : Fin n) : 0≤d i := by
    by_cases hi : i=j
    · rw [hi,hj]
    · exact (hd i hi).le
  have hp : v₀∈K := Metric.mem_closedBall_self hr.le
  have hL (v : F) (hv : v∈K) {t : ℝ} (ht : 0<t) :
      L (v,t)=exp (full (q v) d t) := by
    unfold L full
    rw [exp_sum]
    apply Finset.prod_congr rfl
    intro i _
    rw [physicalLog,exp_log (ParetoClanMoving.density_pos (add_pos_of_nonneg_of_pos (hd0 i) ht)),
      profile_eq (hD v hv) (add_pos_of_nonneg_of_pos (hd0 i) ht),sub_zero]
  obtain ⟨z,hz,hmax⟩ := ((isCompact_closedBall v₀ r).prod isCompact_Icc).exists_isMaxOn
    (⟨(v₀,t₀),hp,ht₀.le,htT.le⟩ : (K×ˢ Icc 0 T).Nonempty)
    (profile_joint_continuousOn hq hD hA d hd0)
  have hL' (z : F×ℝ) (hz : z.1∈K) (ht : 0<z.2) :
      L z=exp (full (q z.1) d z.2) := by
    rcases z with ⟨v,t⟩
    exact hL v hz ht
  have hm := hmax (show (v₀,t₀)∈K×ˢ Icc 0 T from ⟨hp,ht₀.le,htT.le⟩)
  have ht : 0<z.2 := by
    by_contra! h
    have he : z.2=0 := le_antisymm h hz.2.1
    have hz0 : L z=0 := by
      unfold L
      apply Finset.prod_eq_zero (Finset.mem_univ j)
      rw [hj,he,add_zero,profile_zero (hD _ hz.1) (hA _ hz.1)]
    change L (v₀,t₀)≤L z at hm
    rw [hL v₀ hp ht₀,hz0] at hm
    exact (exp_pos _).not_ge hm
  have hv : z.1∈Metric.ball v₀ r := by
    by_contra! h
    have h : r≤dist z.1 v₀ := le_of_not_gt h
    have H := hside z.1 hz.1 h z.2 ⟨ht,hz.2.2⟩
    have H' : L z<L (v₀,t₀) := by
      rw [hL' z hz.1 ht,hL _ hp ht₀]
      exact exp_lt_exp.mpr H
    exact H'.not_ge hm
  have ht' : z.2<T := by
    by_contra! h
    have he : z.2=T := le_antisymm hz.2.2 h
    have H := htop z.1 hz.1
    have H' : L z<L (v₀,t₀) := by
      rw [hL' z hz.1 ht,hL _ hp ht₀,he]
      exact exp_lt_exp.mpr H
    exact H'.not_ge hm
  refine ⟨z.1,hv,z.2,⟨ht,ht'⟩,?_⟩
  have hnb : K×ˢ Icc 0 T∈𝓝 z :=
    prod_mem_nhds (Metric.closedBall_mem_nhds_of_mem (show z.1∈Metric.ball v₀ r from hv))
      (Icc_mem_nhds ht ht')
  have hlocal := hmax.isLocalMaxOn.isLocalMax hnb
  filter_upwards [hlocal,hnb,(continuous_snd.continuousAt (x:=z)).tendsto.eventually (Ioi_mem_nhds ht)] with y hy hyK hy0
  have hy0 : 0<y.2 := hy0
  change L y≤L z at hy
  rw [hL' y hyK.1 hy0,hL' z hz.1 ht] at hy
  exact exp_le_exp.mp hy

end Asymptotics.ParetoClanUnitJointSelection
