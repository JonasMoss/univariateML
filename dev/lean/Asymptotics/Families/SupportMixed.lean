module

public import Asymptotics.Endpoint.GEVCriticalMixed
public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.RareWindowMixed
public import Asymptotics.Endpoint.GPDJointLimit
import Mathlib.Analysis.InnerProductSpace.ProdL2

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SupportMixed
open Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- Mixed critical/ordinary independent score limit, for an arbitrary
finite dimensional regular block. -/
theorem critical_mixed_rows {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} {G : ℝ → E}
    (hf : Measurable f) (hG : Measurable G)
    (hfi : Integrable f ν) (hGi : Integrable G ν)
    (hcross : ∀ v : E, Integrable (fun d ↦ |f d| * |⟪G d,v⟫|) ν)
    (u : ℕ → ℝ)
    (hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure E} [IsProbabilityMeasure R]
    (hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n ω ↦ (Triang.rowSum s f u n ω,normalizedScore s G n ω))
      atTop id (fun _ ↦ P) (Q.prod R) := by
  let pack : ℝ × E → WithLp 2 (ℝ × E) := WithLp.toLp 2
  let unpack : WithLp 2 (ℝ × E) → ℝ × E := WithLp.ofLp
  have hp : Continuous pack := WithLp.prod_continuous_toLp 2 ℝ E
  have hU : Continuous unpack := WithLp.prod_continuous_ofLp 2 ℝ E
  have hpu (x : ℝ × E) : unpack (pack x) = x := rfl
  let J n ω := (Triang.rowSum s f u n ω,normalizedScore s G n ω)
  have hm n : AEMeasurable (J n) P :=
    (hF.forall_aemeasurable n).prodMk (hN.forall_aemeasurable n)
  have hpack : TendstoInDistribution (fun n ω ↦ pack (J n ω)) atTop pack
      (fun _ ↦ P) (Q.prod R) := by
    apply TendstoInDistribution.of_tendsto_charFun
      (fun n ↦ hp.measurable.comp_aemeasurable (hm n)) hp.measurable.aemeasurable
    intro t
    let w : E := (WithLp.ofLp t).2
    let g : ℝ → ℝ := fun d ↦ ⟪G d,w⟫
    let v (n : ℕ) := (Real.sqrt (n:ℝ))⁻¹
    have hg : Measurable g := continuous_inner.measurable.comp (hG.prodMk measurable_const)
    have hgi : Integrable g ν := hGi.inner_const w
    have hinner (x : ℝ × E) : ⟪pack x,t⟫ = (WithLp.ofLp t).1*x.1+⟪x.2,w⟫ := by
      rw [WithLp.prod_inner_apply]
      simp [pack,w,real_inner_comm]
    have htarget : charFun ((Q.prod R).map pack) t = charFun Q ((WithLp.ofLp t).1)*charFun R w := by
      rw [charFun_apply,integral_map hp.measurable.aemeasurable (by fun_prop)]
      have he : (fun x : ℝ × E ↦ Complex.exp ((↑⟪pack x,t⟫:ℂ)*Complex.I)) =
          fun x ↦ Triang.phase ((WithLp.ofLp t).1*x.1)*Triang.phase ⟪x.2,w⟫ := by
        funext x
        rw [hinner,← Triang.phase_add]
        unfold Triang.phase
        rw [mul_comm]
      rw [he,integral_prod_mul (fun x : ℝ ↦ Triang.phase ((WithLp.ofLp t).1*x)) (fun z : E ↦ Triang.phase ⟪z,w⟫)]
      rw [charFun_apply_real,charFun_apply]
      congr 1 <;> apply integral_congr_ae <;> exact ae_of_all _ fun x ↦ by
        unfold Triang.phase
        push_cast
        ring_nf
    rw [htarget]
    let A n := ∫ d,Triang.phase (((WithLp.ofLp t).1*u n)*f d) ∂ν
    let B n := ∫ d,Triang.phase (v n*g d) ∂ν
    let D n := ∫ d,Triang.phase (((WithLp.ofLp t).1*u n)*f d+v n*g d) ∂ν
    have hF' := hF.tendsto_charFun ((WithLp.ofLp t).1)
    rw [Measure.map_id] at hF'
    simp_rw [Triang.rowSum_char s hf u] at hF'
    have hN' := hN.tendsto_charFun w
    rw [Measure.map_id] at hN'
    have hnchar (n : ℕ) : charFun (P.map (normalizedScore s G n)) w = B n^n := by
      rw [charFun_apply,integral_map (hN.forall_aemeasurable n) (by fun_prop)]
      rw [← Triang.iid_phase_power s (hg.const_mul (v n)) n]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        unfold normalizedScore Triang.phase g v
        dsimp only
        rw [real_inner_smul_left, sum_inner, ← Finset.mul_sum]
        push_cast
        ring_nf
    simp_rw [hnchar] at hN'
    have hjchar (n : ℕ) : charFun (P.map (fun ω ↦ pack (J n ω))) t = D n^n := by
      rw [charFun_apply,integral_map (show AEMeasurable (fun ω ↦ pack (J n ω)) P from hp.measurable.comp_aemeasurable (hm n)) (by fun_prop)]
      unfold D
      have hpw := Triang.iid_phase_power s (k:=fun d ↦ ((WithLp.ofLp t).1*u n)*f d+v n*g d)
        ((hf.const_mul ((WithLp.ofLp t).1*u n)).add (hg.const_mul (v n))) n
      rw [← hpw]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        dsimp only
        rw [hinner]
        unfold J Triang.rowSum normalizedScore Triang.phase g v
        rw [real_inner_smul_left,sum_inner,Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum]
        push_cast
        ring_nf
    have hProd : Tendsto (fun n ↦ A n^n*B n^n) atTop (𝓝 (charFun Q ((WithLp.ofLp t).1)*charFun R w)) := hF'.mul hN'
    have he : Tendsto (fun n ↦ ‖D n^n-A n^n*B n^n‖) atTop (𝓝 0) := by
      let C := (∫ d,|f d| * |g d| ∂ν)+(∫ d,|f d| ∂ν)*(∫ d,|g d| ∂ν)
      have hlim := hu.const_mul (|(WithLp.ofLp t).1| * C)
      rw [mul_zero] at hlim
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim (fun _ ↦ norm_nonneg _)
      intro n
      have ha : ‖A n‖≤1 := Triang.phase_mean_norm_le (hf.const_mul _)
      have hb : ‖B n‖≤1 := Triang.phase_mean_norm_le (hg.const_mul _)
      have hd : ‖D n‖≤1 := Triang.phase_mean_norm_le ((hf.const_mul _).add (hg.const_mul _))
      have hab : ‖A n*B n‖≤1 := by
        rw [norm_mul]
        nlinarith only [mul_le_mul ha hb (norm_nonneg _) zero_le_one]
      have hh := Triang.phase_cov_bound hf hg hfi hgi (hcross w) ((WithLp.ofLp t).1*u n) (v n)
      change ‖D n-A n*B n‖≤_ at hh
      have hpow := Triang.pow_close (D n) (A n*B n) hd hab n
      rw [mul_pow] at hpow
      refine hpow.trans ((mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg n)).trans_eq ?_)
      simp only [abs_mul]
      change _ = |(WithLp.ofLp t).1| * C * ((n:ℝ)*(|u n| * |v n|))
      ring
    have he' : Tendsto (fun n ↦ D n^n-A n^n*B n^n) atTop (𝓝 0) := by
      apply (tendsto_iff_norm_sub_tendsto_zero).mpr
      simpa only [sub_zero] using he
    have hh := he'.add hProd
    simp only [zero_add] at hh
    refine hh.congr fun n ↦ ?_
    change _ = charFun (P.map (fun ω ↦ pack (J n ω))) t
    rw [hjchar]
    ring
  exact (hpack.continuous_comp hU).congr
    (fun n ↦ ae_of_all _ fun ω ↦ hpu (J n ω)) (ae_of_all _ hpu)


theorem joint_of_mixed_char_any_tail {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure ℝ} [IsProbabilityMeasure F] {Q : Measure E} [IsProbabilityMeasure Q]
    (hmix : ∀ (t : ℝ) (u : E), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi t) : ℂ)*charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q) := by
  have hrect (t : ℝ) (B : Set E) (hB : MeasurableSet B) (hnull : Q (frontier B)=0) :
      Tendsto (fun n ↦ P.real ((X n ⁻¹' Ioi t) ∩ (Y n ⁻¹' B)))
        atTop (𝓝 (F.real (Ioi t)*Q.real B)) := by
    by_cases hp : 0 < F.real (Ioi t)
    · exact Threshold.mixed_char_rectangle hX hY t _ hp (hmix t) B hB hnull
    · have hz : F.real (Ioi t)=0 := le_antisymm (le_of_not_gt hp) measureReal_nonneg
      have ht := Complex.continuous_re.continuousAt.tendsto.comp (hmix t 0)
      rw [hz,Complex.ofReal_zero,zero_mul] at ht
      have htail : Tendsto (fun n ↦ P.real (X n ⁻¹' Ioi t)) atTop (𝓝 0) := by
        refine ht.congr ?_
        intro n
        simp only [Function.comp_apply,inner_zero_right,Complex.ofReal_zero,zero_mul,
          Complex.exp_zero,setIntegral_const,Complex.real_smul,mul_one,
          Complex.ofReal_re,Complex.zero_re]
      rw [hz,zero_mul]
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds htail
      · exact fun _ ↦ measureReal_nonneg
      · exact fun _ ↦ measureReal_mono inter_subset_left
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  let T := {s : Set E | MeasurableSet s ∧ Q (frontier s) = 0}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  have hT : IsPiSystem T := by
    intro a ha b hb _
    refine ⟨ha.1.inter hb.1, measure_mono_null (frontier_inter_subset a b) ?_⟩
    exact measure_union_null (measure_mono_null inter_subset_left ha.2)
      (measure_mono_null inter_subset_right hb.2)
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × E) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × E) := ⟨F.prod Q, inferInstance⟩
  have hq : (⟨(F.prod Q).map id, inferInstance⟩ : ProbabilityMeasure (ℝ × E)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  apply (hS.prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨a,b,_,rfl⟩, _, ⟨hB,_⟩, rfl⟩
    exact measurableSet_Ioc.prod hB
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨⟨a,b⟩,hab,hvsub⟩ := (nhds_basis_Ioo x.1).mem_iff.mp hv
    obtain ⟨d,hxd,hdb⟩ := exists_between hab.2
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hnull⟩ := exists_null_frontier_thickening Q {x.2} hr
    rw [Metric.thickening_singleton] at hnull
    refine ⟨Ioc a d ×ˢ Metric.ball x.2 r',
      ⟨_, ⟨a,d,hab.1.trans hxd,rfl⟩, _, ⟨Metric.isOpen_ball.measurableSet,hnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,mem_of_superset (Ioo_mem_nhds hab.1 hxd) Ioo_subset_Ioc_self,
        _,Metric.ball_mem_nhds _ hr'.1,subset_rfl⟩, ?_⟩
    have hleft : Ioc a d ⊆ v := fun y hy ↦ hvsub ⟨hy.1,hy.2.trans_lt hdb⟩
    exact (prod_mono hleft ((Metric.ball_subset_ball hr'.2.le).trans hrsub)).trans hsub
  · rintro _ ⟨_, ⟨a,b,hab,rfl⟩, B, ⟨hB,hnull⟩, rfl⟩
    have hh (t : ℝ) : Tendsto (fun n ↦ (μ n : Measure (ℝ × E)).real (Ioi t ×ˢ B))
        atTop (𝓝 (F.real (Ioi t) * Q.real B)) := by
      refine (hrect t B hB hnull).congr fun n ↦ ?_
      exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hXY n)
          (measurableSet_Ioi.prod hB))).symm
    have he (M : Measure (ℝ × E)) [IsProbabilityMeasure M] :
        M.real (Ioc a b ×ˢ B) = M.real (Ioi a ×ˢ B) - M.real (Ioi b ×ˢ B) := by
      rw [← Ioi_sdiff_Ioi]
      have hset : (Ioi a \ Ioi b) ×ˢ B = (Ioi a ×ˢ B) \ (Ioi b ×ˢ B) := by
        rw [prod_sdiff_prod, sdiff_self, prod_empty, empty_union]
      rw [hset, measureReal_sdiff (prod_mono_left (Ioi_subset_Ioi hab.le))
        (measurableSet_Ioi.prod hB)]
    have htarget : (F.prod Q).real (Ioc a b ×ˢ B) =
        F.real (Ioi a)*Q.real B-F.real (Ioi b)*Q.real B := by
      rw [he, measureReal_prod_prod, measureReal_prod_prod]
    have ht : Tendsto (fun n ↦ (μ n : Measure (ℝ × E)).real (Ioc a b ×ˢ B))
        atTop (𝓝 ((q : Measure (ℝ × E)).real (Ioc a b ×ˢ B))) := by
      change Tendsto _ _ (𝓝 ((F.prod Q).real (Ioc a b ×ˢ B)))
      rw [htarget]
      exact ((hh a).sub (hh b)).congr fun n ↦ (he (μ n)).symm
    have hc := tendsto_real_toNNReal ht
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using hc


theorem cut_crossing_as_mark_sum {ν : Measure ℝ} {c α : ℝ} (hα : 1 < α) (s : IIDSample P ν)
    (n M : ℕ) (v t : ℝ) {C : ℕ}
    (hH : 0 < (α*(M:ℝ)^(α-1)+t)/(α-1))
    (hC : (α*(M:ℝ)^(α-1)+t)/(α-1) < C) :
    Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t =
      {ω | (α*(M:ℝ)^(α-1)+t)/(α-1) <
        ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator (Endpoint.cappedInverse C v)
          (Edge.scale c α n * s.obs i ω)} := by
  classical
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  ext ω
  let A := (Finset.range n).filter (fun i ↦ Edge.Window.sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ))
  let y := fun i ↦ Edge.Window.sampleDistance c α s n i ω
  have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M f ω := by
    unfold A
    rw [Finset.sum_filter]
    unfold Edge.Window.sampleWindowSum
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
    · rw [ite_eq_left hi,indicator_of_mem hi]
    · rw [ite_eq_right hi,indicator_of_notMem hi]
  have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ↔
      (∃ i ∈ A, y i+v ≤ 0) := by simp [A,y,and_assoc]
  change ((∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ∨
    t < (α-1)*Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
    H < Edge.Window.sampleWindowSum (c:=c) (α:=α) s n M (Endpoint.cappedInverse C v) ω
  rw [hbad,← he,← he]
  have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
      H < ∑ i ∈ A, (y i+v)⁻¹ := by
    unfold H
    rw [div_lt_iff₀ (sub_pos.mpr hα)]
    constructor <;> intro h <;> linarith
  rw [hh]
  exact Endpoint.cappedInverse_crossing A y hH hC


/-- The characteristic factor of a single observation can be replaced
by its mean on every fixed rescaled endpoint window. This formulation
also admits scores with infinite second moment at the opposite edge. -/
@[expose] def RareRows (ν : Measure ℝ) (c α : ℝ) (G : ℕ → ℝ → E) : Prop :=
  ∀ M : ℝ, 0 < M → ∀ u : E,
    let g (n : ℕ) := Edge.bulkChar 1 (fun x ↦ ⟪G n x,u⟫) n
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (M / Edge.scale c α n),
      ‖g n x - ∫ y, g n y ∂ν‖ ∂ν) atTop (𝓝 0)

theorem rareRows_constant {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}
    (h : Edge.EdgeLaw ν c α) {G : ℝ → E} (hG : Measurable G) (hG2 : MemLp G 2 ν) :
    RareRows ν c α (fun _ ↦ G) :=
  fun M hM u ↦ Edge.rare_score_char h M hM 1 (fun x ↦ ⟪G x,u⟫)
    (continuous_inner.measurable.comp (hG.prodMk measurable_const)) (hG2.inner_const u)

theorem fixed_window_rows_limit {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : Edge.EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : 1<α) (s : IIDSample P ν)
    (G : ℕ → ℝ → E) (hG : ∀ n, Measurable (G n)) (hG2 : RareRows ν c α G)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n) atTop id (fun _ ↦ P) Q)
    (M : ℕ) (hM : 0<M) (v t : ℝ) (u : E)
    (ht : 0<α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ ∫ ω in Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) := by
  let score (n : ℕ) : ℝ → ℝ := fun x ↦ ⟪G n x,u⟫
  let g (n : ℕ) := Threshold.scoreChar 1 (score n) n
  let a (n : ℕ) := ∫ x,g n x ∂ν
  let B (n : ℕ) := Iic ((M:ℝ)/Edge.scale c α n)
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  let w (n : ℕ) (d : ℝ) := (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
    (Edge.scale c α n*d)
  have hw (n : ℕ) : Measurable (w n) :=
    ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp (by fun_prop)
  have hS (n : ℕ) : Measurable (score n) := continuous_inner.measurable.comp ((hG n).prodMk measurable_const)
  have hg (n : ℕ) : Measurable (g n) := Threshold.scoreChar_measurable 1 (hS n) n
  have hg1 (n : ℕ) (x : ℝ) : ‖g n x‖ ≤ 1 := (Threshold.scoreChar_norm 1 (score n) n x).le
  have hrare := hG2 M (Nat.cast_pos.mpr hM) u
  have hproj (n : ℕ) (ω : Ω) : ⟪normalizedScore s (G n) n ω,u⟫ = normalizedScore s (score n) n ω := by
    unfold normalizedScore score
    rw [real_inner_smul_left,sum_inner]
    rfl
  have hcf := hclt.tendsto_charFun u
  rw [Measure.map_id] at hcf
  have hpow : Tendsto (fun n ↦ (a n)^n) atTop (𝓝 (charFun Q u)) := by
    refine hcf.congr fun n ↦ ?_
    rw [charFun_apply,integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    simp_rw [hproj]
    have hh := (Threshold.scoreChar_unrestricted s 1 (hS n) n).symm
    simpa [real_inner_comm] using hh
  have hev := Edge.Window.fixed_window_crossing_limit h hp hα s M v t ht
  have hprob : Tendsto (fun n ↦ (P.real (Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t):ℂ)) atTop
      (𝓝 ((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)) :=
    Complex.continuous_ofReal.continuousAt.tendsto.comp hev
  have hmain := hprob.mul hpow
  let z := ((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u
  have hdiff := (hmain.sub (tendsto_const_nhds (x:=z))).norm
  rw [sub_self,norm_zero] at hdiff
  have hsum := hrare.add hdiff
  rw [zero_add] at hsum
  apply (tendsto_iff_norm_sub_tendsto_zero).2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr : 0 < Edge.scale c α n := Edge.scale_pos h hn
  have hzero (d : ℝ) (hd : d ∉ B n) : w n d=0 := by
    unfold w
    apply indicator_of_notMem
    intro h
    have hh : Edge.scale c α n*d ≤ M := h.2
    apply hd
    exact (le_div_iff₀ hr).mpr (by linarith)
  have hb := rare_window_mixed_bound s (w n) (g n) (hw n) (hg n) (hg1 n)
    (B n) measurableSet_Iic hzero n H
  have hE : Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t =
      {ω | H < ∑ i ∈ Finset.range n,w n (s.obs i ω)} :=
    cut_crossing_as_mark_sum (c:=c) hα s n M v t hH hC
  rw [← hE] at hb
  have hprod (ω : Ω) : (∏ i ∈ Finset.range n,g n (s.obs i ω)) =
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) := by
    rw [← Fin.prod_univ_eq_prod_range]
    rw [hproj]
    simpa [real_inner_comm] using Threshold.scoreChar_prod s 1 (score n) n ω
  simp_rw [hprod] at hb
  let y := ∫ ω in Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) ∂P
  let x := (P.real (Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t):ℂ)*(a n)^n
  change ‖y-z‖ ≤ _
  calc
    _ ≤ ‖y-x‖+‖x-z‖ := by rw [show y-z=(y-x)+(x-z) by ring]; exact norm_add_le _ _
    _ ≤ _ := add_le_add hb le_rfl


theorem fixed_window_mixed_limit {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : Edge.EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : 1<α) (s : IIDSample P ν)
    (G : ℝ → E) (hG : Measurable G) (hG2 : MemLp G 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q)
    (M : ℕ) (hM : 0<M) (v t : ℝ) (u : E)
    (ht : 0<α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ ∫ ω in Edge.Window.sampleCutCrossing (c:=c) (α:=α) s n M v t,
      Complex.exp ((↑⟪normalizedScore s G n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) :=
  fixed_window_rows_limit h hp hα s (fun _ ↦ G) (fun _ ↦ hG)
    (rareRows_constant h hG hG2) hclt M hM v t u ht

open Edge Edge.Window

theorem cut_crossing_subset {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ} (h : EdgeLaw ν c α) (s : IIDSample P ν)
    (M : ℕ) (v t ε : ℝ) (hM : |v| ≤ (M:ℝ)) :
    ∀ᶠ n : ℕ in atTop,
      sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε) ≤ᵐ[P]
        {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
          t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v} ∪
        cutError (c:=c) (α:=α) s n M v ε := by
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let E : Set Ω := {ω | ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∨
    t < score ν α (scale c α n) n (fun i ↦ s.obs i ω) v}
  let H := cutError (c:=c) (α:=α) s n M v ε
  have hb (ω : Ω) (hw : ∀ i, 0 < sampleDistance c α s n i ω) :
      (∃ i < n, sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
        sampleDistance c α s n i ω+v ≤ 0) ↔
      ¬ feasible (scale c α n) n (fun i ↦ s.obs i ω) v := by
    unfold feasible
    push Not
    constructor
    · rintro ⟨i,hi,_,hh⟩
      exact ⟨i,hi,hh⟩
    · rintro ⟨i,hi,hh⟩
      have hh' : sampleDistance c α s n i ω+v ≤ 0 := hh
      have hmem : sampleDistance c α s n i ω ∈ Ioc (0:ℝ) (M:ℝ) :=
        ⟨hw i,by linarith [neg_abs_le v]⟩
      exact ⟨i,hi,hmem,hh⟩
  have hsub₁ : sampleCutCrossing (c:=c) (α:=α) s n M v (t+ε) ≤ᵐ[P] E∪H := by
    filter_upwards [sampleDistance_ae_pos h s hn] with ω hw
    intro he
    by_cases hh : ω ∈ H
    · exact Or.inr hh
    · left
      change (_ ∨ t+ε < sampleCutScore (c:=c) (α:=α) s n M v ω) at he
      rw [hb ω hw] at he
      rcases he with hbad | hs
      · exact Or.inl hbad
      · right
        have hlt : |score ν α (scale c α n) n (fun i ↦ s.obs i ω) v -
          sampleCutScore (c:=c) (α:=α) s n M v ω| < ε := lt_of_not_ge hh
        linarith [(abs_lt.mp hlt).1]
  exact hsub₁

theorem cut_crossing_nullMeasurable {ν : Measure ℝ} {c α : ℝ} (hα : 1 < α) (s : IIDSample P ν)
    (n M : ℕ) (v t : ℝ) (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    NullMeasurableSet (sampleCutCrossing (c:=c) (α:=α) s n M v t) P := by
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  rw [cut_crossing_as_mark_sum (c:=c) hα s n M v t hH hC]
  apply nullMeasurableSet_lt aemeasurable_const
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp_aemeasurable
    ((s.law i).aemeasurable.const_mul _)

theorem fractional_rows_crossing {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p)
    (hα : 1<α) (hα2 : α<2) (s : IIDSample P ν)
    (G : ℕ → ℝ → E) (hG : ∀ n, Measurable (G n)) (hG2 : RareRows ν c α G)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (fun n ↦ normalizedScore s (G n) n) atTop id (fun _ ↦ P) Q)
    (v : ℝ) (u : E) :
    Tendsto (fun n ↦ ∫ ω in {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v},
      Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonThresholdCrossing α v 0):ℂ)*charFun Q u)) := by
  obtain ⟨C,hC,hbound⟩ := Edge.inverse_tail_bound h hpD hα hα2
  have hbound' (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      Window.tailSecond ν (scale c α n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0:ℕ)] with n hb hn
    rwa [Window.tailSecond_eq (scale_pos h hn)]
  let L := (poissonLaw α).real (poissonThresholdCrossing α v 0)
  let F (n : ℕ) : Set Ω := {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v}
  let g (n : ℕ) (ω : Ω) :=
    Complex.exp ((↑⟪normalizedScore s (G n) n ω,u⟫ : ℂ)*Complex.I)
  let z := (L:ℂ)*charFun Q u
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 L) :=
    Edge.fractional_crossing h hpD hα hα2 s v 0
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : E ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  change Tendsto (fun n ↦ ∫ ω in F n,g n ω ∂P) atTop (𝓝 z)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/10
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa [e,one_div] using hh'
  have hthr := poissonThresholdCrossing_zero_continuous hα hα2 v he
  obtain ⟨k,hk⟩ := ((Metric.tendsto_nhds.mp hthr) δ hδ).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hθ : |(poissonLaw α).real (poissonThresholdCrossing α v ε)-L| < δ := by
    simpa only [Real.dist_eq,L,ε] using hk
  have hcut := poissonCutCrossing_limit hα hα2 v ε
  have herror := Window.errorBound_dyadic hα2 C v ε
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  obtain ⟨q,hq₁,hq₂,hq₃⟩ := (((Metric.tendsto_nhds.mp hcut) δ hδ).and
    ((herror.eventually (Iio_mem_nhds hδ)).and
      (hp.eventually (eventually_gt_atTop (2*|v|+1))))).exists
  let M : ℕ := 2^q
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by
    change 2*|v|+1 < (M:ℝ) at hq₃
    linarith
  have hMsmall : |v| ≤ (M:ℝ) := by linarith [abs_nonneg v]
  have hMp : 0 < α*(M:ℝ)^(α-1)+ε := by positivity
  let Lc := (poissonLaw α).real (poissonCutCrossing α M v ε)
  have hLc : |Lc-L| < 2*δ := by
    have hh : |Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε)| < δ := by
      simpa only [Real.dist_eq,Lc,M] using hq₁
    rw [show Lc-L = (Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε))+
      ((poissonLaw α).real (poissonThresholdCrossing α v ε)-L) by ring]
    exact (abs_add_le _ _).trans_lt (by linarith)
  have hErr : Window.errorBound C α M v ε < δ := hq₂
  let E (n : ℕ) := sampleCutCrossing (c:=c) (α:=α) s n M v ε
  let H (n : ℕ) := Window.cutError (c:=c) (α:=α) s n M v ε
  let zc := (Lc:ℂ)*charFun Q u
  have hE := Window.fixed_window_crossing_limit h hpD hα s M v ε hMp
  have hEmix := fixed_window_rows_limit h hpD hα s G hG hG2 hclt M hM v ε u hMp
  have hzc : ‖zc-z‖ < 2*δ := by
    change ‖(Lc:ℂ)*charFun Q u-(L:ℂ)*charFun Q u‖ < _
    rw [← sub_mul,← Complex.ofReal_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs]
    exact (mul_le_mul_of_nonneg_left (norm_charFun_le_one u) (abs_nonneg (Lc-L))).trans_lt
      (by simpa using hLc)
  filter_upwards [(Metric.tendsto_nhds.mp hF) δ hδ,
    (Metric.tendsto_nhds.mp hE) δ hδ,(Metric.tendsto_nhds.mp hEmix) δ hδ,
    Window.cutError_bound h hpD hα s hC hbound' M hM hMv hε,
    cut_crossing_subset h s M v 0 ε hMsmall] with n hnF hnE hnMix hnErr hnsub
  have hfsub : E n ≤ᵐ[P] (F n) ∪ H n := by
    simpa [E,F,H,zero_add] using hnsub
  have hFmeas : NullMeasurableSet (F n) P := by
    unfold F Edge.feasible Edge.score
    push Not
    suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | scale c α n*s.obs i ω+v≤0}) ∪
        {ω | 0 < (α-1)*∑ x ∈ Finset.range n,(scale c α n*s.obs x ω+v)⁻¹ -
          (α-1)*(n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν)}) P by
      convert hh using 1
      ext ω
      simp
    · apply NullMeasurableSet.union
      · exact NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
          nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const
      · apply nullMeasurableSet_lt aemeasurable_const
        exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _

  have hdiff := GPDJoint.mixed_integral_diff_bound
    (cut_crossing_nullMeasurable (c:=c) hα s n M v ε hMp) hFmeas (hg n) (hg1 n) hfsub
  have hnF' : |P.real (F n)-L| < δ := by simpa only [Real.dist_eq] using hnF
  have hnE' : |P.real (E n)-Lc| < δ := by simpa only [Real.dist_eq,E,Lc] using hnE
  have hnMix' : ‖(∫ ω in E n,g n ω ∂P)-zc‖ < δ := by
    simpa only [dist_eq_norm,E,g,zc,Lc] using hnMix
  have herr : P.real (H n) < δ := hnErr.trans_lt hErr
  have hdiff' : ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖ < 6*δ := by
    linarith [(abs_lt.mp hnF').2,(abs_lt.mp hnE').1,(abs_lt.mp hLc).1]
  rw [dist_eq_norm]
  calc
    _ ≤ ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖+
        ‖(∫ ω in E n,g n ω ∂P)-zc‖+‖zc-z‖ := by
      rw [show (∫ ω in F n,g n ω ∂P)-z =
        ((∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P))+((∫ ω in E n,g n ω ∂P)-zc)+(zc-z) by ring]
      exact (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ < η := by dsimp [δ] at *; linarith


theorem fractional_mixed_crossing {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hpD : EdgeDensity ν c α p)
    (hα : 1<α) (hα2 : α<2) (s : IIDSample P ν)
    (G : ℝ → E) (hG : Measurable G) (hG2 : MemLp G 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q)
    (v : ℝ) (u : E) :
    Tendsto (fun n ↦ ∫ ω in {ω | ¬ Edge.feasible (Edge.scale c α n) n (fun i ↦ s.obs i ω) v ∨
      0 < Edge.score ν α (Edge.scale c α n) n (fun i ↦ s.obs i ω) v},
      Complex.exp ((↑⟪normalizedScore s G n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonThresholdCrossing α v 0):ℂ)*charFun Q u)) :=
  fractional_rows_crossing h hpD hα hα2 s (fun _ ↦ G) (fun _ ↦ hG)
    (rareRows_constant h hG hG2) hclt v u

/-- A rare disagreement does not change a bounded mixed integral. -/
theorem mixed_tail_transfer {A B : ℕ → Set Ω}
    (hA : ∀ n, NullMeasurableSet (A n) P) (hB : ∀ n, NullMeasurableSet (B n) P)
    (g : ℕ → Ω → ℂ) (hg : ∀ n, AEMeasurable (g n) P)
    (hg1 : ∀ n w, ‖g n w‖≤1)
    (hdis : Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0))
    {z : ℂ} (hlim : Tendsto (fun n ↦ ∫ w in B n,g n w ∂P) atTop (𝓝 z)) :
    Tendsto (fun n ↦ ∫ w in A n,g n w ∂P) atTop (𝓝 z) := by
  let D n := (A n \ B n) ∪ (B n \ A n)
  have hD (n : ℕ) : NullMeasurableSet (D n) P :=
    ((hA n).diff (hB n)).union ((hB n).diff (hA n))
  have hb (n : ℕ) : ‖(∫ w in A n,g n w ∂P)-(∫ w in B n,g n w ∂P)‖≤P.real (D n) := by
    have hi : Integrable (g n) P :=
      ⟨(hg n).aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ (hg1 n))⟩
    rw [← integral_indicator₀ (hA n),← integral_indicator₀ (hB n),
      ← integral_sub (hi.indicator₀ (hA n)) (hi.indicator₀ (hB n))]
    apply (norm_integral_le_integral_norm _).trans
    have he : (∫ w, (D n).indicator (fun _ ↦ (1:ℝ)) w ∂P)=P.real (D n) := by
      rw [integral_indicator₀ (hD n)]
      simp [measureReal_def]
    rw [← he]
    apply integral_mono ((hi.indicator₀ (hA n)).sub (hi.indicator₀ (hB n))).norm
      ((integrable_const _).indicator₀ (hD n))
    intro w
    by_cases ha : w∈A n <;> by_cases hb : w∈B n <;>
      simp [D,ha,hb,hg1 n w]
  have hzero : Tendsto (fun n ↦ (∫ w in A n,g n w ∂P)-(∫ w in B n,g n w ∂P)) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [sub_zero]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hdis
      (fun _ ↦ norm_nonneg _) hb
  have hh := hzero.add hlim
  simpa only [zero_add,sub_add_cancel] using hh

/-- Transfer from an inverse-gap score crossing to an actual estimator's
tail. The hypotheses are measurable tail events and a feasible-score error
vanishing at every fixed tolerance. No independence assumption is needed. -/
theorem crossing_disagreement {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : EdgeLaw ν c α) {p : ℝ → ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) (s : IIDSample P ν) (v : ℝ)
    (S : ℕ → Ω → ℝ)
    (herr : ∀ ε>0, Tendsto (fun n ↦ P.real {w |
      Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∧
      ε≤|S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|}) atTop (𝓝 0)) :
    let A n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨ 0<S n w}
    let B n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
      0<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v}
    Tendsto (fun n ↦ P.real ((A n \ B n) ∪ (B n \ A n))) atTop (𝓝 0) := by
  let A n := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨ 0<S n w}
  let B (n : ℕ) (t : ℝ) := {w | ¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
    t<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v}
  let L := fun t ↦ (poissonLaw α).real (poissonThresholdCrossing α v t)
  change Tendsto (fun n ↦ P.real ((A n \ B n 0) ∪ (B n 0 \ A n))) atTop (𝓝 0)
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le measureReal_nonneg,?_⟩
  intro η hη
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa only [e,one_div] using hh'
  have hpos := poissonThresholdCrossing_zero_continuous ha ha2 v he
  have hneg := poissonThresholdCrossing_zero_continuous ha ha2 v (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using he.neg)
  obtain ⟨k,hk⟩ := ((hneg.sub hpos).eventually (Iio_mem_nhds (show L 0-L 0<η/2 by linarith))).exists
  let ε := e k
  have hε : 0<ε := by dsimp [ε,e]; positivity
  have hlimneg := fractional_crossing h hp ha ha2 s v (-ε)
  have hlimpos := fractional_crossing h hp ha ha2 s v ε
  have hdiff : Tendsto (fun n ↦ P.real (B n (-ε))-P.real (B n ε)) atTop (𝓝 (L (-ε)-L ε)) :=
    hlimneg.sub hlimpos
  have hk' : L (-ε)-L ε<η/2 := hk
  filter_upwards [hdiff.eventually (Iio_mem_nhds hk'),(herr ε hε).eventually
    (Iio_mem_nhds (show (0:ℝ)<η/2 by positivity))] with n hn hh
  let D := {w | Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∧
      ε≤|S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|}
  have hsub : (A n \ B n 0) ∪ (B n 0 \ A n) ⊆ (B n (-ε) \ B n ε) ∪ D := by
    intro w hw
    by_cases hd : w∈D
    · exact Or.inr hd
    · left
      have hf : Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v := by
        by_contra hnf
        rcases hw with hw|hw
        · exact hw.2 (Or.inl hnf)
        · exact hw.2 (Or.inl hnf)
      have herr' : |S n w-Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v|<ε :=
        lt_of_not_ge fun hge ↦ hd ⟨hf,hge⟩
      have hs := abs_lt.mp herr'
      rcases hw with hw|hw
      · have hS : 0<S n w := hw.1.resolve_left (not_not_intro hf)
        have hB : Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v≤0 :=
          le_of_not_gt fun hb ↦ hw.2 (Or.inr hb)
        refine ⟨Or.inr (by linarith [hs.2]), ?_⟩
        intro hb
        change (¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
          ε<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v) at hb
        rcases hb with hb|hb
        · exact hb hf
        · linarith
      · have hB : 0<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v :=
          hw.1.resolve_left (not_not_intro hf)
        have hS : S n w≤0 := le_of_not_gt fun hs ↦ hw.2 (Or.inr hs)
        refine ⟨Or.inr (by linarith), ?_⟩
        intro hb
        change (¬ Edge.feasible (scale c α n) n (fun i ↦ s.obs i w) v ∨
          ε<Edge.score ν α (scale c α n) n (fun i ↦ s.obs i w) v) at hb
        rcases hb with hb|hb
        · exact hb hf
        · linarith [hs.1]
  have hmono : B n ε⊆B n (-ε) := by
    intro w hw
    rcases hw with h|h
    · exact Or.inl h
    · exact Or.inr (by linarith)
  have hmeas : NullMeasurableSet (B n ε) P := by
    unfold B Edge.feasible Edge.score
    push Not
    suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | scale c α n*s.obs i ω+v≤0}) ∪
        {ω | ε < (α-1)*∑ x ∈ Finset.range n,(scale c α n*s.obs x ω+v)⁻¹ -
          (α-1)*(n:ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν)}) P by
      convert hh using 1
      ext ω
      simp
    apply NullMeasurableSet.union
    · exact NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
        nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const
    · apply nullMeasurableSet_lt aemeasurable_const
      exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
        (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _
  have hbound := (measureReal_mono (μ:=P) hsub).trans (measureReal_union_le (B n (-ε) \ B n ε) D)
  have he := measureReal_inter_add_sdiff₀ (μ:=P) (s:=B n (-ε)) hmeas
  rw [inter_eq_right.mpr hmono] at he
  change P.real D<η/2 at hh
  linarith

theorem crossing_nullMeasurable {ν : Measure ℝ}
    (s : IIDSample P ν) (r : ℝ) (n : ℕ) (v : ℝ)
    {S : Ω → ℝ} (hS : AEMeasurable S P) (t : ℝ) :
    NullMeasurableSet {w | ¬ Edge.feasible r n (fun i ↦ s.obs i w) v ∨ t<S w} P := by
  unfold Edge.feasible
  push Not
  suffices hh : NullMeasurableSet
      ((⋃ i : ℕ, ⋃ _ : i<n, {ω | r*s.obs i ω+v≤0}) ∪ {ω | t<S ω}) P by
    convert hh using 1
    ext ω
    simp
  exact (NullMeasurableSet.iUnion fun i ↦ NullMeasurableSet.iUnion fun _ : i<n ↦
    nullMeasurableSet_le (((s.law i).aemeasurable.const_mul _).add_const _) aemeasurable_const).union
    (nullMeasurableSet_lt aemeasurable_const hS)

theorem raw_score_aemeasurable {ν : Measure ℝ}
    (s : IIDSample P ν) (α r : ℝ) (n : ℕ) (v : ℝ) :
    AEMeasurable (fun w ↦ Edge.score ν α r n (fun i ↦ s.obs i w) v) P := by
  unfold Edge.score
  exact (AEMeasurable.const_mul (Finset.aemeasurable_fun_sum _ fun i _ ↦
    (((s.law i).aemeasurable.const_mul _).add_const _).inv) _).sub_const _

end Asymptotics.SupportMixed
