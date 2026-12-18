module

public import Asymptotics.Families.C1Near
public import Asymptotics.Families.C1RemainderCommon
public import Asymptotics.Wald.BlocksEnvelope
public import Asymptotics.Confine.Basic
import Mathlib.Analysis.InnerProductSpace.Calculus
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-! # Dimension-free local likelihood via relative-score envelopes

A score differentiable at truth almost everywhere, with a locally integrable
relative Lipschitz envelope, admits a shrinking-ball uniform LLN for its
linearization. The derivative need not be continuous on the ball (nor exist
at every observation). No moment above order one of the derivative envelope,
and no restriction on parameter dimension, is needed.
-/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.RelativeScoreLLN

variable {d : ℕ} {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {ν : Measure X} {P : Measure Ω}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

structure LocalData (ν : Measure X) (p : InteriorPoint V)
    (ℓ : X → V → ℝ) (g : X → V → V) (H : X → V →L[ℝ] V) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  deriv_log : ∀ x q, q∈Metric.closedBall p.truth radius →
    HasFDerivAt (ℓ x) (innerSL ℝ (g x q)) q
  continuous_score : ∀ x, ContinuousOn (g x) (Metric.closedBall p.truth radius)
  measurable_score : ∀ q∈Metric.closedBall p.truth radius, Measurable (fun x ↦ g x q)
  measurable_hessian : Measurable H
  integrable_hessian : Integrable H ν
  deriv_score_ae : ∀ᵐ x ∂ν, HasFDerivAt (g x) (H x) p.truth
  envelope : X → ℝ
  integrable_envelope : Integrable envelope ν
  bound : ∀ᵐ x ∂ν, ∀ q∈Metric.closedBall p.truth radius,
    ‖g x q-g x p.truth‖ ≤ envelope x*‖q-p.truth‖

theorem relative_envelope {p : InteriorPoint V} {ℓ : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V} (h : LocalData ν p ℓ g H)
    {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, r≤h.radius ∧ ∃ e : X → ℝ, Measurable e ∧ Integrable e ν ∧
      (∫ x,e x ∂ν)<ε ∧
      ∀ᵐ x ∂ν, ∀ q∈Metric.closedBall p.truth r,
        ‖g x q-g x p.truth-H x (q-p.truth)‖≤e x*‖q-p.truth‖ := by
  let K := Metric.closedBall p.truth h.radius
  let D := K \ {p.truth}
  let L (x : X) (q : V) := ‖g x q-g x p.truth-H x (q-p.truth)‖/‖q-p.truth‖
  have hpK : p.truth∈K := Metric.mem_closedBall_self h.radius_pos.le
  have hm (q : V) (hq : q∈D) : Measurable (fun x ↦ L x q) :=
    (((h.measurable_score q hq.1).sub (h.measurable_score _ hpK)).sub
      ((ContinuousLinearMap.measurable_apply (q-p.truth)).comp h.measurable_hessian)).norm.div_const _
  have hc (x : X) : ContinuousOn (L x) D := by
    have h₁ := (h.continuous_score x).mono (show D⊆K from diff_subset)
    have h₂ : Continuous (fun q : V ↦ H x (q-p.truth)) :=
      (H x).continuous.comp (continuous_id.sub continuous_const)
    exact ((h₁.sub continuousOn_const).sub h₂.continuousOn).norm.div
      ((continuous_id.sub continuous_const).norm.continuousOn)
      (fun q hq ↦ norm_ne_zero_iff.mpr (sub_ne_zero.mpr (fun he ↦ hq.2 he)))
  have hi := h.integrable_envelope.add h.integrable_hessian.norm
  have hb : ∀ᵐ x ∂ν, ∀ q∈D, L x q≤h.envelope x+‖H x‖ := by
    filter_upwards [h.bound] with x hx q hq
    have hqne : q≠p.truth := fun he ↦ hq.2 he
    have hp : 0<‖q-p.truth‖ := norm_pos_iff.mpr (sub_ne_zero.mpr hqne)
    apply (div_le_iff₀ hp).2
    calc
      _ ≤ ‖g x q-g x p.truth‖+‖H x (q-p.truth)‖ := norm_sub_le _ _
      _ ≤ h.envelope x*‖q-p.truth‖+‖H x‖*‖q-p.truth‖ :=
        add_le_add (hx q hq.1) ((H x).le_opNorm _)
      _ = _ := by ring
  have hl : ∀ᵐ x ∂ν, ∀ c>0, ∃ W∈𝓝 p.truth,
      ∀ q∈D ∩ id ⁻¹' W, L x q≤(0:ℝ)+c := by
    filter_upwards [h.deriv_score_ae] with x hx
    intro c hc
    have hev := Asymptotics.isLittleO_iff.mp hx.isLittleO hc
    refine ⟨{q | ‖g x q-g x p.truth-H x (q-p.truth)‖≤c*‖q-p.truth‖},hev,?_⟩
    intro q hq
    have hn : 0<‖q-p.truth‖ := norm_pos_iff.mpr (sub_ne_zero.mpr (fun he ↦ hq.1.2 he))
    exact (div_le_iff₀ hn).2 (by simpa using hq.2)
  obtain ⟨U,e,hU,hpU,hem,hei,hub,he⟩ := exists_integrable_neighborhood_envelope
    (z:=p.truth) (domain:=D) (embed:=id) (L:=L) (floor:=fun _ ↦ (0:ℝ))
    (upper:=fun x ↦ h.envelope x+‖H x‖) (target:=ε)
    hm hc measurable_const (by simp) hi hb hl (by simpa using hε)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds hpU)
  let s := min (r/2) h.radius
  have hs : 0<s := lt_min (half_pos hr) h.radius_pos
  refine ⟨s,hs,min_le_right _ _,e,hem,hei,he,?_⟩
  filter_upwards [hub] with x hx q hq
  by_cases hqeq : q=p.truth
  · simp [hqeq]
  have hqD : q∈D := ⟨Metric.closedBall_subset_closedBall (min_le_right _ _) hq,hqeq⟩
  have hqU : q∈U := hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt
    ((min_le_left _ _).trans_lt (by linarith))))
  have hqL := hx q ⟨hqD,hqU⟩
  exact (div_le_iff₀ (norm_pos_iff.mpr (sub_ne_zero.mpr hqeq))).mp hqL

variable [IsProbabilityMeasure P] [IsProbabilityMeasure ν]

theorem uniform_score {p : InteriorPoint V} {ℓ : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V} (h : LocalData ν p ℓ g H)
    (sample : IIDSample P ν) (J : V →L[ℝ] V)
    (hmean : (∫ x,H x ∂ν) = -J) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, r≤h.radius ∧ Tendsto (fun n ↦ P {w | ¬ ∀ q∈Metric.closedBall p.truth r,
      ‖empiricalMean sample (fun x ↦ g x q) n w -
        empiricalMean sample (fun x ↦ g x p.truth) n w + J (q-p.truth)‖
        ≤ ε*‖q-p.truth‖}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hrH,e,hem,hei,he,hbound⟩ := relative_envelope h (half_pos hε)
  let S (n : ℕ) (w : Ω) := empiricalMean sample H n w
  let T (n : ℕ) (w : Ω) := empiricalMean sample e n w
  let G (n : ℕ) := {w | T n w < ε/2 ∧ ‖S n w+J‖<ε/2}
  have hTm (n : ℕ) : AEMeasurable (T n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hem.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hSm (n : ℕ) : AEMeasurable (S n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ h.measurable_hessian.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hG (n : ℕ) : NullMeasurableSet (G n) P :=
    (nullMeasurableSet_lt (hTm n) aemeasurable_const).inter
      (nullMeasurableSet_lt ((hSm n).add_const J).norm aemeasurable_const)
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w∈G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hem hei,
      sample.empiricalMean_tendsto_ae h.measurable_hessian h.integrable_hessian] with w ht hs
    have hs' : Tendsto (fun n ↦ ‖S n w+J‖) atTop (𝓝 0) := by
      have hh := (hs.add tendsto_const_nhds (b:=J)).norm
      rw [hmean,neg_add_cancel,norm_zero] at hh
      exact hh
    filter_upwards [ht.eventually (Iio_mem_nhds he),hs'.eventually (Iio_mem_nhds (half_pos hε))] with n hn hn'
    exact ⟨hn,hn'⟩
  have hsmall := nullEvent_failure hG hev
  let E : Set Ω := {w | ∀ i : ℕ, ∀ q∈Metric.closedBall p.truth r,
    ‖g (sample.obs i w) q-g (sample.obs i w) p.truth-H (sample.obs i w) (q-p.truth)‖
      ≤e (sample.obs i w)*‖q-p.truth‖}
  have hE : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have hh := hbound
    rw [← (sample.law i).map_eq] at hh
    exact ae_of_ae_map (sample.law i).aemeasurable hh
  refine ⟨r,hr,hrH,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsmall
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have hsub : {w | ¬ ∀ q∈Metric.closedBall p.truth r,
      ‖empiricalMean sample (fun x ↦ g x q) n w -
        empiricalMean sample (fun x ↦ g x p.truth) n w + J (q-p.truth)‖
        ≤ ε*‖q-p.truth‖} ⊆ (G n)ᶜ ∪ Eᶜ := by
    intro w hw
    by_contra hbad
    have hg : w∈G n := not_not.mp fun hh ↦ hbad (Or.inl hh)
    have he' : w∈E := not_not.mp fun hh ↦ hbad (Or.inr hh)
    apply hw
    intro q hq
    let v := q-p.truth
    let R := ∑ i ∈ Finset.range n, (g (sample.obs i w) q-g (sample.obs i w) p.truth-
      H (sample.obs i w) v)
    have hR : ‖(n:ℝ)⁻¹ • R‖≤T n w*‖v‖ := by
      rw [norm_smul,Real.norm_of_nonneg (by positivity)]
      have hsum : ‖R‖ ≤ ∑ i ∈ Finset.range n, e (sample.obs i w)*‖v‖ :=
        (norm_sum_le _ _).trans (Finset.sum_le_sum fun i _ ↦ he' i q hq)
      calc
        _ ≤ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,e (sample.obs i w)*‖v‖ :=
          mul_le_mul_of_nonneg_left hsum (by positivity)
        _ = _ := by unfold T empiricalMean; rw [← Finset.sum_mul]; simp [smul_eq_mul,mul_assoc]
    have heq : empiricalMean sample (fun x ↦ g x q) n w -
        empiricalMean sample (fun x ↦ g x p.truth) n w + J v =
        (n:ℝ)⁻¹ • R + (S n w+J) v := by
      simp only [R,S,empiricalMean,Finset.sum_sub_distrib,ContinuousLinearMap.add_apply,
        ContinuousLinearMap.smul_apply,ContinuousLinearMap.sum_apply,smul_sub]
      abel
    rw [heq]
    exact (norm_add_le _ _).trans ((add_le_add hR ((S n w+J).le_opNorm v)).trans
      (by have h1 := mul_le_mul_of_nonneg_right hg.1.le (norm_nonneg v)
          have h2 := mul_le_mul_of_nonneg_right hg.2.le (norm_nonneg v)
          linarith only [h1,h2]))
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans_eq (by rw [hE,add_zero]))

theorem quadratic_deriv (J : V →L[ℝ] V) (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (p q : V) :
    HasFDerivAt (fun t ↦ ⟪J (t-p),t-p⟫_ℝ/2) (innerSL ℝ (J (q-p))) q := by
  have h := (hasFDerivAt_id (𝕜 := ℝ) q).sub_const p
  have hJ := J.hasFDerivAt.comp q h
  have hh := (hJ.inner ℝ h).const_mul (1/2:ℝ)
  have hh' := hh.congr_fderiv (g' := innerSL ℝ (J (q-p))) ?_
  · convert hh' using 1
    funext t
    simp [Function.comp_apply,id]
    ring
  ·
    ext v
    change (1/2:ℝ)*(⟪J (q-p),v⟫_ℝ+⟪J v,q-p⟫_ℝ)=⟪J (q-p),v⟫_ℝ
    rw [hsym v (q-p)]
    ring

theorem sample_expansion {p : InteriorPoint V} {ℓ : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V} (h : LocalData ν p ℓ g H)
    (sample : IIDSample P ν) (J : V →L[ℝ] V)
    (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    {n : ℕ} (hn : 0<n) (w : Ω) {r ε : ℝ} (hr : 0<r) (hrH : r≤h.radius)
    (hε : 0≤ε)
    (hu : ∀ q∈Metric.closedBall p.truth r,
      ‖empiricalMean sample (fun x ↦ g x q) n w -
        empiricalMean sample (fun x ↦ g x p.truth) n w + J (q-p.truth)‖ ≤ ε*‖q-p.truth‖)
    {q : V} (hq : q∈Metric.closedBall p.truth r) :
    let a := Real.sqrt (n:ℝ) • (q-p.truth)
    |(sampleLogLikelihood sample ℓ n w p.truth-sampleLogLikelihood sample ℓ n w q)-
      (⟪J a,a⟫_ℝ/2-⟪normalizedScore sample (fun x ↦ g x p.truth) n w,a⟫_ℝ)|
      ≤ε*‖a‖^2 := by
  dsimp only
  let t := p.truth
  let G (q : V) := ∑ i ∈ Finset.range n,g (sample.obs i w) q
  let F (q : V) := sampleLogLikelihood sample ℓ n w q+(n:ℝ)*(⟪J (q-t),q-t⟫_ℝ/2)
  let D (q : V) := innerSL ℝ (G q+(n:ℝ) • J (q-t))
  have hd (q : V) (hq : q∈Metric.closedBall t r) : HasFDerivAt F (D q) q := by
    have h₁ : HasFDerivAt (sampleLogLikelihood sample ℓ n w) (innerSL ℝ (G q)) q := by
      dsimp only [G]
      rw [map_sum]
      exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ (Metric.closedBall_subset_closedBall hrH hq)
    have h₂ := (quadratic_deriv J hsym t q).const_mul (n:ℝ)
    have hh := h₁.add h₂
    change HasFDerivAt (sampleLogLikelihood sample ℓ n w +
      fun q ↦ (n:ℝ)*(⟪J (q-t),q-t⟫_ℝ/2)) (D q) q
    simpa only [D,map_add,map_smul] using hh
  have hlin (q : V) (hq : q∈Metric.closedBall t r) : ‖D q-D t‖≤((n:ℝ)*ε)*‖q-t‖ := by
    have hD : D q-D t=innerSL ℝ (G q-G t+(n:ℝ) • J (q-t)) := by
      dsimp [D]
      simp only [sub_self,map_zero,smul_zero,add_zero,map_add,map_sub]
      abel
    rw [hD,innerSL_apply_norm]
    have hh := mul_le_mul_of_nonneg_left (hu q hq) (show 0≤(n:ℝ) by positivity)
    rw [← Real.norm_of_nonneg (show 0≤(n:ℝ) by positivity),← norm_smul] at hh
    have hEq : (n:ℝ) • (empiricalMean sample (fun x ↦ g x q) n w -
        empiricalMean sample (fun x ↦ g x t) n w + J (q-t)) =
        G q-G t+(n:ℝ) • J (q-t) := by
      simp only [empiricalMean,smul_add,smul_sub,smul_smul,
        mul_inv_cancel₀ (show (n:ℝ)≠0 by exact_mod_cast hn.ne'),one_smul,G]
    rw [hEq,Real.norm_of_nonneg (show 0≤(n:ℝ) by positivity)] at hh
    simpa only [mul_assoc] using hh
  have hb := C1RemainderCommon.remainder_bound (p:=t) (D:=D)
    (mul_nonneg (Nat.cast_nonneg n) hε) hr.le hd hlin hq
  let a := Real.sqrt (n:ℝ) • (q-t)
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 := Real.sq_sqrt (show 0≤(n:ℝ) by positivity)
  have hquad : ⟪J a,a⟫_ℝ=(n:ℝ)*⟪J (q-t),q-t⟫_ℝ := by
    dsimp [a]
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,← mul_assoc,← pow_two,hs2]
  have hscore : ⟪normalizedScore sample (fun x ↦ g x t) n w,a⟫_ℝ=⟪G t,q-t⟫_ℝ := by
    unfold normalizedScore a G
    rw [real_inner_smul_left,real_inner_smul_right,← mul_assoc,inv_mul_cancel₀ hs.ne',one_mul]
  have hnorm : ‖a‖^2=(n:ℝ)*‖q-t‖^2 := by
    unfold a
    rw [norm_smul,Real.norm_of_nonneg hs.le,mul_pow,hs2]
  change |(sampleLogLikelihood sample ℓ n w t-sampleLogLikelihood sample ℓ n w q)-
    (⟪J a,a⟫_ℝ/2-⟪normalizedScore sample (fun x ↦ g x t) n w,a⟫_ℝ)|≤ε*‖a‖^2
  rw [hquad,hscore,hnorm]
  have he : sampleLogLikelihood sample ℓ n w t-sampleLogLikelihood sample ℓ n w q-
    ((n:ℝ)*⟪J (q-t),q-t⟫_ℝ/2-⟪G t,q-t⟫_ℝ)=
      -C1RemainderCommon.err F t (D t) q := by
    simp [C1RemainderCommon.err,F,D]
    ring
  rw [he,abs_neg]
  exact hb.trans (by ring_nf; exact le_rfl)

section Limits
variable {p : InteriorPoint V} {ℓ : X → V → ℝ} {g : X → V → V} {H : X → V →L[ℝ] V}
theorem LocalData.near_mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (h : LocalData ν p ℓ g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x,H x ∂ν)=-(J : V →L[ℝ] V))
    (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (hpos : ∀ v : V, v≠0 → 0<⟪J v,v⟫_ℝ)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : FiniteNear.NearMaximizes sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample (fun x ↦ g x p.truth) n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample (fun x ↦ g x p.truth) n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let a := rootNError m.estimate p.truth
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore sample (fun x ↦ g x p.truth) n w)
  let A (n : ℕ) (w : Ω) (θ : (EuclideanSpace ℝ (Fin d))) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : (EuclideanSpace ℝ (Fin d))) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample (fun x ↦ g x p.truth) n w,v⟫
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) hpos
  have hlin : TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨ε, hε, hcmp⟩ := Chaining.relative_quadratic_comparison (d := d) hk hR ht
    obtain ⟨r,hr,hrH,hstoch⟩ := uniform_score h sample (J : V →L[ℝ] V) hmean hε
    have hstoch' := hstoch.eventually (Iio_mem_nhds hη')
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := (hmax (k*t^2/8) (by positivity)).eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hstoch', hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnstoch hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ (m.estimate n w ∈ p.domain ∧ ∀ θ ∈ p.domain,
      sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w)+k*t^2/8)}
    let F : Set Ω := {w | ¬ ∀ q : V, q∈Metric.closedBall p.truth r →
      ‖(empiricalMean (F:=V) sample (fun x ↦ g x q) n w -
        empiricalMean (F:=V) sample (fun x ↦ g x p.truth) n w + (J : V →L[ℝ] V) (q-p.truth) : V)‖ ≤ ε*‖(q-p.truth : V)‖}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : m.estimate n w ∈ p.domain ∧ ∀ θ ∈ p.domain,
          sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w)+k*t^2/8 :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ q∈Metric.closedBall p.truth r,
          ‖(empiricalMean (F:=V) sample (fun x ↦ g x q) n w -
            empiricalMean (F:=V) sample (fun x ↦ g x p.truth) n w + (J : V →L[ℝ] V) (q-p.truth) : V)‖ ≤ ε*‖(q-p.truth : V)‖ :=
        not_not.mp fun h ↦ hbad (Or.inr h)
      let θb : V := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
      have hθb : dist θb p.truth < r := by
        rw [dist_eq_norm, show θb - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by dsimp only [θb]; rw [add_sub_cancel_left],
          norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
        apply (div_lt_iff₀ hs).mpr
        exact hb.trans (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hnsqrt)
      have hθaK : m.estimate n w∈Metric.closedBall p.truth r := Metric.mem_closedBall.mpr ha.le
      have hθbK : θb∈Metric.closedBall p.truth r := Metric.mem_closedBall.mpr hθb.le
      have hbscale : Real.sqrt (n : ℝ) • (θb-p.truth) = b n w := by
        dsimp [θb]
        rw [add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
      have haexp := sample_expansion h sample (J : V →L[ℝ] V) hsym hn w hr hrH hε.le hstochw hθaK
      have hbexp := sample_expansion h sample (J : V →L[ℝ] V) hsym hn w hr hrH hε.le hstochw hθbK
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ ε*‖a n w‖^2 at haexp
      change |A n w θb - q n w (Real.sqrt (n:ℝ) • (θb-p.truth))| ≤
        ε*‖Real.sqrt (n:ℝ) • (θb-p.truth)‖^2 at hbexp
      rw [hbscale] at hbexp
      have haexp' := haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
      have hbexp' := hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        quadratic_growth (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) hsym hbound (J.apply_symm_apply _) _
      have hAa : A n w (m.estimate n w) ≤ A n w θb+k*t^2/8 := by
        have hh := hmaxw.2 θb (h.ball_subset (Metric.closedBall_subset_closedBall hrH hθbK))
        dsimp [A]
        linarith
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp' hbexp' (by linarith))
    calc
      _ ≤ P (((B ∪ C) ∪ D) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ D) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) hnstoch
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  refine ⟨hlin, hcons, ?_⟩
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

/-- Gaussian efficiency in the library's common vocabulary. The score
moments supply the inverse-information CLT, and the global consistency
argument may be any route (e.g. block Wald). -/
theorem LocalData.efficient_near_mle_limit
    (h : LocalData ν p ℓ g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x,H x ∂ν)=-(J : V →L[ℝ] V))
    (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (hpos : ∀ v : V, v≠0 → 0<⟪J v,v⟫_ℝ)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν (fun x ↦ g x p.truth) I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : FiniteNear.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I := by
  have hInv (x : EuclideanSpace ℝ (Fin d)) :
      J.symm x = Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x := by
    apply J.injective
    rw [J.apply_symm_apply]
    change x = (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d)))
      (Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x)
    rw [hI, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit), map_one]
    rfl
  have hc : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample (fun x ↦ g x p.truth) n w)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
    simpa only [hInv] using moments.inverse_information_clt sample
  obtain ⟨he, hco, hl⟩ := h.near_mle_limit J hmean hsym hpos sample m hcons hmax hc
  exact ⟨by simpa only [hInv] using he, hco, moments.posDef, hl⟩


end Limits

end Asymptotics.RelativeScoreLLN
