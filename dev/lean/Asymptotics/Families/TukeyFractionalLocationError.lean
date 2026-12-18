module

public import Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

/-!
# Translation of the fractional Tukey score

Split the residual at the midpoint, subtracting both inverse poles.
The two one-sided remainders are translates of the same function of
distance, with equal centerings. Each can be estimated separately
without assuming independent observations at opposite edges.

## Deviations

The approximation is in probability at each fixed local displacement
on the joint feasibility event. The shape and scale are fixed.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.TukeyFractionalCenter
open Edge SupportEdgeTruncation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- Translation analogue of the radius estimate. Extend the remainder
constantly beyond distance one, allowing observations to cross the cut. -/
theorem weaker_pole_translation (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1 < α) (ha2 : α < 2) {κ C : ℝ} (hk : 0 < κ) (hk1 : κ ≤ 1) (hC : 0 ≤ C)
    (hsupp : ∀ᵐ d ∂ν, d ∈ Ioc (0 : ℝ) 2)
    {f : ℝ → ℝ} (hf : ∀ d ∈ Ioc (0 : ℝ) 1, DifferentiableAt ℝ f d)
    (hb : ∀ d ∈ Ioc (0 : ℝ) 1, |deriv f d| ≤ C * d ^ (κ - 2)) (s : IIDSample P ν)
    (v ε : ℝ) (hε : 0 < ε) :
    let g := fun d ↦ f (min d 1)
    Tendsto (fun n ↦ P.real {ω | Edge.feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∧
      ε ≤ |(∑ i ∈ Finset.range n, (g (s.obs i ω + v / scale c α n) - g (s.obs i ω))) /
        scale c α n|}) atTop (𝓝 0) := by
  intro g
  let r := scale c α
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro η hη
  obtain ⟨δ,hδ,hnear⟩ :=
    ParetoClanFractionalScore.near_contact_limit_small he s v (η/3) (by positivity)
  obtain ⟨m,hm,hmin⟩ :=
    ParetoClanFractionalScore.near_contact_limit_small he s 0 (η/3) (by positivity)
  let B := 2*(1+|v|/δ)
  have hB : 1≤B := by dsimp [B]; linarith [div_nonneg (abs_nonneg v) hδ.le]
  let K := C*B^(2-κ)* (2*|v|)
  have hK : 0≤K := mul_nonneg (mul_nonneg hC (rpow_nonneg (by linarith) _)) (by positivity)
  let G (n : ℕ) (d : ℝ) := K/(r n)^2*(Ioi (m/r n)).indicator (fun d ↦ d^(κ-2)) d
  have hGm (n : ℕ) : Measurable (G n) :=
    ((show Measurable (fun d : ℝ ↦ d^(κ-2)) by fun_prop).indicator measurableSet_Ioi).const_mul _
  have hr0 : r 0=0 := by unfold r scale; simp [Real.zero_rpow (inv_ne_zero he.exponent_pos.ne')]
  have hGi (n : ℕ) : Integrable (G n) ν := by
    by_cases hn : 0<n
    · exact ((integrable_indicator_iff measurableSet_Ioi).mpr
        (power_above_integrable (ν:=ν) (div_pos hm (scale_pos he hn))
          (by linarith : κ≤2))).const_mul _
    · have hn' : n=0 := by omega
      subst n
      have h : G 0=fun _ ↦ 0 := by funext d; simp [G,hr0]
      rw [h]
      exact integrable_const 0
  have hGn (n : ℕ) : ∀ᵐ d ∂ν,0≤G n d := by
    filter_upwards [he.distance_pos] with d hd
    unfold G
    by_cases hmem : d∈Ioi (m/r n)
    · rw [indicator_of_mem hmem]
      exact mul_nonneg (div_nonneg hK (sq_nonneg _)) (rpow_nonneg hd.le _)
    · simp only [indicator_of_notMem hmem,mul_zero,le_refl]
  have hGmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,G n d ∂ν)) atTop (𝓝 0) := by
    have h := (truncated_power_small he hp ha ha2 hk (by linarith) hm).const_mul K
    rw [mul_zero] at h
    apply h.congr
    intro n
    unfold G
    rw [integral_const_mul,integral_indicator measurableSet_Ioi]
    change K*((n:ℝ)/(r n)^2*(∫ d in Ioi (m/r n),d^(κ-2) ∂ν))=_
    ring
  let A (n : ℕ) (ω : Ω) := ∑ i∈Finset.range n,G n (s.obs i ω)
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) :=
    nonnegativeRows_negligible s hGm hGi hGn hGmean
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hA ε hε).eventually
    (Iio_mem_nhds (show 0<η/3 by positivity))
  have hpos : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioc (0:ℝ) 2 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioc.mem).mpr hsupp
  filter_upwards [hnear,hmin,hE,eventually_gt_atTop (0:ℕ)]
    with n hnear' hmin' hE' hn
  have hr := scale_pos he hn
  have hr' : 0<r n := hr
  let E := {ω | ε≤‖A n ω-0‖}
  let F := {ω | ∃ i : Fin n,0<r n*s.obs i ω+v ∧ r n*s.obs i ω+v≤δ}
  let H := {ω | ∃ i : Fin n,0<r n*s.obs i ω+0 ∧ r n*s.obs i ω+0≤m}
  have hsub : {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∧
      ε≤ |(∑ i∈Finset.range n,(g (s.obs i ω+v/r n)-g (s.obs i ω)))/r n|} ≤ᵐ[P] (E∪F)∪H := by
    filter_upwards [hpos] with ω hw
    rintro ⟨hfeas,herr⟩
    by_contra hbad
    have hgap (i : ℕ) (hi : i∈Finset.range n) : δ<r n*s.obs i ω+v :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,
        hfeas i (Finset.mem_range.mp hi),h⟩))
    have htruth (i : ℕ) (hi : i∈Finset.range n) : m/r n<s.obs i ω := by
      apply (div_lt_iff₀ hr).mpr
      by_contra! hh
      exact hbad (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,by linarith [mul_pos hr (hw i).1],by linarith⟩)
    have hbound (i : ℕ) (hi : i∈Finset.range n) :
        |g (s.obs i ω+v/r n)-g (s.obs i ω)|/r n ≤ G n (s.obs i ω) := by
      let d := s.obs i ω
      let z := d+v/r n
      have hd : d∈Ioc (0:ℝ) 2 := hw i
      have h' : δ/r n<d+v/r n := by
        apply (div_lt_iff₀ hr).mpr
        have hh := hgap i hi
        rwa [show (d+v/r n)*r n=r n*d+v by rw [add_mul,div_mul_cancel₀ _ hr'.ne',mul_comm d]]
      have hposz : 0<d+v/r n := (div_pos hδ hr).trans h'
      have hratio : d/(1+|v|/δ)≤d+v/r n := by
        apply (div_le_iff₀ (show 0<1+|v|/δ by positivity)).mpr
        have hm' := mul_le_mul_of_nonneg_left h'.le (div_nonneg (abs_nonneg v) hδ.le)
        rw [show |v|/δ*(δ/r n)=|v|/r n by field_simp [hδ.ne']] at hm'
        have hh : -v/r n≤|v|/r n := div_le_div_of_nonneg_right (by linarith [neg_abs_le v]) hr.le
        rw [mul_add,mul_one,mul_comm (d+v/r n)]
        rw [neg_div] at hh
        linarith
      have hB2 : 2 ≤ B := by unfold B; linarith [div_nonneg (abs_nonneg v) hδ.le]
      have hB0 : 0 < B := by linarith
      have h1 : d / B ≤ 1 := (div_le_iff₀ hB0).mpr (by linarith [hd.2])
      have hz : d / B ≤ z := (div_le_div_of_nonneg_left hd.1.le
        (show 0 < 1 + |v|/δ by positivity)
        (by unfold B; linarith [div_nonneg (abs_nonneg v) hδ.le])).trans hratio
      have hdiff (x : ℝ) (hx : x∈Icc (d/B) 1) : DifferentiableAt ℝ f x :=
        hf x ⟨(div_pos hd.1 hB0).trans_le hx.1,hx.2⟩
      have hder (x : ℝ) (hx : x∈Icc (d/B) 1) : ‖deriv f x‖≤C*B^(2-κ)*d^(κ-2) := by
        rw [Real.norm_eq_abs]
        apply (hb x ⟨(div_pos hd.1 hB0).trans_le hx.1,hx.2⟩).trans
        apply (mul_le_mul_of_nonneg_left
          (rpow_le_rpow_of_nonpos (div_pos hd.1 hB0) hx.1 (by linarith)) hC).trans_eq
        rw [div_rpow hd.1.le hB0.le,div_eq_mul_inv,←rpow_neg hB0.le,neg_sub]
        ring
      have hh := Convex.norm_image_sub_le_of_norm_deriv_le hdiff hder (convex_Icc _ _)
        (show min d 1 ∈ Icc (d/B) 1 from
          ⟨le_min (div_le_self hd.1.le hB) h1, min_le_right _ _⟩)
        (show min z 1 ∈ Icc (d/B) 1 from ⟨le_min hz h1,min_le_right _ _⟩)
      simp only [Real.norm_eq_abs] at hh
      have hdif : |min z 1-min d 1|≤2*|v|/r n := by
        have hv : |z-d|=|v|/r n := by unfold z; rw [add_sub_cancel_left,abs_div,abs_of_pos hr]
        have h₂ : |min z 1-min d 1|≤|z-d| := by
          rcases le_total z 1 with hz|hz <;> rcases le_total d 1 with hd|hd
          · rw [min_eq_left hz,min_eq_left hd]
          · rw [min_eq_left hz,min_eq_right hd,
              abs_of_nonpos (by linarith),abs_of_nonpos (by linarith)]
            linarith
          · rw [min_eq_right hz,min_eq_left hd,
              abs_of_nonneg (by linarith),abs_of_nonneg (by linarith)]
            linarith
          · rw [min_eq_right hz,min_eq_right hd,sub_self,abs_zero]; exact abs_nonneg _
        rw [mul_div_assoc,← hv]
        linarith [abs_nonneg (z-d)]
      apply (div_le_div_of_nonneg_right hh hr.le).trans
      have hk' : 0≤C*B^(2-κ)*d^(κ-2) :=
        mul_nonneg (mul_nonneg hC (rpow_nonneg (by linarith) _)) (rpow_nonneg hd.1.le _)
      apply (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hdif hk') hr.le).trans_eq
      unfold G K
      rw [indicator_of_mem (show d∈Ioi (m/r n) from htruth i hi)]
      ring
    have herr' : |(∑ i∈Finset.range n,(g (s.obs i ω+v/r n)-g (s.obs i ω)))/r n|≤A n ω := by
      rw [abs_div,abs_of_pos hr]
      apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hr.le).trans
      rw [Finset.sum_div]
      exact Finset.sum_le_sum (fun i hi ↦ hbound i hi)
    have hlt : |A n ω|<ε := by
      by_contra! hh
      exact hbad (Or.inl (Or.inl (by change ε≤‖A n ω-0‖; simpa using hh)))
    linarith [le_abs_self (A n ω)]
  have hE'' : P.real E<η/3 := hE'
  have hF' : P.real F<η/3 := hnear'
  have hH' : P.real H<η/3 := hmin'
  exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans_lt
    ((measureReal_union_le _ _).trans_lt (by linarith [measureReal_union_le (μ:=P) E F]))

end Asymptotics.TukeyFractionalCenter

namespace Asymptotics.TukeyLambdaRegular

open TukeyFractionalCenter

private noncomputable def rem (l : ℝ) (hl : 0 < l) (x : ℝ) :=
  subuniformPhysicalScore l hl x - (1/l-1)/x + (1/l-1)/(2-x)

private theorem rem_deriv {l x : ℝ} (hl : 0 < l) (h1 : l < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (rem l hl) (fractionalLeftResidualD l hl x + (1/l-1)/(2-x)^2) x := by
  have h := (fractionalLeftResidual_deriv hl h1 hx).add
    ((hasDerivAt_const x (1/l-1)).div ((hasDerivAt_id x).const_sub 2) (sub_pos.mpr hx.2).ne')
  have hh : HasDerivAt (fun y ↦ fractionalLeftResidual l y + (1/l-1)/(2-y))
      (fractionalLeftResidualD l hl x + (1/l-1)/(2-x)^2) x := by
    convert h using 1
    · rfl
    · simp only [id_eq]; ring
  apply hh.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy
  unfold rem fractionalLeftResidual
  rw [subuniformPhysicalScore_eq hl h1 hy]

private theorem residualD_continuous {l : ℝ} (hl : 0 < l) :
    ContinuousOn (fractionalLeftResidualD l hl) (Ioo 0 2) := by
  have hq : Continuous (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)) :=
    (clampedCDF_continuous hl).comp (by fun_prop)
  have hu (d : ℝ) (hd : d∈Ioo (0:ℝ) 2) := (subuniform_quantile_inverse hl hd).1
  have hA : ContinuousOn (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)^(l-1)) (Ioo 0 2) :=
    hq.continuousOn.rpow_const (fun d hd ↦ Or.inl (hu d hd).1.ne')
  have hC (a : ℝ) : ContinuousOn (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)^a) (Ioo 0 2) :=
    hq.continuousOn.rpow_const (fun d hd ↦ Or.inl (hu d hd).1.ne')
  have hB (a : ℝ) : ContinuousOn (fun d : ℝ ↦ (1-clampedCDF hl ((d-1)/l))^a) (Ioo 0 2) :=
    (continuous_const.sub hq).continuousOn.rpow_const
      (fun d hd ↦ Or.inl (sub_pos.mpr (hu d hd).2).ne')
  have hD : ContinuousOn (fun d : ℝ ↦ jumpWeightDenom l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) :=
    hA.add (hB _)
  have hs : ContinuousOn (fun d : ℝ ↦ jumpWeightSlope l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) :=
    ((hC _).sub (hB _)).const_mul _
  have hE := ((hC (l-3)).add (hB (l-3))).const_mul ((l-1)*(l-2))
  have hN := (hE.neg.mul hD).add ((hs.pow 2).const_mul 2)
  have hS : ContinuousOn (fun d : ℝ ↦ subuniformScoreD l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) := by
    exact hN.div ((hD.pow 4).const_mul (l^2)) (fun d hd ↦
      mul_ne_zero (pow_ne_zero 2 hl.ne') (pow_ne_zero 4 (jumpWeightDenom_pos (hu d hd)).ne'))
  have hRD : ContinuousOn (fractionalLeftResidualD l hl) (Ioo 0 2) := by
    unfold fractionalLeftResidualD
    exact hS.add (continuousOn_const.div (continuousOn_id.pow 2)
      (fun d hd ↦ pow_ne_zero _ hd.1.ne'))
  exact hRD

private theorem rem_bounds {l : ℝ} (hl : 1 / 2 < l) (h1 : l < 1) :
    ∃ C ≥ 0, ∀ x ∈ Ioc (0 : ℝ) 1,
      |rem l (by linarith) x| ≤ C * x ^ (1 / l - 2) ∧
      |deriv (rem l (by linarith)) x| ≤ C * x ^ (1 / l - 3) := by
  let hL : 0<l := by linarith
  have hα : 1<1/l := (one_lt_div hL).2 h1
  have hα2 : 1/l<2 := (div_lt_iff₀ hL).2 (by linarith)
  obtain ⟨C,hC,δ,hδ,h⟩ := fractionalLeftResidual_bound_near hL h1
  obtain ⟨D,hD,η,hη,h'⟩ := fractionalLeftResidualD_bound_near hL h1
  let e := min (1/2) (min δ η)
  have he : 0<e := lt_min (by norm_num) (lt_min hδ hη)
  have hsub : Icc e 1⊆Ioo (0:ℝ) 2 := fun d hd ↦ ⟨he.trans_le hd.1,hd.2.trans_lt (by norm_num)⟩
  obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn
    ((continuousOn_of_forall_continuousAt fun d hd ↦
      (fractionalLeftResidual_deriv hL h1 hd).continuousAt).mono hsub)
  obtain ⟨N,hN⟩ := isCompact_Icc.exists_bound_of_continuousOn ((residualD_continuous hL).mono hsub)
  let K := C+D+max 0 M+max 0 N
  have hK : 0≤K := by dsimp [K]; positivity
  have ha := sub_pos.mpr hα
  refine ⟨K+(1/l-1),by positivity,?_⟩
  intro d hd
  have hx : d∈Ioo (0:ℝ) 2 := ⟨hd.1,hd.2.trans_lt (by norm_num)⟩
  have hpow1 : 1≤d^(1/l-2) := by
    simpa using rpow_le_rpow_of_nonpos hd.1 hd.2 (show 1/l-2≤0 by linarith)
  have hpow2 : 1≤d^(1/l-3) := by
    simpa using rpow_le_rpow_of_nonpos hd.1 hd.2 (show 1/l-3≤0 by linarith)
  have hr : |fractionalLeftResidual l d| ≤ K*d^(1/l-2) ∧
      |fractionalLeftResidualD l hL d| ≤ K*d^(1/l-3) := by
    by_cases hde : d < e
    · have hR := h d ⟨hd.1,hde.trans_le ((min_le_right _ _).trans (min_le_left _ _))⟩
      have hRD := h' d ⟨hd.1,hde.trans_le ((min_le_right _ _).trans (min_le_right _ _))⟩
      have hC' : C≤K := by unfold K; linarith [le_max_left 0 M,le_max_left 0 N]
      have hD' : D≤K := by unfold K; linarith [le_max_left 0 M,le_max_left 0 N]
      exact ⟨hR.trans (mul_le_mul_of_nonneg_right hC' (rpow_nonneg hd.1.le _)),
        hRD.trans (mul_le_mul_of_nonneg_right hD' (rpow_nonneg hd.1.le _))⟩
    · have hmem : d∈Icc e 1 := ⟨le_of_not_gt hde,hd.2⟩
      have hKM : M≤K := by unfold K; linarith [le_max_right 0 M,le_max_left 0 N]
      have hKN : N≤K := by unfold K; linarith [le_max_left 0 M,le_max_right 0 N]
      constructor
      · simpa only [Real.norm_eq_abs] using (hM d hmem).trans
          (hKM.trans (le_mul_of_one_le_right hK hpow1))
      · simpa only [Real.norm_eq_abs] using (hN d hmem).trans
          (hKN.trans (le_mul_of_one_le_right hK hpow2))
  have hden : 1≤2-d := by linarith [hd.2]
  have hh {x y : ℝ} (hx : 1≤x) (hy : 1≤y) : |(1/l-1)/x| ≤ (1/l-1)*y := by
    rw [abs_of_nonneg (div_nonneg ha.le (zero_le_one.trans hx))]
    exact (div_le_self ha.le hx).trans (le_mul_of_one_le_right ha.le hy)
  constructor
  · unfold rem
    rw [subuniformPhysicalScore_eq hL h1 hx,add_mul]
    exact (abs_add_le _ _).trans (add_le_add hr.1 (hh hden hpow1))
  · rw [(rem_deriv hL h1 hx).deriv,add_mul]
    exact (abs_add_le _ _).trans (add_le_add hr.2 (hh (one_le_pow₀ hden) hpow2))

private noncomputable def cutRem (l : ℝ) (hl : 0 < l) (x : ℝ) :=
  rem l hl (min x 1)

private theorem cutRem_zero {l : ℝ} (hl : 0 < l) {x : ℝ} (hx : 1 ≤ x) :
    cutRem l hl x = 0 := by
  unfold cutRem rem
  rw [min_eq_right hx, subuniformPhysicalScore_midpoint]
  ring

private theorem loc_decomp {l : ℝ} (hl : 0 < l) (h1 : l < 1) {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 2) :
    fractionalLocScore l hl x =
      ((1/l-1)/(2-x) + cutRem l hl (2-x)) - ((1/l-1)/x + cutRem l hl x) := by
  unfold fractionalLocScore
  rcases le_total x 1 with h|h
  · rw [cutRem_zero hl (by linarith : 1 ≤ 2-x)]
    unfold cutRem rem
    rw [min_eq_left h]
    ring
  · rw [cutRem_zero hl h]
    unfold cutRem rem
    rw [min_eq_left (by linarith : 2-x ≤ 1),subuniformPhysicalScore_reflect hl h1 hx,
      show 2-(2-x) = x by ring]
    ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem rem_error {l : ℝ} (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (v ε : ℝ) (hε : 0 < ε) :
    let r := Edge.scale 1 (1/l)
    let μ := law (subuniformParam l)
    let f := cutRem l (by linarith)
    let M := ∫ x, f x ∂μ
    Tendsto (fun n ↦ P.real {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∧
      ε ≤ |(∑ i ∈ Finset.range n, (f (s.obs i ω+v/r n)-M))/r n|}) atTop (𝓝 0) := by
  intro r μ f M
  have hL : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap hL h1)
  have hα : 1 < 1/l := (one_lt_div hL).mpr h1
  have hα' : 1/l < 2 := (div_lt_iff₀ hL).mpr (by linarith)
  obtain ⟨C,hC,hb⟩ := rem_bounds hl h1
  obtain ⟨he,hd⟩ := subuniform_edge_law hL h1
  have hsupp : ∀ᵐ d ∂μ,d∈Ioc (0:ℝ) 2 :=
    (subuniform_support hL h1).mono fun _ h ↦ ⟨h.1,h.2.le⟩
  have hm : Measurable f := by
    have hc := (clampedCDF_continuous hL).measurable
    unfold f cutRem rem subuniformPhysicalScore subuniformObsScore
    fun_prop
  have hf : ∀ᵐ d ∂μ, |f d| ≤ C*d^(1/l-1-1) := by
    filter_upwards [hsupp] with d hd
    rcases le_total d 1 with h|h
    · unfold f cutRem
      rw [min_eq_left h, show 1/l-1-1 = 1/l-2 by ring]
      exact (hb d ⟨hd.1,h⟩).1
    · unfold f
      rw [cutRem_zero hL h,abs_zero]
      exact mul_nonneg hC (rpow_nonneg hd.1.le _)
  have hcent := centered_weaker_pole_bounded he hd hα hα' (κ:=1/l-1)
    (by linarith) (by linarith) hC (by norm_num : (0:ℝ)<2) hsupp hm hf s
  have hshift := weaker_pole_translation he hd hα hα' (κ:=1/l-1)
    (by linarith) (by linarith) hC hsupp (f:=rem l hL)
    (fun d hd ↦ (rem_deriv hL h1 ⟨hd.1,hd.2.trans_lt (by norm_num)⟩).differentiableAt)
    (fun d hd ↦ by rw [show 1/l-1-2 = 1/l-3 by ring]; exact (hb d hd).2)
    s v (ε/2) (by positivity)
  let E (n : ℕ) := {ω | ε/2≤‖(∑ i∈Finset.range n,(f (s.obs i ω)-M))/r n-0‖}
  let F (n : ℕ) := {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∧
    ε/2≤|(∑ i∈Finset.range n,(f (s.obs i ω+v/r n)-f (s.obs i ω)))/r n|}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) :=
    tendstoInMeasure_iff_measureReal_norm.mp hcent (ε/2) (by positivity)
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) := hshift
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF) (fun _ ↦ measureReal_nonneg)
  intro n
  apply le_trans _ (measureReal_union_le (E n) (F n))
  refine measureReal_mono ?_
  rintro ω ⟨hfeas,herr⟩
  by_contra hbad
  have hsmall : |(∑ i∈Finset.range n,(f (s.obs i ω)-M))/r n| < ε/2 := by
    by_contra! h
    exact hbad (Or.inl (by simpa only [E,mem_ofPred_eq,sub_zero,Real.norm_eq_abs] using h))
  have hshift' : |(∑ i∈Finset.range n,(f (s.obs i ω+v/r n)-f (s.obs i ω)))/r n| < ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inr ⟨hfeas,h⟩)
  have hh := (abs_add_le _ _).trans_lt (add_lt_add hshift' hsmall)
  rw [← add_div,← Finset.sum_add_distrib] at hh
  simp only [sub_add_sub_cancel,add_halves] at hh
  exact herr.not_gt hh

/-- The local translation score equals the difference of the right
and left singular scores up to a term negligible on joint feasibility. -/
theorem fractionalLocation_score_error {l : ℝ} (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (v ε : ℝ) (hε : 0 < ε) :
    let r := Edge.scale 1 (1/l)
    let μ := law (subuniformParam l)
    Tendsto (fun n ↦ P.real {ω |
      Edge.feasible (r n) n (fun i ↦ s.obs i ω) (-v) ∧
      Edge.feasible (r n) n (fun i ↦ 2-s.obs i ω) v ∧
      ε ≤ |(∑ i ∈ Finset.range n, fractionalLocScore l (by linarith) (s.obs i ω-v/r n))/(r n) -
        (Edge.score μ (1/l) (r n) n (fun i ↦ 2-s.obs i ω) v -
          Edge.score μ (1/l) (r n) n (fun i ↦ s.obs i ω) (-v))|}) atTop (𝓝 0) := by
  intro r μ
  have hL : 0 < l := by linarith
  let t := subuniformReflectedSample hL h1 s
  let f := cutRem l hL
  let M := ∫ x, f x ∂μ
  let a := 1/l-1
  let J (n : ℕ) (d : ℕ → ℝ) (u : ℝ) :=
    (∑ i ∈ Finset.range n, (f (d i+u/r n)-M))/r n
  let E (n : ℕ) := {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) (-v) ∧
    ε/2 ≤ |J n (fun i ↦ s.obs i ω) (-v)|}
  let F (n : ℕ) := {ω | Edge.feasible (r n) n (fun i ↦ 2-s.obs i ω) v ∧
    ε/2 ≤ |J n (fun i ↦ 2-s.obs i ω) v|}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) :=
    rem_error hl h1 s (-v) (ε/2) (by positivity)
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) :=
    rem_error hl h1 t v (ε/2) (by positivity)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF) (Eventually.of_forall fun _ ↦ measureReal_nonneg)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr : 0 < r n := Edge.scale_pos (subuniform_edge_law hL h1).1 hn
  apply le_trans _ (measureReal_union_le (E n) (F n))
  refine measureReal_mono ?_
  rintro ω ⟨hleft,hright,hbad⟩
  by_contra h
  let X (i : ℕ) := s.obs i ω
  let Y (i : ℕ) := 2-s.obs i ω
  have hX : |J n X (-v)| < ε/2 := lt_of_not_ge fun hh ↦ h (Or.inl ⟨hleft,hh⟩)
  have hY : |J n Y v| < ε/2 := lt_of_not_ge fun hh ↦ h (Or.inr ⟨hright,hh⟩)
  have hrow (i : ℕ) (hi : i ∈ Finset.range n) :
      fractionalLocScore l hL (X i-v/r n)/r n =
        (a*(r n*Y i+v)⁻¹ + (f (Y i+v/r n)-M)/r n) -
        (a*(r n*X i+ -v)⁻¹ + (f (X i+ -v/r n)-M)/r n) := by
    have hx : X i-v/r n ∈ Ioo (0:ℝ) 2 := by
      have h₁ : 0 < r n * X i + -v := hleft i (Finset.mem_range.mp hi)
      have h₂ : 0 < r n * (2-X i) + v := hright i (Finset.mem_range.mp hi)
      constructor
      · apply sub_pos.mpr
        apply (div_lt_iff₀ hr).mpr
        nlinarith
      · have hh : X i - 2 < v/r n := (lt_div_iff₀ hr).mpr (by nlinarith)
        linarith
    have hy : 2-(X i-v/r n)=Y i+v/r n := by unfold X Y; ring
    have hx' : X i-v/r n=X i+ -v/r n := by ring
    have heq (d u : ℝ) : a/(d+u/r n)/r n = a*(r n*d+u)⁻¹ := by
      rw [div_div,add_mul,div_mul_cancel₀ _ hr.ne',mul_comm d,div_eq_mul_inv]
    rw [loc_decomp hL h1 hx,hy,hx',sub_div,add_div,add_div]
    change a/(Y i+v/r n)/r n + f (Y i+v/r n)/r n -
      (a/(X i+ -v/r n)/r n + f (X i+ -v/r n)/r n) = _
    rw [heq,heq]
    ring
  have heq : (∑ i ∈ Finset.range n, fractionalLocScore l hL (X i-v/r n))/r n -
      (Edge.score μ (1/l) (r n) n Y v - Edge.score μ (1/l) (r n) n X (-v)) =
      J n Y v - J n X (-v) := by
    rw [Finset.sum_div, Finset.sum_congr rfl hrow]
    unfold J Edge.score
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,
      ← Finset.sum_div]
    unfold a
    ring
  have hsmall := (abs_sub _ _).trans_lt (add_lt_add hY hX)
  rw [add_halves,← heq] at hsmall
  exact hbad.not_gt hsmall

end Asymptotics.TukeyLambdaRegular

end
