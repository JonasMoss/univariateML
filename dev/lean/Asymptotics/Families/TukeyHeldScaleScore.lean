module

public import Asymptotics.Families.TukeyHeldScaleSmoothContact
public import Asymptotics.Threshold.JumpScale
public import Asymptotics.Face.Halfspace
import all Asymptotics.Families.TukeyHeldScaleSmoothContact
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Threshold UnivariateML.LocScaleTukeyLambda

theorem jumpLocationScore_quantile {l : ℝ} (hl : 0<l) {u : ℝ} (hu : u∈Icc 0 1) :
    jumpLocationScore hl (quantile l u)= -jumpLogSlope l u := by
  unfold jumpLocationScore jumpClampedSlope
  rw [clampedCDF_graph hl hu rfl]

theorem jumpLocationScore_reflect {l : ℝ} (hl : 0<l) {x : ℝ}
    (hx : x∈Icc (-1/l) (1/l)) :
    jumpLocationScore hl (-x)= -jumpLocationScore hl x := by
  let u := clampedCDF hl x
  have hu : u∈Icc 0 1 := clampedCDF_mem hl x
  have hu' : 1-u∈Icc 0 1 := ⟨by linarith [hu.2],by linarith [hu.1]⟩
  have hq : quantile l u=x := clampedCDF_tight hl hx
  have hq' : quantile l (1-u)= -x := by rw [reflect_quantile',hq]
  rw [← hq',jumpLocationScore_quantile hl hu',← hq,jumpLocationScore_quantile hl hu]
  unfold jumpLogSlope jumpWeightSlope jumpWeightDenom
  rw [show 1-(1-u)=u by ring]
  ring

theorem jumpLocationScore_moments {l : ℝ} (hl : 2<l) :
    let hL : 0<l := by linarith
    let Q := boundedQuantileLaw 0 1 l
    let g := jumpLocationScore hL
    Measurable g ∧ MemLp g 2 Q ∧ (∫ x,g x ∂Q)=0 ∧ 0<Var[g; Q] := by
  let hL : 0<l := by linarith
  let Q := boundedQuantileLaw 0 1 l
  let g := jumpLocationScore hL
  let := boundedQuantileLaw_probability 0 1 hL
  have hg : Continuous g := (jumpClampedSlope_continuous hl).neg
  have hs : ∀ᵐ x ∂Q,x∈Ioo (-1/l) (1/l) := by
    simpa [Q,leftEdge,rightEdge,neg_div] using (bounded_support (m:=0) (s:=1) one_pos hL)
  obtain ⟨C,hC⟩ := isCompact_Icc.exists_bound_of_continuousOn (s:=Icc (-1/l) (1/l)) hg.continuousOn
  have h2 : MemLp g 2 Q := MemLp.of_bound hg.measurable.aestronglyMeasurable C
    (hs.mono fun x hx ↦ hC x (Ioo_subset_Icc_self hx))
  have hj : Integrable g Q := h2.integrable (by norm_num)
  have href : Q.map (fun x : ℝ ↦ -x)=Q := by
    simpa [Q] using (boundedQuantileLaw_reflect (m:=0) (s:=1) hL)
  have hmean : (∫ x,g x ∂Q)=0 := by
    have he := integral_map (μ:=Q) measurable_neg.aemeasurable hg.aestronglyMeasurable
    rw [href] at he
    have hh : (fun x ↦ g (-x)) =ᵐ[Q] fun x ↦ -g x :=
      hs.mono fun x hx ↦ jumpLocationScore_reflect hL (Ioo_subset_Icc_self hx)
    rw [integral_congr_ae hh,integral_neg] at he
    linarith
  refine ⟨hg.measurable,h2,hmean,lt_of_le_of_ne (variance_nonneg _ _) ?_⟩
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero h2 hz.symm
  rw [hmean] at hae
  have hx (x : ℝ) (hh : x∈Ioo (-1/l) (1/l)) (hn : x≠0) : g x≠0 := by
    let u := clampedCDF hL x
    have hu : u∈Ioo 0 1 := clampedCDF_interior hL hh
    have hq : quantile l u=x := clampedCDF_tight hL (Ioo_subset_Icc_self hh)
    have hne : u≠1-u := by
      intro he
      have h := reflect_quantile' l u
      rw [←he,hq] at h
      exact hn (by linarith)
    have hpow : u^(l-2)≠(1-u)^(l-2) := by
      rcases lt_or_gt_of_ne hne with h|h
      · exact (Real.rpow_lt_rpow hu.1.le h (by linarith)).ne
      · exact (Real.rpow_lt_rpow (sub_pos.mpr hu.2).le h (by linarith)).ne'
    change -jumpLogSlope l u≠0
    unfold jumpLogSlope jumpWeightSlope
    exact neg_ne_zero.mpr (div_ne_zero (neg_ne_zero.mpr (mul_ne_zero (by linarith) (sub_ne_zero.mpr hpow)))
      (pow_ne_zero _ (jumpWeightDenom_pos hu).ne'))
  have hn : ∀ᵐ x ∂Q,x≠0 := by
    let := bounded_nullSingleton (m:=0) (s:=1) one_pos hL
    exact ae_iff.mpr (by simpa using (measure_singleton (μ:=Q) (0:ℝ)))
  have hf : ∀ᵐ x ∂Q,False := by
    filter_upwards [hs,hn,hae] with x h1 h2 h3
    exact hx x h1 h2 h3
  have hzero : Q=0 := by simpa using hf
  have H : Q univ=1 := measure_univ
  rw [hzero] at H
  simpa using H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem jumpLocationScore_clt {l : ℝ} (hl : 2<l) (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    let g := jumpLocationScore (by linarith : 0<l)
    TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g; boundedQuantileLaw 0 1 l].toNNReal) := by
  let g := jumpLocationScore (by linarith : 0<l)
  obtain ⟨hg,h2,hm,_⟩ := jumpLocationScore_moments hl
  let X : ℕ→Ω→ℝ := fun i ω ↦ g (s.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hv : Var[X 0;P]=Var[g;boundedQuantileLaw 0 1 l] := by
    change Var[g ∘ s.obs 0;P]=_
    rw [← variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal) := ⟨measurable_id.aemeasurable,by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹*(∑ k ∈ Finset.range n,X k ω-
    (n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,g,smul_eq_mul]


/-- Actual restricted global fit, with quantile graph coordinates existentially eliminated. -/
def HeldScaleLocationFits {l : ℝ} (s : IIDSample P (boundedQuantileLaw 0 1 l))
    (m : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n>0, ∀ᵐ ω ∂P, ∃ p : Fin n→ℝ,
    (m.estimate n ω,p)∈heldScaleGraph (fun i ↦ s.obs i ω) l 1 ∧
    ∀ (v : ℝ) (q : Fin n→ℝ), (v,q)∈heldScaleGraph (fun i ↦ s.obs i ω) l 1 →
      graphLikelihood l 1 (v,q)≤graphLikelihood l 1 (m.estimate n ω,p)

theorem jumpLocationScore_left_joint {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    let g := jumpLocationScore (by linarith : 0<l)
    let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω+1/l),normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal)) := by
  let := boundedQuantileLaw_probability 0 1 (show 0<l by linarith)
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  obtain ⟨hg,h2,hm,_⟩ := jumpLocationScore_moments hl
  have hs := (bounded_tail_slopes (m:=0) (s:=1) one_pos (show 1<l by linarith)).1
  simp only [leftEdge,zero_sub,one_div_one,← cdf_eq_real] at hs
  have h := jump_score_joint s one_pos hs _ hg h2 hm (jumpLocationScore_clt hl s)
  exact h.congr (fun n ↦ ae_of_all _ fun ω ↦ by congr 1 <;> ring) (ae_of_all _ fun _ ↦ rfl)

/-- The signed-score selector is the actual global held-scale fit outside
an event whose probability tends to zero. The two contacts are not
replaced by the true location in the comparison. -/
theorem heldScale_smooth_contact_probability {l : ℝ} (hl : 3≤l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    let g := jumpLocationScore (by linarith : 0<l)
    Tendsto (fun n ↦ P {ω | m.estimate n ω ≠
      if 0<normalizedScore s g n ω then sampleMin s n ω+1/l
      else sampleMax s n ω-1/l}) atTop (𝓝 0) := by
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let A n ω := sampleMax s n ω-1/l
  let B n ω := sampleMin s n ω+1/l
  let Z := normalizedScore s g
  let Q := gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal
  obtain ⟨hg,h2,hmean,hvar⟩ := jumpLocationScore_moments (show 2<l by linarith)
  have hv : Var[g;boundedQuantileLaw 0 1 l].toNNReal≠0 := by
    exact ne_of_gt (Real.toNNReal_pos.mpr hvar)
  let : NullSingletonClass Q := nullSingletonClass_gaussianReal hv
  have hclt : TendstoInDistribution Z atTop id (fun _ ↦ P) Q := jumpLocationScore_clt (by linarith) s
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show (0:ℝ)<1 by norm_num))
  have hmap : Continuous (fun z : ℝ×ℝ ↦ (-z.2,z.1)) := by fun_prop
  let : IsProbabilityMeasure (((expMeasure (1/1)).prod (expMeasure (1/1))).map (fun z : ℝ×ℝ ↦ (-z.2,z.1))) :=
    (Measure.isProbabilityMeasure_map_iff hmap.measurable.aemeasurable).mpr inferInstance
  have hinterval := held_scale_location_interval_limit (m:=0) (s:=1) one_pos (show 1<l by linarith) s
  have ht : BoundedInProbability P (fun n ω ↦ ((n:ℝ)*A n ω,(n:ℝ)*B n ω)) := by
    simpa [A,B] using boundedInProbability_of_limit hinterval
  obtain ⟨C,hC,hLip⟩ := jumpClampedSlope_lipschitz hl
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Icc (-1/l) (1/l) := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x∈Icc (-1/l) (1/l)) measurableSet_Icc.mem).mpr
    have h := bounded_support (m:=0) (s:=1) one_pos hL
    exact h.mono fun x hx ↦ by simpa [leftEdge,rightEdge,neg_div] using Ioo_subset_Icc_self hx
  change Tendsto (fun n ↦ P {ω | m.estimate n ω ≠ if 0<Z n ω then B n ω else A n ω}) atTop (𝓝 0)
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim,?_⟩
  intro η hη
  have hη3 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη3
  let D (k : ℕ) : Set ℝ := Icc (-(1/(k+1:ℝ))) (1/(k+1:ℝ))
  have hD : Antitone D := by
    intro a b hab
    have hh : 1/(b+1:ℝ)≤1/(a+1:ℝ) := one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.succ_le_succ hab)
    exact Icc_subset_Icc (neg_le_neg hh) hh
  have hi : (⋂ k,D k)={0} := by
    ext x
    simp only [mem_iInter,mem_singleton_iff,D,mem_Icc,← abs_le]
    constructor
    · intro h
      by_contra hn
      obtain ⟨k,hk⟩ := exists_nat_gt (1 / |x|)
      have hp : 0 < |x| := abs_pos.mpr hn
      have hh := h k
      have hh' := (le_div_iff₀ (show 0<(k+1:ℝ) by positivity)).mp hh
      have hk' := (div_lt_iff₀ hp).mp hk
      nlinarith
    · rintro rfl k
      simp <;> positivity
  have hdlim : Tendsto (fun k ↦ Q (D k)) atTop (𝓝 0) := by
    have h := tendsto_measure_iInter_atTop (μ:=Q) (fun k ↦ measurableSet_Icc.nullMeasurableSet) hD
      ⟨0,measure_ne_top _ _⟩
    change Tendsto (fun k ↦ Q (D k)) atTop (𝓝 (Q (⋂ k,D k))) at h
    rw [hi,measure_singleton] at h
    exact h
  obtain ⟨k,hk⟩ := (hdlim.eventually (Iio_mem_nhds hη3)).exists
  have hclosed : IsClosed (D k) := isClosed_Icc
  have hsmall := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hclt.tendsto hclosed
  change limsup (fun n ↦ (P.map (Z n)) (D k)) atTop ≤ (Q.map id) (D k) at hsmall
  rw [Measure.map_id] at hsmall
  have hsmall' := eventually_lt_of_limsup_lt (hsmall.trans_lt hk)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (Z n)) (D k)) from
      ⟨⊤,Eventually.of_forall fun _ ↦ le_top⟩)
  have hlarge := (Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).eventually
    (eventually_gt_atTop (C*R*(k+1)))
  filter_upwards [hRt,hsmall',hlarge,eventually_gt_atTop (0:ℕ)] with n htail hscore hnlarge hn
  rw [Measure.map_apply_of_aemeasurable (hclt.forall_aemeasurable n) hclosed.measurableSet] at hscore
  let E := {ω | R < ‖((n:ℝ)*A n ω,(n:ℝ)*B n ω)‖}
  let F := Z n ⁻¹' D k
  have hsub : ∀ᵐ ω ∂P, ω∈{ω | m.estimate n ω ≠ if 0<Z n ω then B n ω else A n ω} → ω∈E∪F := by
    filter_upwards [hm n hn,hsupp] with ω hfit hw
    rintro hbad
    by_contra hnot
    have hE : ‖((n:ℝ)*A n ω,(n:ℝ)*B n ω)‖≤R := le_of_not_gt (fun h ↦ hnot (Or.inl h))
    have hF : |Z n ω| > 1/(k+1:ℝ) := by
      by_contra! hh
      exact hnot (Or.inr (abs_le.mp hh))
    have hA : (n:ℝ)*|A n ω| ≤ R := by
      have h := (norm_fst_le ((n:ℝ)*A n ω,(n:ℝ)*B n ω)).trans hE
      simpa [Real.norm_eq_abs,abs_mul,abs_of_nonneg (show 0≤(n:ℝ) from Nat.cast_nonneg n)] using h
    have hB : (n:ℝ)*|B n ω| ≤ R := by
      have h := (norm_snd_le ((n:ℝ)*A n ω,(n:ℝ)*B n ω)).trans hE
      simpa [Real.norm_eq_abs,abs_mul,abs_of_nonneg (show 0≤(n:ℝ) from Nat.cast_nonneg n)] using h
    have hmax : C*(n:ℝ)*max |A n ω| |B n ω| ≤ C*R := by
      rw [mul_assoc,mul_max_of_nonneg _ _ (show 0≤(n:ℝ) from Nat.cast_nonneg n)]
      exact mul_le_mul_of_nonneg_left (max_le hA hB) hC
    have hpos : 0<Real.sqrt n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hZ : Z n ω * Real.sqrt n=∑ i : Fin n,g (s.obs i ω) := by
      unfold Z normalizedScore
      rw [←Fin.sum_univ_eq_sum_range]
      simp only [smul_eq_mul]
      field_simp [hpos.ne']
    have hsmall : C*R < (1/(k+1:ℝ))*Real.sqrt n := by
      rw [one_div_mul_eq_div]
      exact (lt_div_iff₀ (by positivity)).mpr hnlarge
    obtain ⟨p,hp,hopt⟩ := hfit
    have hsel := heldScale_smooth_contact_of_sign hl hC hLip s hn ω (fun i ↦ hw i)
      (m.estimate n ω) p hp hopt
    dsimp only at hsel
    change (C*(n:ℝ)*max |A n ω| |B n ω| < _ → m.estimate n ω=B n ω) ∧
      (_ < -(C*(n:ℝ)*max |A n ω| |B n ω|) → m.estimate n ω=A n ω) at hsel
    by_cases hz : 0<Z n ω
    · rw [if_pos hz] at hbad
      apply hbad (hsel.1 ?_)
      rw [←hZ]
      rw [abs_of_pos hz] at hF
      exact hmax.trans_lt (hsmall.trans_le (mul_le_mul_of_nonneg_right hF.le hpos.le))
    · rw [if_neg hz] at hbad
      apply hbad (hsel.2 ?_)
      rw [←hZ]
      rw [abs_of_nonpos (le_of_not_gt hz)] at hF
      have hh := mul_le_mul_of_nonneg_right hF.le hpos.le
      linarith
  have hbound := (measure_mono_ae hsub).trans (measure_union_le E F)
  exact hbound.trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hscore)


theorem jumpLocationScore_right_joint {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    let g := jumpLocationScore (by linarith : 0<l)
    let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(1/l-sampleMax s n ω),-normalizedScore s g n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 Var[g;boundedQuantileLaw 0 1 l].toNNReal)) := by
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let r : IIDSample P (boundedQuantileLaw 0 1 l) :=
    { obs := fun i ω ↦ -s.obs i ω
      independent := (reflectedSample s).independent
      law := fun i ↦ by
        have h := (reflectedSample s).law i
        change HasLaw (fun ω ↦ -s.obs i ω) ((boundedQuantileLaw 0 1 l).map (fun x : ℝ ↦ -x)) P at h
        rw [boundedQuantileLaw_reflect hL,neg_zero] at h
        exact h }
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Icc (-1/l) (1/l) := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x∈Icc (-1/l) (1/l)) measurableSet_Icc.mem).mpr
    exact (bounded_support (m:=0) (s:=1) one_pos hL).mono fun x hx ↦ by
      simpa [leftEdge,rightEdge,neg_div] using Ioo_subset_Icc_self hx
  apply (jumpLocationScore_left_joint hl r).congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  filter_upwards [hsupp] with ω hw
  apply Prod.ext
  · change (n:ℝ)*(sampleMin r n ω+1/l)=(n:ℝ)*(1/l-sampleMax s n ω)
    have he : sampleMin r n ω= -sampleMax s n ω := by
      unfold sampleMax sampleMin reflectedSample mapSample
      simp [r]
    rw [he]
    ring
  · change normalizedScore r g n ω= -normalizedScore s g n ω
    unfold normalizedScore
    have he : ∑ i ∈ Finset.range n,g (r.obs i ω)= -(∑ i ∈ Finset.range n,g (s.obs i ω)) := by
      rw [←Finset.sum_neg_distrib]
      exact Finset.sum_congr rfl fun i _ ↦ jumpLocationScore_reflect hL (hw i)
    rw [he,smul_neg]

/-- A finite-measure rare-event transfer, allowing a.e. inclusion and
without needing to restrict the exceptional event to be measurable. -/
theorem contact_tail_transfer {E F H : ℕ→Set Ω} {r : ℝ}
    (hEF : ∀ᶠ n in atTop,∀ᵐ ω ∂P,ω∈E n→ω∈F n∪H n)
    (hFE : ∀ᶠ n in atTop,∀ᵐ ω ∂P,ω∈F n→ω∈E n∪H n)
    (hH : Tendsto (fun n ↦ P (H n)) atTop (𝓝 0))
    (hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 r)) :
    Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 r) := by
  have hHr : Tendsto (fun n ↦ P.real (H n)) atTop (𝓝 0) := by
    simpa [measureReal_def,Function.comp_def] using (ENNReal.continuousAt_toReal (by simp : (0:ℝ≥0∞)≠⊤)).tendsto.comp hH
  have hlo : Tendsto (fun n ↦ P.real (F n)-P.real (H n)) atTop (𝓝 r) := by simpa using hF.sub hHr
  have hhi : Tendsto (fun n ↦ P.real (F n)+P.real (H n)) atTop (𝓝 r) := by simpa using hF.add hHr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlo hhi
  · filter_upwards [hFE] with n hn
    have h := ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hn)
    have h' := measureReal_union_le (μ:=P) (E n) (H n)
    change P.real (F n)≤P.real (E n∪H n) at h
    linarith
  · filter_upwards [hEF] with n hn
    exact (ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hn)).trans (measureReal_union_le _ _)

/-- The mixed rectangle limit for a half-normal sign and either endpoint,
with both open and closed endpoint tails available. -/
theorem jumpContact_rectangle {X Y : ℕ→Ω→ℝ} {v : ℝ≥0} (hv : v≠0)
    (h : let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
      TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P)
        ((expMeasure 1).prod (gaussianReal 0 v)))
    (A B : Set ℝ) (hA : MeasurableSet A) (hB : MeasurableSet B)
    (ha : expMeasure 1 (frontier A)=0) (hb : gaussianReal 0 v (frontier B)=0) :
    Tendsto (fun n ↦ P.real {ω | X n ω∈A ∧ Y n ω∈B}) atTop
      (𝓝 ((expMeasure 1).real A * (gaussianReal 0 v).real B)) := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let Q := (expMeasure 1).prod (gaussianReal 0 v)
  have hbd : Q.map id (frontier (A×ˢB))=0 := by
    rw [Measure.map_id]
    rw [frontier_prod_eq]
    apply measure_union_null
    · dsimp [Q]; rw [Measure.prod_prod,hb,mul_zero]
    · dsimp [Q]; rw [Measure.prod_prod,ha,zero_mul]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hbd
  change Tendsto (fun n ↦ (P.map (fun ω ↦ (X n ω,Y n ω))) (A×ˢB)) atTop (𝓝 (Q.map id (A×ˢB))) at ht
  rw [Measure.map_id] at ht
  have ht' := (ENNReal.continuousAt_toReal (measure_ne_top Q (A×ˢB))).tendsto.comp ht
  change Tendsto (fun n ↦ (P.map (fun ω ↦ (X n ω,Y n ω))).real (A×ˢB)) atTop (𝓝 (Q.real (A×ˢB))) at ht'
  dsimp [Q] at ht'
  rw [measureReal_prod_prod] at ht'
  exact ht'.congr fun n ↦ by
    rw [measureReal_def,Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) (hA.prod hB)]
    rfl

theorem gaussian_jump_half {v : ℝ≥0} (hv : v≠0) :
    (gaussianReal 0 v).real (Ioi 0)=1/2 ∧ (gaussianReal 0 v).real (Ici 0)=1/2 := by
  let Q := gaussianReal 0 v
  let := nullSingletonClass_gaussianReal (μ:=0) hv
  have h := Face.gaussian_half_nonpositive v hv
  have he : Q.real (Iic 0)=1/2 := by
    rw [measureReal_def,h]
    norm_num
  have hf : Q.real (Ioi 0)=1/2 := by
    rw [←compl_Iic,probReal_compl_eq_one_sub measurableSet_Iic,he]
    norm_num
  refine ⟨hf,?_⟩
  have hset : Ici (0:ℝ) = Ioi 0 ∪ {0} := by ext x; simp [le_iff_lt_or_eq]
  rw [hset]
  have heq : Q (Ioi 0∪{0})=Q (Ioi 0) := le_antisymm
    (by simpa using (measure_union_le (μ:=Q) (Ioi 0) {0})) (measure_mono subset_union_left)
  rw [measureReal_def,heq,←measureReal_def]
  exact hf

/-- Positive upper tail and negative lower tail of the actual location
fit. Each is half the exponential tail; strictness of the latter is
chosen to yield a full CDF result at every real threshold. -/
theorem contact_tails_of {l : ℝ} (hl : 2<l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hH : let g := jumpLocationScore (by linarith : 0<l)
      Tendsto (fun n ↦ P {ω | m.estimate n ω ≠
        if 0<normalizedScore s g n ω then sampleMin s n ω+1/l
        else sampleMax s n ω-1/l}) atTop (𝓝 0)) {t : ℝ} (ht : 0≤t) :
    Tendsto (fun (n : ℕ) ↦ P.real {ω | t<(n:ℝ)*m.estimate n ω}) atTop (𝓝 (Real.exp (-t)/2)) ∧
    Tendsto (fun (n : ℕ) ↦ P.real {ω | (n:ℝ)*m.estimate n ω≤ -t}) atTop (𝓝 (Real.exp (-t)/2)) := by
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let Z := normalizedScore s g
  let A (n : ℕ) ω := (n:ℝ)*(1/l-sampleMax s n ω)
  let B (n : ℕ) ω := (n:ℝ)*(sampleMin s n ω+1/l)
  let H n := {ω | m.estimate n ω≠ if 0<Z n ω then sampleMin s n ω+1/l else sampleMax s n ω-1/l}
  let v := Var[g;boundedQuantileLaw 0 1 l].toNNReal
  have hv : v≠0 := (Real.toNNReal_pos.mpr (jumpLocationScore_moments (show 2<l by linarith)).2.2.2).ne'
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let := nullSingletonClass_gaussianReal (μ:=0) hv
  let := exp_nullSingleton (a:=1)
  have hH : Tendsto (fun n ↦ P (H n)) atTop (𝓝 0) := hH
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (-1/l) (1/l) := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x∈Ioo (-1/l) (1/l)) measurableSet_Ioo.mem).mpr
    exact (bounded_support (m:=0) (s:=1) one_pos hL).mono fun x hx ↦ by
      simpa [leftEdge,rightEdge,neg_div] using hx
  have hAB : ∀ᶠ n in atTop,∀ᵐ ω ∂P,0<A n ω ∧ 0<B n ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    filter_upwards [hsupp] with ω hw
    have ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun j : Fin n ↦ s.obs j ω)).2
    have ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn (fun j : Fin n ↦ s.obs j ω)).2
    dsimp [A,B]
    rw [sampleMin_eq_fin s hn ω,sampleMax_eq_fin s hn ω,←hi,←hj]
    exact ⟨mul_pos (Nat.cast_pos.mpr hn) (sub_pos.mpr (hw j).2),
      mul_pos (Nat.cast_pos.mpr hn) (by linarith only [(hw i).1,show -1/l= -(1/l) by ring])⟩
  have hsel : ∀ (n : ℕ) ω,ω∉H n→
      (n:ℝ)*m.estimate n ω=if 0<Z n ω then B n ω else -A n ω := by
    intro n ω h
    have hh : m.estimate n ω=if 0<Z n ω then sampleMin s n ω+1/l else sampleMax s n ω-1/l := not_not.mp h
    rw [hh]
    split_ifs <;> dsimp [A,B] <;> ring
  have hLJ : TendstoInDistribution (fun n ω ↦ (B n ω,Z n ω)) atTop id (fun _ ↦ P)
      ((expMeasure 1).prod (gaussianReal 0 v)) := jumpLocationScore_left_joint (by linarith) s
  have hRJ : TendstoInDistribution (fun n ω ↦ (A n ω,-Z n ω)) atTop id (fun _ ↦ P)
      ((expMeasure 1).prod (gaussianReal 0 v)) := jumpLocationScore_right_joint (by linarith) s
  have hpos := jumpContact_rectangle hv hLJ (Ioi t) (Ioi 0) measurableSet_Ioi measurableSet_Ioi
    (by rw [frontier_Ioi]; exact measure_singleton _) (by rw [frontier_Ioi]; exact measure_singleton _)
  rw [exp_tail one_pos,if_pos ht,(gaussian_jump_half hv).1] at hpos
  simp only [one_mul,mul_one_div] at hpos
  have hneg := jumpContact_rectangle hv hRJ (Ici t) (Ici 0) measurableSet_Ici measurableSet_Ici
    (by rw [frontier_Ici]; exact measure_singleton _) (by rw [frontier_Ici]; exact measure_singleton _)
  have hex : (expMeasure 1).real (Ici t)=Real.exp (-t) := by
    rw [show Ici t=Ioi t∪{t} by ext x; simp [le_iff_lt_or_eq]]
    have heq : expMeasure 1 (Ioi t∪{t})=expMeasure 1 (Ioi t) := le_antisymm
      (by simpa using (measure_union_le (μ:=expMeasure 1) (Ioi t) {t})) (measure_mono subset_union_left)
    rw [measureReal_def,heq,←measureReal_def,exp_tail one_pos,if_pos ht,one_mul]
  rw [hex,(gaussian_jump_half hv).2,mul_one_div] at hneg
  constructor
  · apply contact_tail_transfer (H:=H) _ _ hH hpos
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      intro hh
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change t<(n:ℝ)*m.estimate n ω at hh
        rw [hsel n ω h] at hh
        by_cases hz : 0<Z n ω
        · exact ⟨by simpa [hz] using hh,hz⟩
        · rw [if_neg hz] at hh
          linarith [hw.1]
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      rintro ⟨hb,hz⟩
      change 0<Z n ω at hz
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change t<(n:ℝ)*m.estimate n ω
        rw [hsel n ω h,if_pos hz]
        exact hb
  · apply contact_tail_transfer (H:=H) _ _ hH hneg
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      intro hh
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change (n:ℝ)*m.estimate n ω≤ -t at hh
        rw [hsel n ω h] at hh
        by_cases hz : 0<Z n ω
        · rw [if_pos hz] at hh
          linarith [hw.2]
        · rw [if_neg hz] at hh
          exact ⟨show t≤A n ω from by linarith only [hh],show 0≤ -Z n ω from neg_nonneg.mpr (le_of_not_gt hz)⟩
    · filter_upwards [hAB] with n hn
      filter_upwards [hn] with ω hw
      rintro ⟨ha,hz⟩
      by_cases h : ω∈H n
      · exact Or.inr h
      · left
        change (n:ℝ)*m.estimate n ω≤ -t
        have hz' : ¬0<Z n ω := by change 0≤ -Z n ω at hz; linarith
        rw [hsel n ω h,if_neg hz']
        exact neg_le_neg ha

theorem heldScale_smooth_contact_tails {l : ℝ} (hl : 3≤l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) {t : ℝ} (ht : 0≤t) :
    Tendsto (fun (n : ℕ) ↦ P.real {ω | t<(n:ℝ)*m.estimate n ω}) atTop (𝓝 (Real.exp (-t)/2)) ∧
    Tendsto (fun (n : ℕ) ↦ P.real {ω | (n:ℝ)*m.estimate n ω≤ -t}) atTop (𝓝 (Real.exp (-t)/2)) :=
  contact_tails_of (by linarith) s m (heldScale_smooth_contact_probability hl s m hm) ht

/-- Symmetric double exponential law in standardized location units. -/
noncomputable def symmetricContactLaw : Measure ℝ :=
    (1/2:ℝ≥0∞) • expMeasure 1 + (1/2:ℝ≥0∞) • (expMeasure 1).map (fun x : ℝ ↦ -x)

instance symmetricContactLaw_probability : IsProbabilityMeasure symmetricContactLaw := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let : IsProbabilityMeasure ((expMeasure 1).map (fun x : ℝ ↦ -x)) :=
    (Measure.isProbabilityMeasure_map_iff measurable_neg.aemeasurable).mpr inferInstance
  constructor
  simp only [symmetricContactLaw,Measure.add_apply,Measure.smul_apply,measure_univ,smul_eq_mul,mul_one]
  exact ENNReal.add_halves 1

theorem symmetricContactLaw_tail (t : ℝ) :
    symmetricContactLaw.real (Ioi t)=if 0≤t then exp (-t)/2 else 1-exp t/2 := by
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  let := exp_nullSingleton (a:=1)
  have h_ref : (expMeasure 1).map (fun x : ℝ ↦ -x) (Ioi t)=expMeasure 1 (Iio (-t)) := by
    rw [Measure.map_apply measurable_neg measurableSet_Ioi]
    congr 1
    ext x
    simp [lt_neg]
  have h_exp (z : ℝ) : (expMeasure 1).real (Iio z)=1-(expMeasure 1).real (Ioi z) := by
    have hI : Iic z=Iio z∪{z} := by ext x; simp [le_iff_lt_or_eq]
    have heq : expMeasure 1 (Iic z)=expMeasure 1 (Iio z) := by
      rw [hI]
      exact le_antisymm (by simpa using measure_union_le (μ:=expMeasure 1) (Iio z) {z})
        (measure_mono subset_union_left)
    have h := probReal_compl_eq_one_sub (μ:=expMeasure 1) (measurableSet_Ioi (a:=z))
    rw [compl_Ioi,measureReal_def,heq,←measureReal_def] at h
    exact h
  unfold symmetricContactLaw
  rw [measureReal_def,Measure.add_apply,Measure.smul_apply,Measure.smul_apply,h_ref]
  simp only [smul_eq_mul]
  rw [ENNReal.toReal_add (ENNReal.mul_ne_top (by norm_num) (measure_ne_top _ _)) (ENNReal.mul_ne_top (by norm_num) (measure_ne_top _ _)),ENNReal.toReal_mul,ENNReal.toReal_mul]
  change (1/2:ℝ≥0∞).toReal*(expMeasure 1).real (Ioi t)+(1/2:ℝ≥0∞).toReal*(expMeasure 1).real (Iio (-t))=_
  rw [h_exp,exp_tail one_pos,exp_tail one_pos]
  by_cases ht : 0≤t
  · rcases ht.eq_or_lt with he|h
    · subst t; norm_num
    · rw [if_pos ht,if_neg (by linarith : ¬0≤ -t),if_pos ht]
      norm_num [ENNReal.toReal_div] <;> ring
  · have ht' : 0≤ -t := by linarith
    rw [if_neg ht,if_pos ht',if_neg ht]
    norm_num [ENNReal.toReal_div]
    ring

/-- Half-exponential tails on both sides give the symmetric
double-exponential limit. -/
theorem contact_limit_of (m : EstimatorSequence Ω ℝ)
    (htails : ∀ t : ℝ,0≤t →
      Tendsto (fun (n : ℕ) ↦ P.real {ω | t<(n:ℝ)*m.estimate n ω}) atTop (𝓝 (Real.exp (-t)/2)) ∧
      Tendsto (fun (n : ℕ) ↦ P.real {ω | (n:ℝ)*m.estimate n ω≤ -t}) atTop (𝓝 (Real.exp (-t)/2))) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw := by
  apply distribution_of_tails (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul _)
  intro t
  rw [symmetricContactLaw_tail]
  by_cases ht : 0≤t
  · rw [if_pos ht]
    exact (htails t ht).1
  · rw [if_neg ht]
    have h := (htails (-t) (by linarith)).2
    have he (n : ℕ) : {ω | t<(n:ℝ)*m.estimate n ω} =
        {ω | (n:ℝ)*m.estimate n ω≤ t}ᶜ := by ext ω; simp [not_le]
    have ht := (tendsto_const_nhds (x:= (1:ℝ))).sub h
    rw [neg_neg] at ht
    apply ht.congr
    intro n
    change 1-P.real {ω | (n:ℝ)*m.estimate n ω≤ t}=_
    rw [show (fun ω ↦ (n:ℝ)*m.estimate n ω) ⁻¹' Ioi t={ω | t<(n:ℝ)*m.estimate n ω} by rfl,he,
      probReal_compl_eq_one_sub]
    exact (measurableSet_le ((m.measurable_estimate n).const_mul _) measurable_const)

/-- The actual location estimator has a symmetric double-exponential
limit on the smooth jump branch with lambda at least three. -/
theorem heldScale_smooth_contact_limit {l : ℝ} (hl : 3≤l)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw :=
  contact_limit_of m fun _ ht ↦ heldScale_smooth_contact_tails hl s m hm ht

end Asymptotics.TukeyLambdaRegular
end
