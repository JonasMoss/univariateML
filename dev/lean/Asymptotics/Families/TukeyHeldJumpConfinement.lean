module

public import Asymptotics.Families.TukeyHeldJumpEndpoints
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all Asymptotics.Families.TukeyHeldLocationJump
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.Calculus.Deriv.Inverse
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Asymptotics.Local.Uniform
import Mathlib.Topology.Homeomorph.Defs
import all Asymptotics.Threshold.Uniform
import all Asymptotics.Families.TukeyLambdaEdges
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The compact quantile homeomorphism for any positive held shape. -/
noncomputable def boundedQuantileHomeo {l : ℝ} (hl : 0<l) :
    Icc (0:ℝ) 1 ≃ₜ Icc (-1/l) (1/l) := by
  let f : Icc (0:ℝ) 1 → Icc (-1/l) (1/l) :=
    fun u ↦ ⟨quantile l u,quantile_bounds hl u.2⟩
  have hf : Continuous f := ((quantile_continuous hl).comp continuous_subtype_val).subtype_mk _
  have hb : Function.Bijective f := by
    constructor
    · intro u v he
      apply Subtype.ext
      exact (quantile_strictMonoOn hl).injOn u.2 v.2 (congrArg Subtype.val he)
    · intro z
      obtain ⟨v,hv,he⟩ := quantile_covers hl z.2
      exact ⟨⟨v,hv⟩,Subtype.ext he⟩
  exact (Equiv.ofBijective f hb).toHomeomorphOfContinuousClosed hf hf.isClosedMap

theorem boundedQuantileHomeo_apply {l : ℝ} (hl : 0<l) (u : Icc (0:ℝ) 1) :
    ((boundedQuantileHomeo hl u : Icc (-1/l) (1/l)) : ℝ)=quantile l u := by unfold boundedQuantileHomeo; rfl

noncomputable def clampQuantile {l : ℝ} (hl : 0<l) (z : ℝ) : Icc (-1/l) (1/l) :=
  ⟨max (-1/l) (min (1/l) z),le_max_left _ _,
    max_le (by have h : 0<1/l := one_div_pos.mpr hl; rw [neg_div]; linarith) (min_le_left _ _)⟩

noncomputable def clampedCDF {l : ℝ} (hl : 0<l) (z : ℝ) : ℝ :=
  ((boundedQuantileHomeo hl).symm (clampQuantile hl z) : Icc (0:ℝ) 1)

theorem clampedCDF_continuous {l : ℝ} (hl : 0<l) : Continuous (clampedCDF hl) := by
  let f := clampQuantile hl
  have hf : Continuous f := by unfold f clampQuantile; fun_prop
  exact continuous_subtype_val.comp ((boundedQuantileHomeo hl).symm.continuous.comp hf)

theorem clampedCDF_mem {l : ℝ} (hl : 0<l) (z : ℝ) : clampedCDF hl z∈Icc 0 1 :=
  ((boundedQuantileHomeo hl).symm (clampQuantile hl z)).2

theorem clampedCDF_graph {l : ℝ} (hl : 0<l) {z u : ℝ} (hu : u∈Icc 0 1)
    (he : quantile l u=z) : clampedCDF hl z=u := by
  have hz := he ▸ quantile_bounds hl hu
  have hc : clampQuantile hl z=boundedQuantileHomeo hl ⟨u,hu⟩ := by
    apply Subtype.ext
    change max (-1/l) (min (1/l) z)=quantile l u
    rw [min_eq_right hz.2,max_eq_right hz.1,he]
  unfold clampedCDF
  rw [hc,Homeomorph.symm_apply_apply]

/-- Continuous extension of the graph density, clamped only outside
the support. It agrees with the finite-data likelihood on every
feasible graph point; it is not a density outside support. -/
noncomputable def clampedDensity {l : ℝ} (hl : 0<l) (m s x : ℝ) : ℝ :=
  weight l (clampedCDF hl ((x-m)/s))/s

theorem clampedDensity_continuousOn {l : ℝ} (hl : 0<l) :
    ContinuousOn (fun z : ℝ×ℝ×ℝ ↦ clampedDensity hl z.1 z.2.1 z.2.2)
      {z | 0<z.2.1} := by
  have h : ContinuousOn (fun z : ℝ×ℝ×ℝ ↦ clampedCDF hl ((z.2.2-z.1)/z.2.1))
      {z | 0<z.2.1} :=
    (clampedCDF_continuous hl).comp_continuousOn
      ((continuous_snd.snd.sub continuous_fst).continuousOn.div continuous_snd.fst.continuousOn
        (fun z hz ↦ (show 0<z.2.1 from hz).ne'))
  exact ((weight_continuousOn l).comp h (fun z _ ↦ clampedCDF_mem hl _)).div
    continuous_snd.fst.continuousOn (fun z hz ↦ (show 0<z.2.1 from hz).ne')

theorem clampedDensity_pos {l : ℝ} (hl : 1<l) {s : ℝ} (hs : 0<s) (m x : ℝ) :
    0<clampedDensity (show 0<l by linarith) m s x := by
  unfold clampedDensity
  exact div_pos ((weight_pos (clampedCDF_mem _ _)).mpr (Or.inl (not_lt.mpr hl.le))) hs

theorem clampedDensity_graph {l : ℝ} (hl : 0<l) {m s x u : ℝ} (hs : 0<s)
    (hu : u∈Icc 0 1) (he : m+s*quantile l u=x) :
    clampedDensity hl m s x=weight l u/s := by
  unfold clampedDensity
  have h : quantile l u=(x-m)/s := (eq_div_iff hs.ne').mpr (by linarith only [he])
  rw [clampedCDF_graph hl hu h]

theorem clampedCDF_tight {l : ℝ} (hl : 0<l) {z : ℝ}
    (hz : z∈Icc (-1/l) (1/l)) : quantile l (clampedCDF hl z)=z := by
  have h := boundedQuantileHomeo_apply hl ((boundedQuantileHomeo hl).symm (clampQuantile hl z))
  rw [Homeomorph.apply_symm_apply] at h
  unfold clampedCDF
  exact h.symm.trans (by change max (-1/l) (min (1/l) z)=z; rw [min_eq_right hz.2,max_eq_right hz.1])

/-- Closed-support graph law; contacts are irrelevant to the integral,
but retain their positive finite-data density. -/
theorem boundedQuantileLaw_density {m s l : ℝ} (hs : 0<s) (hl : 1<l) :
    boundedQuantileLaw m s l = volume.withDensity (fun x ↦
      (Ioo (leftEdge m s l) (rightEdge m s l)).indicator
        (fun y ↦ ENNReal.ofReal (clampedDensity (by linarith : 0<l) m s y)) x) := by
  let hL : 0<l := by linarith
  let f := fun u : ℝ ↦ m+s*quantile l u
  let A := Ioo (leftEdge m s l) (rightEdge m s l)
  have hf : Continuous f := ((quantile_continuous hL).const_mul s).const_add m
  have hj (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      HasDerivWithinAt f (s*(u^(l-1)+(1-u)^(l-1))) (Ioo 0 1) u := by
    have h := UnivariateML.AE10TukeyLambda.quantile_deriv (l:=l) hu
    have he : UnivariateML.AE4TukeyLambda.quantileExtended l=quantile l := by
      funext t
      simp [UnivariateML.AE4TukeyLambda.quantileExtended,hL.ne',quantile]
    rw [he] at h
    exact ((h.const_mul s).const_add m).hasDerivWithinAt
  have hinj : InjOn f (Ioo 0 1) := by
    intro u hu v hv h
    apply (quantile_strictMonoOn hL).injOn (Ioo_subset_Icc_self hu) (Ioo_subset_Icc_self hv)
    exact mul_left_cancel₀ hs.ne' (add_left_cancel h)
  have himage : f '' Ioo 0 1=A := by
    ext x
    constructor
    · rintro ⟨u,hu,rfl⟩
      obtain ⟨h1,h2⟩ := quantile_interior_bounds hL hu
      change m-s/l<m+s*quantile l u ∧ m+s*quantile l u<m+s/l
      have h1' := mul_lt_mul_of_pos_left h1 hs
      have h2' := mul_lt_mul_of_pos_left h2 hs
      simp only [div_eq_mul_inv,neg_mul,one_mul] at h1' h2' ⊢
      constructor <;> linarith only [h1',h2']
    · intro hx
      have hz : (x-m)/s∈Icc (-1/l) (1/l) := by
        change m-s/l<x ∧ x<m+s/l at hx
        constructor
        · apply (le_div_iff₀ hs).mpr
          rw [show (-1/l)*s= -(s/l) by ring]
          linarith only [hx.1]
        · apply (div_le_iff₀ hs).mpr
          rw [show (1/l)*s=s/l by ring]
          linarith only [hx.2]
      obtain ⟨u,hu,he⟩ := quantile_covers hL hz
      have hu' : u∈Ioo (0:ℝ) 1 := by
        constructor
        · apply lt_of_le_of_ne hu.1
          intro h
          rw [← h,quantile_zero hL] at he
          have H := (eq_div_iff hs.ne').mp he
          have hx1 : m-s/l<x := hx.1
          rw [show (-1/l)*s= -(s/l) by ring] at H
          linarith only [H,hx1]
        · apply lt_of_le_of_ne hu.2
          intro h
          rw [h,quantile_one hL] at he
          have H := (eq_div_iff hs.ne').mp he
          have hx2 : x<m+s/l := hx.2
          rw [show (1/l)*s=s/l by ring] at H
          linarith only [H,hx2]
      exact ⟨u,hu',by unfold f; rw [he]; field_simp; ring⟩
  have hden (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) :
      ENNReal.ofReal |s*(u^(l-1)+(1-u)^(l-1))| *
        ENNReal.ofReal (clampedDensity hL m s (f u))=1 := by
    have hp : 0<s*(u^(l-1)+(1-u)^(l-1)) := mul_pos hs (add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _))
    rw [clampedDensity_graph hL hs (Ioo_subset_Icc_self hu) rfl,
      abs_of_pos hp,← ENNReal.ofReal_mul hp.le]
    have hw : weight l u=(u^(l-1)+(1-u)^(l-1))⁻¹ := by
      simp [weight,not_lt.mpr hl.le,hl.ne',one_div]
    rw [hw]
    have hD : 0<u^(l-1)+(1-u)^(l-1) := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
    rw [show s*(u^(l-1)+(1-u)^(l-1))*((u^(l-1)+(1-u)^(l-1))⁻¹/s)=1 by field_simp]
    simp
  have hmeas : Measurable (fun x ↦ clampedDensity hL m s x) := by
    apply Continuous.measurable
    have h := ((clampedDensity_continuousOn hL).comp_continuous
      (show Continuous (fun x : ℝ ↦ (m,s,x)) by fun_prop) (fun x ↦ hs))
    exact h
  ext T hT
  rw [boundedQuantileLaw,Measure.map_apply hf.measurable hT,Threshold.uniformLaw]
  simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
  rw [Measure.restrict_apply (hf.measurable hT),withDensity_apply _ hT]
  let B := f ⁻¹' T ∩ Ioo (0:ℝ) 1
  have hB : MeasurableSet B := (hf.measurable hT).inter measurableSet_Ioo
  have hBT : f '' B=T∩A := by
    rw [← himage]
    exact image_preimage_inter _ _ _
  have hchange := lintegral_image_eq_lintegral_abs_deriv_mul hB
    (fun u hu ↦ (hj u hu.2).mono inter_subset_right) (hinj.mono inter_subset_right)
    (fun x ↦ ENNReal.ofReal (clampedDensity hL m s x))
  rw [hBT] at hchange
  have he : (∫⁻ u in B,ENNReal.ofReal |s*(u^(l-1)+(1-u)^(l-1))| *
        ENNReal.ofReal (clampedDensity hL m s (f u)))=volume B := by
    rw [setLIntegral_congr_fun hB (fun u hu ↦ hden u hu.2),lintegral_const,
      Measure.restrict_apply_univ,one_mul]
  rw [he] at hchange
  change volume B = ∫⁻ x in T, A.indicator (fun y ↦ ENNReal.ofReal (clampedDensity hL m s y)) x
  rw [← hchange,← lintegral_indicator (hT.inter (show MeasurableSet A from measurableSet_Ioo)),← lintegral_indicator hT]
  apply lintegral_congr
  intro x
  by_cases ht : x∈T <;> by_cases ha : x∈A <;> simp [ht,ha]

theorem weight_compact_bounds {l : ℝ} (hl : 1<l) :
    ∃ L U : ℝ, 0<L ∧ L≤U ∧ ∀ u∈Icc (0:ℝ) 1,L≤weight l u ∧ weight l u≤U := by
  obtain ⟨u,hu,hm⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr (by norm_num : (0:ℝ)≤1))
    (weight_continuousOn l)
  obtain ⟨v,hv,hM⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr (by norm_num : (0:ℝ)≤1))
    (weight_continuousOn l)
  exact ⟨weight l u,weight l v,(weight_pos hu).mpr (Or.inl (not_lt.mpr hl.le)),
    hm hv,fun t ht ↦ ⟨hm ht,hM ht⟩⟩

noncomputable def clampLog {l : ℝ} (hl : 0<l) (x : ℝ) (q : ℝ×ℝ) : ℝ :=
  Real.log (clampedDensity hl q.1 q.2 x)

theorem clampLog_continuousOn {l : ℝ} (hl : 1<l) :
    ContinuousOn (fun z : ℝ×(ℝ×ℝ) ↦ clampLog (by linarith : 0<l) z.1 z.2)
      {z | 0<z.2.2} := by
  have h := (clampedDensity_continuousOn (show 0<l by linarith)).comp
    (show ContinuousOn (fun z : ℝ×(ℝ×ℝ) ↦ (z.2.1,z.2.2,z.1)) {z | 0<z.2.2} by fun_prop)
    (fun z hz ↦ hz)
  exact h.log (fun z hz ↦ (clampedDensity_pos hl hz z.2.1 z.1).ne')

theorem clampLog_uniform {l m s : ℝ} (hl : 1<l) {d D M : ℝ}
    (hd : 0<d) (hdD : d≤D) (hM : 0≤M)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    ∀ᵐ ω ∂P, ∀ ε>0,∀ᶠ n in atTop,∀ q∈Icc (-M) M ×ˢ Icc d D,
      |empiricalMean sample (fun x ↦ clampLog (by linarith : 0<l) x q) n ω-
        ∫ x,clampLog (by linarith : 0<l) x q ∂boundedQuantileLaw m s l|<ε := by
  let := boundedQuantileLaw_probability m s (show 0<l by linarith)
  let K : Set (ℝ×ℝ) := Icc (-M) M ×ˢ Icc d D
  let : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_Icc.prod isCompact_Icc)
  let : Nonempty K := ⟨⟨(0,d),⟨⟨by linarith,hM⟩,⟨le_rfl,hdD⟩⟩⟩⟩
  let hL : 0<l := by linarith
  let f (x : ℝ) (q : K) := clampLog hL x q
  have hcont (x : ℝ) : Continuous (f x) := by
    apply (clampLog_continuousOn hl).comp_continuous
      (show Continuous (fun q : K ↦ (x,(q:ℝ×ℝ))) by fun_prop)
    intro q
    exact hd.trans_le q.2.2.1
  have hmeas (q : K) : Measurable (fun x ↦ f x q) := by
    apply Continuous.measurable
    apply (clampLog_continuousOn hl).comp_continuous
      (show Continuous (fun x : ℝ ↦ (x,(q:ℝ×ℝ))) by fun_prop)
    intro x
    exact hd.trans_le q.2.2.1
  obtain ⟨L,U,hL0,hLU,hw⟩ := weight_compact_bounds hl
  have hD : 0<D := hd.trans_le hdD
  let C := |Real.log (L/D)|+|Real.log (U/d)|
  have hbound (x : ℝ) (q : K) : ‖f x q‖≤C := by
    have hq := q.2.2
    have hq0 := hd.trans_le hq.1
    have hh := hw _ (clampedCDF_mem hL ((x-(q:ℝ×ℝ).1)/(q:ℝ×ℝ).2))
    have hlo : L/D≤clampedDensity hL (q:ℝ×ℝ).1 (q:ℝ×ℝ).2 x := by
      unfold clampedDensity
      exact (div_le_div_of_nonneg_left hL0.le hq0 hq.2).trans
        (div_le_div_of_nonneg_right hh.1 hq0.le)
    have hhi : clampedDensity hL (q:ℝ×ℝ).1 (q:ℝ×ℝ).2 x≤U/d := by
      unfold clampedDensity
      exact (div_le_div_of_nonneg_right hh.2 hq0.le).trans
        (div_le_div_of_nonneg_left (hL0.le.trans hLU) hd hq.1)
    have h1 := Real.log_le_log (div_pos hL0 hD) hlo
    have h2 := Real.log_le_log (clampedDensity_pos hl hq0 _ _) hhi
    change |Real.log (clampedDensity hL (q:ℝ×ℝ).1 (q:ℝ×ℝ).2 x)|≤C
    apply abs_le.mpr
    dsimp [C]
    constructor <;> linarith [le_abs_self (Real.log (U/d)),le_abs_self (-Real.log (L/D)),
      abs_nonneg (Real.log (U/d)),abs_nonneg (Real.log (L/D)),neg_abs_le (Real.log (L/D))]
  have hu := sample.uniform_strong_law hcont hmeas (integrable_const C) hbound
  filter_upwards [hu] with ω hw
  intro ε hε
  filter_upwards [hw ε hε] with n hn q hq
  exact hn ⟨q,hq⟩

theorem clampedDensity_measurable {l : ℝ} (hl : 0<l) {s : ℝ} (hs : 0<s) (m : ℝ) :
    Measurable (clampedDensity hl m s) := by
  apply Continuous.measurable
  have h := (clampedCDF_continuous hl).comp (show Continuous (fun x : ℝ ↦ (x-m)/s) by fun_prop)
  unfold clampedDensity
  exact ((weight_continuousOn l).comp_continuous h (fun x ↦ clampedCDF_mem hl _)).div_const s

set_option maxHeartbeats 500000 in
theorem clampLog_integrable {l : ℝ} (hl : 1<l) {s : ℝ} (hs : 0<s) (m : ℝ)
    (Q : Measure ℝ) [IsFiniteMeasure Q] :
    Integrable (fun x ↦ clampLog (by linarith : 0<l) x (m,s)) Q := by
  obtain ⟨L,U,hL,hLU,hw⟩ := weight_compact_bounds hl
  let C := |Real.log (L/s)|+|Real.log (U/s)|
  apply (integrable_const C).mono'
  · exact ((clampedDensity_measurable (by linarith) hs m).log).aestronglyMeasurable
  · exact ae_of_all _ fun x ↦ by
      have h := hw _ (clampedCDF_mem (show 0<l by linarith) ((x-m)/s))
      have hlo := Real.log_le_log (div_pos hL hs) (div_le_div_of_nonneg_right h.1 hs.le)
      have hhi := Real.log_le_log (clampedDensity_pos hl hs m x) (div_le_div_of_nonneg_right h.2 hs.le)
      change |Real.log (clampedDensity (by linarith : 0<l) m s x)|≤C
      apply abs_le.mpr
      dsimp [C]
      change Real.log (L/s) ≤ Real.log (clampedDensity (show 0<l by linarith) m s x) at hlo
      constructor <;> linarith [le_abs_self (Real.log (U/s)),neg_abs_le (Real.log (L/s)),
        abs_nonneg (Real.log (U/s)),abs_nonneg (Real.log (L/s))]

/-- Any strictly wider compatible support loses positive probability
outside the true support, irrespective of its shape inside. -/
theorem wider_support_mass {m s m' s' l : ℝ} (hs : 0<s) (hs' : 0<s') (hl : 1<l)
    (hleft : leftEdge m' s' l≤leftEdge m s l)
    (hright : rightEdge m s l≤rightEdge m' s' l)
    (hne : (m',s')≠(m,s)) :
    (boundedQuantileLaw m' s' l).real (Ioo (leftEdge m s l) (rightEdge m s l))<1 := by
  let ν := boundedQuantileLaw m' s' l
  let := boundedQuantileLaw_probability m' s' (show 0<l by linarith)
  let hL : 0<l := by linarith
  have hstrict : leftEdge m' s' l<leftEdge m s l ∨ rightEdge m s l<rightEdge m' s' l := by
    by_contra! h
    have h1 := le_antisymm hleft h.1
    have h2 := le_antisymm hright h.2
    simp only [leftEdge,rightEdge] at h1 h2
    apply hne
    apply Prod.ext
    · linarith only [h1,h2]
    · have he : s'/l=s/l := by linarith only [h1,h2]
      exact (div_left_inj' hL.ne').mp he
  have hmass_pos : 0<ν.real ((Ioo (leftEdge m s l) (rightEdge m s l))ᶜ) := by
    rcases hstrict with h|h
    · have he : m'+s'*quantile l 0<leftEdge m s l := by
        rw [quantile_zero hL]
        unfold leftEdge at *
        convert h using 1 <;> ring
      have hcont : Continuous (fun u ↦ m'+s'*quantile l u) :=
        ((quantile_continuous hL).const_mul s').const_add m'
      obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp (hcont.continuousAt (x:=0).eventually (Iio_mem_nhds he))
      let u := min (δ/2) (1/2)
      have hu : u∈Ioo (0:ℝ) 1 := ⟨lt_min (half_pos hδ) (by norm_num),(min_le_right _ _).trans_lt (by norm_num)⟩
      have huδ : u∈Metric.ball (0:ℝ) δ := by
        rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hu.1]
        exact (min_le_left _ _).trans_lt (by linarith)
      have hqu : m'+s'*quantile l u<leftEdge m s l := hδ' huδ
      have he' := (bounded_tail_at_quantile (m:=m') hs' hL hu).1
      have hsub : Iic (m'+s'*quantile l u)⊆(Ioo (leftEdge m s l) (rightEdge m s l))ᶜ := by
        intro x hx hmem
        exact (hqu.trans hmem.1).not_ge hx
      exact hu.1.trans_le (he' ▸ measureReal_mono (μ:=ν) hsub)
    · have he : m'+s'*quantile l 1>rightEdge m s l := by
        rw [quantile_one hL]
        unfold rightEdge at *
        convert h using 1 <;> ring
      have hcont : Continuous (fun u ↦ m'+s'*quantile l (1-u)) := by
        exact (((quantile_continuous hL).comp (continuous_const.sub continuous_id)).const_mul s').const_add m'
      obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp (hcont.continuousAt (x:=0).eventually
        (Ioi_mem_nhds (by simpa using he)))
      let u := min (δ/2) (1/2)
      have hu : u∈Ioo (0:ℝ) 1 := ⟨lt_min (half_pos hδ) (by norm_num),(min_le_right _ _).trans_lt (by norm_num)⟩
      have huδ : u∈Metric.ball (0:ℝ) δ := by
        rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hu.1]
        exact (min_le_left _ _).trans_lt (by linarith)
      have hqu : rightEdge m s l<m'+s'*quantile l (1-u) := hδ' huδ
      have he' := (bounded_tail_at_quantile (m:=m') hs' hL hu).2
      have hsub : Ici (m'+s'*quantile l (1-u))⊆(Ioo (leftEdge m s l) (rightEdge m s l))ᶜ := by
        intro x hx hmem
        exact (hmem.2.trans hqu).not_ge hx
      exact hu.1.trans_le (he' ▸ measureReal_mono (μ:=ν) hsub)
  rw [probReal_compl_eq_one_sub measurableSet_Ioo] at hmass_pos
  linarith

theorem heldShape_expected_gap {m s m' s' l : ℝ} (hs : 0<s) (hs' : 0<s') (hl : 1<l)
    (hleft : leftEdge m' s' l≤leftEdge m s l)
    (hright : rightEdge m s l≤rightEdge m' s' l)
    (hne : (m',s')≠(m,s)) :
    (∫ x,clampLog (by linarith : 0<l) x (m',s') ∂boundedQuantileLaw m s l) <
      ∫ x,clampLog (by linarith : 0<l) x (m,s) ∂boundedQuantileLaw m s l := by
  let hL : 0<l := by linarith
  let ν := boundedQuantileLaw m s l
  let ν' := boundedQuantileLaw m' s' l
  let := boundedQuantileLaw_probability m s hL
  let := boundedQuantileLaw_probability m' s' hL
  let A := Ioo (leftEdge m s l) (rightEdge m s l)
  let A' := Ioo (leftEdge m' s' l) (rightEdge m' s' l)
  let f := clampedDensity hL m s
  let g := clampedDensity hL m' s'
  have hf := clampedDensity_measurable hL hs m
  have hg := clampedDensity_measurable hL hs' m'
  have hfp (x : ℝ) : 0<f x := clampedDensity_pos hl hs m x
  have hgp (x : ℝ) : 0<g x := clampedDensity_pos hl hs' m' x
  have hA : MeasurableSet A := measurableSet_Ioo
  have hA' : MeasurableSet A' := measurableSet_Ioo
  have hsub : A⊆A' := Ioo_subset_Ioo hleft hright
  obtain ⟨L,U,hL0,hLU,hw⟩ := weight_compact_bounds hl
  have hratio_bound (x : ℝ) : g x/f x≤(U/s')/(L/s) := by
    have hlo : L/s≤f x := div_le_div_of_nonneg_right (hw _ (clampedCDF_mem hL _)).1 hs.le
    have hhi : g x≤U/s' := div_le_div_of_nonneg_right (hw _ (clampedCDF_mem hL _)).2 hs'.le
    exact (div_le_div_of_nonneg_right hhi (hfp x).le).trans
      (div_le_div_of_nonneg_left (div_nonneg (hL0.le.trans hLU) hs'.le) (div_pos hL0 hs) hlo)
  have hi : Integrable (fun x ↦ g x/f x) ν := by
    apply (integrable_const ((U/s')/(L/s))).mono'
      (hg.div hf).aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      change ‖g x/f x‖≤_
      rw [Real.norm_of_nonneg (div_nonneg (hgp x).le (hfp x).le)]
      exact hratio_bound x
  have hmass : (∫ x,g x/f x ∂ν)=ν'.real A := by
    rw [show ν=volume.withDensity (A.indicator (fun x ↦ ENNReal.ofReal (f x))) from boundedQuantileLaw_density hs hl,
      integral_withDensity_eq_integral_toReal_smul ((hf.ennreal_ofReal).indicator hA)
        (ae_of_all _ fun x ↦ by by_cases hx:x∈A <;> simp [hx,ENNReal.ofReal_lt_top])]
    have he : (fun x ↦ ((A.indicator (fun y ↦ ENNReal.ofReal (f y))) x).toReal • (g x/f x))=
        A.indicator g := by
      funext x
      by_cases hx:x∈A
      · simp only [indicator_of_mem hx,ENNReal.toReal_ofReal (hfp x).le,smul_eq_mul]
        field_simp [(hfp x).ne']
      · simp [hx]
    rw [he,integral_indicator hA,integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun x ↦ (hgp x).le)
      hg.aestronglyMeasurable]
    rw [show ν'=volume.withDensity (A'.indicator (fun x ↦ ENNReal.ofReal (g x))) from boundedQuantileLaw_density hs' hl,
      measureReal_def,withDensity_apply _ hA]
    congr 1
    apply setLIntegral_congr_fun hA
    intro x hx
    rw [indicator_of_mem (hsub hx)]
  have hlog := integral_mono_ae
    ((clampLog_integrable hl hs' m' ν).sub (clampLog_integrable hl hs m ν))
    (hi.sub (integrable_const 1)) (ae_of_all _ fun x ↦ ?_)
  · simp only [Pi.sub_apply,Pi.one_apply,integral_sub (clampLog_integrable hl hs' m' ν)
      (clampLog_integrable hl hs m ν),integral_sub hi (integrable_const 1),integral_const,
      probReal_univ,one_smul,hmass] at hlog
    have h := wider_support_mass hs hs' hl hleft hright hne
    change ν'.real A<1 at h
    linarith only [hlog,h]
  · change Real.log (g x)-Real.log (f x)≤g x/f x-1
    rw [← Real.log_div (hgp x).ne' (hfp x).ne']
    exact Real.log_le_sub_one_of_pos (div_pos (hgp x) (hfp x))


/-- Sample extremes converge almost surely to the true support contacts. -/
theorem bounded_extremes_ae {m s l : ℝ} (hs : 0<s) (hl : 0<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ sampleMin sample n ω) atTop (𝓝 (leftEdge m s l)) ∧
      Tendsto (fun n ↦ sampleMax sample n ω) atTop (𝓝 (rightEdge m s l)) := by
  let := boundedQuantileLaw_probability m s hl
  let u (k : ℕ) := (1:ℝ)/(k+2)
  have hu (k : ℕ) : u k∈Ioo (0:ℝ) 1 := by
    unfold u
    exact ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith [Nat.cast_nonneg (α:=ℝ) k])⟩
  let a k := m+s*quantile l (u k)
  let b k := m+s*quantile l (1-u k)
  have hU : Tendsto u atTop (𝓝 0) := by
    have h : Tendsto (fun k : ℕ ↦ (k:ℝ)+2) atTop atTop :=
      tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop
    apply h.inv_tendsto_atTop.congr
    intro k
    change ((k:ℝ)+2)⁻¹=u k
    simp [u,one_div]
  have hA : Tendsto a atTop (𝓝 (leftEdge m s l)) := by
    have h := (((quantile_continuous hl).continuousAt (x:=0).tendsto.comp hU).const_mul s).const_add m
    rw [quantile_zero hl] at h
    convert h using 1
    · rfl
    · unfold leftEdge; congr 1; ring
  have hB : Tendsto b atTop (𝓝 (rightEdge m s l)) := by
    have hh : Tendsto (fun k ↦ 1-u k) atTop (𝓝 1) := by simpa only [sub_zero] using tendsto_const_nhds.sub hU
    have h := (((quantile_continuous hl).continuousAt (x:=1).tendsto.comp hh).const_mul s).const_add m
    rw [quantile_one hl] at h
    convert h using 1
    · rfl
    · unfold rightEdge; congr 1; ring
  have hsupport : ∀ᵐ ω ∂P,∀ i,sample.obs i ω∈Ioo (leftEdge m s l) (rightEdge m s l) := by
    apply ae_all_iff.mpr
    intro i
    exact ((sample.law i).ae_iff (p:=fun x ↦ x∈Ioo (leftEdge m s l) (rightEdge m s l))
      measurableSet_Ioo.mem).mpr (bounded_support hs hl)
  have hhit (k : ℕ) : ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      sampleMin sample n ω≤a k ∧ b k≤sampleMax sample n ω := by
    let f := (Iic (a k)).indicator (fun _ : ℝ ↦ (1:ℝ))
    let g := (Ici (b k)).indicator (fun _ : ℝ ↦ (1:ℝ))
    have hfm : Measurable f := measurable_const.indicator measurableSet_Iic
    have hgm : Measurable g := measurable_const.indicator measurableSet_Ici
    have hfi : Integrable f (boundedQuantileLaw m s l) := (integrable_const _).indicator measurableSet_Iic
    have hgi : Integrable g (boundedQuantileLaw m s l) := (integrable_const _).indicator measurableSet_Ici
    have hF := sample.empiricalMean_tendsto_ae hfm hfi
    have hG := sample.empiricalMean_tendsto_ae hgm hgi
    have hμf : ∫ x,f x ∂boundedQuantileLaw m s l=u k := by
      unfold f
      rw [integral_indicator measurableSet_Iic,setIntegral_const,smul_eq_mul,mul_one]
      exact (bounded_tail_at_quantile hs hl (hu k)).1
    have hμg : ∫ x,g x ∂boundedQuantileLaw m s l=u k := by
      unfold g
      rw [integral_indicator measurableSet_Ici,setIntegral_const,smul_eq_mul,mul_one]
      exact (bounded_tail_at_quantile hs hl (hu k)).2
    rw [hμf] at hF
    rw [hμg] at hG
    filter_upwards [hF,hG] with ω hwF hwG
    filter_upwards [hwF.eventually (Ioi_mem_nhds (hu k).1),hwG.eventually (Ioi_mem_nhds (hu k).1),
      eventually_gt_atTop (0:ℕ)] with n hnF hnG hn
    constructor
    · by_contra! hfail
      have hh : ∀ i<n,a k<sample.obs i ω := (lt_sampleMin_iff sample hn ω (a k)).mp hfail
      have hzero : empiricalMean sample f n ω=0 := by
        unfold empiricalMean
        rw [Finset.sum_eq_zero]
        · simp
        · intro i hi
          simp [f,not_le.mpr (hh i (Finset.mem_range.mp hi))]
      rw [hzero] at hnF
      exact (lt_irrefl _ hnF)
    · by_contra! hfail
      have hh := (sampleMax_lt_iff sample hn ω (b k)).mp hfail
      have hzero : empiricalMean sample g n ω=0 := by
        unfold empiricalMean
        rw [Finset.sum_eq_zero]
        · simp
        · intro i hi
          simp [g,not_le.mpr (hh i (Finset.mem_range.mp hi))]
      rw [hzero] at hnG
      exact (lt_irrefl _ hnG)
  filter_upwards [ae_all_iff.mpr hhit,hsupport] with ω hw hsup
  constructor
  · rw [Metric.tendsto_nhds]
    intro ε hε
    obtain ⟨k,hk⟩ := (Metric.tendsto_nhds.mp hA ε hε).exists
    filter_upwards [hw k,eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hlo : leftEdge m s l<sampleMin sample n ω :=
      (lt_sampleMin_iff sample hn0 ω _).mpr fun i _ ↦ (hsup i).1
    rw [Real.dist_eq,abs_of_pos (sub_pos.mpr hlo)]
    exact (sub_le_sub_right hn.1 _).trans_lt ((le_abs_self _).trans_lt hk)
  · rw [Metric.tendsto_nhds]
    intro ε hε
    obtain ⟨k,hk⟩ := (Metric.tendsto_nhds.mp hB ε hε).exists
    filter_upwards [hw k,eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hhi : sampleMax sample n ω<rightEdge m s l :=
      (sampleMax_lt_iff sample hn0 ω _).mpr fun i _ ↦ (hsup i).2
    rw [Real.dist_eq,abs_of_neg (sub_neg.mpr hhi),neg_sub]
    apply (sub_le_sub_left hn.2 _).trans_lt
    rw [Real.dist_eq,abs_sub_comm] at hk
    exact (le_abs_self _).trans_lt hk

/-- Actual maximum over the unrestricted two-coordinate graph at fixed
shape, with arbitrary values on samples of size one. -/
def HeldJumpFits {m s l : ℝ} (sample : IIDSample P (boundedQuantileLaw m s l))
    (fit : EstimatorSequence Ω (ℝ×ℝ)) : Prop :=
  ∀ n≥2,∀ᵐ ω ∂P, let q := fit.estimate n ω
    0<q.2 ∧ ∃ p : Fin n→ℝ, (q.1,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l q.2 ∧
      ∀ (v t : ℝ),0<t → ∀ u : Fin n→ℝ,
        (v,u)∈heldScaleGraph (fun i ↦ sample.obs i ω) l t →
        graphLikelihood l t (v,u)≤graphLikelihood l q.2 (q.1,p)

theorem clampLog_graph {l : ℝ} (hl : 1<l) {n : ℕ} (x : Fin n→ℝ) {m s : ℝ} (hs : 0<s)
    (p : Fin n→ℝ) (hp : (m,p)∈heldScaleGraph x l s) :
    Real.log (graphLikelihood l s (m,p)) =
      ∑ i, clampLog (by linarith : 0<l) (x i) (m,s) := by
  unfold graphLikelihood
  rw [Real.log_prod (fun i _ ↦ (div_pos ((weight_pos (hp i).1).mpr (Or.inl (not_lt.mpr hl.le))) hs).ne')]
  apply Finset.sum_congr rfl
  intro i hi
  unfold clampLog
  rw [clampedDensity_graph (by linarith) hs (hp i).1 (hp i).2]


theorem clampLog_param_continuousOn {l : ℝ} (hl : 1<l) (x : ℝ)
    (K : Set (ℝ×ℝ)) (hK : ∀ q∈K,0<q.2) :
    ContinuousOn (fun q ↦ clampLog (by linarith : 0<l) x q) K := by
  let hL : 0<l := by linarith
  have hc : ContinuousOn (fun q : ℝ×ℝ ↦ (x-q.1)/q.2) K :=
    (continuous_const.sub continuous_fst).continuousOn.div continuous_snd.continuousOn
      (fun q hq ↦ (hK q hq).ne')
  have h := (clampedCDF_continuous hL).comp_continuousOn hc
  have hw := (weight_continuousOn l).comp h (fun q _ ↦ clampedCDF_mem hL _)
  have hd := hw.div continuous_snd.continuousOn (fun q hq ↦ (hK q hq).ne')
  apply hd.log
  intro q hq
  exact (clampedDensity_pos hl (hK q hq) q.1 x).ne'

set_option maxHeartbeats 1000000 in
/-- Global consistency on the full held-shape positive-scale graph, including
all larger support competitors. This is not the interior full-line Wald
theorem: it uses the strict loss of probability outside the true interval. -/
theorem heldJump_consistent_ae {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P,Tendsto (fun n ↦ fit.estimate n ω) atTop (𝓝 (m,s)) := by
  let hL : 0<l := by linarith
  let := boundedQuantileLaw_probability m s hL
  obtain ⟨L,U,hL0,hLU,hw⟩ := weight_compact_bounds hl
  let d := s/2
  let D := (U/L)*s+s
  let M := |m|+s/l+D/l
  let K := Icc (-M) M ×ˢ Icc d D
  have hd : 0<d := by positivity
  have hD : s≤D := by dsimp [D]; exact le_add_of_nonneg_left (mul_nonneg (div_nonneg (hL0.le.trans hLU) hL0.le) hs.le)
  have hdD : d≤D := (by dsimp [d]; linarith : d≤s).trans hD
  have hM : 0≤M := by dsimp [M]; exact add_nonneg (add_nonneg (abs_nonneg _) (div_nonneg hs.le hL.le)) (div_nonneg (hs.le.trans hD) hL.le)
  have htK : (m,s)∈K := by
    refine ⟨⟨?_,?_⟩,by dsimp [d]; exact ⟨by linarith,hD⟩⟩
    · dsimp [M]; linarith [neg_abs_le m,div_nonneg hs.le hL.le,div_nonneg (hd.trans_le hdD).le hL.le]
    · dsimp [M]; linarith [le_abs_self m,div_nonneg hs.le hL.le,div_nonneg (hd.trans_le hdD).le hL.le]
  let H (q : ℝ×ℝ) := ∫ x,clampLog hL x q ∂boundedQuantileLaw m s l
  let E (n : ℕ) (ω : Ω) (q : ℝ×ℝ) := empiricalMean sample (fun x ↦ clampLog hL x q) n ω
  have hsupport : ∀ᵐ ω ∂P,∀ i,sample.obs i ω∈Ioo (leftEdge m s l) (rightEdge m s l) := by
    apply ae_all_iff.mpr
    intro i
    exact ((sample.law i).ae_iff (p:=fun x ↦ x∈Ioo (leftEdge m s l) (rightEdge m s l))
      measurableSet_Ioo.mem).mpr (bounded_support hs hL)
  have hfit : ∀ᵐ ω ∂P,∀ n≥2, let q := fit.estimate n ω
      0<q.2 ∧ ∃ p : Fin n→ℝ, (q.1,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l q.2 ∧
        ∀ v t,0<t → ∀ u : Fin n→ℝ,(v,u)∈heldScaleGraph (fun i ↦ sample.obs i ω) l t →
          graphLikelihood l t (v,u)≤graphLikelihood l q.2 (q.1,p) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 2≤n
    · filter_upwards [hm n hn] with ω h
      exact fun _ ↦ h
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  filter_upwards [hfit,hsupport,bounded_extremes_ae hs hL sample,clampLog_uniform hl hd hdD hM sample]
    with ω hfit hsup hlim hu
  have hspan : ∀ᶠ n in atTop, s/l<sampleMax sample n ω-sampleMin sample n ω := by
    have hh := hlim.2.sub hlim.1
    have he : rightEdge m s l-leftEdge m s l=2*(s/l) := by unfold leftEdge rightEdge; ring
    rw [he] at hh
    exact hh.eventually (Ioi_mem_nhds (by linarith [div_pos hs hL] : s/l<2*(s/l)))
  have hfitfacts : ∀ᶠ n in atTop,
      fit.estimate n ω∈K ∧
      leftEdge (fit.estimate n ω).1 (fit.estimate n ω).2 l≤sampleMin sample n ω ∧
      sampleMax sample n ω≤rightEdge (fit.estimate n ω).1 (fit.estimate n ω).2 l ∧
      E n ω (m,s)≤E n ω (fit.estimate n ω) := by
    filter_upwards [hspan,eventually_ge_atTop (2:ℕ)] with n hsp hn
    let q := fit.estimate n ω
    let x : Fin n→ℝ := fun i ↦ sample.obs i ω
    have hn' : 0<n := by omega
    obtain ⟨hq,p,hp,hmax⟩ := hfit n hn
    change 0<q.2 at hq
    have htruth : ∃ v,(m,v)∈heldScaleGraph x l s := by
      apply ExistsUnique.exists ((held_positive_shape_scale_location_graph x hL hs m).mpr ?_)
      intro i
      apply abs_le.mpr
      have h := hsup i
      change m-s/l<x i ∧ x i<m+s/l at h
      constructor <;> linarith [h.1,h.2]
    obtain ⟨v,hv⟩ := htruth
    have hprod := hmax m s hs v hv
    have htr : (L/s)^n≤graphLikelihood l s (m,v) := by
      unfold graphLikelihood
      rw [← show (∏ _ : Fin n,L/s)=(L/s)^n by simp [div_pow]]
      exact Finset.prod_le_prod₀ (fun i _ ↦ div_nonneg hL0.le hs.le)
        (fun i _ ↦ div_le_div_of_nonneg_right (hw _ (hv i).1).1 hs.le)
    have hu' : graphLikelihood l q.2 (q.1,p)≤(U/q.2)^n := by
      unfold graphLikelihood
      rw [← show (∏ _ : Fin n,U/q.2)=(U/q.2)^n by simp [div_pow]]
      exact Finset.prod_le_prod₀ (fun i _ ↦ (div_pos ((weight_pos (hp i).1).mpr (Or.inl (not_lt.mpr hl.le))) hq).le)
        (fun i _ ↦ div_le_div_of_nonneg_right (hw _ (hp i).1).2 hq.le)
    have hscale : q.2≤D := by
      have h := (htr.trans hprod).trans hu'
      have hh : L/s≤U/q.2 := le_of_not_gt fun he ↦ (pow_lt_pow_left₀ he
        (div_nonneg (hL0.le.trans hLU) hq.le) hn'.ne').not_ge h
      have h' := (div_le_div_iff₀ hs hq).mp hh
      have h'' : q.2≤U*s/L := (le_div_iff₀ hL0).mpr (by nlinarith only [h'])
      dsimp [D]
      rw [div_mul_eq_mul_div]
      linarith only [h'',hs]
    have hbounds := graph_bounds hL hq x hp
    have heL : leftEdge q.1 q.2 l≤sampleMin sample n ω := by
      rw [sampleMin_eq_fin sample hn']
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn' x).2
      rw [← hi]
      exact (hbounds i).1
    have heR : sampleMax sample n ω≤rightEdge q.1 q.2 l := by
      rw [sampleMax_eq_fin sample hn']
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.max_spec hn' x).2
      rw [← hi]
      exact (hbounds i).2
    have hdq : d≤q.2 := by
      have h : s/l<2*(q.2/l) := by simp only [leftEdge,rightEdge] at heL heR; linarith only [heL,heR,hsp]
      have h' := mul_lt_mul_of_pos_right h hL
      field_simp [hL.ne'] at h'
      dsimp [d]
      linarith only [h']
    have hmBound : q.1∈Icc (-M) M := by
      have h := hbounds ⟨0,hn'⟩
      have h0 := hsup 0
      change q.1-q.2/l≤sample.obs 0 ω ∧ sample.obs 0 ω≤q.1+q.2/l at h
      change m-s/l<sample.obs 0 ω ∧ sample.obs 0 ω<m+s/l at h0
      have hsc := div_le_div_of_nonneg_right hscale hL.le
      dsimp [M]
      constructor <;> linarith only [h.1,h.2,h0.1,h0.2,hsc,le_abs_self m,neg_abs_le m]
    have hpos : 0<graphLikelihood l s (m,v) := by
      unfold graphLikelihood
      exact Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hv i).1).mpr (Or.inl (not_lt.mpr hl.le))) hs
    have hlog := Real.log_le_log hpos hprod
    rw [clampLog_graph hl x hs v hv,clampLog_graph hl x hq p hp] at hlog
    refine ⟨⟨hmBound,⟨hdq,hscale⟩⟩,heL,heR,?_⟩
    unfold E empiricalMean
    rw [smul_eq_mul,smul_eq_mul,← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    exact mul_le_mul_of_nonneg_left hlog (inv_nonneg.mpr (Nat.cast_nonneg n))
  have hH : ContinuousOn H K := by
    have hU : TendstoUniformlyOn (fun n ↦ E n ω) H atTop K := by
      apply Metric.tendstoUniformlyOn_iff.mpr
      intro ε hε
      filter_upwards [hu ε hε] with n hn q hq
      simpa [Real.dist_eq,abs_sub_comm,H,E] using hn q hq
    apply hU.continuousOn
    apply Eventually.frequently
    apply Eventually.of_forall
    intro n
    unfold E empiricalMean
    simp only [smul_eq_mul]
    apply ContinuousOn.mul continuousOn_const
    apply continuousOn_finsetSum
    intro i hi
    exact clampLog_param_continuousOn hl (sample.obs i ω) K (fun q hq ↦ hd.trans_le hq.2.1)
  by_contra hn
  rw [Metric.tendsto_nhds] at hn
  push Not at hn
  obtain ⟨ε,hε,hfreq⟩ := hn
  let Bad := K∩{q:ℝ×ℝ | ε≤dist q (m,s)}
  have hBad : IsCompact Bad := (isCompact_Icc.prod isCompact_Icc).inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hfreq' : ∃ᶠ n in atTop,fit.estimate n ω∈Bad :=
    (hfreq.and_eventually hfitfacts).mono fun n h ↦ ⟨h.2.1,h.1⟩
  obtain ⟨q,hq,φ,hφ,hqLim⟩ := hBad.tendsto_subseq' hfreq'
  change Tendsto (fun n ↦ fit.estimate (φ n) ω) atTop (𝓝 q) at hqLim
  have hφ' := hφ.tendsto_atTop
  have hff := hφ'.eventually hfitfacts
  have hleft : leftEdge q.1 q.2 l≤leftEdge m s l := by
    apply le_of_tendsto_of_tendsto
      (show Tendsto (fun n ↦ leftEdge (fit.estimate (φ n) ω).1 (fit.estimate (φ n) ω).2 l) atTop
        (𝓝 (leftEdge q.1 q.2 l)) from by unfold leftEdge; exact (continuous_fst.continuousAt.tendsto.comp hqLim).sub ((continuous_snd.continuousAt.tendsto.comp hqLim).div_const l))
      (hlim.1.comp hφ')
    exact hff.mono fun n h ↦ h.2.1
  have hright : rightEdge m s l≤rightEdge q.1 q.2 l := by
    apply le_of_tendsto_of_tendsto (hlim.2.comp hφ')
      (show Tendsto (fun n ↦ rightEdge (fit.estimate (φ n) ω).1 (fit.estimate (φ n) ω).2 l) atTop
        (𝓝 (rightEdge q.1 q.2 l)) from by unfold rightEdge; exact (continuous_fst.continuousAt.tendsto.comp hqLim).add ((continuous_snd.continuousAt.tendsto.comp hqLim).div_const l))
    exact hff.mono fun n h ↦ h.2.2.1
  have hgap := heldShape_expected_gap hs (hd.trans_le hq.1.2.1) hl hleft hright
    (show q≠(m,s) from fun h ↦ by have hh : ε≤dist q (m,s) := hq.2; rw [h,dist_self] at hh; exact hε.not_ge hh)
  have hHlim : Tendsto (fun n ↦ H (fit.estimate (φ n) ω)) atTop (𝓝 (H q)) :=
    (hH q hq.1).tendsto.comp (tendsto_nhdsWithin_iff.mpr ⟨hqLim,hff.mono fun n h ↦ h.1⟩)
  let δ := (H (m,s)-H q)/4
  have hδ : 0<δ := by dsimp [δ]; linarith only [hgap]
  have hbad : ∀ᶠ n in atTop, H (fit.estimate (φ n) ω)<H q+δ :=
    hHlim.eventually (Iio_mem_nhds (by linarith only [hδ]))
  have hU := hφ'.eventually (hu δ hδ)
  obtain ⟨n,hn⟩ := (hff.and (hbad.and hU)).exists
  have hT := (abs_lt.mp (hn.2.2 _ htK)).1
  have hQ := (abs_lt.mp (hn.2.2 _ hn.1.1)).2
  have hc := hn.1.2.2.2
  dsimp [E,H] at hT hQ hgap hn
  dsimp [E] at hc
  dsimp [δ,H] at hT hQ hn
  linarith only [hT,hQ,hgap,hc,hn.2.1]

/-- The left-anchored scale score, multiplied by the physical scale.
For lambda>2 it extends continuously to both endpoints. -/
noncomputable def anchorG (l u : ℝ) : ℝ :=
  -1+(quantile l u+1/l)*(l-1)*(u^(l-2)-(1-u)^(l-2))*(weight l u)^2

theorem anchorG_continuousOn {l : ℝ} (hl : 2<l) : ContinuousOn (anchorG l) (Icc 0 1) := by
  have hl0 : 0<l := by linarith
  have hpow : Continuous (fun u : ℝ ↦ u^(l-2)) := Real.continuous_rpow_const (by linarith)
  have hB : Continuous (fun u : ℝ ↦ u^(l-2)-(1-u)^(l-2)) :=
    hpow.sub (hpow.comp (show Continuous (fun u : ℝ ↦ 1-u) by fun_prop))
  unfold anchorG
  exact continuousOn_const.add
    ((((quantile_continuous hl0).add_const (1/l)).continuousOn.mul continuousOn_const).mul
      hB.continuousOn |>.mul ((weight_continuousOn l).pow 2))

theorem anchorF_deriv {l u : ℝ} (hl : 1<l) (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (fun t ↦ (quantile l t+1/l)*weight l t) (-anchorG l u) u := by
  let D := u^(l-1)+(1-u)^(l-1)
  let B := u^(l-2)-(1-u)^(l-2)
  have hD : 0<D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
  have hq : HasDerivAt (quantile l) D u := by
    have h := UnivariateML.AE10TukeyLambda.quantile_deriv (l:=l) hu
    have he : UnivariateML.AE4TukeyLambda.quantileExtended l=quantile l := by
      funext t
      simp [UnivariateML.AE4TukeyLambda.quantileExtended,show l≠0 by linarith,quantile]
    rwa [he] at h
  have hder : HasDerivAt (fun t : ℝ ↦ t^(l-1)+(1-t)^(l-1)) ((l-1)*B) u := by
    have h1 := Real.hasDerivAt_rpow_const (x:=u) (p:=l-1) (Or.inl hu.1.ne')
    have h2 := (Real.hasDerivAt_rpow_const (x:=1-u) (p:=l-1)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    convert h1.add h2 using 1
    · rfl
    · dsimp [B]; rw [show l-1-1=l-2 by ring]; ring
  have hw : HasDerivAt (weight l) (-((l-1)*B)/D^2) u := by
    convert hder.inv hD.ne' using 1
    funext t
    simp [weight,not_lt.mpr hl.le,hl.ne',one_div]
  have H := (hq.add_const (1/l)).mul hw
  have hval : weight l u=D⁻¹ := by simp [weight,not_lt.mpr hl.le,hl.ne',D,one_div]
  convert H using 1
  unfold anchorG
  rw [hval,mul_inv_cancel₀ hD.ne']
  dsimp [B]
  field_simp [hD.ne']
  ring

theorem anchorG_mean {l : ℝ} (hl : 2<l) :
    ∫ u in (0:ℝ)..1,anchorG l u = -2/l := by
  have hl1 : 1<l := by linarith
  have hl0 : 0<l := by linarith
  let F := fun u ↦ (quantile l u+1/l)*weight l u
  have hF : ContinuousOn F (Icc 0 1) :=
    ((quantile_continuous hl0).add_const (1/l)).continuousOn.mul (weight_continuousOn l)
  have hG : IntervalIntegrable (fun u ↦ -anchorG l u) volume 0 1 := by
    apply ContinuousOn.intervalIntegrable
    rw [uIcc_of_le (by norm_num : (0:ℝ)≤1)]
    exact (anchorG_continuousOn hl).neg
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le (by norm_num : (0:ℝ)≤1)
    hF (fun u hu ↦ anchorF_deriv hl1 hu) hG
  rw [intervalIntegral.integral_neg] at h
  have h0 : F 0=0 := by
    unfold F
    rw [quantile_zero hl0]
    ring
  have h1 : F 1=2/l := by
    unfold F
    rw [quantile_one hl0]
    have hw : weight l 1=1 := by
      unfold weight
      simp [not_lt.mpr hl1.le,hl1.ne',Real.zero_rpow (show l-1≠0 by linarith)]
    rw [hw]
    ring
  rw [h0,h1,sub_zero] at h
  rw [show -2/l=-(2/l) by ring,← h,neg_neg]

noncomputable def leftAnchorScore {l : ℝ} (hl : 0<l) (x : ℝ) (q : ℝ×ℝ) :=
  anchorG l (clampedCDF hl ((x-q.1)/q.2))

theorem leftAnchorScore_continuousOn {l : ℝ} (hl : 2<l) :
    ContinuousOn (fun z : ℝ×(ℝ×ℝ) ↦ leftAnchorScore (by linarith : 0<l) z.1 z.2)
      {z | 0<z.2.2} := by
  let hL : 0<l := by linarith
  have h : ContinuousOn (fun z : ℝ×(ℝ×ℝ) ↦ clampedCDF hL ((z.1-z.2.1)/z.2.2))
      {z | 0<z.2.2} :=
    (clampedCDF_continuous hL).comp_continuousOn
      ((continuous_fst.sub continuous_snd.fst).continuousOn.div continuous_snd.snd.continuousOn
        (fun z hz ↦ (show 0<z.2.2 from hz).ne'))
  exact (anchorG_continuousOn hl).comp h (fun z _ ↦ clampedCDF_mem hL _)

theorem leftAnchorScore_truth_mean {m s l : ℝ} (hs : 0<s) (hl : 2<l) :
    (∫ x,leftAnchorScore (by linarith : 0<l) x (m,s) ∂boundedQuantileLaw m s l)=-2/l := by
  let hL : 0<l := by linarith
  let f := fun u : ℝ ↦ m+s*quantile l u
  have hf : Measurable f := (((quantile_continuous hL).const_mul s).const_add m).measurable
  have hscore : Measurable (fun x ↦ leftAnchorScore hL x (m,s)) := by
    apply Continuous.measurable
    have H := (clampedCDF_continuous hL).comp (show Continuous (fun x : ℝ ↦ (x-m)/s) by fun_prop)
    exact (anchorG_continuousOn hl).comp_continuous H (fun _ ↦ clampedCDF_mem hL _)
  rw [boundedQuantileLaw,integral_map hf.aemeasurable hscore.aestronglyMeasurable,
    Threshold.uniformLaw]
  simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
  have he : (fun x ↦ leftAnchorScore hL (f x) (m,s))=ᵐ[volume.restrict (Ioo (0:ℝ) 1)]
      anchorG l := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    unfold leftAnchorScore f
    rw [show (m+s*quantile l u-m)/s=quantile l u by field_simp; ring]
    rw [clampedCDF_graph hL (Ioo_subset_Icc_self hu) rfl]
  rw [integral_congr_ae he,← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le
    (by norm_num : (0:ℝ)≤1),anchorG_mean hl]

theorem clampedCDF_deriv {l z : ℝ} (hl : 1<l) (hz : z∈Ioo (-1/l) (1/l)) :
    HasDerivAt (clampedCDF (by linarith : 0<l)) (weight l (clampedCDF (by linarith : 0<l) z)) z := by
  let hL : 0<l := by linarith
  let u := clampedCDF hL z
  have hU : u∈Icc (0:ℝ) 1 := clampedCDF_mem hL z
  have he := clampedCDF_tight hL (Ioo_subset_Icc_self hz)
  have hu : u∈Ioo (0:ℝ) 1 := by
    constructor
    · apply lt_of_le_of_ne hU.1
      intro h
      change quantile l u=z at he
      rw [← h,quantile_zero hL] at he
      exact hz.1.ne he
    · apply lt_of_le_of_ne hU.2
      intro h
      change quantile l u=z at he
      rw [h,quantile_one hL] at he
      exact hz.2.ne he.symm
  let D := u^(l-1)+(1-u)^(l-1)
  have hD : 0<D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
  have hq : HasDerivAt (quantile l) D u := by
    have h := UnivariateML.AE10TukeyLambda.quantile_deriv (l:=l) hu
    have hh : UnivariateML.AE4TukeyLambda.quantileExtended l=quantile l := by
      funext t; simp [UnivariateML.AE4TukeyLambda.quantileExtended,hL.ne',quantile]
    rwa [hh] at h
  have hh := hq.of_local_left_inverse (clampedCDF_continuous hL).continuousAt hD.ne'
    (show ∀ᶠ y in 𝓝 z,quantile l (clampedCDF hL y)=y by
      filter_upwards [Ioo_mem_nhds hz.1 hz.2] with y hy
      exact clampedCDF_tight hL (Ioo_subset_Icc_self hy))
  have hw : weight l u=D⁻¹ := by simp [weight,not_lt.mpr hl.le,hl.ne',D,one_div]
  rw [hw]
  exact hh

theorem anchorLog_deriv_left {l a t x : ℝ} (hl : 2<l) (ht : 0<t)
    (hx : a≤x) (hR : x<a+2*t/l) :
    HasDerivAt (fun v ↦ clampLog (by linarith : 0<l) x (a+v/l,v))
      (leftAnchorScore (by linarith : 0<l) x (a+t/l,t)/t) t := by
  let hL : 0<l := by linarith
  have hl1 : 1<l := by linarith
  have hw0 : weight l 0=1 := by simp [weight,not_lt.mpr hl1.le,hl1.ne',Real.zero_rpow (show l-1≠0 by linarith)]
  have hG0 : anchorG l 0 = -1 := by unfold anchorG; rw [quantile_zero hL]; ring
  rcases hx.eq_or_lt with he|he
  · subst x
    have hCDF (v : ℝ) (hv : 0<v) : clampedCDF hL ((a-(a+v/l))/v)=0 := by
      rw [show (a-(a+v/l))/v= -1/l by field_simp; ring]
      exact clampedCDF_graph hL (by norm_num : (0:ℝ)∈Icc 0 1) (quantile_zero hL)
    have h : (fun v ↦ clampLog hL a (a+v/l,v)) =ᶠ[𝓝 t] fun v ↦ -Real.log v := by
      filter_upwards [Ioi_mem_nhds ht] with v hv
      unfold clampLog clampedDensity
      dsimp only
      rw [hCDF v hv,hw0,one_div,Real.log_inv]
    have hd := (Real.hasDerivAt_log ht.ne').neg
    have hd' := hd.congr_of_eventuallyEq h
    unfold leftAnchorScore
    dsimp only
    rw [hCDF t ht,hG0,neg_div,one_div]
    exact hd'
  let z := (x-a)/t-1/l
  have hz : z∈Ioo (-1/l) (1/l) := by
    constructor
    · change -1/l<(x-a)/t-1/l
      have hh : 0<(x-a)/t := div_pos (sub_pos.mpr he) ht
      simpa only [zero_sub,neg_div] using sub_lt_sub_right hh (1/l)
    · change (x-a)/t-1/l<1/l
      have h : (x-a)/t<2/l := (div_lt_iff₀ ht).mpr (by
        rw [show 2/l*t=2*t/l by ring]; linarith only [hR])
      rw [show 2/l=2*(1/l) by ring] at h
      linarith only [h]
  let u := clampedCDF hL z
  have hU : u∈Icc (0:ℝ) 1 := clampedCDF_mem hL z
  have hqu : quantile l u=z := clampedCDF_tight hL (Ioo_subset_Icc_self hz)
  have hu : u∈Ioo (0:ℝ) 1 := by
    constructor
    · apply lt_of_le_of_ne hU.1
      intro h
      rw [← h,quantile_zero hL] at hqu
      exact hz.1.ne hqu
    · apply lt_of_le_of_ne hU.2
      intro h
      rw [h,quantile_one hL] at hqu
      exact hz.2.ne hqu.symm
  let D := u^(l-1)+(1-u)^(l-1)
  let B := u^(l-2)-(1-u)^(l-2)
  have hD : 0<D := add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
  have hw : weight l u=D⁻¹ := by simp [weight,not_lt.mpr hl1.le,hl1.ne',D,one_div]
  have hZ : HasDerivAt (fun v : ℝ ↦ (x-a)/v-1/l) (-(x-a)/t^2) t := by
    convert (((hasDerivAt_inv ht.ne').const_mul (x-a)).sub_const (1/l)) using 1
    · funext v; simp [div_eq_mul_inv]
    · ring
  have hCDF : HasDerivAt (fun v ↦ clampedCDF hL ((x-a)/v-1/l))
      (weight l u*(-(x-a)/t^2)) t := by
    have H := (clampedCDF_deriv hl1 hz).comp t hZ
    convert H using 1
    rfl
  have hDder : HasDerivAt (fun u : ℝ ↦ u^(l-1)+(1-u)^(l-1)) ((l-1)*B) u := by
    have h1 := Real.hasDerivAt_rpow_const (x:=u) (p:=l-1) (Or.inl hu.1.ne')
    have h2 := (Real.hasDerivAt_rpow_const (x:=1-u) (p:=l-1)
      (Or.inl (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
    convert h1.add h2 using 1
    · rfl
    · dsimp [B]; rw [show l-1-1=l-2 by ring]; ring
  have hW : HasDerivAt (weight l) (-((l-1)*B)/D^2) u := by
    convert hDder.inv hD.ne' using 1
    funext v; simp [weight,not_lt.mpr hl1.le,hl1.ne',one_div]
  have hWc : HasDerivAt (fun v ↦ weight l (clampedCDF hL ((x-a)/v-1/l)))
      ((-((l-1)*B)/D^2)*(weight l u*(-(x-a)/t^2))) t := by
    have H := hW.comp t hCDF
    convert H using 1
    rfl
  have hlog := ((hWc.log (by change weight l u≠0; rw [hw]; positivity)).sub (Real.hasDerivAt_log ht.ne'))
  have heq : (fun v ↦ clampLog hL x (a+v/l,v)) =ᶠ[𝓝 t]
      fun v ↦ Real.log (weight l (clampedCDF hL ((x-a)/v-1/l)))-Real.log v := by
    filter_upwards [Ioi_mem_nhds ht] with v hv
    unfold clampLog clampedDensity
    dsimp only
    rw [show (x-(a+v/l))/v=(x-a)/v-1/l by field_simp [hv.ne']; ring,
      Real.log_div ((weight_pos (clampedCDF_mem hL _)).mpr (Or.inl (not_lt.mpr hl1.le))).ne' hv.ne']
  have H := hlog.congr_of_eventuallyEq heq
  convert H using 1
  unfold leftAnchorScore anchorG
  dsimp only
  rw [show (x-(a+t/l))/t=z by dsimp [z]; field_simp [ht.ne']; ring]
  change (-1+(quantile l u+1/l)*(l-1)*B*(weight l u)^2)/t=
    ((-((l-1)*B)/D^2)*(weight l u*(-(x-a)/t^2)))/weight l u-t⁻¹
  rw [hqu,hw]
  dsimp [z]
  field_simp [hD.ne',ht.ne',hL.ne']
  ring

/-- The anchored score has a strictly negative empirical mean uniformly
in a fixed neighborhood of the true held-shape parameter. -/
theorem leftAnchorScore_near_negative_ae {m s l : ℝ} (hs : 0<s) (hl : 2<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    ∃ δ>0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : ℝ×ℝ, dist q (m,s)<δ →
      empiricalMean sample (fun x ↦ leftAnchorScore (by linarith : 0<l) x q) n ω<0 := by
  let hL : 0<l := by linarith
  let := boundedQuantileLaw_probability m s hL
  let K : Set (ℝ×(ℝ×ℝ)) := Icc (leftEdge m s l) (rightEdge m s l) ×ˢ
    (Icc (m-1) (m+1) ×ˢ Icc (s/2) (2*s))
  let F : ℝ×(ℝ×ℝ)→ℝ := fun z ↦ leftAnchorScore hL z.1 z.2
  have hc : ContinuousOn F K := (leftAnchorScore_continuousOn hl).mono
    (fun z hz ↦ (half_pos hs).trans_le hz.2.2.1)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  obtain ⟨d,hd,hud⟩ := Metric.uniformContinuousOn_iff.mp
    (hK.uniformContinuousOn_of_continuous hc) (1/l) (one_div_pos.mpr hL)
  let δ := min d (min 1 (s/2))
  have hδ : 0<δ := lt_min hd (lt_min zero_lt_one (half_pos hs))
  refine ⟨δ,hδ,?_⟩
  let f : ℝ→ℝ := fun x ↦ leftAnchorScore hL x (m,s)
  have hf : Continuous f := (anchorG_continuousOn hl).comp_continuous
    ((clampedCDF_continuous hL).comp (by fun_prop)) (fun x ↦ clampedCDF_mem hL _)
  obtain ⟨u,hu,hmax⟩ := isCompact_Icc.exists_isMaxOn
    (show (Icc (0:ℝ) 1).Nonempty from ⟨0,by norm_num⟩) (anchorG_continuousOn hl).abs
  have hi : Integrable f (boundedQuantileLaw m s l) := by
    apply (integrable_const |anchorG l u|).mono' hf.measurable.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs]
      exact hmax (clampedCDF_mem hL _)
  have hmean := sample.empiricalMean_tendsto_ae hf.measurable hi
  have hm : (∫ x,f x ∂boundedQuantileLaw m s l) = -2/l :=
    leftAnchorScore_truth_mean hs hl
  rw [hm] at hmean
  have hsupport : ∀ᵐ ω ∂P,∀ i,sample.obs i ω∈Ioo (leftEdge m s l) (rightEdge m s l) := by
    apply ae_all_iff.mpr
    intro i
    exact ((sample.law i).ae_iff (p:=fun x ↦ x∈Ioo (leftEdge m s l) (rightEdge m s l))
      measurableSet_Ioo.mem).mpr (bounded_support hs hL)
  filter_upwards [hmean,hsupport] with ω hmean hsup
  have hev := hmean.eventually (Iio_mem_nhds (show -2/l < -1/l by
    rw [show -2/l = -(2*(1/l)) by ring,show -1/l = -(1/l) by ring]; linarith [one_div_pos.mpr hL]))
  filter_upwards [hev,eventually_ge_atTop (1:ℕ)] with n hn hn1 q hq
  rw [Prod.dist_eq] at hq
  have hq1 : |q.1-m|<1 := (lt_of_le_of_lt (le_max_left _ _) hq).trans_le
    ((min_le_right _ _).trans (min_le_left _ _))
  have hq2 : |q.2-s|<s/2 := (lt_of_le_of_lt (le_max_right _ _) hq).trans_le
    ((min_le_right _ _).trans (min_le_right _ _))
  have hqK : q∈Icc (m-1) (m+1) ×ˢ Icc (s/2) (2*s) := by
    obtain ⟨h1,h2⟩ := abs_lt.mp hq1
    obtain ⟨h3,h4⟩ := abs_lt.mp hq2
    exact ⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩⟩
  have htK : (m,s)∈Icc (m-1) (m+1) ×ˢ Icc (s/2) (2*s) :=
    ⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩⟩
  have hpoint (i : ℕ) : F (sample.obs i ω,q) ≤ f (sample.obs i ω)+1/l := by
    have hx := Ioo_subset_Icc_self (hsup i)
    have h := hud _ (show (sample.obs i ω,q)∈K from ⟨hx,hqK⟩)
      _ (show (sample.obs i ω,(m,s))∈K from ⟨hx,htK⟩)
      (by rw [Prod.dist_eq,dist_self,max_eq_right dist_nonneg]; exact (by
        rw [Prod.dist_eq]; exact hq.trans_le (min_le_left _ _)) )
    rw [Real.dist_eq] at h
    change |F (sample.obs i ω,q)-f (sample.obs i ω)|<1/l at h
    linarith [(abs_lt.mp h).2]
  have hsum := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hpoint i)
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hsum
  have hn0 : 0<(n:ℝ) := by exact_mod_cast (show 0<n by omega)
  change empiricalMean sample f n ω < -1/l at hn
  unfold empiricalMean at hn ⊢
  simp only [smul_eq_mul] at hn ⊢
  have hh := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr hn0.le)
  rw [mul_add,← mul_assoc,inv_mul_cancel₀ hn0.ne',one_mul] at hh
  change (n:ℝ)⁻¹ * (∑ i∈Finset.range n,F (sample.obs i ω,q))<0
  calc
    _ ≤ (n:ℝ)⁻¹ * (∑ i∈Finset.range n,f (sample.obs i ω)) + 1/l := hh
    _ < 0 := by rw [show -1/l = -(1/l) by ring] at hn; linarith only [hn]

theorem boundedQuantileLaw_reflect {m s l : ℝ} (hl : 0<l) :
    (boundedQuantileLaw m s l).map (fun x : ℝ ↦ -x) = boundedQuantileLaw (-m) s l := by
  let r : ℝ→ℝ := fun x ↦ 1-x
  have hr : Measurable r := by fun_prop
  have hmp : MeasurePreserving r (volume : Measure ℝ) volume :=
    volume.measurePreserving_sub_left 1
  have hI : r ⁻¹' Ioo (0:ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0<1-x ∧ 1-x<1) ↔ (0<x ∧ x<1)
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  have hu : (Threshold.uniformLaw 0 1).map r = Threshold.uniformLaw 0 1 := by
    unfold Threshold.uniformLaw
    simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
    ext A hA
    rw [Measure.map_apply hr hA,Measure.restrict_apply (hr hA),Measure.restrict_apply hA]
    rw [← hI,← preimage_inter,← Measure.map_apply hr (hA.inter measurableSet_Ioo),hmp.map_eq,hI]
  let f : ℝ→ℝ := fun u ↦ m+s*quantile l u
  let g : ℝ→ℝ := fun u ↦ -m+s*quantile l u
  have hf : Measurable f := (continuous_const.add ((quantile_continuous hl).const_mul s)).measurable
  have hg : Measurable g := ((continuous_const.add ((quantile_continuous hl).const_mul s))).measurable
  change ((Threshold.uniformLaw 0 1).map f).map (fun x : ℝ ↦ -x) = (Threshold.uniformLaw 0 1).map g
  rw [Measure.map_map measurable_neg hf,← hu,Measure.map_map hg hr]
  congr 1
  funext u
  change -(m+s*quantile l u) = -m+s*quantile l (1-u)
  rw [reflect_quantile']
  ring

/-- A deterministic strict likelihood comparison from the negative anchored score
throughout a segment of feasible widths. -/
theorem anchorLog_sum_strict {l a u v : ℝ} (hl : 2<l) (hu : 0<u) (huv : u<v)
    {n : ℕ} (x : Fin n→ℝ)
    (hx : ∀ i,a≤x i ∧ x i≤a+2*u/l)
    (hneg : ∀ t∈Ioo u v, ∑ i,leftAnchorScore (by linarith : 0<l) (x i) (a+t/l,t)<0) :
    (∑ i,clampLog (by linarith : 0<l) (x i) (a+v/l,v)) <
      ∑ i,clampLog (by linarith : 0<l) (x i) (a+u/l,u) := by
  let hL : 0<l := by linarith
  let F (t : ℝ) := ∑ i,clampLog hL (x i) (a+t/l,t)
  have ha : StrictAntiOn F (Icc u v) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc ..)
    · apply continuousOn_finsetSum
      intro i _
      exact (clampLog_param_continuousOn (by linarith : 1<l) (x i) {q | 0<q.2}
        (fun q h ↦ h)).comp (by fun_prop) (fun t ht ↦ hu.trans_le ht.1)
    · intro t ht
      rw [interior_Icc] at ht
      have ht0 := hu.trans ht.1
      have hd (i : Fin n) : HasDerivAt (fun w ↦ clampLog hL (x i) (a+w/l,w))
          (leftAnchorScore hL (x i) (a+t/l,t)/t) t :=
        anchorLog_deriv_left hl ht0 (hx i).1
          ((hx i).2.trans_lt (by
            have hh := div_lt_div_of_pos_right (mul_lt_mul_of_pos_left ht.1 (by norm_num : (0:ℝ)<2)) hL
            linarith only [hh]))
      have h := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i)
      change deriv F t < 0
      rw [h.deriv,← Finset.sum_div]
      exact div_neg_of_neg_of_pos (hneg t ht) ht0
  exact ha ⟨le_rfl,huv.le⟩ ⟨huv.le,le_rfl⟩ huv


theorem heldJump_rightContact_ae {m s l : ℝ} (hs : 0<s) (hl : 2<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      rightEdge (fit.estimate n ω).1 (fit.estimate n ω).2 l=sampleMax sample n ω := by
  let hL : 0<l := by linarith
  obtain ⟨δ,hδ,hneg⟩ := leftAnchorScore_near_negative_ae hs hl sample
  have hfit : ∀ᵐ ω ∂P,∀ n≥2, let q := fit.estimate n ω
      0<q.2 ∧ ∃ p : Fin n→ℝ, (q.1,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l q.2 ∧
        ∀ v t,0<t → ∀ u : Fin n→ℝ,(v,u)∈heldScaleGraph (fun i ↦ sample.obs i ω) l t →
          graphLikelihood l t (v,u)≤graphLikelihood l q.2 (q.1,p) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 2≤n
    · filter_upwards [hm n hn] with ω h
      exact fun _ ↦ h
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  filter_upwards [hfit,hneg,heldJump_consistent_ae hs (by linarith) sample fit hm,
    bounded_extremes_ae hs hL sample] with ω hfit hneg hlim hext
  let q (n : ℕ) := fit.estimate n ω
  let a (n : ℕ) := leftEdge (q n).1 (q n).2 l
  let b (n : ℕ) := sampleMax sample n ω
  let k (n : ℕ) := intervalParam l (a n) (b n)
  have ha : Tendsto a atTop (𝓝 (leftEdge m s l)) :=
    (continuous_fst.continuousAt.tendsto.comp hlim).sub
      ((continuous_snd.continuousAt.tendsto.comp hlim).div_const l)
  have hb : Tendsto b atTop (𝓝 (rightEdge m s l)) := hext.2
  have hk : Tendsto k atTop (𝓝 (m,s)) := by
    have h := (show Continuous (fun z : ℝ×ℝ ↦ intervalParam l z.1 z.2) by
      unfold intervalParam; fun_prop).continuousAt.tendsto.comp (ha.prodMk_nhds hb)
    have he : intervalParam l (leftEdge m s l) (rightEdge m s l)=(m,s) := by
      apply Prod.ext <;> simp [intervalParam,leftEdge,rightEdge] <;> field_simp <;> ring
    rwa [he] at h
  have hspan : ∀ᶠ n in atTop,a n<b n := ((hb.sub ha).eventually
    (Ioi_mem_nhds (show 0<rightEdge m s l-leftEdge m s l by
      unfold leftEdge rightEdge; linarith [div_pos hs hL]))).mono fun n h ↦ sub_pos.mp h
  have hnear := hlim.eventually (Metric.ball_mem_nhds (m,s) hδ)
  have hknear := hk.eventually (Metric.ball_mem_nhds (m,s) hδ)
  filter_upwards [hneg,hspan,hnear,hknear,eventually_ge_atTop (2:ℕ)] with n hneg hab hqnear hknear hn
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  have hn' : 0<n := by omega
  obtain ⟨hqs,p,hp,hmax⟩ := hfit n hn
  change 0<(q n).2 at hqs
  have hbounds := graph_bounds hL hqs x hp
  have hbnds : ∀ i,a n≤x i ∧ x i≤b n := by
    intro i
    refine ⟨(hbounds i).1,?_⟩
    unfold b
    rw [sampleMax_eq_fin sample hn']
    exact (UnivariateML.Endpoint.max_spec hn' x).1 i
  have hbr : b n≤rightEdge (q n).1 (q n).2 l := by
    unfold b
    rw [sampleMax_eq_fin sample hn']
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.max_spec hn' x).2
    rw [← hi]
    exact (hbounds i).2
  apply le_antisymm _ hbr
  by_contra! hbad
  change b n<rightEdge (q n).1 (q n).2 l at hbad
  have hks : 0<(k n).2 := by unfold k intervalParam; dsimp; positivity
  have hkv : (k n).2<(q n).2 := by
    have h : b n-a n<2*((q n).2/l) := by
      dsimp [a,leftEdge,rightEdge] at *; linarith only [hbad]
    have hh := mul_lt_mul_of_pos_left h hL
    field_simp [hL.ne'] at hh
    change l*(b n-a n)/2<(q n).2
    linarith
  have hka : a n+(k n).2/l=(k n).1 := by
    unfold k intervalParam; dsimp; field_simp; ring
  have hqa : a n+(q n).2/l=(q n).1 := by unfold a leftEdge; ring
  have hxb : ∀ i,a n≤x i ∧ x i≤a n+2*(k n).2/l := by
    intro i
    have he : a n+2*(k n).2/l=b n := by unfold k intervalParam; dsimp; field_simp; ring
    rw [he]; exact hbnds i
  have hN (t : ℝ) (ht : t∈Ioo (k n).2 (q n).2) :
      ∑ i,leftAnchorScore hL (x i) (a n+t/l,t)<0 := by
    have ha1 : (k n).1≤a n+t/l := by rw [← hka]; exact add_le_add_right (div_le_div_of_nonneg_right ht.1.le hL.le) _
    have ha2 : a n+t/l≤(q n).1 := by rw [← hqa]; exact add_le_add_right (div_le_div_of_nonneg_right ht.2.le hL.le) _
    have hnear : dist (a n+t/l,t) (m,s)<δ := by
      change dist (q n) (m,s)<δ at hqnear
      change dist (k n) (m,s)<δ at hknear
      rw [Prod.dist_eq,max_lt_iff] at hqnear hknear
      rw [Prod.dist_eq,max_lt_iff]
      simp only [Real.dist_eq,Prod.fst,Prod.snd] at hqnear hknear ⊢
      obtain ⟨hk1,hk2⟩ := hknear
      obtain ⟨hq1,hq2⟩ := hqnear
      exact ⟨abs_lt.mpr ⟨by linarith only [(abs_lt.mp hk1).1,ha1],
        by linarith only [(abs_lt.mp hq1).2,ha2]⟩,
        abs_lt.mpr ⟨by linarith only [(abs_lt.mp hk2).1,ht.1],
        by linarith only [(abs_lt.mp hq2).2,ht.2]⟩⟩
    have h := hneg _ hnear
    unfold empiricalMean at h
    rw [smul_eq_mul,← Fin.sum_univ_eq_sum_range] at h
    exact (mul_neg_iff.mp h).resolve_right (fun h' ↦ (inv_pos.mpr (by exact_mod_cast hn')).not_gt h'.1) |>.2
  have hlt := anchorLog_sum_strict hl hks hkv x hxb hN
  rw [hka,hqa] at hlt
  obtain ⟨r,hr⟩ := interval_graph hL hab x hbnds
  have hle := hmax (k n).1 (k n).2 hks r hr
  have hpos : 0<graphLikelihood l (k n).2 ((k n).1,r) := by
    unfold graphLikelihood
    exact Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hr i).1).mpr (Or.inl (not_lt.mpr (show 1≤l by linarith)))) hks
  have hh := Real.log_le_log hpos hle
  rw [clampLog_graph (by linarith : 1<l) x hks r hr,
    clampLog_graph (by linarith : 1<l) x hqs p hp] at hh
  exact hlt.not_ge hh


theorem heldJump_leftContact_ae {m s l : ℝ} (hs : 0<s) (hl : 2<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      leftEdge (fit.estimate n ω).1 (fit.estimate n ω).2 l=sampleMin sample n ω := by
  let hL : 0<l := by linarith
  let R : IIDSample P (boundedQuantileLaw (-m) s l) :=
    { obs := fun i ω ↦ -sample.obs i ω
      independent := (reflectedSample sample).independent
      law := fun i ↦ by
        have h := (reflectedSample sample).law i
        change HasLaw (fun ω ↦ -sample.obs i ω) ((boundedQuantileLaw m s l).map (fun x : ℝ ↦ -x)) P at h
        rw [boundedQuantileLaw_reflect hL] at h
        exact h }
  let F : EstimatorSequence Ω (ℝ×ℝ) :=
    { estimate := fun n ω ↦ (-(fit.estimate n ω).1,(fit.estimate n ω).2)
      measurable_estimate := fun n ↦ ((fit.measurable_estimate n).fst.neg).prodMk ((fit.measurable_estimate n).snd) }
  have hR : HeldJumpFits R F := by
    intro n hn
    filter_upwards [hm n hn] with ω h
    obtain ⟨hs',p,hp,hmax⟩ := h
    let q := fit.estimate n ω
    have he (x : Fin n→ℝ) (z t : ℝ) (v : Fin n→ℝ)
        (hv : (z,v)∈heldScaleGraph x l t) :
        (-z,fun i ↦ 1-v i)∈heldScaleGraph (fun i ↦ -x i) l t := by
      intro i
      have h := hv i
      change v i∈Icc 0 1 ∧ z+t*quantile l (v i)=x i at h
      change 1-v i∈Icc 0 1 ∧ -z+t*quantile l (1-v i)= -x i
      refine ⟨⟨sub_nonneg.mpr h.1.2,by linarith [h.1.1]⟩,?_⟩
      rw [reflect_quantile']
      linarith only [h.2]
    refine ⟨hs',fun i ↦ 1-p i,he _ _ _ _ hp,?_⟩
    intro v t ht u hu
    have hU := he (fun i : Fin n ↦ R.obs i ω) v t u hu
    have hU' : (-v,fun i ↦ 1-u i)∈heldScaleGraph (fun i : Fin n ↦ sample.obs i ω) l t := by
      simpa [R] using hU
    have hh := hmax (-v) t ht _ hU'
    simpa only [F,graphLikelihood,reflect_weight'] using hh
  filter_upwards [heldJump_rightContact_ae hs hl R F hR] with ω h
  filter_upwards [h] with n hn
  have hmax : sampleMax R n ω = -sampleMin sample n ω := by
    unfold sampleMax sampleMin reflectedSample mapSample
    simp [R]
  rw [hmax] at hn
  change -(fit.estimate n ω).1+(fit.estimate n ω).2/l = -sampleMin sample n ω at hn
  unfold leftEdge
  linarith only [hn]

/-- Every exact held-shape graph maximizer eventually equals the two
sample contacts, for the smooth jump case lambda > 2. -/
theorem heldJump_exact_eventually {m s l : ℝ} (hs : 0<s) (hl : 2<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,fit.estimate n ω=ushapedFit sample n ω := by
  filter_upwards [heldJump_leftContact_ae hs hl sample fit hm,
    heldJump_rightContact_ae hs hl sample fit hm] with ω hL hR
  filter_upwards [hL,hR] with n hL hR
  unfold leftEdge rightEdge at *
  unfold ushapedFit intervalParam
  apply Prod.ext
  · dsimp; linarith only [hL,hR]
  · dsimp
    rw [← hL,← hR]
    field_simp
    ring


/-- The held non-alias bounded jump fit: both physical coordinates have
rate n and their joint law is the linear image of independent exponentials. -/
theorem heldJump_actual_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l) (hne : l≠2)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (fit : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldJumpFits sample fit) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((fit.estimate n ω).1-m),(n:ℝ)*(s-(fit.estimate n ω).2)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/s)).prod (expMeasure (1/s))).map
        (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop,fit.estimate n ω=ushapedFit sample n ω := by
    rcases lt_or_gt_of_ne hne with h|h
    · have h₀ : ∀ᵐ ω ∂P, ∀ n≥2,fit.estimate n ω=ushapedFit sample n ω := by
        apply ae_all_iff.mpr
        intro n
        by_cases hn : 2≤n
        · filter_upwards [hm n hn,ushaped_fit_ae hs hl h sample hn] with ω hf hu
          intro _
          obtain ⟨hf0,p,hp,hmax⟩ := hf
          obtain ⟨hu0,u,hu,hbest⟩ := hu
          have h1 := hmax _ _ hu0 u hu
          obtain ⟨h2,heq⟩ := hbest _ _ hf0 p hp
          exact heq (le_antisymm h2 h1)
        · exact ae_of_all _ fun ω h ↦ (hn h).elim
      filter_upwards [h₀] with ω h
      filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
      exact h n hn
    · exact heldJump_exact_eventually hs h sample fit hm
  have H := ushaped_mle_limit hs hl sample
  have ha (n : ℕ) : AEMeasurable (fun ω ↦
      ((n:ℝ)*((fit.estimate n ω).1-m),(n:ℝ)*(s-(fit.estimate n ω).2))) P :=
    (((fit.measurable_estimate n).fst.sub_const m).const_mul _).aemeasurable.prodMk
      (((fit.measurable_estimate n).snd.const_sub s).const_mul _).aemeasurable
  apply limit_of_sub_tendstoInMeasure H ha
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((ha n).sub (H.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [he] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp only [Pi.sub_apply,hn,sub_self]

end Asymptotics.TukeyLambdaRegular
end
