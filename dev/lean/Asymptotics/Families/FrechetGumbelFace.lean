module

public import Asymptotics.Families.GEVSeamReported
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon

set_option linter.style.header false
set_option maxHeartbeats 800000

/-! # Fréchet at the Gumbel face in completed GEV coordinates -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.FrechetGumbelFace

noncomputable section

open GEVRegular GEVRegular.Seam Face FaceHessianCommon
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "p" => (!₂[0,1,0] : V)

def coneDomain (C : Set V) : Set V := seamFitDomain ∩ {q | q-p∈C}
def half : Set V := {h | 0≤h 2}
def plane : Set V := {h | h 2=0}

theorem half_closed : IsClosed half := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)
theorem plane_closed : IsClosed plane := isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const
theorem half_convex : Convex ℝ half := coordinateDomain_convex 2
theorem plane_convex : Convex ℝ plane := coordinateNull_convex 2
theorem half_zero : (0:V)∈half := by change 0≤(0:V) 2; simp
theorem plane_zero : (0:V)∈plane := by change (0:V) 2=0; simp
theorem half_smul (c : ℝ) (hc : 0≤c) (h : V) (hh : h∈half) : c • h∈half := by
  change 0≤c*h 2
  exact mul_nonneg hc hh
theorem plane_smul (c : ℝ) (_hc : 0≤c) (h : V) (hh : h∈plane) : c • h∈plane := by
  change c*h 2=0
  rw [show h 2=0 from hh,mul_zero]

theorem fitDomain_eq : coneDomain half = {q : V | 0<q 1 ∧ 0≤q 2 ∧ q 2≤1} := by
  ext q
  change (0<q 1 ∧ -1≤q 2 ∧ q 2≤1) ∧ 0≤(q-p) 2 ↔ _
  simp only [PiLp.sub_apply]
  change (0<q 1 ∧ -1≤q 2 ∧ q 2≤1) ∧ 0≤q 2-0 ↔ _
  constructor
  · rintro ⟨⟨h1,_,h2⟩,h3⟩
    exact ⟨h1,by linarith,h2⟩
  · rintro ⟨h1,h2,h3⟩
    exact ⟨⟨h1,by linarith,h3⟩,by linarith⟩

theorem actual_frechet {q : V} (hq : q∈coneDomain half) (hpos : 0<q 2) (x : ℝ) :
    Frechet.logDensity x (Frechet.fromGEV (Frechet.physicalV q)) = seamVectorLog x q := by
  rw [fitDomain_eq] at hq
  have h : Frechet.physicalV q∈Frechet.gevDomain := ⟨hq.1,hpos,hq.2.2⟩
  rw [Frechet.extended_logDensity_eq_gev (Frechet.fromGEV_mem h),
    Frechet.toGEV_fromGEV h]
  rfl

/-- The standardized GEV chart is valid at every positive-scale Gumbel
truth. Shape is unchanged and the scale/location chart is a bijection. -/
theorem reported_actual_frechet (μ : ℝ) {σ : ℝ} (hs : 0<σ) {q : V}
    (hq : q∈coneDomain half) (ht : 0<q 2) (x : ℝ) :
    Frechet.logDensity (μ+σ*x) (Frechet.fromGEV (Frechet.physicalV (report μ σ q))) =
      seamVectorLog x q+((-Real.log σ:ℝ):EReal) := by
  have hshape : report μ σ q 2=q 2 := by rw [report_apply]; norm_num [scaleFactor,shiftFactor]
  have hrep : report μ σ q∈coneDomain half := by
    rw [fitDomain_eq] at hq ⊢
    have hscale : report μ σ q 1=σ*q 1 := by rw [report_apply]; norm_num [scaleFactor,shiftFactor]
    exact ⟨by rw [hscale]; exact mul_pos hs hq.1,by rw [hshape]; exact hq.2.1,by rw [hshape]; exact hq.2.2⟩
  rw [actual_frechet hrep (hshape ▸ ht)]
  exact log_report μ hs x hq.1

private theorem good_inter {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {C : Set V} (h0 : (0:V)∈C)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain C) m) :
    Consistent P m.estimate p := by
  let D := coneDomain C
  have hpD : p∈D := ⟨seam_truth_mem,by change p-p∈C; rwa [sub_self]⟩
  apply consistent_of_positive_excludes m (K:=D) (domain:=D) (truth:=p)
    (C:=extendedMeanGap s (fun x ↦ -x-Real.exp (-x)) seamVectorLog) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,hE⟩ := seam_full_domain_excludes s hε
    exact ⟨δ,hδ,G,hG,fun n w hw q hq ↦ hE n w hw q ⟨hq.1.1,hq.2⟩⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hfit
    apply hw
    refine ⟨hfit.1,?_⟩
    apply extendedMeanGap_le_of_competitive s hn (by norm_num : (0:ℝ)≤0)
    have hcomp := hfit.2 hpD
    have he : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) p)=
        ((∑ i∈Finset.range n,(-s.obs i w-Real.exp (-s.obs i w))):ℝ) := by
      rw [Frechet.coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      exact seam_truth_logE _
    rw [← he]
    simpa using hcomp

def I : Information (op seamInformation) := matrixInformation seam_information_posDef

def b (C : Set V) (hC : IsClosed C) (h0 : (0:V)∈C)
    (s : IIDSample P Frechet.standardLaw) (n : ℕ) (ω : Ω) : V :=
  argmax hC h0 I (normalizedScore s seamScore n ω)

theorem b_limit {C : Set V} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0:V)∈C)
    (s : IIDSample P Frechet.standardLaw) :
    TendstoInDistribution (b C hC h0 s) atTop
      (argmax hC h0 I ∘ (op seamInformation : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 seamInformation⁻¹) :=
  (score_clt (g:=fun x (_:V) ↦ seamScore x) («p»:=p) seam_scoreMoments s).continuous_comp
    (argmax_lipschitz hC hc h0 I).continuous

def contrastUpper (s : IIDSample P Frechet.standardLaw) (n : ℕ) (w : Ω) (q : V) : ℝ :=
    sampleLogLikelihood s VUpper n w p - sampleLogLikelihood s VUpper n w q

/-- Constrained moving-support comparison with the feasible cone oracle.
The lower bound is global over C, and the oracle lies in the real support
with probability tending to one. -/
theorem comparison_events {C : Set V} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0:V)∈C)
    (hsmul : ∀ c : ℝ, 0≤c → ∀ h∈C, c • h∈C)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate p)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain C) m) :
    ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n →
        let a := rootNError m.estimate p n w
        let u := normalizedScore s seamScore n w
        let bb := b C hC h0 s n w
        let θb := p+(Real.sqrt (n:ℝ))⁻¹ • bb
        I.curvature/2*‖a-bb‖^2 ≤ criterion (op seamInformation) u a-criterion (op seamInformation) u bb ∧
        |contrastUpper s n w (m.estimate n w)-criterion (op seamInformation) u a|≤ε*‖a‖^2 ∧
        |contrastUpper s n w θb-criterion (op seamInformation) u bb|≤ε*‖bb‖^2 ∧
        contrastUpper s n w (m.estimate n w)≤contrastUpper s n w θb := by
  intro ε hε
  let window := Frechet.window
  obtain ⟨r,hr,hrsub,hscale,G,hG,hcurv⟩ := seam_curvature_lln s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) p<r}
  let J (n : ℕ) : Set Ω := {w | ‖b C hC h0 s n w‖<Real.sqrt (n:ℝ)*window n}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈coneDomain C ∧
    IsMaxOn (fun q ↦ ∑ i∈Finset.range n,seamVectorLog (s.obs i w) q) (coneDomain C) (m.estimate n w)}
  let L (n : ℕ) : Set Ω := {w | ¬∃ i : Fin n, tailWindow n≤|s.obs i w|}
  let W (n : ℕ) : Set Ω := {w | window n≤r ∧ 2*window n*(tailWindow n+1)≤1/2}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit (b_limit hC hc h0 s)) Frechet.rootN_window_tendsto
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_not] using tailWindow_failure s
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [Frechet.window_tendsto_zero.eventually (eventually_lt_nhds hr),
      window_tail_tendsto.eventually (eventually_lt_nhds (by norm_num : (0:ℝ)<1/4))] with n hn hn'
    have hw : W n=univ := by
      ext w
      simp only [W,mem_setOf_eq,mem_univ,iff_true]
      exact ⟨hn.le,by dsimp [window]; linarith⟩
    simp [hw]
  refine ⟨fun n ↦ ((((G n∩H n)∩J n)∩K n)∩L n)∩W n,
    good_inter (good_inter (good_inter (good_inter (good_inter hG hH) hJ) hK) hL) hW,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwK⟩,hwL⟩,hwW⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  dsimp only
  let bb := b C hC h0 s n w
  let θb := p+(Real.sqrt (n:ℝ))⁻¹ • bb
  let a := rootNError m.estimate p n w
  let u := normalizedScore s seamScore n w
  have hnear : dist θb p<window n := by
    rw [dist_eq_norm,show θb-p=(Real.sqrt (n:ℝ))⁻¹ • bb by simp [θb],
      norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_lt_iff₀ hs).mpr (by rw [mul_comm]; exact hwJ)
  have hθb : θb∈Metric.closedBall p r := hnear.le.trans hwW.1
  have hθa : m.estimate n w∈Metric.closedBall p r := (show dist (m.estimate n w) p<r from hwH).le
  have hbscale : Real.sqrt (n:ℝ) • (θb-p)=bb := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hb := argmax_spec hC h0 I u
  have ha : a∈C := hsmul _ hs.le _ hwK.1.2
  have hbD : θb∈coneDomain C := by
    refine ⟨box_mem_domain (hscale _ hθb),?_⟩
    change θb-p∈C
    rw [show θb-p=(Real.sqrt (n:ℝ))⁻¹ • bb by simp [θb]]
    exact hsmul _ (inv_nonneg.mpr hs.le) _ hb.1
  have haexp := vector_relative_expansion s hr hε.le hrsub hn w hcurv' _ hθa
  have hbexp := vector_relative_expansion s hr hε.le hrsub hn w hcurv' _ hθb
  dsimp only at haexp hbexp
  rw [hbscale] at hbexp
  refine ⟨growth hc I hb.1 ha hb.2,haexp,hbexp,?_⟩
  have hba := hwK.2 hbD
  change (∑ i∈Finset.range n,seamVectorLog (s.obs i w) θb) ≤ (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (m.estimate n w)) at hba
  have hB : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) θb) =
      ((sampleLogLikelihood s VUpper n w θb : ℝ):EReal) := by
    unfold sampleLogLikelihood
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    apply upper_eq_when_clear (r:=window n) (B:=tailWindow n) (hscale _ hθb)
      (by exact (Real.rpow_pos_of_pos (by positivity) _).le)
    · rw [← dist_eq_norm]; exact hnear.le
    · exact (lt_of_not_ge (fun h ↦ hwL ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le
    · exact hwW.2
  have hA : (∑ i∈Finset.range n,seamVectorLog (s.obs i w) (m.estimate n w)) ≤
      ((sampleLogLikelihood s VUpper n w (m.estimate n w) : ℝ):EReal) := by
    unfold sampleLogLikelihood
    rw [Frechet.coe_sum_ereal]
    exact Finset.sum_le_sum fun i hi ↦ upper_majorizes (hscale _ hθa) _
  have hh := hba.trans hA
  rw [hB] at hh
  unfold contrastUpper
  exact sub_le_sub_left (EReal.coe_le_coe_iff.mp hh) _

theorem mle_limit_cone {C : Set V} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0:V)∈C)
    (hsmul : ∀ c : ℝ, 0≤c → ∀ h∈C, c • h∈C)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain C) m) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (argmax hC h0 I ∘ (op seamInformation : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 seamInformation⁻¹) := by
  have hcons := consistent h0 s m hm
  have h := MovingSupport.limit_of_local_comparison_slack
    (a:=rootNError m.estimate p) (b:=b C hC h0 s)
    (fun n ↦ (((m.measurable_estimate n).sub_const p).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) (b_limit hC hc h0 s) I.positive
    (qa:=fun n w ↦ criterion (op seamInformation) (normalizedScore s seamScore n w) (rootNError m.estimate p n w))
    (qb:=fun n w ↦ criterion (op seamInformation) (normalizedScore s seamScore n w) (b C hC h0 s n w))
    (Aa:=fun n w ↦ contrastUpper s n w (m.estimate n w))
    (Ab:=fun n w ↦ contrastUpper s n w (p+(Real.sqrt (n:ℝ))⁻¹ • b C hC h0 s n w)) (by
      intro ε hε
      obtain ⟨G,hG,h⟩ := comparison_events hC hc h0 hsmul s m hcons hm ε hε
      refine ⟨G,hG,?_⟩
      intro n w hw
      obtain ⟨h1,h2,h3,h4⟩ := h n w hw
      exact ⟨h1,h2.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le),h3.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le),
        h4.trans (by linarith)⟩)
  exact ⟨hcons,h.2⟩

/-- The actual real log density on the support; the real logarithm assigns
an arbitrary finite value outside it, never used on the clearance events. -/
def realLog (x : ℝ) (q : V) : ℝ :=
  Real.log (Endpoint.GEV.density (-x) (Frechet.physicalV q))

theorem realLog_measurable : Measurable (fun xq : ℝ × V ↦ realLog xq.1 xq.2) := by
  unfold realLog Endpoint.GEV.density Frechet.physicalV
  apply Measurable.log
  dsimp only
  apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
  · fun_prop
  · apply Measurable.ite (measurableSet_lt measurable_const (by fun_prop))
    · fun_prop
    · apply Measurable.ite ((measurableSet_eq_fun (by fun_prop) measurable_const).inter
        (measurableSet_eq_fun (by fun_prop) measurable_const))
      · fun_prop
      · exact measurable_const

theorem sample_measurable (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s realLog n w (m.estimate n w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    realLog_measurable.comp_aemeasurable ((s.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)

theorem support_clearance (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hroot : BoundedInProbability P (rootNError m.estimate p)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        sampleLogLikelihood s realLog n w (m.estimate n w) = sampleLogLikelihood s VUpper n w (m.estimate n w) ∧
        sampleLogLikelihood s realLog n w p = sampleLogLikelihood s VUpper n w p := by
  obtain ⟨r,hr,_,hbox,_⟩ := VH_local_envelope
  let J (n : ℕ) : Set Ω := {w | ‖rootNError m.estimate p n w‖<Real.sqrt (n:ℝ)*Frechet.window n}
  let L (n : ℕ) : Set Ω := {w | ¬∃ i : Fin n, tailWindow n≤|s.obs i w|}
  let W (n : ℕ) : Set Ω := {w | 0<n ∧ Frechet.window n≤r ∧ 2*Frechet.window n*(tailWindow n+1)≤1/2}
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window hroot Frechet.rootN_window_tendsto
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) := by
    simpa only [L,compl_ofPred,not_not] using tailWindow_failure s
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ),Frechet.window_tendsto_zero.eventually (eventually_lt_nhds hr),
      window_tail_tendsto.eventually (eventually_lt_nhds (by norm_num : (0:ℝ)<1/4))] with n hn h1 h2
    have hw : W n=univ := by
      ext w
      simp only [W,mem_ofPred_eq,mem_univ,iff_true]
      exact ⟨hn,h1.le,by linarith⟩
    simp [hw]
  refine ⟨fun n ↦ (J n∩L n)∩W n,good_inter (good_inter hJ hL) hW,?_⟩
  intro n w hw
  obtain ⟨⟨hwJ,hwL⟩,hn,hwr,hwt⟩ := hw
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hnear : ‖m.estimate n w-p‖≤Frechet.window n := by
    change ‖Real.sqrt (n:ℝ) • (m.estimate n w-p)‖<Real.sqrt (n:ℝ)*Frechet.window n at hwJ
    rw [norm_smul,Real.norm_of_nonneg hs.le] at hwJ
    exact (lt_of_mul_lt_mul_left hwJ hs.le).le
  have hwindow : 0≤Frechet.window n := by exact (Real.rpow_pos_of_pos (by positivity) _).le
  have he (q : V) (hq : ‖q-p‖≤Frechet.window n) :
      sampleLogLikelihood s realLog n w q=sampleLogLikelihood s VUpper n w q := by
    have hq' : q∈Metric.closedBall p r := by
      rw [Metric.mem_closedBall,dist_eq_norm]
      exact hq.trans hwr
    unfold sampleLogLikelihood
    apply Finset.sum_congr rfl
    intro i hi
    have h := upper_eq_when_clear (hbox q hq') hwindow hq
      (lt_of_not_ge (fun h ↦ hwL ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le hwt
    -- In the fitted box scale is positive, so equality of extended logs
    -- with a finite value implies the same ordinary log density.
    unfold realLog
    unfold seamVectorLog Endpoint.GEV.logDensity at h
    split at h
    · exact EReal.coe_eq_coe_iff.mp h
    · simp at h
  exact ⟨he _ hnear,he _ (by simpa using hwindow)⟩

theorem value_error {C : Set V} (hC : IsClosed C) (hc : Convex ℝ C) (h0 : (0:V)∈C)
    (hsmul : ∀ c : ℝ, 0≤c → ∀ h∈C, c • h∈C)
    (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain C) m) :
    TendstoInMeasure P (fun n w ↦
      (sampleLogLikelihood s realLog n w p-sampleLogLikelihood s realLog n w (m.estimate n w))-
      criterion (op seamInformation) (normalizedScore s seamScore n w) (b C hC h0 s n w))
      atTop (fun _ ↦ 0) := by
  have hlim := mle_limit_cone hC hc h0 hsmul s m hm
  have hA := boundedInProbability_of_limit hlim.2
  have hB := boundedInProbability_of_limit (b_limit hC hc h0 s)
  obtain ⟨Q,hQ,hclear⟩ := support_clearance s m hA
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  apply tendsto_order.2
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη' : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨R1,hR1,hRt1⟩ := hA (η/3) hη'
  obtain ⟨R2,hR2,hRt2⟩ := hB (η/3) hη'
  let R := max R1 R2
  have hR : 0≤R := hR1.trans (le_max_left _ _)
  let ε := δ/(2*(R^2+1))
  have hε : 0<ε := by dsimp [ε]; positivity
  obtain ⟨G,hG,h⟩ := comparison_events hC hc h0 hsmul s m hlim.1 hm ε hε
  have hGQ := good_inter hG hQ
  filter_upwards [hRt1,hRt2,hGQ.eventually (Iio_mem_nhds hη')] with n hn1 hn2 hnG
  let U := {w | R1<‖rootNError m.estimate p n w‖}
  let W := {w | R2<‖b C hC h0 s n w‖}
  have hsub : {w | δ≤‖((sampleLogLikelihood s realLog n w p-
      sampleLogLikelihood s realLog n w (m.estimate n w))-
      criterion (op seamInformation) (normalizedScore s seamScore n w) (b C hC h0 s n w))-0‖} ⊆
      U∪W∪(G n∩Q n)ᶜ := by
    intro w hw
    by_contra hh
    have hGQ' : w∈G n∩Q n := by
      by_contra hn
      exact hh (Or.inr hn)
    have ha : ‖rootNError m.estimate p n w‖≤R := (le_of_not_gt
      (fun ha ↦ hh (Or.inl (Or.inl ha)))).trans (le_max_left _ _)
    have hb : ‖b C hC h0 s n w‖≤R := (le_of_not_gt
      (fun hb ↦ hh (Or.inl (Or.inr hb)))).trans (le_max_right _ _)
    obtain ⟨h1,h2,h3,h4⟩ := h n w hGQ'.1
    obtain ⟨he1,he2⟩ := hclear n w hGQ'.2
    have hnon : 0≤I.curvature/2*‖rootNError m.estimate p n w-b C hC h0 s n w‖^2 :=
      mul_nonneg (div_nonneg I.positive.le (by norm_num)) (sq_nonneg _)
    have hq := hnon.trans h1
    have h2' := h2.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) ha 2) hε.le)
    have h3' := h3.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hb 2) hε.le)
    rw [abs_le] at h2' h3'
    have hbound : |contrastUpper s n w (m.estimate n w)-
      criterion (op seamInformation) (normalizedScore s seamScore n w) (b C hC h0 s n w)|≤ε*R^2 := by
      rw [abs_le]
      constructor <;> linarith
    have hsmall : ε*R^2<δ := by
      dsimp [ε]
      rw [div_mul_eq_mul_div,div_lt_iff₀ (by positivity)]
      nlinarith [sq_nonneg R]
    change δ≤‖((sampleLogLikelihood s realLog n w p-sampleLogLikelihood s realLog n w (m.estimate n w))-criterion (op seamInformation) (normalizedScore s seamScore n w) (b C hC h0 s n w))-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs,he1,he2] at hw
    exact (not_lt_of_ge (hw.trans hbound)) hsmall
  calc
    _ ≤ P (U∪W∪(G n∩Q n)ᶜ) := measure_mono hsub
    _ ≤ P U+P W+P (G n∩Q n)ᶜ := (measure_union_le _ _).trans
      (add_le_add (measure_union_le _ _) le_rfl)
    _ < η := by
      have hsum := ENNReal.add_lt_add (ENNReal.add_lt_add hn1 hn2) hnG
      convert hsum using 1
      symm
      rw [← ENNReal.add_div,← ENNReal.add_div,show η+η+η=η*3 by ring]
      exact ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)

theorem mle_limit_face (s : IIDSample P Frechet.standardLaw) (m : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain half) m) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (argmax half_closed half_zero I ∘ (op seamInformation : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 seamInformation⁻¹) :=
  mle_limit_cone half_closed half_convex half_zero half_smul s m hm

def profileQuadratic (u : V) : ℝ :=
  2*(criterion (op seamInformation) u (argmax plane_closed plane_zero I u)-
    criterion (op seamInformation) u (argmax half_closed half_zero I u))

set_option maxHeartbeats 150000 in
theorem profileQuadratic_continuous : Continuous profileQuadratic := by
  let d : V→V := argmax half_closed half_zero I
  let f : V→V := argmax plane_closed plane_zero I
  have hd : Continuous d := (argmax_lipschitz half_closed half_convex half_zero I).continuous
  have hf : Continuous f := (argmax_lipschitz plane_closed plane_convex plane_zero I).continuous
  change Continuous (fun u : V ↦ 2*(criterion (op seamInformation) u (f u)-criterion (op seamInformation) u (d u)))
  unfold criterion
  fun_prop

theorem profileQuadratic_law :
    (multivariateGaussian (0:V) seamInformation⁻¹).map (profileQuadratic ∘ op seamInformation)=chiBarLaw := by
  let v := EuclideanSpace.basisFun (Fin 3) ℝ 2
  have hv : v≠0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 2) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  let w := op seamInformation⁻¹ v
  have hmid (x : V) : op seamInformation (op seamInformation⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv seamInformation
      ((Matrix.isUnit_iff_isUnit_det _).mp seam_information_posDef.isUnit),map_one]
    rfl
  have hpos : 0<⟪v,w⟫_ℝ := by
    change 0<⟪v,op seamInformation⁻¹ v⟫_ℝ
    rw [Matrix.inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr seam_information_posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v≠0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hhalf : half={h | 0≤⟪v,h⟫_ℝ} := by
    ext h
    change 0≤h 2 ↔ 0≤⟪v,h⟫_ℝ
    change _ ↔ _
    rw [show v=EuclideanSpace.basisFun (Fin 3) ℝ 2 from rfl,EuclideanSpace.basisFun_inner]
  have hplane : plane={h | ⟪v,h⟫_ℝ=0} := by
    ext h
    change h 2=0 ↔ ⟪v,h⟫_ℝ=0
    change _ ↔ _
    rw [show v=EuclideanSpace.basisFun (Fin 3) ℝ 2 from rfl,EuclideanSpace.basisFun_inner]
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr seam_information_posDef).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law half_closed plane_closed half_convex plane_convex half_zero plane_zero
    I hhalf hplane (fun z : V ↦ (rfl : op seamInformation z=op seamInformation z)) (hmid v) hpos hN
  unfold chiBarLaw profileQuadratic
  exact hLaw.map_eq

theorem profile_lr (s : IIDSample P Frechet.standardLaw) (m f : EstimatorSequence Ω V)
    (hm : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain half) m)
    (hf : Frechet.ExtendedMaximizes s seamVectorLog (coneDomain plane) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s realLog n w (m.estimate n w) -
        sampleLogLikelihood s realLog n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw := by
  have h := (score_clt (g:=fun x (_:V) ↦ seamScore x) («p»:=p) seam_scoreMoments s).continuous_comp
    profileQuadratic_continuous
  have hlim : TendstoInDistribution (fun n w ↦ profileQuadratic (normalizedScore s seamScore n w))
      atTop id (fun _ ↦ P) chiBarLaw := by
    apply (tendstoInDistribution_iff_forall_integral_rclike_tendsto ℝ
      h.forall_aemeasurable aemeasurable_id).mpr
    intro g
    have ht := (tendstoInDistribution_iff_forall_integral_rclike_tendsto ℝ
      h.forall_aemeasurable h.aemeasurable_limit).mp h g
    rw [← integral_map h.aemeasurable_limit g.continuous.measurable.aestronglyMeasurable,
      profileQuadratic_law] at ht
    exact ht

  have hD := value_error half_closed half_convex half_zero half_smul s m hm
  have hF := value_error plane_closed plane_convex plane_zero plane_smul s f hf
  apply limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ ((sample_measurable s m n).sub (sample_measurable s f n)).const_mul 2)
  rw [tendstoInMeasure_iff_norm] at hD hF ⊢
  intro δ hδ
  have hδ' : 0<δ/4 := by positivity
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using (hD (δ/4) hδ').add (hF (δ/4) hδ'))
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hh
  have h1 : |(sampleLogLikelihood s realLog n w p-sampleLogLikelihood s realLog n w (m.estimate n w))-
      criterion (op seamInformation) (normalizedScore s seamScore n w) (b half half_closed half_zero s n w)|<δ/4 := by
    apply lt_of_not_ge
    intro hh'
    apply hh
    left
    simpa [Real.norm_eq_abs] using hh'
  have h2 : |(sampleLogLikelihood s realLog n w p-sampleLogLikelihood s realLog n w (f.estimate n w))-
      criterion (op seamInformation) (normalizedScore s seamScore n w) (b plane plane_closed plane_zero s n w)|<δ/4 := by
    apply lt_of_not_ge
    intro hh'
    apply hh
    right
    simpa [Real.norm_eq_abs] using hh'
  rw [abs_lt] at h1 h2
  change δ≤‖(2*(sampleLogLikelihood s realLog n w (m.estimate n w)-sampleLogLikelihood s realLog n w (f.estimate n w))-
    profileQuadratic (normalizedScore s seamScore n w))-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs] at hw
  unfold profileQuadratic b at *
  have hh' : |2*(sampleLogLikelihood s realLog n w (m.estimate n w)-sampleLogLikelihood s realLog n w (f.estimate n w))-
    2*(criterion (op seamInformation) (normalizedScore s seamScore n w)
      (argmax plane_closed plane_zero I (normalizedScore s seamScore n w))-
      criterion (op seamInformation) (normalizedScore s seamScore n w)
      (argmax half_closed half_zero I (normalizedScore s seamScore n w)))|<δ := by
    rw [abs_lt]
    constructor <;> linarith
  exact (not_lt_of_ge hw) hh'

end
end Asymptotics.FrechetGumbelFace
end
