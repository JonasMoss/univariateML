module

public import Asymptotics.Families.GammaFaceLimit
public import Asymptotics.Families.BNBinomSeamDensity
import all Asymptotics.Families.BNBinomSeamDensity
public import Asymptotics.Families.BNBinomLocal
public import Asymptotics.Held.Consistency
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Face.Hessian
public import Asymptotics.Local.FeasibleTaylor
import all Asymptotics.Face.Hessian
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.PSeries
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Analysis.Calculus.ParametricIntegral
import all UnivariateML.Family.Base8bBNBinom
import all Asymptotics.Families.NbinomHeldProb
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace InnerProductSpace MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators
open scoped InnerProductSpace
open scoped ContDiff

namespace Asymptotics.BNBinomNegativeBinomialFace
noncomputable section
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
open Face FaceHessianCommon Matrix

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 600000 in
theorem local_joint_event {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) {ε : ℝ} (hε : 0<ε) :
    ∃ d>0, ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n w, w∈G n → ∀ z∈domain, ‖z-truth r q‖≤d →
      |empiricalMean s (fun k ↦ extLog k z) n w-
       empiricalMean s (fun k ↦ extLog k (truth r q)) n w-
       ⟪empiricalMean s (fun k ↦ score k (truth r q)) n w,z-truth r q⟫_ℝ+
       ⟪op (information (truth r q)) (z-truth r q),z-truth r q⟫_ℝ/2|≤ε*‖z-truth r q‖^2 := by
  let p := truth r q
  let N := collar hr hq
  let d := min N.radius (min (r/2) (q/2))
  have hd : 0<d := lt_min N.radius_pos (lt_min (half_pos hr) (half_pos hq))
  let K := Metric.closedBall p d ∩ coordinateDomain 2
  have hK : IsCompact K := (isCompact_closedBall p d).inter_right
    (isClosed_le continuous_const (pr 2).continuous)
  have hpK : p∈K := ⟨Metric.mem_closedBall_self hd.le,by change (0:ℝ)≤0; exact le_rfl⟩
  have hKd : K⊆domain := by
    intro z hz
    have hh := Metric.mem_closedBall.mp hz.1
    have hh0 : |z 0-r|≤d := by
      change ‖(z-p) 0‖≤d
      exact (PiLp.norm_apply_le (z-p) 0).trans (by simpa [dist_eq_norm] using hh)
    have hh1 : |z 1-q|≤d := by
      change ‖(z-p) 1‖≤d
      exact (PiLp.norm_apply_le (z-p) 1).trans (by simpa [dist_eq_norm] using hh)
    have hd0 : d≤r/2 := (min_le_right _ _).trans (min_le_left _ _)
    have hd1 : d≤q/2 := (min_le_right _ _).trans (min_le_right _ _)
    exact ⟨by linarith [neg_le_of_abs_le hh0],by linarith [neg_le_of_abs_le hh1],hz.2⟩
  have hKc : Convex ℝ K := (convex_closedBall p d).inter (coordinateDomain_convex 2)
  obtain ⟨ρ,hρ,-,G,hG,hgood⟩ := LeftFeasibleTaylor.uniform_near s one_pos hK hpK
    (f:=hessian)
    (fun k z hz ↦ (hessian_continuousAt (hKd hz) k).continuousWithinAt)
    (fun _ _ ↦ Measurable.of_discrete)
    ((truth_power_integrable hr hq (by decide : (3:ℕ)≤6)).const_mul N.C)
    (fun k z hz ↦ (N.bound z (Metric.closedBall_subset_closedBall (min_le_left _ _) hz.1) (hKd hz) k).2.2)
    hε
  let d' := min d ρ
  refine ⟨d',lt_min hd hρ,G,hG,?_⟩
  intro n w hw z hz hz'
  let K' := Metric.closedBall p d'∩coordinateDomain 2
  have hK'c : Convex ℝ K' := (convex_closedBall p d').inter (coordinateDomain_convex 2)
  have hK'sub : K'⊆K := fun z hz ↦ ⟨Metric.closedBall_subset_closedBall (min_le_left _ _) hz.1,hz.2⟩
  have hpK' : p∈K' := ⟨Metric.mem_closedBall_self (lt_min hd hρ).le,by change (0:ℝ)≤0; exact le_rfl⟩
  have hzK' : z∈K' := ⟨by simpa [Metric.mem_closedBall,dist_eq_norm] using hz',hz.2.2⟩
  have h := LeftFeasibleTaylor.mean_second_order (L:=extLog) (g:=score) (H:=hessian) s hK'c hpK' hε.le hzK'
    (fun k z hz ↦ score_deriv (hKd (hK'sub hz)) k)
    (fun k z hz ↦ ((score_contDiffAt (hKd (hK'sub hz)) k).differentiableAt (by norm_num)).hasFDerivAt)
    n w (-op (information p)) (by
      intro z hz
      rw [← mean_hessian hr hq]
      exact (hgood n w hw).2 z (hK'sub hz) ((Metric.mem_closedBall.mp hz.1).trans (min_le_right _ _)))
  simpa only [neg_apply,inner_neg_left,neg_div,sub_neg_eq_add] using h

set_option maxHeartbeats 600000 in
theorem joint_expansions {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) {D : Set V} (hD : D⊆domain) :
    UniformExpansion P (localDomain D (truth r q)) (contrast s extLog (truth r q))
      (op (information (truth r q))) (normalizedScore s (fun k ↦ score k (truth r q))) ∧
    RelativeExpansion P (localDomain D (truth r q)) (contrast s extLog (truth r q))
      (op (information (truth r q))) (normalizedScore s (fun k ↦ score k (truth r q)))
      (matrixInformation (information_posDef hr hq)).curvature := by
  let p := truth r q
  let I := matrixInformation (information_posDef hr hq)
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  have hbound (n : ℕ) (hn : 0<n) (w : Ω) {ε d : ℝ} {h : V}
      (hh : h∈localDomain D p n) (hrh : ‖h‖≤Face.scale n*d)
      (hb : ∀ z∈domain, ‖z-p‖≤d →
        |empiricalMean s (fun k ↦ extLog k z) n w-empiricalMean s (fun k ↦ extLog k p) n w-
        ⟪empiricalMean s (fun k ↦ score k p) n w,z-p⟫_ℝ+
        ⟪op (information p) (z-p),z-p⟫_ℝ/2|≤ε*‖z-p‖^2) :
      |contrast s extLog p n w h-criterion (op (information p))
         (normalizedScore s (fun k ↦ score k p) n w) h|≤ε*‖h‖^2 := by
    let z := localMap p n h
    have hdiff : z-p=(Face.scale n)⁻¹ • h := by simp [z,add_sub_cancel_left]
    have hnorm : ‖z-p‖=‖h‖/Face.scale n := by
      rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
      ring
    have hnear : ‖z-p‖≤d := by
      rw [hnorm]
      exact (div_le_iff₀ (Face.scale_pos n)).mpr (by simpa [mul_comm] using hrh)
    have hE := hb z (hD hh) hnear
    let E := empiricalMean s (fun k ↦ extLog k z) n w-empiricalMean s (fun k ↦ extLog k p) n w-
      ⟪empiricalMean s (fun k ↦ score k p) n w,z-p⟫_ℝ+
      ⟪op (information p) (z-p),z-p⟫_ℝ/2
    have hsc : Face.scale n^2=n := by rw [Face.scale_eq hn,sq_sqrt (by positivity)]
    have hsc0 := (Face.scale_pos n).ne'
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have heq : contrast s extLog p n w h-criterion (op (information p))
        (normalizedScore s (fun k ↦ score k p) n w) h= -(n:ℝ)*E := by
      unfold contrast criterion E
      rw [FaceHessianCommon.normalizedScore_mean s hn w,hdiff]
      change sampleLogLikelihood s extLog n w p-sampleLogLikelihood s extLog n w z-
        (⟪op (information p) h,h⟫_ℝ/2-⟪Face.scale n • empiricalMean s (fun k ↦ score k p) n w,h⟫_ℝ)=_
      simp only [empiricalMean,sampleLogLikelihood,smul_eq_mul,map_smul,real_inner_smul_left,real_inner_smul_right]
      field_simp
      ring_nf
      have hsc3 : Face.scale n^3=(n:ℝ)*Face.scale n := by rw [pow_succ,hsc]
      rw [hsc3,hsc]
      ring
    rw [heq,abs_mul,abs_neg,abs_of_nonneg hnR.le]
    calc
      _≤(n:ℝ)*(ε*‖z-p‖^2) := mul_le_mul_of_nonneg_left hE hnR.le
      _=_ := by rw [hnorm,div_pow,hsc]; field_simp
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0<e := by positivity
    obtain ⟨d,hd,G,hG,hgood⟩ := local_joint_event hr hq s he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/d))] with n hn hnr
    apply measure_mono
    rintro w ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖≤R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖≤Face.scale n*d := hR''.trans (le_of_lt ((div_lt_iff₀ hd).mp hnr))
    have hb := hbound n hn w hh hs (hgood n w hw)
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hm := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2=ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hm),heq]
  · let e := I.curvature/8
    have he : 0<e := by exact div_pos I.positive (by norm_num)
    obtain ⟨d,hd,G,hG,hgood⟩ := local_joint_event hr hq s he
    refine ⟨d,hd,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := hbound n hn w hh hsmall (hgood n w hw)
    have hl : e*‖h‖^2<I.curvature/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith [I.positive]) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hl

def orderedNull : Set V := orderedDomain∩coordinateNull 2

theorem ordered_interior_near {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    ∃ d>0, ∀ z : V, ‖z-truth r q‖<d → 0≤z 2 → z∈orderedDomain := by
  let p := truth r q
  let W : Set V := {z | 0<z 0 ∧ 0<z 1 ∧ z 0*z 2<z 1}
  have hW : IsOpen W := (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter
      (isOpen_lt ((pr 0).continuous.mul (pr 2).continuous) (pr 1).continuous))
  have hpW : p∈W := ⟨hr,hq,by change r*0<q; simpa⟩
  obtain ⟨d,hd,hb⟩ := Metric.isOpen_iff.mp hW p hpW
  exact ⟨d,hd,fun z hz ht ↦ by
    have hh := hb (Metric.mem_ball.mpr (by simpa [dist_eq_norm] using hz))
    exact ⟨⟨hh.1,hh.2.1,ht⟩,hh.2.2.le⟩⟩

def localFit (r q : ℝ) (d : ℝ) : Set V :=
  Metric.ball (truth r q) d∩coordinateDomain 2
def localNull (r q : ℝ) (d : ℝ) : Set V :=
  Metric.ball (truth r q) d∩coordinateNull 2

theorem localFit_convex (r q d : ℝ) : Convex ℝ (localFit r q d) :=
  (convex_ball _ _).inter (coordinateDomain_convex 2)
theorem localNull_convex (r q d : ℝ) : Convex ℝ (localNull r q d) :=
  (convex_ball _ _).inter (coordinateNull_convex 2)
theorem localFit_truth {r q d : ℝ} (hd : 0<d) : truth r q∈localFit r q d :=
  ⟨Metric.mem_ball_self hd,by change (0:ℝ)≤0; exact le_rfl⟩
theorem localNull_truth {r q d : ℝ} (hd : 0<d) : truth r q∈localNull r q d :=
  ⟨Metric.mem_ball_self hd,by rfl⟩

theorem localFit_tangent {r q d : ℝ} (hd : 0<d) :
    tangent (localFit r q d) (truth r q) =
      {z : V | 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ} := by
  have he : {z : V | 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ}=coordinateDomain 2 := by
    ext z
    change 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ ↔ 0≤z 2
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_le continuous_const (pr 2).continuous)
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : 0≤localMap (truth r q) n z 2 := hn.2
    change 0≤0+(Face.scale n)⁻¹*z 2 at hh
    rw [zero_add] at hh
    exact nonneg_of_mul_nonneg_right hh (inv_pos.mpr (Face.scale_pos n))
  · intro z hz
    obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop (‖z‖/d))).exists
    apply local_subset_tangent _ _ n
    change localMap (truth r q) n z∈localFit r q d
    refine ⟨?_,?_⟩
    · rw [Metric.mem_ball,dist_eq_norm,localMap_apply,add_sub_cancel_left,norm_smul,
        Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),inv_mul_eq_div]
      exact (div_lt_iff₀ (Face.scale_pos n)).mpr (by nlinarith [(div_lt_iff₀ hd).mp hn])
    · change 0≤0+(Face.scale n)⁻¹*z 2
      exact add_nonneg le_rfl (mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hz)

theorem localNull_tangent {r q d : ℝ} (hd : 0<d) :
    tangent (localNull r q d) (truth r q) =
      {z : V | ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0} := by
  have he : {z : V | ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0}=coordinateNull 2 := by
    ext z
    change ⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ=0 ↔ z 2=0
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_eq (pr 2).continuous continuous_const)
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : localMap (truth r q) n z 2=0 := hn.2
    change 0+(Face.scale n)⁻¹*z 2=0 at hh
    rw [zero_add] at hh
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  · intro z hz
    obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop (‖z‖/d))).exists
    apply local_subset_tangent _ _ n
    change localMap (truth r q) n z∈localNull r q d
    refine ⟨?_,?_⟩
    · rw [Metric.mem_ball,dist_eq_norm,localMap_apply,add_sub_cancel_left,norm_smul,
        Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),inv_mul_eq_div]
      exact (div_lt_iff₀ (Face.scale_pos n)).mpr (by nlinarith [(div_lt_iff₀ hd).mp hn])
    · change 0+(Face.scale n)⁻¹*z 2=0
      rw [show z 2=0 from hz,mul_zero,add_zero]

theorem ext_max {r q : ℝ} (s : IIDSample P (law (truth r q))) {D : Set V}
    (hD : D⊆domain) (m : EstimatorSequence Ω V) :
    MaximizesInProbability s logDensity D m ↔ MaximizesInProbability s extLog D m := by
  exact ExpFamily.maximizesInProbability_iff_add s (L:=logDensity) (K:=extLog) (c:=fun _ ↦ 0)
    (fun k z hz ↦ by rw [extLog_eq (hD hz),add_zero]) m |>.symm

theorem restrict_max {r q : ℝ} (s : IIDSample P (law (truth r q))) {D B : Set V}
    {d : ℝ} (hd : 0<d) (hBD : B⊆D)
    (hB : ∀ z∈D, dist z (truth r q)<d → z∈B)
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s extLog D m)
    (hc : Consistent P m.estimate (truth r q)) : MaximizesInProbability s extLog B m := by
  have hc' := (tendstoInMeasure_iff_dist.mp hc) d hd
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hc') (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | ¬(m.estimate n w∈D ∧ IsMaxOn (sampleLogLikelihood s extLog n w) D (m.estimate n w))} ∪
    {w | d≤dist (m.estimate n w) (truth r q)}) ?_).trans (measure_union_le _ _)
  intro w hbad
  by_contra hg
  simp only [mem_union,mem_setOf_eq,not_or,not_not,not_le] at hg
  exact hbad ⟨hB _ hg.1.1 hg.2,hg.1.2.on_subset hBD⟩

theorem extLog_measurable : Measurable (fun z : ℕ×V ↦ extLog z.1 z.2) := by
  apply measurable_from_prod_countable_right
  intro k
  change Measurable (extLog k)
  have hq : Measurable Binet.logQuot := GammaFace.measurable_logQuot
  have hs : Measurable Binet.seam := GammaRatioSeam.contDiff_seam.continuous.measurable
  have hcoord (i : Fin 3) : Measurable (fun z : V ↦ z i) := (pr i).continuous.measurable
  unfold extLog seamZero seamStep GammaRatioSeam.ratioExt
  fun_prop

theorem sample_measurable {r q : ℝ} (s : IIDSample P (law (truth r q))) {f : Ω→V}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s extLog n w (f w)) P := by
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦ extLog_measurable.comp_aemeasurable
    ((s.law i).aemeasurable.prodMk hf)

theorem mle_limit_restricted {r q : ℝ} (hr : 0<r) (hq : 0<q)
    {D : Set V} (hD : D⊆domain) (hd : Convex ℝ D) (hp : truth r q∈D)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog D m) (hc : Consistent P m.estimate (truth r q)) :
    let I := matrixInformation (information_posDef hr hq)
    let b := argmax (C:=tangent D (truth r q)) isClosed_closure (zero_mem_tangent _ _ hp) I
    TendstoInDistribution (rootNError m.estimate (truth r q)) atTop
      (b ∘ (op (information (truth r q)) : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information (truth r q))⁻¹) := by
  have h := joint_expansions hr hq s hD
  exact (Face.local_mle_limit hd hp (matrixInformation (information_posDef hr hq))
    (score_clt (g:=score) (scoreMoments hr hq) s) h.1 h.2 m hm hc
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))).1

theorem mle_limit_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog orderedDomain m) :
    let I := matrixInformation (information_posDef hr hq)
    let C : Set V := coordinateDomain 2
    let b := argmax (C:=C) (isClosed_le continuous_const (pr 2).continuous) (by change (0:ℝ)≤0; exact le_rfl) I
    Consistent P m.estimate (truth r q) ∧
    TendstoInDistribution (rootNError m.estimate (truth r q)) atTop
      (b ∘ (op (information (truth r q)) : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information (truth r q))⁻¹) := by
  have hc := consistent_ordered hr hq s m ((ext_max s inter_subset_left m).mpr hm)
  obtain ⟨d,hd,hb⟩ := ordered_interior_near hr hq
  have hBD : localFit r q d⊆orderedDomain := fun z hz ↦ hb z
    (by simpa [Metric.mem_ball,dist_eq_norm] using hz.1) hz.2
  have hmax := restrict_max s hd hBD (fun z hz hnear ↦ ⟨hnear,hz.1.2.2⟩) m hm hc
  have hh := mle_limit_restricted hr hq (hBD.trans inter_subset_left) (localFit_convex r q d)
    (localFit_truth hd) s m hmax hc
  refine ⟨hc,?_⟩
  have he : tangent (localFit r q d) (truth r q)=coordinateDomain 2 := by
    rw [localFit_tangent hd]
    ext z
    change 0≤⟪EuclideanSpace.basisFun (Fin 3) ℝ 2,z⟫_ℝ ↔ 0≤z 2
    rw [EuclideanSpace.basisFun_inner]
  let I := matrixInformation (information_posDef hr hq)
  let C : Set V := coordinateDomain 2
  have hC : IsClosed C := isClosed_le continuous_const (pr 2).continuous
  have hC0 : (0:V)∈C := by change (0:ℝ)≤0; exact le_rfl
  let b := argmax hC hC0 I
  let a := argmax (C:=tangent (localFit r q d) (truth r q)) isClosed_closure
    (zero_mem_tangent _ _ (localFit_truth hd)) I
  have hab (u : V) : a u=b u := by
    obtain ⟨ha,ham⟩ := argmax_spec isClosed_closure
      (zero_mem_tangent _ _ (localFit_truth (r:=r) (q:=q) hd)) I u
    obtain ⟨hb,hbm⟩ := argmax_spec hC hC0 I u
    exact argmax_unique (coordinateDomain_convex 2) I (he ▸ ha) hb (he ▸ ham) hbm
  exact hh.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun z ↦ hab (op (information (truth r q)) z))

theorem profile_lr_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog orderedDomain m)
    (hf : MaximizesInProbability s extLog orderedNull f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s extLog n w (m.estimate n w)-
        sampleLogLikelihood s extLog n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw := by
  let p := truth r q
  have hc := consistent_ordered hr hq s m ((ext_max s inter_subset_left m).mpr hm)
  have hF : orderedNull⊆domain := inter_subset_left.trans inter_subset_left
  have htF : p∈orderedNull := ⟨truth_ordered hr hq,by rfl⟩
  have hcf := consistent hr hq hF htF (recoverOrdered_continuousAt hr hq)
    (fun z hz ↦ recoverOrdered_eq hz.1) s f ((ext_max s hF f).mpr hf)
  obtain ⟨d,hd,hb⟩ := ordered_interior_near hr hq
  have hBD : localFit r q d⊆orderedDomain := fun z hz ↦ hb z
    (by simpa [Metric.mem_ball,dist_eq_norm] using hz.1) hz.2
  have hBF : localNull r q d⊆orderedNull := fun z hz ↦
    ⟨hBD ⟨hz.1,le_of_eq hz.2.symm⟩,hz.2⟩
  have hm' := restrict_max s hd hBD (fun z hz hnear ↦ ⟨hnear,hz.1.2.2⟩) m hm hc
  have hf' := restrict_max s hd hBF (fun z hz hnear ↦ ⟨hnear,hz.2⟩) f hf hcf
  have hD' := hBD.trans inter_subset_left
  have hF' := hBF.trans hF
  have hdm := mle_limit_restricted hr hq hD' (localFit_convex r q d) (localFit_truth hd) s m hm' hc
  have hdf := mle_limit_restricted hr hq hF' (localNull_convex r q d) (localNull_truth hd) s f hf' hcf
  have hv : EuclideanSpace.basisFun (Fin 3) ℝ 2 ≠ 0 := by
    intro he
    have hh := congrArg (fun z : V ↦ z 2) he
    simp [EuclideanSpace.basisFun_apply] at hh
  exact FaceHessianCommon.profiled_lr_of_expansions (g:=score) (scoreMoments hr hq) s
    (localFit_convex r q d) (localNull_convex r q d) (localFit_truth hd) (localNull_truth hd)
    hv (localFit_tangent hd) (localNull_tangent hd)
    (joint_expansions hr hq s hD').1 (joint_expansions hr hq s hF').1 m f hm' hf'
    (boundedInProbability_of_limit hdm) (boundedInProbability_of_limit hdf)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))

theorem ordered_physical_covers {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) :
    ∃ p∈orderedDomain, 0<p 2 ∧ ∀ k : ℕ, mass p k=UnivariateML.Base8bBNBinom.gammaMass k r a b := by
  by_cases h : r≤b
  · let p : V := !₂[r,b/a,a⁻¹]
    refine ⟨p,⟨⟨hr,div_pos hb ha,(inv_pos.mpr ha).le⟩,?_⟩,inv_pos.mpr ha,?_⟩
    · change r*a⁻¹≤b/a
      exact mul_le_mul_of_nonneg_right h (inv_nonneg.mpr ha.le) |>.trans_eq (by ring)
    · intro k
      have ht : p 2≠0 := (inv_pos.mpr ha).ne'
      rw [mass,if_neg ht]
      change UnivariateML.Base8bBNBinom.gammaMass k r (a⁻¹)⁻¹ ((b/a)/a⁻¹)=_
      rw [inv_inv,show (b/a)/a⁻¹=b by field_simp]
  · let p : V := !₂[b,r/a,a⁻¹]
    refine ⟨p,⟨⟨hb,div_pos hr ha,(inv_pos.mpr ha).le⟩,?_⟩,inv_pos.mpr ha,?_⟩
    · change b*a⁻¹≤r/a
      exact mul_le_mul_of_nonneg_right (le_of_not_ge h) (inv_nonneg.mpr ha.le) |>.trans_eq (by ring)
    · intro k
      have ht : p 2≠0 := (inv_pos.mpr ha).ne'
      rw [mass,if_neg ht]
      change UnivariateML.Base8bBNBinom.gammaMass k b (a⁻¹)⁻¹ ((r/a)/a⁻¹)=_
      rw [inv_inv,show (r/a)/a⁻¹=r by field_simp,held_beta_mass_swap]

end
end Asymptotics.BNBinomNegativeBinomialFace

namespace Asymptotics.BNBinomHeldNegativeBinomialFace
noncomputable section
open Face FaceHessianCommon Matrix
open BNBinomNegativeBinomialFace
local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def e : Fin 2 ↪ Fin 3 := Fin.succEmb 2
def A : U→L[ℝ]V := Held.includeCoordinates e
def chart (r q : ℝ) (z : U) : V := truth r q+A z
def L (r q : ℝ) (k : ℕ) (z : U) : ℝ := extLog k (chart r q z)
def M (r q : ℝ) := Held.information A (information (truth r q))
def G (r q : ℝ) (k : ℕ) : U := A.adjoint (score k (truth r q))
def fitDomain (r q : ℝ) : Set U := chart r q ⁻¹' heldDomain r
def nullDomain (r q : ℝ) : Set U := fitDomain r q∩coordinateNull 1

theorem A_isometry : Isometry A := Held.includeCoordinates_isometry e
theorem A_norm (z : U) : ‖A z‖=‖z‖ := by simpa [dist_eq_norm] using A_isometry.dist_eq z 0
theorem chart_zero (r q : ℝ) : chart r q 0=truth r q := by simp [chart]
theorem chart_isometry (r q : ℝ) : Isometry (chart r q) := by
  intro x y
  rw [chart,chart,edist_add_left]
  exact A_isometry x y
theorem chart_first (r q : ℝ) (z : U) : chart r q z 0=r := by
  unfold chart A
  rw [PiLp.add_apply,Held.includeCoordinates_held e z (by
    rintro ⟨i,hi⟩
    fin_cases i <;> simp [e,Fin.succEmb] at hi),add_zero]
  rfl
theorem chart_free (r q : ℝ) (z : U) (i : Fin 2) :
    chart r q z (e i)=truth r q (e i)+z i := by
  unfold chart A
  rw [PiLp.add_apply,Held.includeCoordinates_free]
theorem chart_second (r q : ℝ) (z : U) : chart r q z 1=q+z 0 := chart_free r q z 0
theorem chart_third (r q : ℝ) (z : U) : chart r q z 2=z 1 := by
  have h := chart_free r q z 1
  change chart r q z 2=0+z 1 at h
  simpa using h
theorem fit_iff {r q : ℝ} (hr : 0<r) (z : U) :
    z∈fitDomain r q ↔ 0<q+z 0 ∧ 0≤z 1 := by
  change (0<chart r q z 0 ∧ 0<chart r q z 1 ∧ 0≤chart r q z 2)∧chart r q z 0=r ↔ _
  rw [chart_first,chart_second,chart_third]
  simp [hr]

theorem fit_convex (r q : ℝ) : Convex ℝ (fitDomain r q) := by
  have h : Convex ℝ (heldDomain r) := domain_convex.inter
    ((convex_singleton r).linear_preimage (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 0).toLinearMap)
  apply h.affine_preimage (AffineMap.mk (chart r q) A.toLinearMap ?_)
  intro x y
  simp [chart,add_comm,add_left_comm]
theorem null_convex (r q : ℝ) : Convex ℝ (nullDomain r q) :=
  (fit_convex r q).inter (coordinateNull_convex 1)
theorem fit_truth {r q : ℝ} (hr : 0<r) (hq : 0<q) : (0:U)∈fitDomain r q := by
  change chart r q 0∈heldDomain r
  rw [chart_zero]
  exact ⟨truth_mem hr hq,rfl⟩
theorem null_truth {r q : ℝ} (hr : 0<r) (hq : 0<q) : (0:U)∈nullDomain r q :=
  ⟨fit_truth hr hq,by rfl⟩
theorem null_subset (r q : ℝ) : nullDomain r q⊆fitDomain r q := inter_subset_left

theorem M_eq_submatrix (r q : ℝ) : M r q=(information (truth r q)).submatrix e e :=
  Held.includeCoordinates_information e _
theorem scoreMoments {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    ScoreMoments (law (truth r q)) (G r q) (M r q) :=
  Held.scoreMoments_restrict (BNBinomNegativeBinomialFace.scoreMoments hr hq) A A_isometry.injective

theorem chart_consistent {r q : ℝ} (hr : 0<r) (hq : 0<q)
    {D : Set U} (hD : D⊆fitDomain r q) (ht : (0:U)∈D)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) D m) : Consistent P m.estimate 0 := by
  apply consistent_of_positive_excludes m (K:=D) (domain:=D)
    (C:=meanGap s (L r q) 0) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw z hz
    exact False.elim (hz.2 hz.1)
  · intro ε hε
    have ht' : truth r q∈heldDomain r := ⟨truth_mem hr hq,rfl⟩
    obtain ⟨d,hd,hE⟩ := excludes_away hr hq (D:=heldDomain r) inter_subset_left ht'
      (recoverHeld_continuousAt hr hq) (fun p hp ↦ by rw [← show p 0=r from hp.2]; exact recoverHeld_eq hp.1) s hε
    obtain ⟨E,hE,hgood⟩ := hE
    refine ⟨d,hd,E,hE,?_⟩
    intro n w hw z hz
    have hmem : chart r q z∈heldDomain r := hD hz.1
    have hdist : ε≤dist (chart r q z) (truth r q) := by
      rw [← chart_zero r q,(chart_isometry r q).dist_eq]
      exact hz.2
    have hh := hgood n w hw (chart r q z) ⟨hmem,hdist⟩
    unfold meanGap at hh
    unfold meanGap L
    simp_rw [chart_zero,extLog_eq (truth_mem hr hq),extLog_eq hmem.1]
    exact hh
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hmax
    apply hw
    exact ⟨hmax.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hmax.2 ht) (by positivity))⟩

def chartInfo {r q : ℝ} (hr : 0<r) (hq : 0<q) : Information (op (M r q)) where
  symmetric x y := by
    rw [M,Held.information_operator]
    simp only [ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    exact (matrixInformation (information_posDef hr hq)).symmetric (A x) (A y)
  curvature := (matrixInformation (information_posDef hr hq)).curvature
  positive := (matrixInformation (information_posDef hr hq)).positive
  lower z := by
    rw [M,Held.information_quadratic,← A_norm z]
    exact (matrixInformation (information_posDef hr hq)).lower (A z)

theorem sample_measurable {r q : ℝ} (s : IIDSample P (law (truth r q))) {f : Ω→U}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s (L r q) n w (f w)) P := by
  have hc : Continuous (chart r q) := by unfold chart; fun_prop
  exact BNBinomNegativeBinomialFace.sample_measurable s (hc.measurable.comp_aemeasurable hf) n

set_option maxHeartbeats 800000 in
theorem chart_expansions {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) {D : Set U} (hD : D⊆fitDomain r q) :
    UniformExpansion P (localDomain D 0) (contrast s (L r q) 0)
      (op (M r q)) (normalizedScore s (G r q)) ∧
    RelativeExpansion P (localDomain D 0) (contrast s (L r q) 0)
      (op (M r q)) (normalizedScore s (G r q)) (chartInfo hr hq).curvature := by
  have H := BNBinomNegativeBinomialFace.joint_expansions hr hq s (D:=domain) Subset.rfl
  have hchart (n : ℕ) (h : U) : chart r q (localMap 0 n h)=localMap (truth r q) n (A h) := by
    simp [chart,localMap_apply,map_smul]
  have hpD (n : ℕ) (z : U) (hz : z∈localDomain D 0 n) :
      A z∈localDomain domain (truth r q) n := by
    change localMap (truth r q) n (A z)∈domain
    rw [← hchart]
    exact (hD hz).1
  have hcontrast (n : ℕ) (om : Ω) (z : U) : contrast s (L r q) 0 n om z =
      contrast s extLog (truth r q) n om (A z) := by
    simp only [contrast,sampleLogLikelihood,L,chart_zero,hchart]
  have hscore (n : ℕ) (om : Ω) : normalizedScore s (G r q) n om =
      A.adjoint (normalizedScore s (fun y ↦ score y (truth r q)) n om) := by
    simp [normalizedScore,G,map_sum,map_smul]
  have hcriterion (n : ℕ) (om : Ω) (z : U) :
      criterion (op (M r q)) (normalizedScore s (G r q) n om) z =
      criterion (op (information (truth r q))) (normalizedScore s (fun y ↦ score y (truth r q)) n om) (A z) := by
    rw [criterion,criterion,M,Held.information_quadratic,hscore,ContinuousLinearMap.adjoint_inner_left]
  constructor
  · intro R ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H.1 R ε hε)
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro om
    rintro ⟨z,hz,hR,he⟩
    refine ⟨A z,hpD n z hz,by rwa [A_norm],?_⟩
    rwa [hcontrast,hcriterion] at he
  · obtain ⟨r,hr,hrel⟩ := H.2
    refine ⟨r,hr,?_⟩
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrel
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro om
    rintro ⟨z,hz,hpos,hR,he⟩
    refine ⟨A z,hpD n z hz,by rwa [A_norm],by rwa [A_norm],?_⟩
    rw [A_norm,← hcontrast,← hcriterion]
    exact he


theorem fit_tangent {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    tangent (fitDomain r q) 0={z:U | 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ} := by
  have he : {z : U | 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ}=coordinateDomain 1 := by
    ext z
    change 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ ↔ 0≤z 1
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1))
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh := (fit_iff hr (localMap 0 n z)).mp hn |>.2
    change 0≤0+(Face.scale n)⁻¹*z 1 at hh
    rw [zero_add] at hh
    exact nonneg_of_mul_nonneg_right hh (inv_pos.mpr (Face.scale_pos n))
  · intro z hz
    obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop (|z 0|/q))).exists
    apply local_subset_tangent _ _ n
    change localMap 0 n z∈fitDomain r q
    rw [fit_iff hr]
    simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul]
    have hs := Face.scale_pos n
    refine ⟨?_,mul_nonneg (inv_nonneg.mpr hs.le) hz⟩
    rw [inv_mul_eq_div]
    have hh : -q<z 0/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [(div_lt_iff₀ hq).mp hn,neg_abs_le (z 0)])
    linarith

theorem null_tangent {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    tangent (nullDomain r q) 0={z:U | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ=0} := by
  have he : {z : U | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ=0}=coordinateNull 1 := by
    ext z
    change ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,z⟫_ℝ=0 ↔ z 1=0
    rw [EuclideanSpace.basisFun_inner]
  rw [he]
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  apply Subset.antisymm
  · unfold tangent
    apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const)
    intro z hz
    obtain ⟨n,hn⟩ := mem_iUnion.mp hz
    have hh : localMap 0 n z 1=0 := hn.2
    change 0+(Face.scale n)⁻¹*z 1=0 at hh
    rw [zero_add] at hh
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (Face.scale_pos n).ne')
  · intro z hz
    obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop (|z 0|/q))).exists
    apply local_subset_tangent _ _ n
    change localMap 0 n z∈nullDomain r q
    have hs := Face.scale_pos n
    refine ⟨?_,?_⟩
    · rw [fit_iff hr]
      simp only [localMap_apply,zero_add,PiLp.smul_apply,smul_eq_mul,show z 1=0 from hz,mul_zero,le_refl,and_true]
      rw [inv_mul_eq_div]
      have hh : -q<z 0/Face.scale n := (lt_div_iff₀ hs).mpr (by linarith [(div_lt_iff₀ hq).mp hn,neg_abs_le (z 0)])
      linarith
    · change localMap 0 n z 1=0
      simp [localMap_apply,PiLp.smul_apply,show z 1=0 from hz]

theorem mle_limit_restricted {r q : ℝ} (hr : 0<r) (hq : 0<q)
    {D : Set U} (hD : D⊆fitDomain r q) (hd : Convex ℝ D) (ht : (0:U)∈D)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) D m) :
    let I := chartInfo hr hq
    let b := argmax (C:=tangent D 0) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M r q) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M r q)⁻¹) := by
  have hc := chart_consistent hr hq hD ht s m hm
  have H := chart_expansions hr hq s hD
  have hh := Face.local_mle_limit hd ht (chartInfo hr hq)
    (score_clt (g:=fun k (_:U) ↦ G r q k) (p:=0) (scoreMoments hr hq) s)
    H.1 H.2 m hm hc
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))
  exact ⟨hc,hh.1⟩

theorem mle_limit_face {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m) :
    let I := chartInfo hr hq
    let b := argmax (C:=tangent (fitDomain r q) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hr hq)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M r q) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M r q)⁻¹) :=
  mle_limit_restricted hr hq Subset.rfl (fit_convex r q) (fit_truth hr hq) s m hm

theorem profile_lr {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m)
    (hf : MaximizesInProbability s (L r q) (nullDomain r q) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (L r q) n w (m.estimate n w) -
        sampleLogLikelihood s (L r q) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hD := (mle_limit_face hr hq s m hm).2
  have hF := (mle_limit_restricted hr hq (null_subset r q) (null_convex r q) (null_truth hr hq) s f hf).2
  have hv : EuclideanSpace.basisFun (Fin 2) ℝ 1≠0 := by
    intro he
    have hh := congrArg (fun z : U ↦ z 1) he
    simp [EuclideanSpace.basisFun_apply] at hh
  exact FaceHessianCommon.profiled_lr_of_expansions (g:=fun k (_:U) ↦ G r q k) (scoreMoments hr hq) s
    (fit_convex r q) (null_convex r q) (fit_truth hr hq) (null_truth hr hq) hv
    (fit_tangent hr hq) (null_tangent hr hq)
    (chart_expansions hr hq s Subset.rfl).1 (chart_expansions hr hq s (null_subset r q)).1 m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))

/-- Every positive physical held-size parameter is covered; held beta
uses the same chart with the two exchangeable labels interchanged. -/
theorem chart_covers {r q : ℝ} {p : V} (hp : p∈heldDomain r) :
    ∃ z∈fitDomain r q, chart r q z=p := by
  let z : U := !₂[p 1-q,p 2]
  have he : chart r q z=p := by
    ext i
    fin_cases i
    · change chart r q z 0=p 0
      rw [chart_first,hp.2]
    · change chart r q z 1=p 1
      rw [chart_second]
      change q+(p 1-q)=p 1
      ring
    · change chart r q z 2=p 2
      rw [chart_third]
      rfl
  exact ⟨z,by change chart r q z∈heldDomain r; rwa [he],he⟩

theorem held_size_actual {r q : ℝ} {z : U} (hz : z∈fitDomain r q) (ht : 0<(chart r q z) 2) (k : ℕ) :
    L r q k z=Real.log (UnivariateML.Base8bBNBinom.gammaMass k r
      ((chart r q z) 2)⁻¹ ((chart r q z) 1/(chart r q z) 2)) := by
  unfold L
  rw [extLog_eq hz.1,logDensity,mass,if_neg ht.ne',chart_first]

theorem held_beta_actual {r q : ℝ} {z : U} (hz : z∈fitDomain r q) (ht : 0<(chart r q z) 2) (k : ℕ) :
    L r q k z=Real.log (UnivariateML.Base8bBNBinom.gammaMass k
      ((chart r q z) 1/(chart r q z) 2) ((chart r q z) 2)⁻¹ r) := by
  rw [held_size_actual hz ht,held_beta_mass_swap]


theorem held_physical_covers {r q a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) :
    ∃ z∈fitDomain r q, 0<(chart r q z) 2 ∧
      ((chart r q z) 2)⁻¹=a ∧ (chart r q z) 1/(chart r q z) 2=b := by
  let p : V := !₂[r,b/a,a⁻¹]
  have hp : p∈heldDomain r := ⟨⟨hr,div_pos hb ha,(inv_pos.mpr ha).le⟩,rfl⟩
  obtain ⟨z,hz,he⟩ := chart_covers (q:=q) hp
  refine ⟨z,hz,?_,?_,?_⟩
  · rw [he]; exact inv_pos.mpr ha
  · rw [he]; exact inv_inv a
  · rw [he]
    change (b/a)/a⁻¹=b
    field_simp

theorem held_beta_mle_limit {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m) :
    let I := chartInfo hr hq
    let b := argmax (C:=tangent (fitDomain r q) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hr hq)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M r q) : U→U)) (fun _ ↦ P) (multivariateGaussian 0 (M r q)⁻¹) :=
  mle_limit_face hr hq s m hm

theorem held_beta_profile_lr {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L r q) (fitDomain r q) m)
    (hf : MaximizesInProbability s (L r q) (nullDomain r q) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (L r q) n w (m.estimate n w) -
        sampleLogLikelihood s (L r q) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw :=
  profile_lr hr hq s m f hm hf

end
end Asymptotics.BNBinomHeldNegativeBinomialFace
end
