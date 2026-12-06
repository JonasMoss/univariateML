module

public import Asymptotics.Families.NSBetaConditionalOppositeCritical
public import Asymptotics.Families.NSBetaOneEdgeLocal
public import Asymptotics.Families.SupportRelativeQuadratic

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaRegularOpposite
open GenBetaPowerLocal GenBetaMoving
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- The opposite-edge regular block uses the one-endpoint GenBeta chart
with power fixed at one. Shape coordinates are (subunit, regular).
No condition greater than two is imposed on the held opposite shape. -/
noncomputable def truth (a b : ℝ) : V := WithLp.toLp 2 ![1,b,a]

theorem truth_mem {a b : ℝ} (ha : 0<a) (hb : 0<b) : truth a b∈positiveDomain :=
  ⟨one_pos,hb,ha⟩

noncomputable def betaSample {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (law (truth a b))) : IIDSample P (betaMeasure a b) := by
  have H := NSBetaOneEdge.datum_law (truth_mem ha hb) (show truth a b 0=1 from rfl) 1 0 true
  have E : (law (truth a b)).map (fun y ↦ 1-exp (-exp y))=betaMeasure a b := by
    have he : (fun y ↦ NSBetaOneEdge.datum 1 0 y true)=(fun y ↦ 1-exp (-exp y)) := by
      funext y; simp [NSBetaOneEdge.datum]
    rw [he] at H
    simpa [truth,NSBetaJoint.betaMeasure_reflect hb ha] using H
  exact E ▸ Threshold.mapSample s (fun y ↦ 1-exp (-exp y)) (by fun_prop)

/-- Quadratic expansion before the subunit extreme is plugged in. The
information already includes the regular opposite endpoint and its
cross-information with both shape scores. -/
theorem majorant_quadratic {a b : ℝ} (ha : 2<a) (hb : 0<b)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (law (truth a b)))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    let p := truth a b
    let A := Held.includeCoordinates e
    let I := (jointInformation p).submatrix e e
    Tendsto (fun n ↦ P {w | ∃ v : F, ‖v‖≤M ∧
      ε≤|sampleLogLikelihood s (upper 0) n w (report 0 p+(sqrt (n:ℝ))⁻¹•A v)-
        sampleLogLikelihood s (upper 0) n w (report 0 p)-
        ⟪normalizedScore s (fun y ↦ A.adjoint (upperScore 0 y (report 0 p))) n w,v⟫+
        ⟪op I v,v⟫/2|}) atTop (𝓝 0) := by
  dsimp only
  let p := truth a b
  have hp := truth_mem (show 0<a by linarith) hb
  have hreg : 2<p 2 := ha
  let := law_isProbabilityMeasure hp
  let A := Held.includeCoordinates e
  let h := localData hp hreg 0
  let u := (0:F)
  let H := Held.relative_restrict h A (Held.includeCoordinates_isometry e) u
  have Hm := Held.relative_mean_hessian_restrict h A (upperMeanHessian hp hreg 0)
  have mom := Held.scoreMoments_restrict (upperScoreMoments hp hreg 0) A
    (Held.includeCoordinates_isometry e).injective
  let info := Face.matrixInformation mom.posDef
  have hQ := SupportRelativeQuadratic.uniform_quadratic H s (op (Held.information A (jointInformation p)))
    info.symmetric Hm M ε hM hε
  have he : (Held.point A (interiorPoint hp hreg 0) u).truth=0 := rfl
  have hc (v : F) : Held.chart A (report 0 p) u v = report 0 p+A v := by simp [Held.chart,u]
  simpa only [H,A,p,he,Held.point,interiorPoint,Held.chart,u,sub_zero,zero_add,add_zero,map_zero,map_smul,
    Held.includeCoordinates_information,sampleLogLikelihood] using hQ


local notation "B" => EuclideanSpace ℝ (Fin 2)

theorem uniform_adjust_ball {p : B} (ha : 0<p 0) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ∃ (u : ℝ) (q : B),
      |u|≤M/sqrt (n:ℝ) ∧ ‖q-p‖≤M/sqrt (n:ℝ) ∧
      ε≤|NSBetaConditionalOppositeCritical.adjust p q n
        (NSBetaConditionalOppositeCritical.data p ha hb s n w) u|}) atTop (𝓝 0) := by
  let e : Fin 2 ↪ Fin 2 := Function.Embedding.refl _
  have H := NSBetaConditionalOppositeCritical.uniform_adjust ha hb hb1 e s M ε hM hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  rintro w ⟨u,q,hu,hq,herr⟩
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let v := sqrt (n:ℝ) • (q-p)
  have hv : ‖v‖≤M := by
    rw [show ‖v‖=sqrt (n:ℝ)*‖q-p‖ by simp [v,norm_smul,abs_of_pos hs]]
    exact (mul_le_mul_of_nonneg_left hq hs.le).trans_eq (by field_simp)
  have hA : Held.includeCoordinates e v=v := by
    ext i
    exact Held.includeCoordinates_free e v i
  have he : NSBetaCriticalJoint.nuisance p e n v=q := by
    unfold NSBetaCriticalJoint.nuisance
    rw [hA]
    dsimp only [v]
    rw [smul_smul,inv_mul_cancel₀ hs.ne',one_smul,add_sub_cancel]
  refine ⟨(u,v),hu,hv,?_⟩
  rw [he]
  exact herr


noncomputable def betaTruth (a b : ℝ) : B := WithLp.toLp 2 ![a,b]

noncomputable def candidate (a b : ℝ) (e : Fin k ↪ Fin 4) (n : ℕ) (v : F) : W :=
  report 0 (truth a b)+(sqrt (n:ℝ))⁻¹•Held.includeCoordinates e v

noncomputable def betaShape (q : W) : B := WithLp.toLp 2 ![q 3,q 2]

noncomputable def displacement (q : W) := exp (-q 0)-1

theorem window_bound (a b : ℝ) (e : Fin k ↪ Fin 4) (M : ℝ) (hM : 0<M) :
    ∀ᶠ n : ℕ in atTop, ∀ v : F,‖v‖≤M →
      |displacement (candidate a b e n v)|≤2*M/sqrt (n:ℝ) ∧
      ‖betaShape (candidate a b e n v)-betaTruth a b‖≤2*M/sqrt (n:ℝ) := by
  have hs := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop M),eventually_gt_atTop (0:ℕ)] with n hN hn v hv
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let q := candidate a b e n v
  have hq (i : Fin 4) : |q i-(report 0 (truth a b)) i|≤M/sqrt (n:ℝ) := by
    have H := PiLp.norm_apply_le (Held.includeCoordinates e v) i
    rw [Real.norm_eq_abs,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v] at H
    change |(report 0 (truth a b)) i+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v i-
      (report 0 (truth a b)) i|≤_
    rw [add_sub_cancel_left,abs_mul,abs_of_pos (inv_pos.mpr hs0)]
    simpa only [div_eq_inv_mul] using mul_le_mul_of_nonneg_left (H.trans hv) (inv_nonneg.mpr hs0.le)
  have hq0 : |q 0|≤M/sqrt (n:ℝ) := by simpa [report_zero] using hq 0
  have hM1 : M/sqrt (n:ℝ)≤1 := (div_le_iff₀ hs0).mpr (by simpa using hN.le)
  constructor
  · unfold displacement
    have H := Real.abs_exp_sub_one_le (x := -q 0) (by rw [abs_neg]; exact hq0.trans hM1)
    rw [abs_neg] at H
    exact H.trans (by rw [mul_div_assoc]; gcongr)
  · have H0 : |q 3-a|≤M/sqrt (n:ℝ) := hq 3
    have H1 : |q 2-b|≤M/sqrt (n:ℝ) := hq 2
    have H2 : ‖betaShape q-betaTruth a b‖≤2*(M/sqrt (n:ℝ)) := by
      rw [EuclideanSpace.norm_eq,Fin.sum_univ_two]
      change sqrt (‖q 3-a‖^2+‖q 2-b‖^2)≤_
      rw [Real.norm_eq_abs,Real.norm_eq_abs]
      apply (sqrt_le_iff).mpr
      refine ⟨by positivity,?_⟩
      nlinarith [pow_le_pow_left₀ (abs_nonneg (q 3-a)) H0 2,
        pow_le_pow_left₀ (abs_nonneg (q 2-b)) H1 2]
    simpa [mul_div_assoc] using H2

noncomputable def conditionalMajorant {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (law (truth a b)))
    (n : ℕ) (w : Ω) (v : F) : ℝ :=
  let q := candidate a b e n v
  sampleLogLikelihood s (upper 0) n w q-
    sampleLogLikelihood s (upper 0) n w (report 0 (truth a b))+
    NSBetaConditionalOppositeCritical.adjust (betaTruth a b) (betaShape q) n
      (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha hb (betaSample ha hb s) n w)
      (displacement q)

theorem uniform_conditional_majorant {a b : ℝ} (ha : 2<a) (hb : 0<b) (hb1 : b≤1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (law (truth a b))) (M ε : ℝ)
    (hM : 0<M) (hε : 0<ε) :
    let ha0 : 0<a := by linarith
    let p := truth a b
    let A := Held.includeCoordinates e
    let I := (jointInformation p).submatrix e e
    Tendsto (fun n ↦ P {w | ∃ v : F, ‖v‖≤M ∧
      ε≤|conditionalMajorant ha0 hb e s n w v-
        ⟪normalizedScore s (fun y ↦ A.adjoint (upperScore 0 y (report 0 p))) n w,v⟫+
        ⟪op I v,v⟫/2|}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<a := by linarith
  let t := betaSample ha0 hb s
  let p := truth a b
  let A := Held.includeCoordinates e
  let I := (jointInformation p).submatrix e e
  have H1 := majorant_quadratic ha hb e s M (ε/2) hM (by positivity)
  have H2 := uniform_adjust_ball (p:=betaTruth a b) ha0 hb hb1 t (2*M) (ε/2) (by positivity) (by positivity)
  have H := H1.add H2
  simp only [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [window_bound a b e M hM] with n hN
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  let q := candidate a b e n v
  let D := sampleLogLikelihood s (upper 0) n w q-sampleLogLikelihood s (upper 0) n w (report 0 p)-
    ⟪normalizedScore s (fun y ↦ A.adjoint (upperScore 0 y (report 0 p))) n w,v⟫+
    ⟪op I v,v⟫/2
  let E := NSBetaConditionalOppositeCritical.adjust (betaTruth a b) (betaShape q) n
      (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha0 hb t n w) (displacement q)
  have hd : |D|<ε/2 := lt_of_not_ge fun h ↦ hbad (Or.inl ⟨v,hv,h⟩)
  have he : |E|<ε/2 := lt_of_not_ge fun h ↦ hbad (Or.inr ⟨displacement q,betaShape q,(hN v hv).1,(hN v hv).2,h⟩)
  have hf : ε≤|D+E| := by
    convert herr using 2
    unfold D E conditionalMajorant
    dsimp [p,A,I,q,t]
    ring <;> rfl
  linarith [abs_add_le D E]

end Asymptotics.NSBetaRegularOpposite
