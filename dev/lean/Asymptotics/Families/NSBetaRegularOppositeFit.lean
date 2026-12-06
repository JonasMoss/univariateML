module

public import Asymptotics.Families.NSBetaRegularOpposite
public import Asymptotics.Families.NSBetaConditionalOppositeCriticalFit
public import Asymptotics.Families.GenBetaConditionalFreeFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaRegularOppositeFit
open NSBetaRegularOpposite GenBetaMoving
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
abbrev Data (n : ℕ) := (Fin n→ℝ)×(ℝ×ℝ×ℝ)

noncomputable def clip (a b : ℝ) (q : W) : W :=
  WithLp.toLp 2 ![q 0,max (1/2) (q 1),max (b/2) (q 2),max (a/2) (q 3)]

theorem clip_continuous (a b : ℝ) : Continuous (clip a b) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 0
  · exact continuous_const.max (PiLp.continuous_apply 2 _ 1)
  · exact continuous_const.max (PiLp.continuous_apply 2 _ 2)
  · exact continuous_const.max (PiLp.continuous_apply 2 _ 3)

theorem clip_positive {a b : ℝ} (ha : 0<a) (hb : 0<b) (q : W) :
    tail (clip a b q)∈GenBetaPowerLocal.positiveDomain :=
  ⟨(by norm_num : 0<(1:ℝ)/2).trans_le (le_max_left _ _),
    (half_pos hb).trans_le (le_max_left _ _),(half_pos ha).trans_le (le_max_left _ _)⟩

theorem upper_continuous_comp {T : Type*} [TopologicalSpace T]
    {y : T→ℝ} {q : T→W} (hy : Continuous y) (hq : Continuous q)
    (hpos : ∀ x,tail (q x)∈GenBetaPowerLocal.positiveDomain) :
    Continuous (fun x ↦ upper 0 (y x) (q x)) := by
  let h (x : T) := exp (y x)/2
  let d (x : T) := exp (y x)-q x 0
  have hh : Continuous h := (continuous_exp.comp hy).div_const _
  have hd : Continuous d := (continuous_exp.comp hy).sub ((PiLp.continuous_apply 2 _ 0).comp hq)
  have hG : Continuous (fun x : T ↦ G0 0 (y x) (q x 0)) := by
    unfold G0 Frechet.smoothGap gap ParetoClanThreshold.gap
    simp only [zero_add]
    have H : Continuous (fun x : T ↦ (1-d x/h x)^(5/2:ℝ)) :=
      (continuous_const.sub (hd.div hh (fun x ↦ (half_pos (exp_pos _)).ne'))).rpow_const
        (fun _ ↦ Or.inr (by norm_num))
    change Continuous (fun x : T ↦ d x+h x*(1-d x/h x)^(5/2:ℝ))
    exact hd.add (hh.mul H)
  have hlog : Continuous (fun x : T ↦ obs 0 (y x) (q x)) :=
    hG.log (fun x ↦ (G0_pos _ _ _).ne')
  exact (GenBetaConditionalFreeFit.logDensity_continuous_comp hlog (tail_continuous.comp hq) hpos).sub hlog

noncomputable def clippedRegular (a b : ℝ) (e : Fin k ↪ Fin 4) (n : ℕ)
    (d : Fin n→ℝ) (v : F) :=
  let q := clip a b (candidate a b e n v)
  ∑ i, (upper 0 (d i) q-upper 0 (d i) (report 0 (truth a b)))

noncomputable def clippedAdjust (a b : ℝ) (e : Fin k ↪ Fin 4) (n : ℕ)
    (d : ℝ×ℝ×ℝ) (v : F) :=
  let q := clip a b (candidate a b e n v)
  let A := q 3
  let B := q 2
  let m := max 0 (min (1/4) d.2.2)
  let u := max (-1/4) (min (1/4) (displacement q))
  (A-a)*d.1+(B-b)*d.2.1+(Beta.logPartition (A,B)-NSBetaConditionalJoint.partition (betaTruth a b))+
    (-(A-1)*(log (1-m+u)-log (1-m))+
      (B+A-1)*(log (1+u)-((n:ℝ)-1)*(log (1-m+u)-log (1-m)-log (1+u))))

noncomputable def clipped (a b : ℝ) (e : Fin k ↪ Fin 4) (n : ℕ) (d : Data n) (v : F) :=
  clippedRegular a b e n d.1 v+clippedAdjust a b e n d.2 v

theorem candidate_continuous (a b : ℝ) (e : Fin k ↪ Fin 4) (n : ℕ) :
    Continuous (candidate a b e n) := by unfold candidate; fun_prop

theorem clippedRegular_continuous {a b : ℝ} (ha : 0<a) (hb : 0<b) (e : Fin k ↪ Fin 4) (n : ℕ) :
    Continuous (fun x : (Fin n→ℝ)×F ↦ clippedRegular a b e n x.1 x.2) := by
  let T := (Fin n→ℝ)×F
  let q (x : T) := clip a b (candidate a b e n x.2)
  have hq : Continuous q := (clip_continuous a b).comp ((candidate_continuous a b e n).comp continuous_snd)
  unfold clippedRegular
  apply continuous_finsetSum
  intro i _
  have hy : Continuous (fun x : T ↦ x.1 i) := (continuous_apply i).comp continuous_fst
  exact (upper_continuous_comp hy hq (fun x ↦ clip_positive ha hb _)).sub
    (upper_continuous_comp hy continuous_const (fun _ ↦ by
      rw [report_tail]; exact truth_mem ha hb))

theorem clippedAdjust_continuous {a b : ℝ} (ha : 0<a) (hb : 0<b) (e : Fin k ↪ Fin 4) (n : ℕ) :
    Continuous (fun x : (ℝ×ℝ×ℝ)×F ↦ clippedAdjust a b e n x.1 x.2) := by
  let T := (ℝ×ℝ×ℝ)×F
  let q (x : T) := clip a b (candidate a b e n x.2)
  let m (x : T) := max 0 (min (1/4) x.1.2.2)
  let u (x : T) := max (-1/4) (min (1/4) (displacement (q x)))
  have hq : Continuous q := (clip_continuous a b).comp ((candidate_continuous a b e n).comp continuous_snd)
  have hm : Continuous m := continuous_const.max (continuous_const.min continuous_fst.snd.snd)
  have hu : Continuous u := continuous_const.max (continuous_const.min
    ((continuous_exp.comp ((PiLp.continuous_apply 2 _ 0).comp hq).neg).sub continuous_const))
  exact NSBetaConditionalOppositeCriticalFit.continuous_adjust_raw (betaTruth a b) n
    (fun x : T ↦ q x 3) (fun x : T ↦ q x 2) (fun x : T ↦ x.1.1) (fun x : T ↦ x.1.2.1) m u
    ((PiLp.continuous_apply 2 _ 3).comp hq) ((PiLp.continuous_apply 2 _ 2).comp hq)
    continuous_fst.fst continuous_fst.snd.fst hm hu
    (fun x ↦ (half_pos ha).trans_le (le_max_left _ _)) (fun x ↦ (half_pos hb).trans_le (le_max_left _ _))
    (fun x ↦ max_le (by norm_num) (min_le_left _ _)) (fun x ↦ le_max_left _ _)

theorem clipped_continuous {a b : ℝ} (ha : 0<a) (hb : 0<b) (e : Fin k ↪ Fin 4) (n : ℕ) :
    Continuous (fun x : Data n×F ↦ clipped a b e n x.1 x.2) := by
  have H := (clippedRegular_continuous ha hb e n).comp
    (continuous_fst.fst.prodMk continuous_snd : Continuous (fun x : Data n×F ↦ (x.1.1,x.2)))
  have H' := (clippedAdjust_continuous ha hb e n).comp
    (continuous_fst.snd.prodMk continuous_snd : Continuous (fun x : Data n×F ↦ (x.1.2,x.2)))
  exact H.add H'

noncomputable def data' {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (GenBetaPowerLocal.law (truth a b)))
    (n : ℕ) (w : Ω) : Data n :=
  ((fun i ↦ s.obs i w),NSBetaConditionalOppositeCritical.data (betaTruth a b) ha hb (betaSample ha hb s) n w)

theorem data'_measurable {a b : ℝ} (ha : 0<a) (hb : 0<b) (s : IIDSample P (GenBetaPowerLocal.law (truth a b)))
    (n : ℕ) : AEMeasurable (data' ha hb s n) P :=
  (AEMeasurable.of_eval fun (i : Fin n) ↦ (s.law i.val).aemeasurable).prodMk
    (NSBetaConditionalOppositeCritical.data_measurable (betaTruth a b) ha hb (betaSample ha hb s) n)


theorem clip_eq_uniform {a b : ℝ} (ha : 0<a) (hb : 0<b) (e : Fin k ↪ Fin 4)
    (M : ℝ) (hM : 0<M) :
    ∀ᶠ n : ℕ in atTop, ∀ v : F,‖v‖≤M → clip a b (candidate a b e n v)=candidate a b e n v := by
  let δ := min (1/2) (min (a/2) (b/2))
  have hδ : 0<δ := lt_min (by norm_num) (lt_min (half_pos ha) (half_pos hb))
  have hs := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/δ)),eventually_gt_atTop (0:ℕ)] with n hN hn v hv
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let q := candidate a b e n v
  have hq (i : Fin 4) : |q i-(report 0 (truth a b)) i|≤M/sqrt (n:ℝ) := by
    have H := PiLp.norm_apply_le (Held.includeCoordinates e v) i
    rw [Real.norm_eq_abs,(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v] at H
    change |(report 0 (truth a b)) i+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v i-
      (report 0 (truth a b)) i|≤_
    rw [add_sub_cancel_left,abs_mul,abs_of_pos (inv_pos.mpr hs0)]
    simpa only [div_eq_inv_mul] using mul_le_mul_of_nonneg_left (H.trans hv) (inv_nonneg.mpr hs0.le)
  change M/δ<sqrt (n:ℝ) at hN
  have hMδ : M/sqrt (n:ℝ)<δ := (div_lt_iff₀ hs0).mpr (by
    have H := (div_lt_iff₀ hδ).mp hN
    linarith)
  have h1 : (1:ℝ)/2≤q 1 := by
    have H : |q 1-1|≤M/sqrt (n:ℝ) := hq 1
    have hh : δ≤1/2 := min_le_left _ _
    linarith [neg_le_abs (q 1-1)]
  have h2 : b/2≤q 2 := by
    have H : |q 2-b|≤M/sqrt (n:ℝ) := hq 2
    have hh : δ≤b/2 := (min_le_right _ _).trans (min_le_right _ _)
    linarith [neg_le_abs (q 2-b)]
  have h3 : a/2≤q 3 := by
    have H : |q 3-a|≤M/sqrt (n:ℝ) := hq 3
    have hh : δ≤a/2 := (min_le_right _ _).trans (min_le_left _ _)
    linarith [neg_le_abs (q 3-a)]
  change clip a b q=q
  ext i
  fin_cases i
  · rfl
  · exact max_eq_right h1
  · exact max_eq_right h2
  · exact max_eq_right h3

theorem clip_eq_probability {a b : ℝ} (ha : 0<a) (hb : 0<b) (hb1 : b≤1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) (M : ℝ)
    (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      clipped a b e n (data' ha hb s n w) v ≠ conditionalMajorant ha hb e s n w v}) atTop (𝓝 0) := by
  let t := betaSample ha hb s
  have H := NSBetaConditionalOppositeCriticalFit.minimum_small (p:=betaTruth a b) ha hb hb1 t
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  have hs := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [clip_eq_uniform ha hb e M hM,window_bound a b e M hM,
    hs.eventually (eventually_gt_atTop (8*M))] with n hclip hwin hN
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  have hm : 0≤(NSBetaConditionalOppositeCritical.data (betaTruth a b) ha hb t n w).2.2 ∧
      (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha hb t n w).2.2≤1/4 :=
    not_not.mp hbad
  have hU : |displacement (candidate a b e n v)|≤1/4 :=
    (hwin v hv).1.trans ((div_le_iff₀ (show 0<sqrt (n:ℝ) by linarith [show 8*M<sqrt (n:ℝ) from hN])).mpr
      (by linarith [show 8*M<sqrt (n:ℝ) from hN]))
  apply herr
  unfold clipped clippedRegular clippedAdjust data' conditionalMajorant
  dsimp only
  dsimp only [t] at hm
  erw [hclip v hv,min_eq_right hm.2,max_eq_right hm.1,min_eq_right (abs_le.mp hU).2,
    max_eq_right (show (-1:ℝ)/4≤_ by linarith [(abs_le.mp hU).1])]
  unfold sampleLogLikelihood NSBetaConditionalOppositeCritical.adjust
    NSBetaConditionalOpposite.correction NSBetaConditionalJoint.partition
  rw [← Finset.sum_sub_distrib,← Fin.sum_univ_eq_sum_range]
  rfl

noncomputable def regScore (a b : ℝ) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) :=
  normalizedScore s (fun y ↦ (Held.includeCoordinates e).adjoint (upperScore 0 y (report 0 (truth a b))))

noncomputable def information (a b : ℝ) (e : Fin k ↪ Fin 4) := (jointInformation (truth a b)).submatrix e e

noncomputable def oracle (a b : ℝ) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) (n : ℕ) (w : Ω) :=
  op (information a b e)⁻¹ (regScore a b e s n w)

noncomputable def quadratic (a b : ℝ) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) (n : ℕ) (w : Ω) (v : F) :=
  ⟪regScore a b e s n w,v⟫-⟪op (information a b e) v,v⟫/2

theorem moments {a b : ℝ} (ha : 2<a) (hb : 0<b) (e : Fin k ↪ Fin 4) :
    ScoreMoments (GenBetaPowerLocal.law (truth a b))
      (fun y ↦ (Held.includeCoordinates e).adjoint (upperScore 0 y (report 0 (truth a b))))
      (information a b e) := by
  have hp := truth_mem (show 0<a by linarith) hb
  have H := Held.scoreMoments_restrict (upperScoreMoments hp (show 2<truth a b 2 from ha) 0)
    (Held.includeCoordinates e) (Held.includeCoordinates_isometry e).injective
  simpa only [information,Held.includeCoordinates_information] using H

theorem quadratic_gap {a b : ℝ} (ha : 2<a) (hb : 0<b) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) :
    ∃ κ>0,∀ n w v,κ*‖v-oracle a b e s n w‖^2≤quadratic a b e s n w (oracle a b e s n w)-quadratic a b e s n w v := by
  let I := information a b e
  let J := op I
  have hI := (moments ha hb e).posDef
  let H := Face.matrixInformation hI
  refine ⟨H.curvature/2,half_pos H.positive,?_⟩
  intro n w v
  let o := oracle a b e s n w
  have hB : J o=regScore a b e s n w := by
    unfold J o oracle
    change op I (op I⁻¹ (regScore a b e s n w))=_
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I
      ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have hEq : quadratic a b e s n w o-quadratic a b e s n w v=⟪J (v-o),v-o⟫/2 := by
    unfold quadratic
    rw [← hB]
    simp only [map_sub,inner_sub_left,inner_sub_right]
    rw [H.symmetric v o]
    ring
  rw [hEq]
  linarith [H.lower (v-o)]

theorem exists_fit {a b : ℝ} (ha : 2<a) (hb : 0<b) (hb1 : b≤1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) :
    let ha0 : 0<a := by linarith
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (multivariateGaussian 0 (information a b e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (conditionalMajorant ha0 hb e s n w) (m n w)}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<a := by linarith
  let := GenBetaPowerLocal.law_isProbabilityMeasure (truth_mem ha0 hb)
  have horacle := (moments ha hb e).inverse_information_clt s
  have horacle' : TendstoInDistribution (oracle a b e s) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information a b e)⁻¹) := horacle
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha0 hb e n)
  let o := oracle a b e s
  let m n w := select n (data' ha0 hb s n w,o n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data'_measurable ha0 hb s n).prodMk ((horacle'.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap ha hb e s
  let L := conditionalMajorant ha0 hb e s
  let C n w := clipped a b e n (data' ha0 hb s n w)
  have heq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ C n w v≠L n w v}) atTop (𝓝 0) :=
    clip_eq_probability ha0 hb hb1 e s M hM
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ v,‖v‖≤M ∧ δ≤|C n w v-quadratic a b e s n w v|}) atTop (𝓝 0) := by
    have H := (uniform_conditional_majorant ha hb hb1 e s M δ hM hδ).add (heq M hM)
    rw [zero_add] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
    intro n
    apply le_trans (measure_mono ?_) (measure_union_le _ _)
    rintro w ⟨v,hv,herr⟩
    by_cases h : C n w v=L n w v
    · left; refine ⟨v,hv,?_⟩
      have H : δ≤|L n w v-quadratic a b e s n w v| := by rw [← h]; exact herr
      convert H using 2
      unfold quadratic
      ring <;> rfl
    · right; exact ⟨v,hv,h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic a b e s)
    (o:=o) (m:=m) (boundedInProbability_of_limit horacle') hκ hgap hexp heq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data' ha0 hb s n w) (o n w) 1 zero_lt_one)
  exact ⟨m,hm,limit_of_sub_tendstoInMeasure horacle' hm H.1,H.2⟩

end Asymptotics.NSBetaRegularOppositeFit
