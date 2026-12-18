module

public import Asymptotics.Endpoint.TriangFaceRates
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The actual centered inverse-distance characteristic mark on the critical
scale, not an ordinary L² score. -/
@[expose] noncomputable def faceChar (a b u : ℝ) (n : ℕ) (x : ℝ) : ℂ :=
  phase (u*((x-a)⁻¹-2/(b-a))/rate n)

theorem faceChar_measurable (a b u : ℝ) (n : ℕ) : Measurable (faceChar a b u n) := by
  unfold faceChar
  exact phase_measurable.comp (by fun_prop)

theorem faceChar_norm (a b u : ℝ) (n : ℕ) (x : ℝ) : ‖faceChar a b u n x‖=1 := by
  unfold faceChar
  exact norm_phase _

theorem faceChar_prod {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b))) (u : ℝ) (n : ℕ) (ω : Ω) :
    (∏ i ∈ Finset.range n,faceChar a b u n (s.obs i ω)) =
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) := by
  rw [face_score_exact hab]
  have he (S : Finset ℕ) : (∏ i ∈ S,faceChar a b u n (s.obs i ω)) =
      phase (∑ i ∈ S,u*((s.obs i ω-a)⁻¹-2/(b-a))/rate n) := by
    classical
    induction S using Finset.induction_on with
    | empty => simp [phase]
    | @insert i S hi ih =>
      rw [Finset.prod_insert hi,Finset.sum_insert hi,ih,faceChar,phase_add]
  rw [he]
  congr 1
  rw [← Finset.sum_div,← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul]
  ring

theorem faceChar_mean {a b : ℝ} (hab : a<b) (u : ℝ) :
    Tendsto (fun n ↦ ∫ x,faceChar a b u n x ∂law (a,b,b)) atTop (𝓝 1) := by
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  have hf (n : ℕ) : AEStronglyMeasurable (faceChar a b u n) (law (a,b,b)) :=
    (faceChar_measurable a b u n).aestronglyMeasurable
  have hb (n : ℕ) : ∀ᵐ x ∂law (a,b,b), ‖faceChar a b u n x‖≤(1:ℝ) :=
    ae_of_all _ fun x ↦ (faceChar_norm a b u n x).le
  have hl : ∀ᵐ x ∂law (a,b,b), Tendsto (fun n ↦ faceChar a b u n x) atTop (𝓝 (1:ℂ)) := by
    apply ae_of_all
    intro x
    have h := criticalRate_atTop.inv_tendsto_atTop.const_mul (u*((x-a)⁻¹-2/(b-a)))
    have h' : Tendsto (fun n ↦ u*((x-a)⁻¹-2/(b-a))/rate n) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,rate,criticalRate] using h
    have hc : Continuous phase := by unfold phase; fun_prop
    have hh := hc.continuousAt (x := (0:ℝ)) |>.tendsto.comp h'
    change Tendsto (phase ∘ _) atTop (𝓝 (1:ℂ))
    simpa only [phase,Complex.ofReal_zero,mul_zero,Complex.exp_zero] using hh
  simpa using tendsto_integral_of_dominated_convergence (fun _ : ℝ ↦ (1:ℝ)) hf
    (integrable_const 1) hb hl

/-- The finite-sample rare-window error tends to zero at the critical
rate. On the upper window the inverse left distance is bounded;
the critical score needs no finite second moment. -/
theorem face_rare_char {a b : ℝ} (hab : a<b) (M : ℝ) (hM : 0<M) (u : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (∫ x in Ioi (b-M/(n:ℝ)),
      ‖faceChar a b u n x-∫ y,faceChar a b u n y ∂law (a,b,b)‖ ∂law (a,b,b)))
      atTop (𝓝 0) := by
  let ν := law (a,b,b)
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let B (n : ℕ) := Ioi (b-M/(n:ℝ))
  let g := faceChar a b u
  let A n := ∫ x,g n x ∂ν
  let C n := 4*|u|/d/rate n+‖A n-1‖
  have hA := (faceChar_mean hab u).sub (tendsto_const_nhds (x:=(1:ℂ)))
  have hAn : Tendsto (fun n ↦ ‖A n-1‖) atTop (𝓝 0) := by
    simpa [A,g,ν] using hA.norm
  have hC : Tendsto C atTop (𝓝 0) := by
    have h := (criticalRate_atTop.inv_tendsto_atTop.const_mul (4*|u|/d)).add hAn
    simpa [C,rate,criticalRate,div_eq_mul_inv] using h
  have hbound := hC.const_mul (2*M/d)
  simp only [mul_zero] at hbound
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbound
  · exact Eventually.of_forall fun _ ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ norm_nonneg _)
  · have hninf := tendsto_natCast_atTop_atTop (R := ℝ)
    have hrinf : Tendsto rate atTop atTop := criticalRate_atTop
    filter_upwards [eventually_gt_atTop (0:ℕ),hninf.eventually (eventually_ge_atTop (2*M/d)),
      hrinf.eventually (eventually_gt_atTop 0)] with n hn hnM hr
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hshort : M/(n:ℝ)≤d/2 := by
      apply (div_le_iff₀ hn').mpr
      have h := (div_le_iff₀ hd).mp hnM
      nlinarith
    have hpoint (x : ℝ) (hx : x∈B n) : ‖g n x-1‖≤4*|u|/d/rate n := by
      have hx' : b-M/(n:ℝ)<x := hx
      have hxa : d/2≤x-a := by dsimp [d] at *; linarith
      have hxp : 0<x-a := (half_pos hd).trans_le hxa
      have hinv : (x-a)⁻¹≤2/d := by
        exact ((inv_le_inv₀ hxp (half_pos hd)).mpr hxa).trans_eq (by ring)
      have h := phase_bound (u*((x-a)⁻¹-2/d)/rate n)
      change ‖g n x-1‖≤_
      apply h.trans
      rw [abs_div,abs_of_pos hr,abs_mul]
      have h' := (abs_sub _ _).trans (add_le_add
        (show |(x-a)⁻¹|≤2/d by rwa [abs_of_pos (inv_pos.mpr hxp)])
        (show |2/d|≤2/d by rw [abs_of_nonneg (by positivity)]))
      apply div_le_div_of_nonneg_right _ hr.le
      exact (mul_le_mul_of_nonneg_left h' (abs_nonneg u)).trans_eq (by ring)
    have hg : Integrable (g n) ν :=
      ⟨(faceChar_measurable a b u n).aestronglyMeasurable,
        HasFiniteIntegral.of_bounded (ae_of_all _ fun x ↦ (faceChar_norm a b u n x).le)⟩
    have hI : (∫ x in B n,‖g n x-A n‖ ∂ν)≤ν.real (B n)*C n := by
      calc
        _ ≤ ∫ x in B n,C n ∂ν := by
          apply integral_mono_ae (hg.sub (integrable_const (A n))).norm.integrableOn
            (integrable_const (C n))
          filter_upwards [ae_restrict_mem (μ:=ν) (measurableSet_Ioi : MeasurableSet (B n))] with x hx
          have hh := norm_sub_le (g n x-1) (A n-1)
          rw [show g n x-1-(A n-1)=g n x-A n by ring] at hh
          exact hh.trans (add_le_add (hpoint x hx) le_rfl)
        _ = _ := by rw [integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]; rfl
    have hmass : (n:ℝ)*ν.real (B n)≤2*M/d := by
      have hh := mul_le_mul_of_nonneg_left (face_tail_mass_upper hab (show 0≤M/(n:ℝ) by positivity)) hn'.le
      dsimp [ν,B,d]
      exact hh.trans_eq (by field_simp)
    change (n:ℝ)*(∫ x in B n,‖g n x-A n‖ ∂ν)≤(2*M/d)*C n
    exact (mul_le_mul_of_nonneg_left hI hn'.le).trans
      ((by rw [← mul_assoc] : (n:ℝ)*(ν.real (B n)*C n)=(n:ℝ)*ν.real (B n)*C n).le.trans
        (mul_le_mul_of_nonneg_right hmass (by dsimp [C]; positivity)))

/-- Factorization for every measurable finite upper-window mark threshold
whose marginal probability converges. Uses the actual critical score
and RareWindowMixed, so it is not an ordinary-score approximation. -/
theorem face_window_mixed_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M)
    (w : ℕ → ℝ → ℝ) (hw : ∀ n, Measurable (w n))
    (hz : ∀ (n : ℕ) x, x∉Ioi (b-M/(n:ℝ)) → w n x=0)
    (t : ℕ → ℝ) (q : ℝ)
    (hq : Tendsto (fun n ↦ P.real {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)})
        atTop (𝓝 q)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u)) := by
  let ν := law (a,b,b)
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let g := faceChar a b u
  let A n := ∫ x,g n x ∂ν
  let E n := {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)}
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0
  let Q := gaussianReal 0 (1/(b-a)^2).toNNReal
  have hclt : TendstoInDistribution S atTop id (fun _ ↦ P) Q := by
    simpa only [S,Q,mul_zero,rate] using collision_right_critical_score hab s 0
  have hcf := hclt.tendsto_charFun u
  rw [Measure.map_id] at hcf
  have hpow : Tendsto (fun n ↦ (A n)^n) atTop (𝓝 (charFun Q u)) := by
    apply hcf.congr
    intro n
    rw [charFun_apply_real,integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    have he : (fun ω ↦ Complex.exp ((u:ℂ)*(S n ω:ℂ)*Complex.I)) = fun ω ↦ phase (u*S n ω) := by
      funext ω
      unfold phase
      rw [Complex.ofReal_mul,mul_comm Complex.I]
    rw [he]
    dsimp only [S]
    simp_rw [← faceChar_prod hab s u n]
    have hh := iid_phase_power s (k := fun x ↦ u*((x-a)⁻¹-2/(b-a))/rate n) (by fun_prop) n
    have hp (ω : Ω) : (∏ i ∈ Finset.range n,faceChar a b u n (s.obs i ω)) =
        phase (∑ i ∈ Finset.range n,u*((s.obs i ω-a)⁻¹-2/(b-a))/rate n) := by
      rw [faceChar_prod hab s u n ω,face_score_exact hab]
      congr 1
      rw [← Finset.sum_div,← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,
        Finset.card_range,nsmul_eq_mul]
      ring
    simp_rw [hp]
    exact hh
  have hprob : Tendsto (fun n ↦ (P.real (E n):ℂ)) atTop (𝓝 (q:ℂ)) :=
    Complex.continuous_ofReal.continuousAt.tendsto.comp hq
  have hmain := hprob.mul hpow
  let z := (q:ℂ)*charFun Q u
  have hdiff := (hmain.sub (tendsto_const_nhds (x:=z))).norm
  rw [sub_self,norm_zero] at hdiff
  have hrare := face_rare_char hab M hM u
  have hsum := hrare.add hdiff
  rw [zero_add] at hsum
  apply (tendsto_iff_norm_sub_tendsto_zero).2
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum
    (fun _ ↦ norm_nonneg _) ?_
  intro n
  have hb := rare_window_mixed_bound s (w n) (g n) (hw n) (faceChar_measurable a b u n)
    (fun x ↦ (faceChar_norm a b u n x).le) (Ioi (b-M/(n:ℝ))) measurableSet_Ioi (hz n) n (t n)
  dsimp only [g] at hb
  simp_rw [faceChar_prod hab s u n] at hb
  let y := ∫ ω in E n, phase (u*S n ω) ∂P
  let x := (P.real (E n):ℂ)*(A n)^n
  change ‖y-z‖≤_
  calc
    _ ≤ ‖y-x‖+‖x-z‖ := by rw [show y-z=(y-x)+(x-z) by ring]; exact norm_add_le _ _
    _ ≤ _ := add_le_add hb le_rfl

/-- Reflection is measure preserving and carries the full face law,
including its boundary density convention. -/
theorem law_neg (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ -x) = law (-b,-a,-c) := by
  apply map_law_of_preserving
  · exact Measure.measurePreserving_neg (volume : Measure ℝ)
  · exact density_neg a b c

@[expose] noncomputable def negSample {a b c : ℝ} (s : IIDSample P (law (a,b,c))) :
    IIDSample P (law (-b,-a,-c)) where
  obs i ω := -s.obs i ω
  independent := s.independent.comp (fun _ x ↦ -x) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x : ℝ ↦ -x) (law (-b,-a,-c)) (law (a,b,c)) from
    ⟨by fun_prop,law_neg a b c⟩).comp (s.law i)

@[expose] def negEstimator (m : EstimatorSequence Ω Param) : EstimatorSequence Ω Param where
  estimate n ω := (-(m.estimate n ω).2.1,-(m.estimate n ω).1,-(m.estimate n ω).2.2)
  measurable_estimate n := by
    have h := m.measurable_estimate n
    fun_prop

theorem neg_globalFits {a b c : ℝ} (s : IIDSample P (law (a,b,c)))
    (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    FaceGlobalFits (negSample s) (negEstimator m) := by
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω hω
  obtain ⟨hd,hmax⟩ := hω
  change (m.estimate n ω).1 < (m.estimate n ω).2.1 ∧
    (m.estimate n ω).1 ≤ (m.estimate n ω).2.2 ∧
    (m.estimate n ω).2.2 ≤ (m.estimate n ω).2.1 at hd
  constructor
  · change -(m.estimate n ω).2.1 < -(m.estimate n ω).1 ∧
      -(m.estimate n ω).2.1 ≤ -(m.estimate n ω).2.2 ∧
      -(m.estimate n ω).2.2 ≤ -(m.estimate n ω).1
    exact ⟨by linarith [hd.1],by linarith [hd.2.2],by linarith [hd.2.1]⟩
  · exact reflect_maximizer hmax

/-- The opposite face inherits the critical marginal by exact reflection. -/
theorem left_face_right_global_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).2.1-b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal) := by
  have h := face_left_global_limit (a := -b) (b := -a) (by linarith) (negSample s)
    (negEstimator m) (neg_globalFits s m hm)
  let f := fun x : ℝ ↦ -x
  have hf : Continuous f := by fun_prop
  have h' := h.continuous_comp hf
  have he : (gaussianReal 0 ((-a- -b)^2).toNNReal).map f = gaussianReal 0 ((b-a)^2).toNNReal := by
    have hf' : f = fun x : ℝ ↦ (-1)*x := by funext x; simp [f]
    rw [hf',gaussianReal_map_const_mul]
    norm_num
    congr 1
    ring_nf
  refine ⟨?_,aemeasurable_id,?_⟩
  · intro n
    have hm' := m.measurable_estimate n
    fun_prop
  ·
    have he' (n : ℕ) (ω : Ω) :
        f (rate n*(((negEstimator m).estimate n ω).1-(-b))) =
          rate n*((m.estimate n ω).2.1-b) := by
      dsimp [f,negEstimator]
      ring
    simpa only [he',Measure.map_id,he,Function.comp_def,id_eq] using h'.tendsto

/-- Finite-window threshold factorization without any convergence
hypothesis on the threshold event itself. -/
theorem face_window_mixed_error {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M)
    (w : ℕ → ℝ → ℝ) (hw : ∀ n, Measurable (w n))
    (hz : ∀ (n : ℕ) x, x∉Ioi (b-M/(n:ℝ)) → w n x=0)
    (t : ℕ → ℝ) (u : ℝ) :
    Tendsto (fun n ↦ ‖(∫ ω in {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)-
      (P.real {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)}:ℂ)*
        (∫ x,faceChar a b u n x ∂law (a,b,b))^n‖) atTop (𝓝 0) := by
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (face_rare_char hab M hM u)
    (fun _ ↦ norm_nonneg _) ?_
  intro n
  have h := rare_window_mixed_bound s (w n) (faceChar a b u n) (hw n) (faceChar_measurable a b u n)
    (fun x ↦ (faceChar_norm a b u n x).le) (Ioi (b-M/(n:ℝ))) measurableSet_Ioi (hz n) n (t n)
  simp_rw [faceChar_prod hab s u n] at h
  exact h

/-- Base-b finite positional representation is injective when all digits
are below b. Used only to encode simultaneous finite box counts as
two scalar mark thresholds. -/
theorem face_count_code_injective {m b : ℕ} (hb : 1<b) {x y : Fin m → ℕ}
    (hx : ∀ j,x j<b) (hy : ∀ j,y j<b)
    (he : (∑ j : Fin m,x j*b^j.val) = ∑ j : Fin m,y j*b^j.val) : x=y := by
  induction m with
  | zero => exact Subsingleton.elim _ _
  | succ m ih =>
    have hex (z : Fin (m+1) → ℕ) :
        (∑ j : Fin (m+1),z j*b^j.val) = z 0+b*(∑ j : Fin m,z j.succ*b^j.val) := by
      rw [Fin.sum_univ_succ]
      simp only [Fin.val_zero,pow_zero,mul_one,Fin.val_succ,pow_succ,Finset.mul_sum]
      congr 1
      apply Finset.sum_congr rfl
      intro j _
      ring
    rw [hex x,hex y] at he
    have hmod := congrArg (fun a ↦ a%b) he
    simp only [Nat.add_mul_mod_self_left] at hmod
    rw [Nat.mod_eq_of_lt (hx 0),Nat.mod_eq_of_lt (hy 0)] at hmod
    have htail : (∑ j : Fin m,x j.succ*b^j.val) = ∑ j : Fin m,y j.succ*b^j.val := by
      have hh : b*(∑ j : Fin m,x j.succ*b^j.val) = b*(∑ j : Fin m,y j.succ*b^j.val) := by
        omega
      exact Nat.eq_of_mul_eq_mul_left (by omega) hh
    have h' := ih (fun j ↦ hx j.succ) (fun j ↦ hy j.succ) htail
    funext j
    refine Fin.cases ?_ (fun i ↦ ?_) j
    · exact hmod
    · exact congrFun h' i

open Classical in
/-- Simultaneous exact finite-window counts factor from the critical
score. Unlike a threshold-event result, this requires no marginal CDF
at either threshold of the encoding. -/
theorem face_finite_count_mixed_error {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M) {m : ℕ}
    (B : ℕ → Fin m → Set ℝ) (hB : ∀ n j,MeasurableSet (B n j))
    (hsub : ∀ (n : ℕ) j,B n j⊆Ioi (b-M/(n:ℝ))) (k : Fin m → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j}
    Tendsto (fun n ↦ ‖(∫ ω in E n,
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)-
      (P.real (E n):ℂ)*(∫ x,faceChar a b u n x ∂law (a,b,b))^n‖)
      atTop (𝓝 0) := by
  classical
  let cnt (n : ℕ) (ω : Ω) (j : Fin m) := ((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card
  let E n := {ω | ∀ j,cnt n ω j=k j}
  let w (n : ℕ) (x : ℝ) := ∑ j : Fin m, if x∈B n j then ((n:ℝ)+1)^j.val else 0
  let code (n : ℕ) (z : Fin m → ℕ) := ∑ j : Fin m,z j*(n+1)^j.val
  let t₁ n := (code n k:ℝ)-1/2
  let t₂ n := (code n k:ℝ)+1/2
  let T (t : ℕ → ℝ) (n : ℕ) := {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)}
  let F (n : ℕ) (ω : Ω) := phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0)
  let A n := (∫ x,faceChar a b u n x ∂law (a,b,b))^n
  have hw (n : ℕ) : Measurable (w n) := by
    unfold w
    apply Finset.measurable_fun_sum
    intro j _
    exact Measurable.ite (hB n j) measurable_const measurable_const
  have hz (n : ℕ) (x : ℝ) (hx : x∉Ioi (b-M/(n:ℝ))) : w n x=0 := by
    unfold w
    apply Finset.sum_eq_zero
    intro j _
    rw [if_neg (fun h ↦ hx (hsub n j h))]
  have hTmeas (t : ℕ → ℝ) (n : ℕ) : NullMeasurableSet (T t n) P := by
    exact nullMeasurableSet_lt aemeasurable_const
      (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (hw n).comp_aemeasurable (s.law i).aemeasurable))
  have hF (n : ℕ) : Integrable (F n) P := by
    have hm : AEMeasurable (F n) P := by
      unfold F
      rw [show (fun ω ↦ phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0)) =
        fun ω ↦ ∏ i ∈ Finset.range n,faceChar a b u n (s.obs i ω) by
          funext ω; exact (faceChar_prod hab s u n ω).symm]
      exact Finset.aemeasurable_fun_prod _ (fun i _ ↦ (faceChar_measurable a b u n).comp_aemeasurable (s.law i).aemeasurable)
    exact ⟨hm.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ fun ω ↦ (norm_phase _).le)⟩
  have hcode (n : ℕ) (ω : Ω) :
      (∑ i ∈ Finset.range n,w n (s.obs i ω)) = (code n (cnt n ω):ℝ) := by
    unfold w code cnt
    rw [Finset.sum_comm]
    push_cast
    apply Finset.sum_congr rfl
    intro j _
    rw [← Finset.sum_filter,Finset.sum_const,nsmul_eq_mul]
  have hN : ∀ᶠ n : ℕ in atTop, ∀ j,k j<n+1 := by
    apply eventually_all.mpr
    intro j
    exact (eventually_ge_atTop (k j)).mono fun n hn ↦ by omega
  have hEq : ∀ᶠ n in atTop, E n=T t₁ n\T t₂ n := by
    filter_upwards [hN,eventually_gt_atTop (0:ℕ)] with n hn hn0
    ext ω
    change (∀ j,cnt n ω j=k j) ↔ (t₁ n<∑ i ∈ Finset.range n,w n (s.obs i ω)) ∧
      ¬(t₂ n<∑ i ∈ Finset.range n,w n (s.obs i ω))
    rw [hcode]
    dsimp only [t₁,t₂]
    constructor
    · intro h
      have h' : cnt n ω=k := funext h
      rw [h']
      constructor <;> linarith
    · rintro ⟨hl,hu⟩
      have he : code n (cnt n ω)=code n k := by
        by_contra h
        rcases lt_or_gt_of_ne h with h' | h'
        · have hh : (code n (cnt n ω):ℝ)+1≤(code n k:ℝ) := by exact_mod_cast h'
          linarith
        · have hh : (code n k:ℝ)+1≤(code n (cnt n ω):ℝ) := by exact_mod_cast h'
          linarith [le_of_not_gt hu]
      have hc (j : Fin m) : cnt n ω j<n+1 :=
        Nat.lt_succ_of_le ((Finset.card_filter_le _ _).trans_eq (Finset.card_range n))
      exact congrFun (face_count_code_injective (by omega) hc hn he)
  have hsubT (n : ℕ) : T t₂ n⊆T t₁ n := by
    intro ω h
    change t₂ n<∑ i ∈ Finset.range n,w n (s.obs i ω) at h
    change t₁ n<∑ i ∈ Finset.range n,w n (s.obs i ω)
    dsimp [t₁,t₂] at *
    linarith
  have h₁ := face_window_mixed_error hab s M hM w hw hz t₁ u
  have h₂ := face_window_mixed_error hab s M hM w hw hz t₂ u
  have hlim := h₁.add h₂
  simp only [add_zero] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
  filter_upwards [hEq] with n hn
  change ‖(∫ ω in E n,F n ω ∂P)-(P.real (E n):ℂ)*A n‖ ≤
    ‖(∫ ω in T t₁ n,F n ω ∂P)-(P.real (T t₁ n):ℂ)*A n‖+
    ‖(∫ ω in T t₂ n,F n ω ∂P)-(P.real (T t₂ n):ℂ)*A n‖
  rw [hn]
  have hint : (∫ ω in T t₁ n\T t₂ n,F n ω ∂P)=
      (∫ ω in T t₁ n,F n ω ∂P)-(∫ ω in T t₂ n,F n ω ∂P) :=
    setIntegral_sdiff₀ (hTmeas t₂ n) (hF n).integrableOn (hsubT n)
  have hprob : P.real (T t₁ n\T t₂ n)=P.real (T t₁ n)-P.real (T t₂ n) := by
    change (P (T t₁ n\T t₂ n)).toReal=(P (T t₁ n)).toReal-(P (T t₂ n)).toReal
    rw [measure_sdiff (hsubT n) (hTmeas t₂ n) (measure_ne_top _ _),
      ENNReal.toReal_sub_of_le (measure_mono (hsubT n)) (measure_ne_top _ _)]
  rw [hint,hprob,Complex.ofReal_sub]
  rw [show ((∫ ω in T t₁ n,F n ω ∂P)-(∫ ω in T t₂ n,F n ω ∂P))-
      ((P.real (T t₁ n):ℂ)-(P.real (T t₂ n):ℂ))*A n =
      ((∫ ω in T t₁ n,F n ω ∂P)-(P.real (T t₁ n):ℂ)*A n)-
      ((∫ ω in T t₂ n,F n ω ∂P)-(P.real (T t₂ n):ℂ)*A n) by ring]
  exact norm_sub_le _ _


theorem faceChar_power_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (u : ℝ) :
    Tendsto (fun n ↦ (∫ x,faceChar a b u n x ∂law (a,b,b))^n)
      atTop (𝓝 (charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u)) := by
  let ν := law (a,b,b)
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let g := faceChar a b u
  let A n := ∫ x,g n x ∂ν
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0
  let Q := gaussianReal 0 (1/(b-a)^2).toNNReal
  have hclt : TendstoInDistribution S atTop id (fun _ ↦ P) Q := by
    simpa only [S,Q,mul_zero,rate] using collision_right_critical_score hab s 0
  have hcf := hclt.tendsto_charFun u
  rw [Measure.map_id] at hcf
  have hpow : Tendsto (fun n ↦ (A n)^n) atTop (𝓝 (charFun Q u)) := by
    apply hcf.congr
    intro n
    rw [charFun_apply_real,integral_map (hclt.forall_aemeasurable n) (by fun_prop)]
    have he : (fun ω ↦ Complex.exp ((u:ℂ)*(S n ω:ℂ)*Complex.I)) = fun ω ↦ phase (u*S n ω) := by
      funext ω
      unfold phase
      rw [Complex.ofReal_mul,mul_comm Complex.I]
    rw [he]
    dsimp only [S]
    simp_rw [← faceChar_prod hab s u n]
    have hh := iid_phase_power s (k := fun x ↦ u*((x-a)⁻¹-2/(b-a))/rate n) (by fun_prop) n
    have hp (ω : Ω) : (∏ i ∈ Finset.range n,faceChar a b u n (s.obs i ω)) =
        phase (∑ i ∈ Finset.range n,u*((s.obs i ω-a)⁻¹-2/(b-a))/rate n) := by
      rw [faceChar_prod hab s u n ω,face_score_exact hab]
      congr 1
      rw [← Finset.sum_div,← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,
        Finset.card_range,nsmul_eq_mul]
      ring
    simp_rw [hp]
    exact hh
  exact hpow

open Classical in
theorem face_finite_count_mixed_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M) {m : ℕ}
    (B : ℕ → Fin m → Set ℝ) (hB : ∀ n j,MeasurableSet (B n j))
    (hsub : ∀ (n : ℕ) j,B n j⊆Ioi (b-M/(n:ℝ))) (k : Fin m → ℕ) (u q : ℝ)
    (hq : Tendsto (fun n ↦ P.real {ω | ∀ j,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j}) atTop (𝓝 q)) :
    Tendsto (fun n ↦ ∫ ω in {ω | ∀ j,((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u)) := by
  have herror := face_finite_count_mixed_error hab s M hM B hB hsub k u
  have hp := (Complex.continuous_ofReal.continuousAt.tendsto.comp hq).mul (faceChar_power_limit hab s u)
  -- Apply Slutsky's algebraic limit at the level of the scalar integrals.
  have hdiff : Tendsto (fun n ↦ (∫ ω in {ω | ∀ j,((Finset.range n).filter
        (fun i ↦ s.obs i ω∈B n j)).card=k j},
        phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)-
      (P.real {ω | ∀ j,((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j}:ℂ)*
        (∫ x,faceChar a b u n x ∂law (a,b,b))^n)
      atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.2
    simpa only [sub_zero] using herror
  simpa only [zero_add,sub_add_cancel,Function.comp_def] using hdiff.add hp

open Classical in
/-- Exact joint Fourier/count limit on every finite set of disjoint
right-edge boxes in the canonical intensity-one scale λ n. -/
theorem face_box_counts_mixed {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {m : ℕ}
    (l r : Fin m → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin m → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ ∫ ω in E n,
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u)) := by
  let M := (b-a)/2*(1+∑ j,|r j|)+1
  have hM : 0<M := by positivity
  let R n := Edge.scale (2/(b-a)) 1 n
  let B n j := Ico (b-r j/R n) (b-l j/R n)
  have hB (n : ℕ) (j : Fin m) : MeasurableSet (B n j) := measurableSet_Ico
  have hsub (n : ℕ) (j : Fin m) : B n j⊆Ioi (b-M/(n:ℝ)) := by
    intro x hx
    by_cases hn : n=0
    · subst n
      simp [B,R,Edge.scale] at hx
    · have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
      have hR : R n=(2/(b-a))*(n:ℝ) := by simp [R,Edge.scale,Real.rpow_one]
      have hRpos : 0<R n := by rw [hR]; positivity
      have hRj : r j≤∑ j : Fin m,|r j| := (le_abs_self _).trans
        (Finset.single_le_sum (fun i _ ↦ abs_nonneg (r i)) (Finset.mem_univ j))
      have hMj : r j*(b-a)/2<M := by
        have hh := mul_le_mul_of_nonneg_left hRj (show 0≤(b-a)/2 by positivity)
        dsimp [M]
        have hdd : 0<b-a := sub_pos.mpr hab
        nlinarith only [hh,hdd]
      have h' : r j/R n < M/(n:ℝ) := by
        rw [hR,show r j/((2/(b-a))*(n:ℝ))=(r j*(b-a)/2)/(n:ℝ) by field_simp]
        exact div_lt_div_of_pos_right hMj hn'
      change b-M/(n:ℝ)<x
      have hx' : b-r j/R n≤x := hx.1
      linarith
  have he (n : ℕ) (ω : Ω) (j : Fin m) (i : ℕ) :
      s.obs i ω∈B n j ↔ b-s.obs i ω∈Ioc (l j/R n) (r j/R n) := by
    change (b-r j/R n≤s.obs i ω ∧ s.obs i ω<b-l j/R n) ↔
      (l j/R n<b-s.obs i ω ∧ b-s.obs i ω≤r j/R n)
    constructor <;> rintro ⟨h₁,h₂⟩ <;> constructor <;> linarith
  have hEq (n : ℕ) : {ω | ∀ j,((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j} =
      {ω | ∀ j,((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc (l j/R n) (r j/R n))).card=k j} := by
    ext ω
    apply forall_congr'
    intro j
    have hf : (Finset.range n).filter (fun i ↦ s.obs i ω∈B n j) =
        (Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc (l j/R n) (r j/R n)) :=
      Finset.filter_congr (fun i _ ↦ he n ω j i)
    rw [hf]
  have hcount := collision_right_box_counts hab s l r hl hlr hd k
  have hq : Tendsto (fun n ↦ P.real {ω | ∀ j,((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j})
      atTop (𝓝 (∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j})) := by
    simpa only [hEq,R] using hcount
  have h := face_finite_count_mixed_limit hab s M hM B hB hsub k u
    (∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j}) (by
      convert hq using 1
      funext n
      congr 1
      ext ω
      apply forall_congr'
      intro j
      apply iff_of_eq
      congr 1
      exact congrArg Finset.card (@Finset.filter_congr_decidable ℕ (Finset.range n)
        (fun i ↦ s.obs i ω∈B n j) _ _))
  push_cast at h
  convert h using 1
  funext n
  apply setIntegral_congr_set
  apply ae_of_all
  intro ω
  apply forall_congr'
  intro j
  apply iff_of_eq
  congr 1
  apply congrArg Finset.card
  ext i
  simp only [Finset.mem_filter]
  exact and_congr_right (fun _ ↦ by simpa only [R] using (he n ω j i).symm)

/-- Critical-score linearization transfers bounded Fourier marks uniformly
over moving events. No independence of the approximation error and the
event is assumed. -/
theorem phase_setIntegral_negligible {X Y : ℕ → Ω → ℝ}
    (hX : ∀ n,AEMeasurable (X n) P) (hY : ∀ n,AEMeasurable (Y n) P)
    (h : TendstoInMeasure P (fun n ω ↦ X n ω-Y n ω) atTop (fun _ ↦ 0))
    (E : ℕ → Set Ω) (hE : ∀ n,NullMeasurableSet (E n) P) (t : ℝ) :
    Tendsto (fun n ↦ ‖(∫ ω in E n,phase (t*X n ω) ∂P)-
      (∫ ω in E n,phase (t*Y n ω) ∂P)‖) atTop (𝓝 0) := by
  let F n ω := phase (t*X n ω)-phase (t*Y n ω)
  have hf (n : ℕ) : AEMeasurable (F n) P :=
    (phase_measurable.comp_aemeasurable ((hX n).const_mul t)).sub
      (phase_measurable.comp_aemeasurable ((hY n).const_mul t))
  have hbound (n : ℕ) (ω : Ω) : ‖F n ω‖≤2 := by
    unfold F
    simpa only [norm_phase,show (1:ℝ)+1=2 by norm_num] using norm_sub_le (phase (t*X n ω)) (phase (t*Y n ω))
  have hLip (n : ℕ) (ω : Ω) : ‖F n ω‖≤|t| * |X n ω-Y n ω| := by
    have he : F n ω=phase (t*Y n ω)*(phase (t*(X n ω-Y n ω))-1) := by
      unfold F
      rw [mul_sub,mul_one,← phase_add,show t*Y n ω+t*(X n ω-Y n ω)=t*X n ω by ring]
    rw [he,norm_mul,norm_phase,one_mul,← abs_mul]
    exact phase_bound _
  have hFi (n : ℕ) : Integrable (F n) P :=
    ⟨(hf n).aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ fun ω ↦ hbound n ω)⟩
  have hnorm : Tendsto (fun n ↦ ∫ ω,‖F n ω‖ ∂P) atTop (𝓝 0) := by
    apply tendsto_order.2
    constructor
    · intro a ha
      exact Eventually.of_forall fun n ↦ ha.trans_le (integral_nonneg fun _ ↦ norm_nonneg _)
    · intro ε hε
      let δ := ε/(2*(|t|+1))
      have hδ : 0<δ := by positivity
      let A n := {ω | δ≤|X n ω-Y n ω|}
      have ht := (tendstoInMeasure_iff_measureReal_norm.mp h) δ hδ
      have hA : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0) := by
        simpa only [A,Real.norm_eq_abs,sub_zero] using ht
      filter_upwards [hA.eventually (Iio_mem_nhds (show 0<ε/4 by positivity))] with n hn
      have hAm : NullMeasurableSet (A n) P :=
        nullMeasurableSet_le aemeasurable_const ((hX n).sub (hY n)).norm
      have hI : Integrable ((A n).indicator (fun _ ↦ (2:ℝ))) P :=
        (integrable_const _).indicator₀ hAm
      have hle : (∫ ω,‖F n ω‖ ∂P)≤ ∫ ω, |t| * δ+(A n).indicator (fun _ ↦ (2:ℝ)) ω ∂P := by
        apply integral_mono (hFi n).norm ((integrable_const _).add hI)
        intro ω
        change ‖F n ω‖≤|t| * δ+(A n).indicator (fun _ ↦ (2:ℝ)) ω
        by_cases hw : ω∈A n
        · rw [indicator_of_mem hw]
          exact (hbound n ω).trans (by linarith [mul_nonneg (abs_nonneg t) hδ.le])
        · rw [indicator_of_notMem hw,add_zero]
          have hsmall : |X n ω-Y n ω|≤δ := (lt_of_not_ge hw).le
          exact (hLip n ω).trans (mul_le_mul_of_nonneg_left hsmall (abs_nonneg _))
      rw [integral_add (integrable_const _) hI,integral_const,integral_indicator₀ hAm,integral_const,
        smul_eq_mul,probReal_univ,one_mul,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ] at hle
      have hδ' : |t| * δ≤ε/2 := by
        dsimp [δ]
        have hh : |t|/(|t|+1)≤1 := (div_le_one₀ (by positivity)).mpr (by linarith)
        calc
          _ = (ε/2)*(|t|/(|t|+1)) := by field_simp
          _ ≤ ε/2 := mul_le_of_le_one_right (by positivity) hh
      change (P (A n)).toReal<ε/4 at hn
      linarith
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hnorm (fun _ ↦ norm_nonneg _) ?_
  intro n
  have hXi : Integrable (fun ω ↦ phase (t*X n ω)) P :=
    ⟨(phase_measurable.comp_aemeasurable ((hX n).const_mul t)).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (ae_of_all _ fun ω ↦ (norm_phase _).le)⟩
  have hYi : Integrable (fun ω ↦ phase (t*Y n ω)) P :=
    ⟨(phase_measurable.comp_aemeasurable ((hY n).const_mul t)).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (ae_of_all _ fun ω ↦ (norm_phase _).le)⟩
  change ‖(∫ ω in E n,phase (t*X n ω) ∂P)-(∫ ω in E n,phase (t*Y n ω) ∂P)‖≤∫ ω,‖F n ω‖ ∂P
  rw [← integral_sub hXi.integrableOn hYi.integrableOn]
  apply (norm_integral_le_integral_norm _).trans
  rw [← integral_indicator₀ (hE n)]
  apply integral_mono ((hFi n).norm.indicator₀ (hE n)) (hFi n).norm
  intro ω
  exact indicator_le_self' (fun _ _ ↦ norm_nonneg _) _

open Classical in
/-- Joint Fourier/count limits for the actual fitted lower endpoint,
with the inverse-information variance d², on every finite set of
disjoint right-edge boxes. -/
theorem face_box_counts_estimate_mixed {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin J → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ ∫ ω in E n,
      phase (u*(rate n*((m.estimate n ω).1-a))) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 ((b-a)^2).toNNReal) u)) := by
  let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
  let X n ω := rate n*((m.estimate n ω).1-a)
  let Y n ω := -(b-a)^2*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0
  have hX (n : ℕ) : AEMeasurable (X n) P := by
    have h := m.measurable_estimate n
    unfold X
    fun_prop
  have hs := collision_right_critical_score hab s 0
  have hY (n : ℕ) : AEMeasurable (Y n) P := by
    unfold Y
    exact (hs.forall_aemeasurable n).const_mul _
  have hE (n : ℕ) : NullMeasurableSet (E n) P := by
    classical
    unfold E
    rw [show {ω | ∀ j : Fin J,((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} =
      ⋂ j : Fin J,{ω | ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} by ext ω; simp]
    apply NullMeasurableSet.iInter
    intro j
    have hcount : AEMeasurable (fun ω ↦ ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card) P := by
      simp_rw [Finset.card_filter]
      apply Finset.aemeasurable_fun_sum
      intro i _
      exact (measurable_const.piecewise measurableSet_Ioc measurable_const).comp_aemeasurable
        (aemeasurable_const.sub (s.law i).aemeasurable)
    exact hcount.nullMeasurableSet_preimage (measurableSet_singleton _)
  have hlin : TendstoInMeasure P (fun n ω ↦ X n ω-Y n ω) atTop (fun _ ↦ 0) := by
    convert face_left_linearization hab s m hm using 1
    funext n ω
    dsimp [X,Y]
    ring
  have herr := phase_setIntegral_negligible hX hY hlin E hE u
  have hlim := face_box_counts_mixed hab s l r hl hlr hd k (u*(-(b-a)^2))
  have hchar : charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) (u*(-(b-a)^2)) =
      charFun (gaussianReal 0 ((b-a)^2).toNNReal) u := by
    rw [charFun_gaussianReal,charFun_gaussianReal]
    congr 1
    simp only [Real.coe_toNNReal _ (by positivity : 0≤1/(b-a)^2),
      Real.coe_toNNReal _ (sq_nonneg (b-a))]
    push_cast
    field_simp
    <;> ring
  rw [hchar] at hlim
  have hlim' : Tendsto (fun n ↦ ∫ ω in E n,phase (u*Y n ω) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 ((b-a)^2).toNNReal) u)) := by
    convert hlim using 1
    funext n
    apply setIntegral_congr_fun₀ (hE n)
    intro ω _
    congr 1
    dsimp [Y]
    ring
  have hdif : Tendsto (fun n ↦ (∫ ω in E n,phase (u*X n ω) ∂P)-
      (∫ ω in E n,phase (u*Y n ω) ∂P)) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.2
    simpa only [sub_zero] using herr
  simpa only [zero_add,sub_add_cancel] using hdif.add hlim'

theorem neg_face_atom {m : EstimatorSequence Ω Param} (n : ℕ) (ω : Ω) :
    ((negEstimator m).estimate n ω).2.2 =
      ((negEstimator m).estimate n ω).2.1 ↔
    (m.estimate n ω).2.2=(m.estimate n ω).1 := by
  change -(m.estimate n ω).2.2= -(m.estimate n ω).1 ↔ _
  exact neg_inj

/-- Exact transformation of the three reported mixed-rate coordinates.
It also fixes the ordering convention for the opposite-face limit. -/
theorem neg_face_coordinates (m : EstimatorSequence Ω Param) (a b : ℝ) (n : ℕ) (ω : Ω) :
    (rate n*(((negEstimator m).estimate n ω).1-(-b)),
     (n:ℝ)*(((negEstimator m).estimate n ω).2.1-(-a)),
     (n:ℝ)*(((negEstimator m).estimate n ω).2.2-(-a))) =
    (- (rate n*((m.estimate n ω).2.1-b)),
     - ((n:ℝ)*((m.estimate n ω).1-a)),
     - ((n:ℝ)*((m.estimate n ω).2.2-a))) := by
  simp only [negEstimator]
  congr 1 <;> ring

end Asymptotics.Endpoint.Triang

end
