module

public import Asymptotics.Families.FKMLJointInformation
public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Edge.FractionalLikelihood
import all Asymptotics.Edge.FractionalPair
import all Asymptotics.Edge.General
import Asymptotics.Edge.Joint
import Asymptotics.Edge.RareWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint convergence of the two likelihood windows and the regular score

The logarithmic marks need no moment estimates. Their characteristic phases
have modulus one and differ from one only on the associated rare window.
The two windows become disjoint. Their union has bounded expected count,
so the oscillation estimate for square-integrable scores applies there.

## Deviations
This theorem retains fixed cutoffs and finite lists of trial values.
-/

public section
noncomputable section
open Filter Set MeasureTheory ProbabilityTheory Topology
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Joint
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint
namespace Marks

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {E F : Type*}
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  [CompleteSpace F] [SecondCountableTopology F]
  {Q : Measure E} [IsProbabilityMeasure Q] {R : Measure F} [IsProbabilityMeasure R]

private theorem cov {a b : ℝ → ℝ} (ha : Measurable a) (hb : Measurable b)
    {B : Set ℝ} (_hB : MeasurableSet B) (hz : ∀ x ∉ B, a x = 0) :
    ‖(∫ x, phase (a x + b x) ∂ν) -
      (∫ x, phase (a x) ∂ν) * (∫ x, phase (b x) ∂ν)‖ ≤
        2 * ∫ x in B, ‖phase (b x) - ∫ y, phase (b y) ∂ν‖ ∂ν := by
  let m := ∫ y, phase (b y) ∂ν
  let f x := (phase (a x) - 1) * (phase (b x) - m)
  have hi := phase_integrable (ν := ν) (ha.add hb)
  have hj := (phase_integrable (ν := ν) ha).mul_const m
  have hk := phase_integrable (ν := ν) hb
  have he : (∫ x, phase (a x + b x) ∂ν) -
      (∫ x, phase (a x) ∂ν) * m = ∫ x, f x ∂ν := by
    have hf : f = fun x ↦ phase (a x + b x) - phase (a x) * m - phase (b x) + m := by
      funext x
      rw [phase_add]
      unfold f
      ring
    simp only [Pi.add_apply] at hi
    have h₁ : Integrable (fun x ↦ phase (a x + b x) - phase (a x) * m) ν := hi.sub hj
    have h₂ : Integrable (fun x ↦ phase (a x + b x) - phase (a x) * m - phase (b x)) ν := h₁.sub hk
    rw [hf,integral_add h₂ (integrable_const m),
      integral_sub h₁ hk,integral_sub hi hj,integral_mul_const,integral_const]
    simp [m]
  rw [he,← setIntegral_eq_integral_of_forall_compl_eq_zero
    (s := B) (f := f) (fun x hx ↦ by simp [f,hz x hx,phase])]
  rw [← integral_const_mul]
  refine norm_integral_le_of_norm_le ((hk.sub (integrable_const m)).norm.const_mul 2).integrableOn
    (ae_of_all _ fun x ↦ ?_)
  unfold f
  rw [norm_mul]
  exact mul_le_mul_of_nonneg_right ((norm_sub_le _ _).trans (by simp; norm_num)) (norm_nonneg _)

private theorem rare_two (s : IIDSample P ν) {f : ℕ → ℝ → E} {g : ℕ → ℝ → F}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    {W : ℕ → Set ℝ} (hW : ∀ n, MeasurableSet (W n))
    (hz : ∀ᶠ n in atTop, ∀ x ∉ W n, f n x = 0)
    (hfg : ∀ M : StrongDual ℝ F, Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in W n,
      ‖phase (M (g n x)) - ∫ y, phase (M (g n y)) ∂ν‖ ∂ν) atTop (𝓝 0))
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n w ↦ (rows s f n w, rows s g n w)) atTop id
      (fun _ ↦ P) (Q.prod R) := by
  apply joint_of_dual hX hY
  intro L
  let A := L.comp (.inl ℝ E F)
  let B := L.comp (.inr ℝ E F)
  let a n x := A (f n x)
  let b n x := B (g n x)
  let α n := ∫ x, phase (a n x) ∂ν
  let β n := ∫ x, phase (b n x) ∂ν
  let γ n := ∫ x, phase (a n x + b n x) ∂ν
  have ha n : Measurable (a n) := A.continuous.measurable.comp (hf n)
  have hb n : Measurable (b n) := B.continuous.measurable.comp (hg n)
  have hs := (hfg B).const_mul 2
  rw [mul_zero] at hs
  have hc (n : ℕ) :
      charFunDual (P.map (fun w ↦ (rows s f n w, rows s g n w))) L = γ n ^ n := by
    have he : (fun w ↦ (rows s f n w, rows s g n w)) =
        rows s (fun k x ↦ (f k x, g k x)) n := by
      funext w
      ext <;> simp [rows, Prod.fst_sum, Prod.snd_sum]
    rw [he, rows_dual s ((hf n).prodMk (hg n)) L]
    simp only [γ, a, b, A, B, ← L.comp_inl_add_comp_inr]
  simp_rw [hc, charFunDual_prod]
  have hprod := (rows_limit s hf hX A).mul (rows_limit s hg hY B)
  have hlim : Tendsto (fun n ↦ γ n ^ n - α n ^ n * β n ^ n) atTop (𝓝 0) := by
    rw [tendsto_iff_norm_sub_tendsto_zero]
    simp only [sub_zero]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hs
      (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
    filter_upwards [hz] with n hn
    have hαβ : ‖α n * β n‖ ≤ 1 := by
      rw [norm_mul]
      exact (mul_le_of_le_one_right (norm_nonneg _) (phase_mean_norm_le (hb n))).trans
        (phase_mean_norm_le (ha n))
    rw [← mul_pow]
    apply (pow_close _ _ (phase_mean_norm_le ((ha n).add (hb n))) hαβ n).trans
    rw [mul_left_comm 2]
    exact mul_le_mul_of_nonneg_left (cov (ha n) (hb n) (hW n)
      (fun x hx ↦ by simp [a, hn x hx])) (Nat.cast_nonneg _)
  simpa only [sub_add_cancel, zero_add, α, β, a, b] using hlim.add hprod


private theorem disjoint_osc {B C : ℕ → Set ℝ} {l r : ℝ}
    (hB : ∀ n, MeasurableSet (B n))
    (hd : ∀ᶠ n in atTop, Disjoint (B n) (C n))
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * ν.real (B n)) atTop (𝓝 l))
    (hr : Tendsto (fun n : ℕ ↦ (n:ℝ) * ν.real (C n)) atTop (𝓝 r))
    {b : ℕ → ℝ → ℝ} (hb : ∀ n, Measurable (b n))
    (hz : ∀ᶠ n in atTop, ∀ x ∉ C n, b n x = 0) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n,
      ‖phase (b n x) - ∫ y, phase (b n y) ∂ν‖ ∂ν) atTop (𝓝 0) := by
  have h := ((hl.mul hr).div_atTop tendsto_natCast_atTop_atTop).mul_const 2
  rw [zero_mul] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg
      fun _ ↦ norm_nonneg _)) ?_
  filter_upwards [hd,hz,eventually_gt_atTop (0:ℕ)] with n hn hz' hn'
  let m := ∫ y, phase (b n y) ∂ν
  have hm : ‖1-m‖ ≤ ν.real (C n) * 2 := by
    have h₁ : 1-m = ∫ x, (1-phase (b n x)) ∂ν := by
      rw [integral_sub (integrable_const _) (phase_integrable (hb n))]
      simp [m]
    rw [h₁,← setIntegral_eq_integral_of_forall_compl_eq_zero
      (s := C n) (fun x hx ↦ by simp [hz' x hx,phase])]
    simpa [mul_comm] using norm_integral_le_of_norm_le_const (μ := ν.restrict (C n))
      (f := fun x ↦ 1-phase (b n x))
      (ae_of_all _ fun x ↦ (norm_sub_le _ _).trans (by simp; norm_num : _ ≤ (2:ℝ)))
  have he : (∫ x in B n, ‖phase (b n x) - m‖ ∂ν) = ν.real (B n) * ‖1-m‖ := by
    rw [← smul_eq_mul,← setIntegral_const]
    apply setIntegral_congr_fun (hB n)
    intro x hx
    simp [hz' x (disjoint_left.mp hn hx),phase]
  rw [he]
  refine (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hm measureReal_nonneg)
    (Nat.cast_nonneg _)).trans_eq ?_
  field_simp [Nat.cast_ne_zero.mpr hn'.ne']


private theorem add_score (s : IIDSample P ν) {f : ℕ → ℝ → E} (hf : ∀ n, Measurable (f n))
    {W : ℕ → Set ℝ} (hW : ∀ n, MeasurableSet (W n))
    (hz : ∀ᶠ n in atTop, ∀ x ∉ W n, f n x = 0) {l : ℝ}
    (ht : Tendsto (fun n : ℕ ↦ (n:ℝ) * ν.real (W n)) atTop (𝓝 l))
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    {G : Type*} [NormedAddCommGroup G] [InnerProductSpace ℝ G] [FiniteDimensional ℝ G]
    [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
    {S : ℝ → G} (hS : Measurable S) (h2 : MemLp S 2 ν)
    (hZ : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n w ↦ (rows s f n w,normalizedScore s S n w))
      atTop id (fun _ ↦ P) (Q.prod T) := by
  let g (n : ℕ) (x : ℝ) := (Real.sqrt n)⁻¹ • S x
  have he : normalizedScore s S = rows s g := by
    funext n w
    simp only [normalizedScore,rows,g,Finset.smul_sum]
  rw [he] at hZ ⊢
  refine rare_two s hf (fun n ↦ hS.const_smul _) hW hz ?_ hX hZ
  intro M
  obtain ⟨u,rfl⟩ := (InnerProductSpace.toDual ℝ G).surjective M
  have e (n : ℕ) (x : ℝ) :
      phase ((InnerProductSpace.toDual ℝ G u) (g n x)) = Threshold.scoreChar u S n x := by
    rw [InnerProductSpace.toDual_apply_apply,real_inner_comm]
    unfold phase g Threshold.scoreChar
    rw [real_inner_smul_left,mul_comm]
  simp_rw [e]
  exact scoreChar_oscillation hS h2 ht u

attribute [local instance] poissonLaw_probability

omit [NormedSpace ℝ E] [CompleteSpace E] [SecondCountableTopology E] in
private theorem mapped {X : Type*} [MeasurableSpace X] {μ : Measure X} [IsProbabilityMeasure μ]
    {U : ℕ → Ω → E} {f : X → E} [IsProbabilityMeasure (μ.map f)]
    (h : TendstoInDistribution U atTop f (fun _ ↦ P) μ) :
    TendstoInDistribution U atTop id (fun _ ↦ P) (μ.map f) := by
  refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
  convert h.tendsto using 2
  simp


variable {m : ℕ}

private def arow (d : ℝ → ℝ) (α : ℝ) (M : ℕ) (v : Fin m → ℝ) (n : ℕ)
    (x : ℝ) (i : Fin m × Bool) :=
  (Ioc (0:ℝ) (M:ℝ)).indicator (fun y ↦ Window.features v y i) (scale 1 α n * d x)

private theorem arow_meas {d : ℝ → ℝ} (hd : Measurable d) (α : ℝ)
    (M : ℕ) (v : Fin m → ℝ) (n : ℕ) : Measurable (arow d α M v n) :=
  Measurable.of_eval fun i ↦
    (((measurable_pi_apply i).comp (Window.features_measurable v)).indicator
    measurableSet_Ioc).comp (hd.const_mul _)

private theorem arow_zero {μ : Measure ℝ} {α : ℝ} (h : EdgeLaw μ 1 α) (d : ℝ → ℝ)
    (M : ℕ) (v : Fin m → ℝ) :
    ∀ᶠ n in atTop, ∀ x ∉ d ⁻¹' Iic ((M:ℝ)/scale 1 α n), arow d α M v n x = 0 := by
  filter_upwards [eventually_gt_atTop 0] with n hn x hx
  funext i
  refine indicator_of_notMem (s := Ioc (0:ℝ) (M:ℝ)) (a := scale 1 α n * d x)
    (fun hy ↦ hx ((le_div_iff₀ (scale_pos h hn)).mpr
    ((mul_comm _ _).le.trans hy.2))) _

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem arow_eq (s : IIDSample P ν) {μ : Measure ℝ} (S : IIDSample P μ)
    {d : ℝ → ℝ} (hs : ∀ i w, S.obs i w = d (s.obs i w))
    (α : ℝ) (M : ℕ) (v : Fin m → ℝ) :
    rows s (arow d α M v) = Window.observed 1 α S M (Window.features v) := by
  funext n w i
  simp only [rows,Finset.sum_apply,arow,Window.observed,Window.sampleWindowSum,
    Window.sampleDistance,hs]

omit [NormedSpace ℝ E] [CompleteSpace E] [SecondCountableTopology E] [NormedSpace ℝ F]
  [CompleteSpace F] in
private theorem decode_joint {G : Type*} [NormedAddCommGroup G] [MeasurableSpace G] [BorelSpace G]
    [SecondCountableTopology G] {T : Measure G} [IsProbabilityMeasure T]
    {X : ℕ → Ω → E} {Y : ℕ → Ω → F} {Z : ℕ → Ω → G}
    (h : TendstoInDistribution (fun n w ↦ ((X n w, Y n w), Z n w))
      atTop id (fun _ ↦ P) ((Q.prod R).prod T))
    {A B : Type*} [NormedAddCommGroup A] [MeasurableSpace A] [BorelSpace A]
    [SecondCountableTopology A] [NormedAddCommGroup B] [MeasurableSpace B] [BorelSpace B]
    [SecondCountableTopology B] {f : E → A} {g : F → B}
    (hf : Continuous f) (hg : Continuous g)
    [IsProbabilityMeasure (Q.map f)] [IsProbabilityMeasure (R.map g)] :
    TendstoInDistribution (fun n w ↦ ((f (X n w),g (Y n w)),Z n w))
      atTop id (fun _ ↦ P) (((Q.map f).prod (R.map g)).prod T) := by
  let D := Prod.map (Prod.map f g) (id : G → G)
  have hD : Continuous D := (hf.prodMap hg).prodMap continuous_id
  have hw := h.continuous_comp hD
  have := (Measure.isProbabilityMeasure_map_iff hw.aemeasurable_limit).mpr inferInstance
  have hw' := mapped hw
  have he : ((Q.prod R).prod T).map (D ∘ id) = ((Q.map f).prod (R.map g)).prod T := by
    rw [Function.comp_id]
    unfold D
    rw [← Measure.map_prod_map _ _ (hf.prodMap hg).measurable measurable_id,
      ← Measure.map_prod_map _ _ hf.measurable hg.measurable,Measure.map_id]
  -- Transport the limit law while retaining the same random variables.
  refine ⟨hw'.forall_aemeasurable,aemeasurable_id,?_⟩
  have hlim := hw'.tendsto
  simp only [Measure.map_id,he] at hlim ⊢
  exact hlim

end Marks

open Marks

attribute [local instance] poissonLaw_probability

private instance cut_prob (α : ℝ) {m : ℕ} (v : Fin m → ℝ) (k : ℕ) :
    IsProbabilityMeasure ((poissonLaw α).map (Window.cutLimit α v k)) :=
  (Measure.isProbabilityMeasure_map_iff (Window.cut_measurable α v k).aemeasurable).mpr
    inferInstance

private instance marks_prob (α : ℝ) {m : ℕ} (v : Fin m → ℝ) (k : ℕ) :
    IsProbabilityMeasure ((poissonLaw α).map (Window.marked α k (Window.features v))) :=
  (Measure.isProbabilityMeasure_map_iff
    (Window.marked_measurable α k (Window.features_measurable v)).aemeasurable).mpr inferInstance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {t r : ℝ}

set_option maxHeartbeats 1500000 in -- Reduce nested pushforwards on products.
theorem cut_joint (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) {m : ℕ} (v u : Fin m → ℝ) (k : ℕ) :
    TendstoInDistribution (fun n w ↦
      ((Window.cutRecord 1 (1/t) (leftGaps s t r) v k n w,
        Window.cutRecord 1 (1/r) (rightGaps s t r) u k n w),
        normalizedScore s (influence t r) n w)) atTop id (fun _ ↦ P)
      ((((poissonLaw (1/t)).map (Window.cutLimit (1/t) v k)).prod
        ((poissonLaw (1/r)).map (Window.cutLimit (1/r) u k))).prod
        (multivariateGaussian 0 (info t r)⁻¹)) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1], hr.2⟩
  have ht'' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ht.1], ht.2.le⟩
  have hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2.le⟩
  let d := gap t r ∘ inside
  let e := gap r t ∘ (fun x ↦ 1 - inside x)
  have hd : Measurable d := (measurable_gap t r).comp measurable_inside
  have he : Measurable e := (measurable_gap r t).comp (measurable_const.sub measurable_inside)
  let M := 2^k
  have hM : 0 < M := by unfold M; positivity
  have hl := gap_edge ht' hr''
  have hR := gap_edge hr' ht''
  let A (n : ℕ) := d ⁻¹' Iic ((M:ℝ)/scale 1 (1/t) n)
  let B (n : ℕ) := e ⁻¹' Iic ((M:ℝ)/scale 1 (1/r) n)
  have hA (n : ℕ) : MeasurableSet (A n) := measurableSet_Iic.preimage hd
  have hB (n : ℕ) : MeasurableSet (B n) := measurableSet_Iic.preimage he
  have hsmall : Tendsto (fun n ↦ (M:ℝ)/scale 1 (1/t) n + (M:ℝ)/scale 1 (1/r) n) atTop (𝓝 0) := by
    simpa using ((tendsto_const_nhds (x:=(M:ℝ))).div_atTop (scale_tendsto hl)).add
      ((tendsto_const_nhds (x:=(M:ℝ))).div_atTop (scale_tendsto hR))
  have hdis : ∀ᶠ n in atTop, Disjoint (A n) (B n) := by
    filter_upwards [hsmall.eventually (gt_mem_nhds one_pos)] with n hn
    exact disjoint_left.mpr fun x hx hy ↦ hn.not_ge
      ((unit_le_gaps ht' hr' x).trans (add_le_add hx hy))
  have ha := Edge.Pair.window_mass s (leftGaps s t r) hd (fun _ _ ↦ rfl) hl hM
  have hb := Edge.Pair.window_mass s (rightGaps s t r) he (fun _ _ ↦ rfl) hR hM
  have htot : Tendsto (fun n : ℕ ↦ (n:ℝ) * unitLaw.real (A n ∪ B n)) atTop
      (𝓝 ((M:ℝ)^(1/t) + (M:ℝ)^(1/r))) := by
    refine (ha.add hb).congr' ?_
    filter_upwards [hdis] with n hn
    rw [measureReal_union hn (hB n),mul_add]
  have hf := arow_meas hd (1/t) M v
  have hg := arow_meas he (1/r) M u
  have hzf := arow_zero hl d M v
  have hzg := arow_zero hR e M u
  have hx := mapped (Window.marks_law hl (gap_density ht' hr'') ((one_lt_div ht'.1).mpr ht.2)
    (leftGaps s t r) M (Window.features_measurable v))
  have hy := mapped (Window.marks_law hR (gap_density hr' ht'') ((one_lt_div hr'.1).mpr hr.2)
    (rightGaps s t r) M (Window.features_measurable u))
  have eq1 := arow_eq s (leftGaps s t r) (d := d) (fun _ _ ↦ rfl) (1/t) M v
  have eq2 := arow_eq s (rightGaps s t r) (d := e) (fun _ _ ↦ rfl) (1/r) M u
  rw [← eq1] at hx
  rw [← eq2] at hy
  have hp := rare_two s hf hg hA hzf (fun L ↦ disjoint_osc hA hdis ha hb
    (fun n ↦ L.continuous.measurable.comp (hg n))
    (hzg.mono fun n hn x hx ↦ by simp only [hn x hx,map_zero])) hx hy
  have eqp : rows s (fun n x ↦ (arow d (1/t) M v n x,arow e (1/r) M u n x)) =
      fun n w ↦ (rows s (arow d (1/t) M v) n w,rows s (arow e (1/r) M u) n w) := by
    funext n w
    ext <;> simp [rows,Prod.fst_sum,Prod.snd_sum]
  rw [← eqp] at hp
  have hS : Measurable (influence t r) :=
    (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)⁻¹).continuous.measurable.comp
      (measurable_central t r)
  have hj := add_score s (fun n ↦ (hf n).prodMk (hg n)) (fun n ↦ (hA n).union (hB n))
    (show ∀ᶠ n in atTop, ∀ x ∉ A n ∪ B n,
      (arow d (1/t) M v n x,arow e (1/r) M u n x) = 0 from by
      filter_upwards [hzf,hzg] with n hf' hg' x h
      exact Prod.ext (hf' x (fun h' ↦ h (Or.inl h'))) (hg' x (fun h' ↦ h (Or.inr h'))))
    htot hp hS (influence_memLp ht hr) (influence_clt s ht hr)
  rw [eqp,eq1,eq2] at hj
  have hL := Window.decode_cont (1/t) M v
  have hU := Window.decode_cont (1/r) M u
  have eql := Measure.map_map hL.measurable
    (Window.marked_measurable (1/t) M (Window.features_measurable v)) (μ := poissonLaw (1/t))
  have eqr := Measure.map_map hU.measurable
    (Window.marked_measurable (1/r) M (Window.features_measurable u)) (μ := poissonLaw (1/r))
  have := (Measure.isProbabilityMeasure_map_iff (μ := (poissonLaw (1/t)).map
    (Window.marked (1/t) M (Window.features v))) hL.measurable.aemeasurable).mpr inferInstance
  have := (Measure.isProbabilityMeasure_map_iff (μ := (poissonLaw (1/r)).map
    (Window.marked (1/r) M (Window.features u))) hU.measurable.aemeasurable).mpr inferInstance
  have hh := decode_joint hj hL hU
  refine ⟨hh.forall_aemeasurable,aemeasurable_id,?_⟩
  have hlim := hh.tendsto
  simp only [Measure.map_id,eql,eqr] at hlim ⊢
  exact hlim

end Asymptotics.FKMLJoint
