module

public import Asymptotics.Basic.Limit
import Mathlib.Analysis.Complex.Trigonometric
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

noncomputable def phase (x : ℝ) : ℂ := Complex.exp (Complex.I * (x : ℂ))

theorem phase_add (x y : ℝ) : phase (x+y) = phase x * phase y := by
  simp [phase, mul_add, Complex.exp_add]

@[simp] theorem norm_phase (x : ℝ) : ‖phase x‖ = 1 := by
  simp [phase,Complex.norm_exp,Complex.mul_re]

theorem phase_bound (x : ℝ) : ‖phase x-1‖ ≤ |x| := by
  exact Real.norm_exp_I_mul_ofReal_sub_one_le

theorem phase_measurable : Measurable phase := by unfold phase; fun_prop

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem phase_integrable {f : ℝ → ℝ} (hf : Measurable f) :
    Integrable (fun x ↦ phase (f x)) ν :=
  ⟨(phase_measurable.comp hf).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (ae_of_all _ (fun x ↦ (norm_phase (f x)).le))⟩

/-- A uniform covariance bound for characteristic factors. No second
moment of either individual score is required. -/
theorem phase_cov_bound {f g : ℝ → ℝ} (hf : Measurable f) (hg : Measurable g)
    (hfi : Integrable f ν) (hgi : Integrable g ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν) (u v : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)‖ ≤
      |u| * |v| *((∫ x, |f x| * |g x| ∂ν) +
        (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν)) := by
  let A := fun x ↦ phase (u*f x)
  let B := fun x ↦ phase (v*g x)
  have ha : Integrable A ν := phase_integrable (hf.const_mul _)
  have hb : Integrable B ν := phase_integrable (hg.const_mul _)
  have hab : Integrable (fun x ↦ A x*B x) ν := by
    dsimp [A,B]
    simp_rw [← phase_add]
    exact phase_integrable ((hf.const_mul _).add (hg.const_mul _))
  let A' := fun x ↦ A x-1
  let B' := fun x ↦ B x-1
  have ha' : Integrable A' ν := ha.sub (integrable_const 1)
  have hb' : Integrable B' ν := hb.sub (integrable_const 1)
  have hab' : Integrable (fun x ↦ A' x*B' x) ν := by
    have h := ((hab.sub ha).sub hb).add (integrable_const (1:ℂ))
    apply h.congr
    exact ae_of_all _ fun x ↦ by dsimp [A',B']; ring
  have he : (∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, A x ∂ν)*(∫ x, B x ∂ν) =
      (∫ x, A' x*B' x ∂ν) -
      (∫ x, A' x ∂ν)*(∫ x, B' x ∂ν) := by
    simp_rw [phase_add]
    change (∫ x, A x*B x ∂ν) - _ = _
    have he' : (fun x ↦ A' x*B' x) = fun x ↦ A x*B x-A x-B x+1 := by
      funext x; dsimp [A',B']; ring
    rw [he',integral_add (f := fun x ↦ A x*B x-A x-B x) (g := fun _ ↦ (1:ℂ)) ((hab.sub ha).sub hb) (integrable_const (1:ℂ)),
      integral_sub (f := fun x ↦ A x*B x-A x) (g := B) (hab.sub ha) hb,integral_sub (f := fun x ↦ A x*B x) (g := A) hab ha]
    unfold A' B'
    rw [integral_sub ha (integrable_const 1),integral_sub hb (integrable_const 1),
      integral_const]
    simp only [probReal_univ,one_smul]
    ring
  change ‖(∫ x, phase (u*f x+v*g x) ∂ν) - (∫ x,A x ∂ν)*(∫ x,B x ∂ν)‖ ≤ _
  rw [he]
  have hA x : ‖A' x‖ ≤ |u| * |f x| := by
    dsimp [A',A]
    simpa only [abs_mul] using phase_bound (u*f x)
  have hB x : ‖B' x‖ ≤ |v| * |g x| := by
    dsimp [B',B]
    simpa only [abs_mul] using phase_bound (v*g x)
  have haB : ‖∫ x,A' x ∂ν‖ ≤ |u| *(∫ x,|f x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    exact integral_mono ha'.norm (hfi.abs.const_mul _) hA
  have hbB : ‖∫ x,B' x ∂ν‖ ≤ |v| *(∫ x,|g x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    exact integral_mono hb'.norm (hgi.abs.const_mul _) hB
  have habB : ‖∫ x,A' x*B' x ∂ν‖ ≤ |u| * |v| *(∫ x,|f x| * |g x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    apply integral_mono hab'.norm (hfg.const_mul _)
    intro x
    change ‖A' x*B' x‖ ≤ _
    rw [norm_mul]
    calc
      _ ≤ (|u| * |f x|)*(|v| * |g x|) := mul_le_mul (hA x) (hB x) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  calc
    _ ≤ ‖∫ x,A' x*B' x ∂ν‖ + ‖(∫ x,A' x ∂ν)*(∫ x,B' x ∂ν)‖ := norm_sub_le _ _
    _ ≤ _ := by
      rw [norm_mul]
      have h := mul_le_mul haB hbB (norm_nonneg _) (mul_nonneg (abs_nonneg _)
        (integral_nonneg fun _ ↦ abs_nonneg _))
      nlinarith

noncomputable def crossMoment (ν : Measure ℝ) (f g : ℝ → ℝ) :=
  (∫ x, |f x| * |g x| ∂ν) + (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν)

theorem phase_mean_norm_le {f : ℝ → ℝ} (hf : Measurable f) :
    ‖∫ x, phase (f x) ∂ν‖ ≤ 1 := by
  apply (norm_integral_le_integral_norm _).trans
  simp only [norm_phase,integral_const,probReal_univ,smul_eq_mul,one_mul,le_refl]

theorem phase_triple_bound {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x+w*h x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)*(∫ x, phase (w*h x) ∂ν)‖ ≤
      |u| * |v| * crossMoment ν f g +
      |u| * |w| * crossMoment ν f h +
      |v| * |w| * crossMoment ν g h := by
  let k := fun x ↦ u*f x+v*g x
  have hk : Measurable k := (hf.const_mul _).add (hg.const_mul _)
  have hki : Integrable k ν := (hfi.const_mul _).add (hgi.const_mul _)
  have hkabs (x : ℝ) : |k x| ≤ |u| * |f x|+|v| * |g x| := by
    unfold k
    simpa only [abs_mul] using abs_add_le (u*f x) (v*g x)
  have hkhbound (x : ℝ) : |k x| * |h x| ≤
      |u| *(|f x| * |h x|)+|v| *(|g x| * |h x|) := by
    calc
      _ ≤ (|u| * |f x|+|v| * |g x|)* |h x| :=
        mul_le_mul_of_nonneg_right (hkabs x) (abs_nonneg _)
      _ = _ := by ring
  have hK := (hfh.const_mul |u|).add (hgh.const_mul |v|)
  have hkh : Integrable (fun x ↦ |k x| * |h x|) ν := by
    apply hK.mono_nonneg (((continuous_abs.measurable.comp hk).mul (continuous_abs.measurable.comp hh)).aestronglyMeasurable)
      (ae_of_all _ fun x ↦ mul_nonneg (abs_nonneg _) (abs_nonneg _))
    exact ae_of_all _ hkhbound
  have hkm : (∫ x, |k x| ∂ν) ≤ |u| *(∫ x, |f x| ∂ν)+|v| *(∫ x, |g x| ∂ν) := by
    rw [← integral_const_mul, ← integral_const_mul,
      ← integral_add (hfi.abs.const_mul _) (hgi.abs.const_mul _)]
    exact integral_mono hki.abs ((hfi.abs.const_mul _).add (hgi.abs.const_mul _)) hkabs
  have hkH : (∫ x, |k x| * |h x| ∂ν) ≤
      |u| *(∫ x, |f x| * |h x| ∂ν)+|v| *(∫ x, |g x| * |h x| ∂ν) := by
    rw [← integral_const_mul, ← integral_const_mul,
      ← integral_add (hfh.const_mul _) (hgh.const_mul _)]
    exact integral_mono hkh hK hkhbound
  let A := ∫ x, phase (u*f x) ∂ν
  let B := ∫ x, phase (v*g x) ∂ν
  let C := ∫ x, phase (w*h x) ∂ν
  let D := ∫ x, phase (k x) ∂ν
  let E := ∫ x, phase (k x+w*h x) ∂ν
  have hD : ‖D-A*B‖ ≤ |u| * |v| * crossMoment ν f g :=
    phase_cov_bound hf hg hfi hgi hfg u v
  have hE : ‖E-D*C‖ ≤ |w| * crossMoment ν k h := by
    have he := phase_cov_bound hk hh hki hhi hkh 1 w
    simpa only [one_mul,abs_one,crossMoment,E,D,C] using he
  have hC : ‖C‖ ≤ 1 := phase_mean_norm_le (hh.const_mul _)
  have hCross : crossMoment ν k h ≤ |u| *crossMoment ν f h+|v| *crossMoment ν g h := by
    unfold crossMoment
    have hm := mul_le_mul_of_nonneg_right hkm (integral_nonneg (μ := ν) fun x ↦ abs_nonneg (h x))
    nlinarith
  change ‖E-A*B*C‖ ≤ _
  rw [show E-A*B*C = (E-D*C)+(D-A*B)*C by ring]
  calc
    _ ≤ ‖E-D*C‖+‖(D-A*B)*C‖ := norm_add_le _ _
    _ ≤ |w| * crossMoment ν k h + |u| * |v| * crossMoment ν f g := by
      rw [norm_mul]
      exact add_le_add hE ((mul_le_of_le_one_right (norm_nonneg _) hC).trans hD)
    _ ≤ _ := by
      have hm := mul_le_mul_of_nonneg_left hCross (abs_nonneg w)
      nlinarith

theorem pow_close (a b : ℂ) (ha : ‖a‖ ≤ 1) (hb : ‖b‖ ≤ 1) (n : ℕ) :
    ‖a^n-b^n‖ ≤ (n:ℝ)*‖a-b‖ := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [pow_succ,pow_succ,show a^n*a-b^n*b = (a^n-b^n)*a+b^n*(a-b) by ring]
    calc
      _ ≤ ‖(a^n-b^n)*a‖+‖b^n*(a-b)‖ := norm_add_le _ _
      _ ≤ (n:ℝ)*‖a-b‖+‖a-b‖ := by
        rw [norm_mul,norm_mul,norm_pow]
        exact add_le_add ((mul_le_of_le_one_right (norm_nonneg _) ha).trans ih)
          (mul_le_of_le_one_left (norm_nonneg _) (pow_le_one₀ (norm_nonneg _) hb))
      _ = _ := by push_cast; ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem iid_phase_power (s : IIDSample P ν) {k : ℝ → ℝ}
    (hk : Measurable k) (n : ℕ) :
    (∫ ω, phase (∑ i ∈ Finset.range n,k (s.obs i ω)) ∂P) =
      (∫ x, phase (k x) ∂ν)^n := by
  let X (i : Fin n) := k ∘ s.obs i
  have hXi (i : Fin n) : AEMeasurable (X i) P := hk.comp_aemeasurable (s.law i).aemeasurable
  have hXind := (s.independent.comp (fun _ ↦ k) (fun _ ↦ hk)).precomp
    (g := fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
  have hsum : AEMeasurable (fun ω ↦ ∑ i : Fin n,X i ω) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ hXi i
  have h := congrFun (hXind.charFun_map_fun_sum_eq_prod hXi) (1:ℝ)
  have hchar (i : Fin n) : charFun (P.map (X i)) 1 = ∫ x,phase (k x) ∂ν := by
    rw [charFun_apply_real,integral_map (hXi i) (by fun_prop)]
    simp only [Complex.ofReal_one,one_mul]
    have he : (fun ω ↦ Complex.exp ((X i ω:ℂ)*Complex.I)) =
        fun ω ↦ phase (k (s.obs i ω)) := by
      funext ω; unfold phase X; rw [mul_comm]; rfl
    rw [he]
    exact (s.law i).integral_comp (phase_measurable.comp hk).aestronglyMeasurable
  rw [charFun_apply_real,integral_map hsum (by fun_prop)] at h
  simp only [Complex.ofReal_one,one_mul] at h
  rw [Finset.prod_apply] at h
  simp_rw [hchar] at h
  rw [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at h
  convert h using 2
  funext ω
  unfold phase
  rw [mul_comm]
  congr 2
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦ k (s.obs i ω))]
  rfl

abbrev Triple := ℝ × ℝ × ℝ
abbrev E3 := EuclideanSpace ℝ (Fin 3)

noncomputable def triplePack (x : Triple) : E3 :=
  WithLp.toLp 2 ![x.1,x.2.1,x.2.2]

noncomputable def tripleUnpack (x : E3) : Triple := (x 0,x 1,x 2)

theorem triplePack_continuous : Continuous triplePack := by
  unfold triplePack
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 3)).symm.continuous.comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp <;> fun_prop

theorem tripleUnpack_continuous : Continuous tripleUnpack := by
  unfold tripleUnpack
  exact (EuclideanSpace.proj 0).continuous.prodMk
    ((EuclideanSpace.proj 1).continuous.prodMk (EuclideanSpace.proj 2).continuous)

theorem tripleUnpack_pack (x : Triple) : tripleUnpack (triplePack x) = x := by
  simp [triplePack,tripleUnpack]

theorem inner_triplePack (x : Triple) (t : E3) :
    ⟪triplePack x,t⟫ = t 0*x.1+t 1*x.2.1+t 2*x.2.2 := by
  rw [EuclideanSpace.inner_eq_star_dotProduct]
  simp [triplePack,dotProduct,Fin.sum_univ_succ,mul_comm,add_assoc]

theorem triple_prod_char {Q R T : Measure ℝ}
    [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [IsProbabilityMeasure T] (t : E3) :
    charFun ((Q.prod (R.prod T)).map triplePack) t =
      charFun Q (t 0)*charFun R (t 1)*charFun T (t 2) := by
  rw [charFun_apply,integral_map triplePack_continuous.measurable.aemeasurable (by fun_prop)]
  have he : (fun x : Triple ↦ Complex.exp ((↑⟪triplePack x,t⟫:ℂ)*Complex.I)) =
      fun x ↦ phase (t 0*x.1)*(phase (t 1*x.2.1)*phase (t 2*x.2.2)) := by
    funext x
    rw [inner_triplePack]
    unfold phase
    push_cast
    rw [← Complex.exp_add,← Complex.exp_add]
    congr 1
    ring
  rw [he,integral_prod_mul (fun x : ℝ ↦ phase (t 0*x)) (fun x : ℝ × ℝ ↦ phase (t 1*x.1)*phase (t 2*x.2)),integral_prod_mul (fun x : ℝ ↦ phase (t 1*x)) (fun x : ℝ ↦ phase (t 2*x))]
  simp only [charFun_apply_real,phase,Complex.ofReal_mul]
  simp [mul_comm,mul_left_comm,mul_assoc]

noncomputable def rowSum (s : IIDSample P ν) (f : ℝ → ℝ) (u : ℕ → ℝ) (n : ℕ) (ω : Ω) :=
  u n * ∑ i ∈ Finset.range n,f (s.obs i ω)

theorem rowSum_aemeasurable (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) : AEMeasurable (rowSum s f u n) P := by
  unfold rowSum
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (s.law i).aemeasurable).const_mul _

theorem rowSum_char (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) (t : ℝ) :
    charFun (P.map (rowSum s f u n)) t = (∫ x,phase ((t*u n)*f x) ∂ν)^n := by
  rw [charFun_apply_real,integral_map (rowSum_aemeasurable s hf u n) (by fun_prop)]
  rw [← iid_phase_power s (hf.const_mul (t*u n)) n]
  apply integral_congr_ae
  exact ae_of_all _ fun ω ↦ by
    unfold phase rowSum
    dsimp only
    rw [← Finset.mul_sum]
    push_cast
    congr 1
    ring

theorem rowSum_joint_char (s : IIDSample P ν) {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (u v w : ℕ → ℝ) (n : ℕ) (t : E3) :
    charFun (P.map (fun ω ↦ triplePack
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))) t =
      (∫ x,phase ((t 0*u n)*f x+(t 1*v n)*g x+(t 2*w n)*h x) ∂ν)^n := by
  have hm : AEMeasurable (fun ω ↦ triplePack
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω)) P :=
    triplePack_continuous.measurable.comp_aemeasurable
      ((rowSum_aemeasurable s hf u n).prodMk
      ((rowSum_aemeasurable s hg v n).prodMk (rowSum_aemeasurable s hh w n)))
  rw [charFun_apply,integral_map hm (by fun_prop)]
  have hpow := iid_phase_power s (k := fun x ↦ (t 0*u n)*f x+(t 1*v n)*g x+(t 2*w n)*h x)
    (((hf.const_mul (t 0*u n)).add (hg.const_mul (t 1*v n))).add (hh.const_mul (t 2*w n))) n
  rw [← hpow]
  apply integral_congr_ae
  exact ae_of_all _ fun ω ↦ by
    dsimp only
    rw [inner_triplePack]
    unfold rowSum phase
    rw [Finset.sum_add_distrib,Finset.sum_add_distrib,← Finset.mul_sum,
      ← Finset.mul_sum,← Finset.mul_sum]
    push_cast
    congr 1
    ring

/-- Three sums of the same observations have the independent product
limit if marginal laws converge and the mixed per-observation covariance
bounds vanish at the chosen scales. Finite *cross* moments suffice. -/
theorem joint_rowSum_of_cross (s : IIDSample P ν) {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℕ → ℝ)
    (huv : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |v n|)) atTop (𝓝 0))
    (huw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |w n|)) atTop (𝓝 0))
    (hvw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|v n| * |w n|)) atTop (𝓝 0))
    {Q R T : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [IsProbabilityMeasure T]
    (hF : TendstoInDistribution (rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hG : TendstoInDistribution (rowSum s g v) atTop id (fun _ ↦ P) R)
    (hH : TendstoInDistribution (rowSum s h w) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n ω ↦
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))
      atTop id (fun _ ↦ P) (Q.prod (R.prod T)) := by
  let J := fun n ω ↦ (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω)
  have hm n : AEMeasurable (J n) P :=
    (rowSum_aemeasurable s hf u n).prodMk
      ((rowSum_aemeasurable s hg v n).prodMk (rowSum_aemeasurable s hh w n))
  have hpack : TendstoInDistribution (fun n ω ↦ triplePack (J n ω)) atTop
      triplePack (fun _ ↦ P) (Q.prod (R.prod T)) := by
    apply TendstoInDistribution.of_tendsto_charFun
      (fun n ↦ triplePack_continuous.measurable.comp_aemeasurable (hm n))
      triplePack_continuous.measurable.aemeasurable
    intro t
    rw [triple_prod_char]
    have hF' := hF.tendsto_charFun (t 0)
    have hG' := hG.tendsto_charFun (t 1)
    have hH' := hH.tendsto_charFun (t 2)
    rw [Measure.map_id] at hF' hG' hH'
    simp_rw [rowSum_char s hf u] at hF'
    simp_rw [rowSum_char s hg v] at hG'
    simp_rw [rowSum_char s hh w] at hH'
    let A n := ∫ x, phase ((t 0*u n)*f x) ∂ν
    let B n := ∫ x, phase ((t 1*v n)*g x) ∂ν
    let C n := ∫ x, phase ((t 2*w n)*h x) ∂ν
    let D n := ∫ x,phase ((t 0*u n)*f x+(t 1*v n)*g x+(t 2*w n)*h x) ∂ν
    have hProd : Tendsto (fun n ↦ A n^n*B n^n*C n^n) atTop
        (𝓝 (charFun Q (t 0)*charFun R (t 1)*charFun T (t 2))) :=
      (hF'.mul hG').mul hH'
    have he : Tendsto (fun n ↦ ‖D n^n-(A n^n*B n^n*C n^n)‖) atTop (𝓝 0) := by
      have hlim1 := huv.const_mul (|t 0| * |t 1| * crossMoment ν f g)
      have hlim2 := huw.const_mul (|t 0| * |t 2| * crossMoment ν f h)
      have hlim3 := hvw.const_mul (|t 1| * |t 2| * crossMoment ν g h)
      have hlim := (hlim1.add hlim2).add hlim3
      simp only [mul_zero,add_zero] at hlim
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
        (fun n ↦ norm_nonneg _) ?_
      intro n
      have hA : ‖A n‖ ≤ 1 := phase_mean_norm_le (hf.const_mul _)
      have hB : ‖B n‖ ≤ 1 := phase_mean_norm_le (hg.const_mul _)
      have hC : ‖C n‖ ≤ 1 := phase_mean_norm_le (hh.const_mul _)
      have hD : ‖D n‖ ≤ 1 := phase_mean_norm_le
        (((hf.const_mul _).add (hg.const_mul _)).add (hh.const_mul _))
      have hABC : ‖A n*B n*C n‖ ≤ 1 := by
        rw [norm_mul,norm_mul]
        nlinarith [mul_nonneg (norm_nonneg (A n)) (norm_nonneg (B n)),
          mul_le_of_le_one_right (norm_nonneg (A n)) hB,
          mul_le_of_le_one_right (mul_nonneg (norm_nonneg (A n)) (norm_nonneg (B n))) hC]
      have hh' := phase_triple_bound (ν := ν) hf hg hh hfi hgi hhi hfg hfh hgh
        (t 0*u n) (t 1*v n) (t 2*w n)
      change ‖D n-A n*B n*C n‖ ≤ _ at hh'
      have hp := pow_close (D n) (A n*B n*C n) hD hABC n
      rw [mul_pow,mul_pow] at hp
      refine hp.trans ((mul_le_mul_of_nonneg_left hh' (Nat.cast_nonneg n)).trans_eq ?_)
      simp only [abs_mul]
      ring
    have hh' : Tendsto (fun n ↦ D n^n-(A n^n*B n^n*C n^n)) atTop (𝓝 0) := by
      apply (tendsto_iff_norm_sub_tendsto_zero).mpr
      simpa only [sub_zero] using he
    have hmain := hh'.add hProd
    convert hmain using 1
    · funext n
      change charFun (P.map (fun ω ↦ triplePack (J n ω))) t = _
      rw [rowSum_joint_char s hf hg hh u v w]
      ring
    · simp
  have h := hpack.continuous_comp tripleUnpack_continuous
  exact h.congr (fun n ↦ ae_of_all _ fun ω ↦ tripleUnpack_pack _) (ae_of_all _ fun x ↦ tripleUnpack_pack x)

end Asymptotics.Endpoint.Triang
end
