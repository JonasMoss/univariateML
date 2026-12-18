module

public import Asymptotics.Families.SupportMixed
import all Asymptotics.Endpoint.TriangCharacteristic
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.SupportTwoCritical
open Endpoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- Two differently normalized scalar rows and a regular vector block
have a product limit when all three scaled cross moments vanish. -/
theorem joint_rows {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f g : ℝ→ℝ} {G : ℝ→E}
    (hf : Measurable f) (hg : Measurable g) (hG : Measurable G)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hGi : Integrable G ν)
    (hfg : Integrable (fun d ↦ |f d| * |g d|) ν)
    (hfG : ∀ v : E,Integrable (fun d ↦ |f d| * |⟪G d,v⟫|) ν)
    (hgG : ∀ v : E,Integrable (fun d ↦ |g d| * |⟪G d,v⟫|) ν)
    (u v : ℕ→ℝ)
    (huv : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |v n|)) atTop (𝓝 0))
    (hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    (hv : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|v n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    {Q R : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure R]
    {T : Measure E} [IsProbabilityMeasure T]
    (hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hB : TendstoInDistribution (Triang.rowSum s g v) atTop id (fun _ ↦ P) R)
    (hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n w ↦ (Triang.rowSum s f u n w,
      Triang.rowSum s g v n w,normalizedScore s G n w)) atTop id (fun _ ↦ P)
      (Q.prod (R.prod T)) := by
  let L := WithLp 2 (ℝ × WithLp 2 (ℝ × E))
  let pack (x : ℝ×ℝ×E) : L := WithLp.toLp 2 (x.1,WithLp.toLp 2 x.2)
  let unpack (x : L) : ℝ×ℝ×E := ((WithLp.ofLp x).1,WithLp.ofLp (WithLp.ofLp x).2)
  have hp : Continuous pack := by
    unfold pack
    exact (WithLp.prod_continuous_toLp 2 ℝ (WithLp 2 (ℝ×E))).comp
      (continuous_fst.prodMk ((WithLp.prod_continuous_toLp 2 ℝ E).comp continuous_snd))
  have hU : Continuous unpack := by
    unfold unpack
    exact (continuous_fst.comp (WithLp.prod_continuous_ofLp 2 ℝ (WithLp 2 (ℝ×E)))).prodMk
      ((WithLp.prod_continuous_ofLp 2 ℝ E).comp
        (continuous_snd.comp (WithLp.prod_continuous_ofLp 2 ℝ (WithLp 2 (ℝ×E)))))
  let J n w := (Triang.rowSum s f u n w,Triang.rowSum s g v n w,normalizedScore s G n w)
  have hm n : AEMeasurable (J n) P := (hF.forall_aemeasurable n).prodMk
    ((hB.forall_aemeasurable n).prodMk (hN.forall_aemeasurable n))
  have H : TendstoInDistribution (fun n w ↦ pack (J n w)) atTop pack (fun _ ↦ P) (Q.prod (R.prod T)) := by
    apply TendstoInDistribution.of_tendsto_charFun
      (fun n ↦ hp.measurable.comp_aemeasurable (hm n)) hp.measurable.aemeasurable
    intro t
    let a := (unpack t).1
    let b := (unpack t).2.1
    let z := (unpack t).2.2
    let h (d : ℝ) : ℝ := inner ℝ (G d) z
    let w (n : ℕ) : ℝ := (Real.sqrt (n:ℝ))⁻¹
    have hh : Measurable h := continuous_inner.measurable.comp (hG.prodMk measurable_const)
    have hhi : Integrable h ν := hGi.inner_const z
    have hinner (x : ℝ×ℝ×E) : ⟪pack x,t⟫=a*x.1+b*x.2.1+⟪x.2.2,z⟫ := by
      unfold pack
      rw [WithLp.prod_inner_apply,WithLp.prod_inner_apply]
      simp [a,b,z,unpack,real_inner_comm]
      ring
    have htarget : charFun ((Q.prod (R.prod T)).map pack) t =
        charFun Q a*charFun R b*charFun T z := by
      rw [charFun_apply,integral_map hp.measurable.aemeasurable (by fun_prop)]
      have he : (fun x : ℝ×ℝ×E ↦ Complex.exp ((↑⟪pack x,t⟫:ℂ)*Complex.I)) =
          fun x ↦ Triang.phase (a*x.1)*(Triang.phase (b*x.2.1)*Triang.phase ⟪x.2.2,z⟫) := by
        funext x
        rw [hinner,← Triang.phase_add,← Triang.phase_add]
        unfold Triang.phase
        congr 1
        push_cast
        ring
      rw [he,integral_prod_mul (fun x : ℝ ↦ Triang.phase (a*x))
          (fun y : ℝ×E ↦ Triang.phase (b*y.1)*Triang.phase ⟪y.2,z⟫),
        integral_prod_mul (fun y : ℝ ↦ Triang.phase (b*y)) (fun y : E ↦ Triang.phase ⟪y,z⟫)]
      rw [charFun_apply_real,charFun_apply_real,charFun_apply]
      have h1 : (∫ x,Triang.phase (a*x) ∂Q)=∫ x,Complex.exp ((x*a:ℝ)*Complex.I) ∂Q := by
        apply integral_congr_ae
        exact ae_of_all _ fun x ↦ by unfold Triang.phase; push_cast; ring_nf
      have h2 : (∫ x,Triang.phase (b*x) ∂R)=∫ x,Complex.exp ((x*b:ℝ)*Complex.I) ∂R := by
        apply integral_congr_ae
        exact ae_of_all _ fun x ↦ by unfold Triang.phase; push_cast; ring_nf
      rw [h1,h2,← mul_assoc]
      simp only [Complex.ofReal_mul,Triang.phase,mul_comm a,mul_comm b]
      congr 1 <;> first | congr 1 <;> apply integral_congr_ae <;> exact ae_of_all _ fun x ↦ by ring_nf | apply integral_congr_ae <;> exact ae_of_all _ fun x ↦ by dsimp only; rw [mul_comm]
    rw [htarget]
    let A n := ∫ d,Triang.phase ((a*u n)*f d) ∂ν
    let B n := ∫ d,Triang.phase ((b*v n)*g d) ∂ν
    let C n := ∫ d,Triang.phase (w n*h d) ∂ν
    let D n := ∫ d,Triang.phase ((a*u n)*f d+(b*v n)*g d+w n*h d) ∂ν
    have hF' := hF.tendsto_charFun a
    have hB' := hB.tendsto_charFun b
    have hN' := hN.tendsto_charFun z
    rw [Measure.map_id] at hF' hB' hN'
    simp_rw [Triang.rowSum_char s hf u] at hF'
    simp_rw [Triang.rowSum_char s hg v] at hB'
    have hnchar (n : ℕ) : charFun (P.map (normalizedScore s G n)) z=C n^n := by
      rw [charFun_apply,integral_map (hN.forall_aemeasurable n) (by fun_prop)]
      rw [← Triang.iid_phase_power s (hh.const_mul (w n)) n]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        unfold normalizedScore Triang.phase h w
        dsimp only
        rw [real_inner_smul_left,sum_inner,← Finset.mul_sum]
        push_cast
        ring_nf
    simp_rw [hnchar] at hN'
    have hjchar (n : ℕ) : charFun (P.map (fun ω ↦ pack (J n ω))) t=D n^n := by
      rw [charFun_apply,integral_map (show AEMeasurable (fun ω ↦ pack (J n ω)) P from hp.measurable.comp_aemeasurable (hm n)) (by fun_prop)]
      unfold D
      have H := Triang.iid_phase_power s (k:=fun d ↦ (a*u n)*f d+(b*v n)*g d+w n*h d)
        (((hf.const_mul _).add (hg.const_mul _)).add (hh.const_mul _)) n
      rw [← H]
      apply integral_congr_ae
      exact ae_of_all _ fun ω ↦ by
        dsimp only
        rw [hinner]
        unfold J Triang.rowSum normalizedScore Triang.phase h w
        rw [real_inner_smul_left,sum_inner,Finset.sum_add_distrib,Finset.sum_add_distrib,
          ← Finset.mul_sum,← Finset.mul_sum,← Finset.mul_sum]
        push_cast
        ring_nf
    have hProd : Tendsto (fun n ↦ A n^n*B n^n*C n^n) atTop
      (𝓝 (charFun Q a*charFun R b*charFun T z)) := (hF'.mul hB').mul hN'
    have herror : Tendsto (fun n ↦ ‖D n^n-A n^n*B n^n*C n^n‖) atTop (𝓝 0) := by
      have hlim := ((huv.const_mul (|a| * |b| * Triang.crossMoment ν f g)).add
        (hu.const_mul (|a| * Triang.crossMoment ν f h))).add
        (hv.const_mul (|b| * Triang.crossMoment ν g h))
      simp only [mul_zero,add_zero] at hlim
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim (fun _ ↦ norm_nonneg _) ?_
      intro n
      have ha : ‖A n‖≤1 := Triang.phase_mean_norm_le (hf.const_mul _)
      have hb : ‖B n‖≤1 := Triang.phase_mean_norm_le (hg.const_mul _)
      have hc : ‖C n‖≤1 := Triang.phase_mean_norm_le (hh.const_mul _)
      have hd : ‖D n‖≤1 := Triang.phase_mean_norm_le
        (((hf.const_mul _).add (hg.const_mul _)).add (hh.const_mul _))
      have habc : ‖A n*B n*C n‖≤1 := by
        rw [norm_mul,norm_mul]
        nlinarith [mul_nonneg (norm_nonneg (A n)) (norm_nonneg (B n)),
          mul_le_of_le_one_right (norm_nonneg (A n)) hb,
          mul_le_of_le_one_right (mul_nonneg (norm_nonneg (A n)) (norm_nonneg (B n))) hc]
      have H := Triang.phase_triple_bound (ν:=ν) hf hg hh hfi hgi hhi hfg (hfG z) (hgG z)
        (a*u n) (b*v n) (w n)
      change ‖D n-A n*B n*C n‖≤_ at H
      have Hp := Triang.pow_close (D n) (A n*B n*C n) hd habc n
      rw [mul_pow,mul_pow] at Hp
      refine Hp.trans ((mul_le_mul_of_nonneg_left H (Nat.cast_nonneg n)).trans_eq ?_)
      simp only [abs_mul]
      ring
    have he : Tendsto (fun n ↦ D n^n-A n^n*B n^n*C n^n) atTop (𝓝 0) := by
      apply (tendsto_iff_norm_sub_tendsto_zero).mpr
      simpa only [sub_zero] using herror
    have H := he.add hProd
    simp only [zero_add] at H
    refine H.congr fun n ↦ ?_
    change _ = charFun (P.map (fun ω ↦ pack (J n ω))) t
    rw [hjchar]
    ring
  exact (H.continuous_comp hU).congr (fun n ↦ ae_of_all _ fun ω ↦ rfl) (ae_of_all _ fun x ↦ rfl)

end Asymptotics.SupportTwoCritical
