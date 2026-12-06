module

public import Asymptotics.Families.StudentSmallDfConfine
import all Asymptotics.Families.StudentSmallDfConfine
import all Asymptotics.Families.StudentCommon

set_option linter.style.header false

/-! # Location-scale confinement from a Student-type upper envelope -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Real

namespace Asymptotics.StudentNuisance

open StudentCommon (V bulkWeight awayWeight bulkWeight_bounds awayWeight_bounds
  bulkWeight_integrable awayWeight_integrable empirical_mono empirical_weight empirical_const_sub)
open StudentSmallDf (tailPenalty penalty_nonneg weighted_scale_bound weighted_location_bound)

/-- An arbitrary likelihood with the stated common tail envelope admits a
uniform exclusion outside a finite location and log-scale rectangle.
The projection need not be one-to-one or have bounded shape coordinates. -/
theorem nuisance_exclusion {Ω Θ : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) (ell : ℝ → Θ → ℝ) (truth : Θ) (S : Set Θ)
    (project : Θ → V)
    (ht : Measurable (fun x ↦ ell x truth))
    (hi : Integrable (fun x ↦ ell x truth) ν)
    {B a₀ : ℝ} (ha₀ : 0 < a₀)
    (hB : ∀ x θ, θ ∈ S → ell x θ ≤ B-(project θ) 1-a₀*tailPenalty x (project θ))
    {b e : ℝ} (hbpos : 0 < b) (he : 0 < e)
    (hc : 1/2 < a₀*b)
    {M0 d : ℝ} (hM0 : 0 < M0) (hd : 0 < d)
    (hbulk : b+e ≤ ∫ x, bulkWeight M0 x ∂ν)
    (haway : ∀ m, b+e ≤ ∫ x, awayWeight d m x ∂ν) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧ Excludes P (meanGap sample ell truth)
      (S \ {θ | |(project θ) 0| ≤ M ∧ |(project θ) 1| ≤ H}) 1 := by
  let L := (∫ x, ell x truth ∂ν)-2
  let c := a₀*b
  have hcp : 0 < c := by linarith [show 1/2 < c from hc]
  let lo := (L-B+c*Real.log (d^2/2))/(2*c-1)
  let M := M0+Real.sqrt (2*Real.exp ((B-L-lo)/c))*Real.exp (B-L)
  let H := |lo|+|B-L|
  have hM : 0 ≤ M := by dsimp [M]; positivity
  have hH : 0 ≤ H := by dsimp [H]; positivity
  let K := Icc (-(M0+d)) (M0+d)
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  let : Nonempty K := ⟨⟨0,by dsimp [K]; constructor <;> linarith⟩⟩
  let v (x : ℝ) : C(K,ℝ) := ⟨fun m ↦ awayWeight d m.val x, by unfold awayWeight; fun_prop⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr (fun m ↦ by
    change Measurable (awayWeight d m.val)
    unfold awayWeight
    fun_prop)
  have hvi : Integrable v ν :=
    (integrable_const (1:ℝ)).mono' hv.aestronglyMeasurable (ae_of_all _ fun x ↦
      (ContinuousMap.norm_le (v x) zero_le_one).mpr fun m ↦ by
        change ‖awayWeight d m.val x‖ ≤ 1
        rw [Real.norm_of_nonneg (awayWeight_bounds d _ _).1]
        exact (awayWeight_bounds d _ _).2)
  have hb : Measurable (bulkWeight M0) := by unfold bulkWeight; fun_prop
  let G (n : ℕ) : Set Ω :=
    {w | 0 < n} ∩ {w | b ≤ empiricalMean sample (bulkWeight M0) n w} ∩
      {w | ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < e} ∩
      {w | L+1 ≤ empiricalMean sample (fun x ↦ ell x truth) n w}
  have mm {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
      [BorelSpace F] [SecondCountableTopology F] {f : ℝ → F}
      (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0 < n} := by
      by_cases hn : 0 < n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm hb n))).inter
      (nullMeasurableSet_lt ((mm hv n).sub_const _).norm aemeasurable_const)).inter
      (nullMeasurableSet_le aemeasurable_const (mm ht n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hb (bulkWeight_integrable M0),
      sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae ht hi] with w hwB hwV hwT
    have hbc : b < ∫ x, bulkWeight M0 x ∂ν := by linarith [hbulk]
    have htc : L+1 < ∫ x, ell x truth ∂ν := by dsimp [L]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ), hwB.eventually_const_lt hbc,
      Metric.tendsto_nhds.mp hwV e he, hwT.eventually_const_lt htc] with n hn hbn hvn htn
    exact ⟨⟨⟨hn,hbn.le⟩,by simpa [dist_eq_norm] using hvn⟩,htn.le⟩
  refine ⟨M,H,hM,hH,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw θ hθ
  let p := project θ
  by_contra! hcomp
  have hn := hw.1.1.1
  have hbmean := hw.1.1.2
  have htruth := hw.2
  let A₀ := empiricalMean sample (fun x ↦ tailPenalty x p) n w
  let A := a₀*A₀
  have hA₀ : 0 ≤ A₀ := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun i _ ↦ penalty_nonneg _ p)
  have hA : 0 ≤ A := mul_nonneg ha₀.le hA₀
  have hupper := empirical_mono sample n w (fun x ↦ hB x θ hθ.1)
  change empiricalMean sample (fun x ↦ ell x θ) n w ≤
    empiricalMean sample (fun x ↦ B-p 1-a₀*tailPenalty x p) n w at hupper
  rw [empirical_const_sub sample hn,empirical_weight] at hupper
  have hcomp' : L ≤ B-p 1-A := by
    change meanGap sample ell truth n w θ ≤ 1 at hcomp
    unfold meanGap at hcomp
    change L+1 ≤ empiricalMean sample (fun x ↦ ell x truth) n w at htruth
    change _ ≤ B-p 1-A at hupper
    linarith
  have hscale₀ : b*(Real.log (d^2/2)-2*p 1) ≤ A₀ := by
    let q : ℝ → ℝ := if p 0 ∈ K then awayWeight d (p 0) else bulkWeight M0
    have hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1 := by
      intro x
      by_cases h : p 0 ∈ K <;> simp [q,h,awayWeight_bounds,bulkWeight_bounds]
    have hfar : ∀ x, 0 < q x → d ≤ |x-p 0| := by
      intro x hx
      by_cases h : p 0 ∈ K
      · simp only [q,ite_eq_left h,awayWeight,lt_max_iff,lt_irrefl, false_or] at hx
        have ht := (lt_min_iff.mp hx).2
        have hh : 1 ≤ |x-p 0|/d := by linarith
        simpa using (le_div_iff₀ hd).mp hh
      · simp only [q,ite_eq_right h,bulkWeight,lt_max_iff,lt_irrefl,false_or] at hx
        have hxx : |x| ≤ M0 := by
          have hh := (sub_pos.mp hx).le
          have hM2 : 0 < M0^2 := by positivity
          have := (div_le_iff₀ hM2).mp hh
          exact (sq_le_sq₀ (abs_nonneg x) hM0.le).mp (by simpa only [sq_abs,one_mul] using this)
        have hm : M0+d ≤ |p 0| := by
          by_contra! hlt
          exact h ⟨by linarith [(abs_lt.mp hlt).1],by linarith [(abs_lt.mp hlt).2]⟩
        have ha := abs_sub_abs_le_abs_sub (p 0) x
        rw [abs_sub_comm] at ha
        linarith
    have hqmean : b ≤ empiricalMean sample q n w := by
      by_cases h : p 0 ∈ K
      · let m : K := ⟨p 0,h⟩
        let E : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ m
        have he : E (∫ x, v x ∂ν) = ∫ x, awayWeight d (p 0) x ∂ν :=
          (E.integral_comp_comm hvi).symm
        have hvn : ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < e := hw.1.2
        have hv' := (ContinuousMap.norm_coe_le_norm
          (empiricalMean sample v n w - ∫ x, v x ∂ν) m).trans_lt hvn
        have he' : E (empiricalMean sample v n w - ∫ x, v x ∂ν) =
            empiricalMean sample (awayWeight d (p 0)) n w - ∫ x, awayWeight d (p 0) x ∂ν := by
          rw [empiricalMean,map_sub,he,map_smul,map_sum]
          rfl
        have hvE : ‖E (empiricalMean sample v n w - ∫ x, v x ∂ν)‖ < e := hv'
        rw [he',Real.norm_eq_abs] at hvE
        simp only [q,ite_eq_left h]
        linarith [(abs_lt.mp hvE).1,haway (p 0)]
      · simpa [q,h] using hbmean
    let a := Real.log (d^2/2)-2*p 1
    by_cases ha : 0 ≤ a
    · have h := empirical_mono sample n w (weighted_scale_bound p q hd hq hfar)
      rw [empirical_weight] at h
      simpa only [mul_comm a b] using (mul_le_mul_of_nonneg_left hqmean ha).trans h
    · exact (mul_nonpos_of_nonneg_of_nonpos hbpos.le (le_of_not_ge ha)).trans hA₀
  have hloc₀ : b*Real.log (1+(max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2) ≤ A₀ := by
    have h := empirical_mono sample n w (weighted_location_bound p hM0)
    rw [empirical_weight] at h
    have hz := (mul_le_mul_of_nonneg_left hbmean (Real.log_nonneg (by nlinarith [sq_nonneg (max 0 (|p 0|-M0)*Real.exp (-p 1))]))).trans h
    linarith only [hz, mul_comm b (Real.log (1 + (max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2))]
  have hscale : c*(Real.log (d^2/2)-2*p 1) ≤ A := by
    have hh := mul_le_mul_of_nonneg_left hscale₀ ha₀.le
    dsimp [c,A]
    nlinarith only [hh]
  have hloc : c*Real.log (1+(max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2) ≤ A := by
    have hh := mul_le_mul_of_nonneg_left hloc₀ ha₀.le
    dsimp [c,A]
    nlinarith only [hh]
  obtain ⟨hhi,hlo,hm⟩ := Face.StudentT.confinement_from_penalties (show 1/2 < c from hc) hA hcomp' hscale hloc
  have hp0 : |p 0| ≤ M := hm
  have hp1 : |p 1| ≤ H := by
    change lo ≤ p 1 at hlo
    rw [abs_le]
    constructor <;> dsimp [H] <;> linarith [le_abs_self (B-L),neg_abs_le lo,abs_nonneg lo,abs_nonneg (B-L)]
  exact hθ.2 ⟨hp0,hp1⟩

theorem awayWeight_mean {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {C : ℝ} (hC : 0 < C)
    (hinterval : ∀ m d : ℝ, 0 < d → (ν (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d))
    {u : ℝ} (hu : u < 1) : ∃ d > (0:ℝ), ∀ m, u ≤ ∫ x, awayWeight d m x ∂ν := by
  let d := (1-u)/(4*C)
  have hd : 0 < d := by dsimp [d]; positivity
  refine ⟨d,hd,fun m ↦ ?_⟩
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hle (x : ℝ) : 1-awayWeight d m x ≤ S.indicator (fun _ ↦ (1:ℝ)) x := by
    by_cases hx : x ∈ S
    · rw [Set.indicator_of_mem hx]
      linarith [(awayWeight_bounds d m x).1]
    · rw [Set.indicator_of_notMem hx]
      have ha : 2*d ≤ |x-m| := by
        by_contra! h
        apply hx
        exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
      have hq : 2 ≤ |x-m|/d := (le_div_iff₀ hd).mpr ha
      unfold awayWeight
      rw [min_eq_left (by linarith),max_eq_right zero_le_one]
      norm_num
  have hi := (integrable_const (μ := ν) (1:ℝ)).sub (awayWeight_integrable d m)
  have h := integral_mono hi ((integrable_const (1:ℝ)).indicator hmeas) hle
  rw [integral_sub' (integrable_const 1) (awayWeight_integrable d m), integral_indicator hmeas] at h
  simp only [integral_const,measure_univ,ENNReal.toReal_one,smul_eq_mul,mul_one,
    Measure.restrict_apply_univ,measureReal_def] at h
  have hS := hinterval m d hd
  have he : C*(4*d) = 1-u := by dsimp [d]; field_simp
  change (ν S).toReal ≤ C*(4*d) at hS
  rw [he] at hS
  linarith


theorem bulkWeight_mean {ν : Measure ℝ} [IsProbabilityMeasure ν] {u : ℝ} (hu : u < 1) :
    ∃ M > (0:ℝ), u ≤ ∫ x, bulkWeight M x ∂ν := by
  have hlim : Tendsto (fun n : ℕ ↦ ∫ x, bulkWeight ((n:ℝ)+1) x ∂ν) atTop
      (𝓝 (∫ x, (1:ℝ) ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence (fun _ ↦ (1:ℝ))
    · intro n
      exact ((by unfold bulkWeight; fun_prop : Measurable (bulkWeight ((n:ℝ)+1))).aestronglyMeasurable)
    · exact integrable_const _
    · intro n
      exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (bulkWeight_bounds _ _).1]; exact (bulkWeight_bounds _ _).2
    · filter_upwards [] with x
      have ht : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)^2) atTop atTop :=
        (tendsto_pow_atTop (by decide : (2:ℕ) ≠ 0)).comp (tendsto_atTop_add_const_right _ _ (tendsto_natCast_atTop_atTop : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop))
      have hzero : Tendsto (fun n : ℕ ↦ x^2/((n:ℝ)+1)^2) atTop (𝓝 0) :=
        tendsto_const_nhds.div_atTop ht
      have hh := (tendsto_const_nhds (x := (0:ℝ))).max ((tendsto_const_nhds (x := (1:ℝ))).sub hzero)
      simpa [bulkWeight] using hh
  simp only [integral_const,probReal_univ,one_smul] at hlim
  obtain ⟨n,hn⟩ := eventually_atTop.mp (hlim.eventually (Ioi_mem_nhds hu))
  exact ⟨(n:ℝ)+1,by positivity,(hn n le_rfl).le⟩

end Asymptotics.StudentNuisance
