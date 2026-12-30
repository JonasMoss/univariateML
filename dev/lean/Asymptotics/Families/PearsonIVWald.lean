module

public import Asymptotics.Families.PearsonIVModel
public import Asymptotics.Families.PearsonIVEnvelope
public import Asymptotics.Basic.UnimodalWald
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global Pearson IV likelihood separation with a lower power bound

The normalized height controls every escape, including sequences on
which skew and power diverge simultaneously. Rational density evaluations
and spatial derivative recovery handle bounded heights.

## Deviations

The uniform power bound here is any constant strictly above one half.
This includes the unrestricted implemented fit and arbitrary fixed powers.
The sections permitting a free power to approach one half require an
additional argument.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open scoped ENNReal
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p q : V}

theorem entropy (hp : p ∈ proper) : Integrable (fun x ↦ L x p) (law p) := by
  let v : GQuantileWald.V := !₂[p 0,p 1]
  have hv : v ∈ GQuantileWald.D := hp.1
  have h := LocationScale.entropy hp.2 (p 3) hv
  have he : law p = LocationScale.law (p 2) (p 3) v := by
    rw [law_eq hp,LocationScale.model_eq _ _ hv]
    rfl
  rw [he]
  simp_rw [LocationScale.log_eq] at h
  exact h

theorem ratio_norm (p : V) (hq : q ∈ proper) :
    (∫⁻ x, ENNReal.ofReal (exp (L x q - L x p)) ∂law p) = 1 := by
  rw [law,lintegral_withDensity_eq_lintegral_mul _ ((cont_L p).measurable.exp.ennreal_ofReal)
    (show Measurable (fun x ↦ ENNReal.ofReal (exp (L x q - L x p))) from
      ((cont_L q).measurable.sub (cont_L p).measurable).exp.ennreal_ofReal)]
  rw [← normalized (q 0) hq.1 hq.2 (q 3)]
  apply lintegral_congr
  intro x
  rw [Pi.mul_apply,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add,show L x p + (L x q - L x p) = L x q by ring]
  rfl

theorem log_cont {g : V → ℝ} (hg : ContinuousOn g proper) :
    ContinuousOn (fun v ↦ L (g v) v) proper := by
  have hs : Continuous (fun v : V ↦ (!₂[v 2,v 3] : GQuantileWald.V)) := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact (EuclideanSpace.proj 2 : V →L[ℝ] ℝ).continuous
    · exact (EuclideanSpace.proj 3 : V →L[ℝ] ℝ).continuous
  let M := model 0 (σ := 1) one_pos
  have hZ : ContinuousOn (fun v : V ↦ log (normalizer (v 2) (v 3))) proper := by
    have h := (M.partition_convex.continuousOn M.isOpen_domain).comp hs.continuousOn
      (s := proper) (fun v hv ↦ hv.2)
    simpa [Function.comp_def,M,model] using h
  have hc (i : Fin 4) : ContinuousOn (fun v : V ↦ v i) proper :=
    (EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous.continuousOn
  have hz := (hg.sub (hc 0)).div (hc 1) (fun _ h ↦ h.1.ne')
  have ht := (continuousOn_const (c := (1 : ℝ))).add (hz.pow 2)
  exact ((((ht.log (fun v _ ↦ (show 0 < 1 + ((g v - v 0) / v 1)^2 by positivity).ne')).neg.mul
    (hc 2)).sub
    ((Real.continuous_arctan.comp_continuousOn hz).mul (hc 3)))).sub
      (((hc 1).log (fun _ h ↦ h.1.ne')).add hZ)

theorem modal (hp : p ∈ proper) :
    MonotoneOn (fun x ↦ L x p) (Iic (mode p)) ∧ AntitoneOn (fun x ↦ L x p) (Ici (mode p)) := by
  constructor
  · refine monotoneOn_of_deriv_nonneg (convex_Iic _) (cont_L p).continuousOn
      (fun x _ ↦ (deriv_L hp x).differentiableAt.differentiableWithinAt) ?_
    intro x hx
    rw [(deriv_L hp x).deriv]
    exact div_nonneg (sub_nonneg.mpr (interior_subset hx)) (Q_pos hp x).le
  · refine antitoneOn_of_deriv_nonpos (convex_Ici _) (cont_L p).continuousOn
      (fun x _ ↦ (deriv_L hp x).differentiableAt.differentiableWithinAt) ?_
    intro x hx
    rw [(deriv_L hp x).deriv]
    exact div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (interior_subset hx)) (Q_pos hp x).le

def divisor (q : V) := 1 + max (H q) 0

theorem divisor_bound (q : V) : 1 ≤ divisor q := le_add_of_nonneg_right (le_max_right _ _)

theorem divisor_cont : ContinuousOn divisor proper := by
  have hc (i : Fin 4) : ContinuousOn (fun v : V ↦ v i) proper :=
    (EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous.continuousOn
  have hm : ContinuousOn mode proper :=
    (hc 0).sub (((hc 1).mul (hc 3)).div (continuousOn_const.mul (hc 2))
      (fun v hv ↦ (show 0 < 2 * v 2 by linarith [hv.2]).ne'))
  exact continuousOn_const.add ((log_cont hm).sup continuousOn_const)

theorem away {F : Filter V} {a : EReal}
    (hc : Tendsto (fun q ↦ (mode q : EReal)) F (𝓝 a)) {x : ℝ} (hx : x ≠ a.toReal) :
    ∃ d > (0 : ℝ), ∀ᶠ q in F, d ≤ |x - mode q| := by
  have hn : (x : EReal) ≠ a := by
    intro he
    exact hx (by rw [← he,EReal.toReal_coe])
  rcases hn.lt_or_gt with hh | hh
  · obtain ⟨y,hy,hy'⟩ := EReal.exists_between_coe_real hh
    refine ⟨y-x,sub_pos.mpr (EReal.coe_lt_coe_iff.mp hy),?_⟩
    filter_upwards [hc.eventually (lt_mem_nhds hy')] with q hq
    linarith [EReal.coe_lt_coe_iff.mp hq,neg_le_abs (x - mode q)]
  · obtain ⟨y,hy,hy'⟩ := EReal.exists_between_coe_real hh
    refine ⟨x-y,sub_pos.mpr (EReal.coe_lt_coe_iff.mp hy'),?_⟩
    filter_upwards [hc.eventually (gt_mem_nhds hy)] with q hq
    linarith [EReal.coe_lt_coe_iff.mp hq,le_abs_self (x - mode q)]

theorem constants {m : ℝ} (hm : 1 / 2 < m) : ∃ a > (0 : ℝ), ∃ r > (1 : ℝ),
    ∀ u ≥ m, r * (a + 1 / sqrt (2 * u))^2 ≤ 1 := by
  have hs : 1 < sqrt (2*m) := by
    have h := sq_sqrt (show 0 ≤ 2*m by linarith)
    nlinarith [sqrt_nonneg (2*m)]
  have h₀ : 0 < sqrt (2*m) := zero_lt_one.trans hs
  have h₁ := (div_lt_one h₀).mpr hs
  obtain ⟨y,hy,hy'⟩ := exists_between h₁
  have hy₀ : 0 < y := lt_trans (by positivity) hy
  refine ⟨y - 1 / sqrt (2*m),sub_pos.mpr hy,(y^2)⁻¹,
    (one_lt_inv₀ (by positivity)).mpr (by nlinarith),fun u hu ↦ ?_⟩
  have ha : 0 < y - 1 / sqrt (2*m) := sub_pos.mpr hy
  rw [inv_mul_le_iff₀ (by positivity),mul_one]
  gcongr
  linarith [one_div_le_one_div_of_le h₀ (sqrt_le_sqrt (by linarith : 2*m ≤ 2*u))]

theorem tall {m : ℝ} (hm : 1 / 2 < m) {D : Set V} (hd : D ⊆ proper)
    (hm' : ∀ v ∈ D, m ≤ v 2) (p : V)
    (F : Filter V) [NeBot F] (a : EReal) (hD : D ∈ F)
    (hc : Tendsto (fun q ↦ (mode q : EReal)) F (𝓝 a)) (hb : Tendsto divisor F atTop) :
    ∃ δ : ℝ, δ < 0 ∧ ∀ᵐ x ∂law p, ∀ᶠ q in F, Unimodal.contrast L p divisor x q ≤ δ := by
  obtain ⟨s,hs,r,hr,hr'⟩ := constants hm
  have hr₀ := sub_pos.mpr hr
  refine ⟨-((r-1)/2),by linarith,?_⟩
  have hl : ∀ᵐ x ∂law p, x ≠ a.toReal := by
    exact ae_iff.mpr (withDensity_absolutelyContinuous _ _ (by simp))
  filter_upwards [hl] with x hx
  obtain ⟨d,hd₀,hx'⟩ := away hc hx
  let C := r * (1 - log s) - r * log d - L x p + (r-1)
  filter_upwards [hD,hx',hb.eventually (eventually_ge_atTop (2*C/(r-1))),
    hb.eventually (eventually_gt_atTop 1)] with v hv hv' hu ht
  have hxv : x ≠ mode v := by
    intro he
    rw [he,sub_self,abs_zero] at hv'
    exact hd₀.not_ge hv'
  have he : divisor v = 1 + H v := by
    unfold divisor at ht ⊢
    rw [max_eq_left (show 0 ≤ H v by
      by_contra! hn
      rw [max_eq_right hn.le] at ht
      linarith)]
  have htail := tail (hd hv) hxv (zero_lt_one.trans hr) hs (hr' _ (hm' v hv))
  have hu' := (div_le_iff₀ hr₀).mp hu
  unfold C at hu'
  change (L x v - L x p) / divisor v ≤ _
  rw [div_le_iff₀ (zero_lt_one.trans ht)]
  rw [he] at hu' ⊢
  linarith [mul_le_mul_of_nonneg_left (log_le_log hd₀ hv') (zero_lt_one.trans hr).le]

theorem lower_criteria (hp : p ∈ proper) {m : ℝ} (hm : 1 / 2 < m)
    {D : Set V} (hd : D ⊆ proper) (hm' : ∀ v ∈ D, m ≤ v 2) :
    Unimodal.Criteria (law p) D p L divisor mode := by
  let _ := probability hp
  refine ⟨fun v _ ↦ (cont_L v).measurable,(cont_L p).measurable,
    fun x ↦ (log_cont (g := fun _ ↦ x) continuousOn_const).mono hd,
    fun _ h ↦ ratio_norm _ (hd h),fun _ h ↦ modal (hd h),?_,
    fun _ _ ↦ divisor_bound _,divisor_cont.mono hd,?_,tall hm hd hm' p⟩
  · intro u hu he
    have hev : ∀ᵐ x ∂(volume : Measure ℝ), Tendsto (fun n ↦ L x (u n)) atTop (𝓝 (L x p)) :=
      ae_iff.mpr ((full p) (ae_iff.mp he))
    exact recovery hp (fun n ↦ hd (hu n)) (Measure.dense_of_ae hev) (fun _ hx ↦ hx)
  · refine ⟨fun x ↦ 1 + |L x p|, (integrable_const _).add (entropy hp).abs,?_⟩
    refine ae_of_all _ fun x v hv ↦ ?_
    have hi := divisor_bound v
    have h : L x v ≤ divisor v := (peak (hd hv) x).trans
      (le_trans (le_max_left _ _) (le_add_of_nonneg_left zero_le_one))
    rw [Unimodal.contrast,div_le_iff₀ (zero_lt_one.trans_le hi)]
    nlinarith [neg_le_abs (L x p),abs_nonneg (L x p)]

theorem lower_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hp : p ∈ proper) (s : IIDSample P (law p)) {m : ℝ} (hm : 1 / 2 < m) {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ proper, m ≤ q 2 → ε ≤ dist q p →
      sampleLogLikelihood s L n ω q < sampleLogLikelihood s L n ω p := by
  let _ := probability hp
  let _ : NullSingletonClass (law p) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  let D := {q ∈ proper | m ≤ q 2}
  have h := lower_criteria hp hm (D := D) (fun _ h ↦ h.1) (fun _ h ↦ h.2)
  filter_upwards [Unimodal.exclusion h s hε] with ω hω
  filter_upwards [hω] with n hn q hq hq'
  exact hn q ⟨hq,hq'⟩

end
end Asymptotics.PearsonIV.Mixed
end
