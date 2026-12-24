module

public import Asymptotics.Intrinsic.LogTangent
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Tangent
import all Asymptotics.Intrinsic.Envelope
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # A dominated chart differentiable only at the truth

## Deviations

The local image must contain all sufficiently close trials, with arbitrarily
small preimages. Density sections are continuous on the chart ball off a
common null set. The derivative is supplied as a linear map into L² with
specified pointwise representatives. No strict derivative is required.
-/

@[expose] public section
open TopologicalSpace MeasureTheory Filter Topology Real Set RealInnerProductSpace
namespace Asymptotics.Intrinsic
variable {X E : Type*} [MeasurableSpace X] [NormedAddCommGroup E] [NormedSpace ℝ E]
    [FiniteDimensional ℝ E] {μ : Measure X}
local notation "L" => Lp ℝ 2 μ

private theorem vanish {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    (g : ι → L) (f : ι → X → ℝ) (hv : ∀ᶠ i in l, ⇑(g i) =ᵐ[μ] f i)
    {W : X → ℝ} (hw : Integrable W μ)
    (hb : ∀ᶠ i in l, ∀ᵐ x ∂μ, (f i x)^2 ≤ W x)
    (ht : ∀ᵐ x ∂μ, Tendsto (fun i ↦ f i x) l (𝓝 0)) :
    Tendsto (fun i ↦ ‖g i‖) l (𝓝 0) := by
  have hi : Tendsto (fun i ↦ ∫ x, (f i x)^2 ∂μ) l (𝓝 0) := by
    rw [← integral_zero X ℝ (μ:=μ)]
    apply tendsto_integral_filter_of_dominated_convergence _ _ _ hw
    · exact ht.mono fun x hx ↦ by simpa using hx.pow 2
    · filter_upwards [hv] with i hi
      exact ((Lp.memLp _).ae_eq hi).integrable_sq.aestronglyMeasurable
    · filter_upwards [hb] with i hi
      exact hi.mono fun x hx ↦ by rw [Real.norm_of_nonneg (sq_nonneg _)]; exact hx
  have h : Tendsto (fun i ↦ ‖g i‖^2) l (𝓝 0) := by
    apply hi.congr'
    filter_upwards [hv] with i hi
    rw [norm_sq_integral]
    exact integral_congr_ae (hi.mono fun x hx ↦ congrArg (fun z : ℝ ↦ z^2) hx.symm)
  simpa [Real.sqrt_sq (norm_nonneg _)] using h.sqrt

/-- Local analytic data on a parameter ball, independent of any inverse or cover. -/
def RootPatch (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ)) (f : E → X → ℝ) : Prop :=
  ∃ (δ : ℝ) (W : X → ℝ), 0 < δ ∧ Integrable W μ ∧
    (∀ h, ‖h‖ ≤ δ → f h ∈ Q) ∧
    (∀ᵐ x ∂μ, ContinuousOn (fun h ↦ f h x) (Metric.closedBall 0 δ)) ∧
    ∀ h, ‖h‖ ≤ δ → ∀ᵐ x ∂μ, (2*(√(f h x)-√(p x)))^2 ≤ W x * ‖h‖^2

/-- The chart is centered at zero. The bound is on the doubled chord. -/
structure FirstChart (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (f : E → X → ℝ) (A : E →L[ℝ] Lp ℝ 2 μ) (D : X → E →L[ℝ] ℝ) : Prop where
  zero : f 0 = p
  version : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ D x h
  deriv : ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ 2*(√(f h x)-√(p x))) (D x) 0
  cover : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
    ∃ h, ‖h‖ ≤ b ∧ f h = q
  localData : RootPatch μ p Q f

namespace FirstChart
variable {p : X → ℝ} {Q : Set (X → ℝ)} {f : E → X → ℝ}
    {A : E →L[ℝ] Lp ℝ 2 μ} {D : X → E →L[ℝ] ℝ}

omit [FiniteDimensional ℝ E] in
theorem of_log (hz : f 0 = p) (hp : ∀ x, 0 ≤ p x)
    (hv : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ D x h)
    (hc : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
      ∃ h, ‖h‖ ≤ b ∧ f h = q)
    {δ : ℝ} (hδ : 0 < δ) (hQ : ∀ h, ‖h‖ ≤ δ → f h ∈ Q)
    (u : X → E → ℝ) (score : X → E →L[ℝ] ℝ)
    (hu : ∀ᵐ x ∂μ, u x 0 = 0 ∧ HasFDerivAt (u x) (score x) 0 ∧
      D x = √(p x) • score x ∧ ContinuousOn (u x) (Metric.closedBall 0 δ) ∧
      ∀ h, ‖h‖ ≤ δ → f h x = p x * exp (u x h))
    {W : X → ℝ} (hw : Integrable W μ)
    (hg : ∀ h, ‖h‖ ≤ δ → ∀ᵐ x ∂μ, f h x - p x - p x*u x h ≤ W x*‖h‖^2) :
    FirstChart μ p Q f A D := by
  refine ⟨hz,hv,?_,hc,δ,_,hδ,hw.const_mul 4,hQ,?_,?_⟩
  · filter_upwards [hu] with x hx
    obtain ⟨h0,hd,hD,_,he⟩ := hx
    have hh := ((((hd.const_smul ((2:ℝ)⁻¹)).exp).const_smul (√(p x))).sub_const
      (√(p x))).const_smul (2:ℝ)
    have hd' : HasFDerivAt (fun h ↦ 2*(√(p x)*exp ((2:ℝ)⁻¹*u x h)-√(p x))) (D x) 0 := by
      apply hh.congr_fderiv
      ext y
      simp [h0,hD,smul_apply]
      ring
    apply hd'.congr_of_eventuallyEq
    filter_upwards [Metric.closedBall_mem_nhds (0:E) hδ] with h hh'
    rw [he h (by simpa using hh'),sqrt_mul (hp x),show exp (u x h) =
        exp (2⁻¹*u x h)^2 by rw [sq,← exp_add]; congr 1; ring,sqrt_sq (exp_pos _).le]
  · filter_upwards [hu] with x hx
    exact (continuousOn_const.mul (continuous_exp.comp_continuousOn hx.2.2.2.1)).congr
      (fun h hh ↦ hx.2.2.2.2 h (by simpa using hh))
  · intro h hh
    filter_upwards [hu,hg h hh] with x hx hg'
    change _ ≤ 4*W x*‖h‖^2
    rw [mul_pow,mul_assoc 4]
    have he := (root_gap (hp x) (hx.2.2.2.2 h hh)).trans hg'
    linarith

theorem simultaneous_of_patch (H : RootPatch μ p Q f) :
    ∃ (δ : ℝ) (W : X → ℝ), 0 < δ ∧ Integrable W μ ∧
      (∀ h, ‖h‖ ≤ δ → f h ∈ Q) ∧
      ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ f h x) (Metric.closedBall 0 δ) ∧
        ∀ h, ‖h‖ ≤ δ → (2*(√(f h x)-√(p x)))^2 ≤ W x*‖h‖^2 := by
  obtain ⟨δ,W,hδ,hw,hQ,hc,hb⟩ := H
  let I := Metric.closedBall (0:E) δ
  let : Nonempty I := ⟨⟨0,Metric.mem_closedBall_self hδ.le⟩⟩
  obtain ⟨u,hu⟩ := exists_dense_seq I
  refine ⟨δ,W,hδ,hw,hQ,?_⟩
  filter_upwards [hc,ae_all_iff.mpr (fun i ↦ hb (u i) (by simpa only [I,Metric.mem_closedBall,dist_zero_right] using (u i).property))] with x hx h
  refine ⟨hx,fun y hy ↦ ?_⟩
  have hm : Continuous (fun i : I ↦ f i.val x) := continuousOn_iff_continuous_domRestrict.mp hx
  exact hu.induction_on (p:=fun i ↦ (2*(√(f i.val x)-√(p x)))^2 ≤ W x*‖i.val‖^2)
    ⟨y,by simpa [I] using hy⟩ (isClosed_le ((continuous_const.mul (hm.sqrt.sub continuous_const)).pow 2) (by fun_prop)) h

theorem simultaneous (H : FirstChart μ p Q f A D) :
    ∃ (δ : ℝ) (W : X → ℝ), 0 < δ ∧ Integrable W μ ∧
      (∀ h, ‖h‖ ≤ δ → f h ∈ Q) ∧
      ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ f h x) (Metric.closedBall 0 δ) ∧
        ∀ h, ‖h‖ ≤ δ → (2*(√(f h x)-√(p x)))^2 ≤ W x*‖h‖^2 :=
  simultaneous_of_patch H.localData

omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] in
private theorem point_norm {c : ℝ} {y : E} {z : ℝ} (h : z^2 ≤ c*‖y‖^2) :
    ‖z‖ ≤ √|c| *‖y‖ := by
  apply le_of_sq_le_sq _ (by positivity)
  rw [Real.norm_eq_abs,sq_abs,mul_pow,sq_sqrt (abs_nonneg _)]
  exact h.trans (mul_le_mul_of_nonneg_right (le_abs_self _) (sq_nonneg _))

omit [FiniteDimensional ℝ E] in
private theorem remainder_dom {g : E → ℝ} {S : E →L[ℝ] ℝ}
    (hz : g 0 = 0) (hd : HasFDerivAt g S 0) {δ w : ℝ} (hδ : 0 < δ)
    (hb : ∀ h, ‖h‖ ≤ δ → g h ^ 2 ≤ w*‖h‖^2) {y : E} (hy : ‖y‖ ≤ δ) :
    (‖y‖⁻¹ * ‖g y - S y‖)^2 ≤ 4*|w| := by
  have hs : ‖S‖ ≤ √|w| := by
    apply hd.le_of_lip' (sqrt_nonneg _)
    filter_upwards [Metric.closedBall_mem_nhds (0:E) hδ] with h hh
    rw [hz,sub_zero,sub_zero]
    exact point_norm (hb h (by simpa using hh))
  by_cases he : y = 0
  · simp [he]
  have hpos := norm_pos_iff.mpr he
  have h : ‖y‖⁻¹ * ‖g y - S y‖ ≤ 2 * √|w| := by
    rw [inv_mul_le_iff₀ hpos]
    exact (norm_sub_le _ _).trans ((add_le_add (point_norm (hb y hy))
      ((S.le_opNorm y).trans (mul_le_mul_of_nonneg_right hs hpos.le))).trans (le_of_eq (by ring)))
  simpa [mul_pow,sq_sqrt (abs_nonneg w),show (2:ℝ)^2 = 4 by norm_num] using pow_le_pow_left₀ (by positivity) h 2

omit [FiniteDimensional ℝ E] in
theorem truth (H : FirstChart μ p Q f A D) : p ∈ Q := by
  obtain ⟨_,_,hδ,_,hQ,_⟩ := H.localData
  simpa [H.zero] using hQ 0 (by simpa using hδ.le)

omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] in
theorem origin_of_zero (hz : f 0 = p) : chord μ p (f 0) = 0 := by
  rw [hz]
  simp only [chord,sub_self,mul_zero,show (fun _ : X ↦ (0 : ℝ)) = 0 from rfl]
  split
  · exact MemLp.toLp_zero _
  · rfl

omit [FiniteDimensional ℝ E] in
theorem origin (H : FirstChart μ p Q f A D) : chord μ p (f 0) = 0 :=
  origin_of_zero H.zero

theorem dqm_of_patch (hz : f 0 = p)
    (hv : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ D x h)
    (hd : ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ 2*(√(f h x)-√(p x))) (D x) 0)
    (H : RootPatch μ p Q f) (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x) : HasFDerivAt (fun h ↦ chord μ p (f h)) A 0 := by
  obtain ⟨δ,W,hδ,hw,hQ,hb⟩ := simultaneous_of_patch H
  let g (h : E) (x : X) := 2*(√(f h x)-√(p x))
  let F (h : E) := ‖h‖⁻¹ • (chord μ p (f h) - A h)
  have h0 (x) : g 0 x = 0 := by simp [g,hz]
  have ht : Tendsto (fun h ↦ ‖F h‖) (𝓝 0) (𝓝 0) := by
    apply vanish F (fun h x ↦ ‖h‖⁻¹ * (g h x - D x h)) _ (hw.abs.const_mul 4)
    · filter_upwards [Metric.closedBall_mem_nhds (0:E) hδ] with h hh
      filter_upwards [hd,hb] with x hx hbx
      simpa only [Real.norm_eq_abs,sq_abs,mul_pow] using
        remainder_dom (g:=fun t ↦ g t x) (h0 x) hx hδ hbx.2 (y:=h) (by simpa using hh)
    · filter_upwards [hd] with x hx
      apply tendsto_zero_iff_norm_tendsto_zero.mpr
      have he := hasFDerivAt_iff_tendsto.mp hx
      simpa only [g,hz,sub_self,mul_zero,sub_zero,norm_mul,
        Real.norm_of_nonneg (inv_nonneg.mpr (norm_nonneg _))] using he
    · filter_upwards [Metric.closedBall_mem_nhds (0:E) hδ] with h hh
      have hf := hq _ (hQ h (by simpa using hh))
      have hp := hq p (hz ▸ hQ 0 (by simpa using hδ.le))
      filter_upwards [Lp.coeFn_smul ‖h‖⁻¹ (chord μ p (f h) - A h),
        Lp.coeFn_sub (chord μ p (f h)) (A h),hv h,chord_ae hp.1 hp.2 hf.1 hf.2]
        with x hs hd ha hc
      simp only [F,g,hs,Pi.smul_apply,smul_eq_mul,hd,Pi.sub_apply,ha,hc]
  rw [hasFDerivAt_iff_tendsto]
  simpa only [F,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (norm_nonneg _)),
    origin_of_zero hz,sub_zero] using ht

/-- Local inverse estimate at the truth, with no global cover. -/
theorem inverse_bound (hz : f 0 = p)
    (ht : HasFDerivAt (fun h ↦ chord μ p (f h)) A 0) (hi : Function.Injective A)
    (hp : Integrable p μ ∧ ∀ x, 0 ≤ p x) :
    ∃ C b : ℝ, 0 < C ∧ 0 < b ∧ ∀ y, ‖y‖ ≤ b →
      (Integrable (f y) μ ∧ ∀ x, 0 ≤ f y x) →
      ∀ r : ℝ, 0 < r → hellingerSq μ p (f y) ≤ r^2 → ‖y‖ ≤ C*r := by
  obtain ⟨K,hK,hk⟩ := A.toLinearMap.injective_iff_antilipschitz.mp hi
  have hk' : 0 < (K : ℝ) := by exact_mod_cast hK
  have he := ht.isLittleO.bound (show 0 < 1 / (2*(K:ℝ)) by positivity)
  obtain ⟨b,hb,hb'⟩ := Metric.mem_nhds_iff.mp he
  refine ⟨4*K,b/2,by positivity,half_pos hb,fun y hy hf r hr hd ↦ ?_⟩
  have h := hb' (show y ∈ Metric.ball (0:E) b by simpa using hy.trans_lt (half_lt_self hb))
  change ‖chord μ p (f y) - chord μ p (f 0) - A (y-0)‖ ≤ _ at h
  rw [origin_of_zero hz,sub_zero,sub_zero,div_mul_eq_mul_div,one_mul,le_div_iff₀ (by positivity)] at h
  have ha : ‖y‖ ≤ K * ‖A y‖ := by simpa [dist_eq_norm] using hk.le_mul_dist y 0
  have hn : ‖chord μ p (f y)‖ ≤ 2*r := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [chord_sq hp.1 hp.2 hf.1 hf.2]
    nlinarith only [hd]
  have hh := norm_sub_norm_le (A y) (chord μ p (f y))
  rw [norm_sub_rev] at hh
  nlinarith only [h,ha,mul_le_mul_of_nonneg_left hh hk'.le,mul_le_mul_of_nonneg_left hn hk'.le]

omit [FiniteDimensional ℝ E] [NormedSpace ℝ E] in
theorem continuous_sections {I : Type*} [PseudoMetricSpace I]
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x) (hp : p ∈ Q)
    {δ : ℝ} {W : X → ℝ} (hw : Integrable W μ) (hQ : ∀ h, ‖h‖ ≤ δ → f h ∈ Q)
    (hb : ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ f h x) (Metric.closedBall 0 δ) ∧
      ∀ h, ‖h‖ ≤ δ → (2*(√(f h x)-√(p x)))^2 ≤ W x*‖h‖^2)
    (u : I → E) (hcont : Continuous u) (hu : ∀ i, ‖u i‖ ≤ δ) :
    Continuous (fun i ↦ chord μ p (f (u i))) ∧
      ∀ᵐ x ∂μ, Continuous (fun i ↦ 2*(√(f (u i) x)-√(p x))) := by
  let z (i : I) (x : X) := 2*(√(f (u i) x)-√(p x))
  have hz : ∀ᵐ x ∂μ, Continuous (fun i : I ↦ z i x) ∧
      ∀ i : I, z i x ^ 2 ≤ |W x| * δ^2 := by
    filter_upwards [hb] with x hx
    have hc : Continuous (fun i : I ↦ f (u i) x) :=
      hx.1.comp_continuous hcont
        (fun i ↦ by simpa using (hu i))
    exact ⟨continuous_const.mul (hc.sqrt.sub continuous_const),fun i ↦
      (hx.2 (u i) (hu i)).trans (mul_le_mul (le_abs_self _)
        (pow_le_pow_left₀ (norm_nonneg _) (hu i) 2) (sq_nonneg _) (abs_nonneg _))⟩
  let c (i : I) := chord μ p (f (u i))
  have hv (i : I) : ⇑(c i) =ᵐ[μ] z i := by
    have h₁ := hq _ hp
    have h₂ := hq _ (hQ _ (hu i))
    exact chord_ae h₁.1 h₁.2 h₂.1 h₂.2
  have hc : Continuous c := by
    apply continuous_iff_continuousAt.mpr
    intro i
    rw [ContinuousAt,tendsto_iff_norm_sub_tendsto_zero]
    apply vanish (fun j ↦ c j-c i) (fun j x ↦ z j x-z i x) _
      ((hw.abs.mul_const (δ^2)).const_mul 4)
    · exact Eventually.of_forall fun j ↦ hz.mono fun x hx ↦ by
        change (z j x-z i x)^2 ≤ 4*(|W x| *δ^2)
        nlinarith only [hx.2 i,hx.2 j,sq_nonneg (z j x+z i x)]
    · exact hz.mono fun x hx ↦ by simpa using
        (hx.1.continuousAt (x:=i) |>.tendsto.sub (tendsto_const_nhds (x:=z i x)))
    · exact Eventually.of_forall fun j ↦
        (Lp.coeFn_sub _ _).trans ((hv j).sub (hv i))
  exact ⟨hc,hz.mono fun _ hx ↦ hx.1⟩

variable (H : FirstChart μ p Q f A D)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
include H hq

theorem dqm : HasFDerivAt (fun h ↦ chord μ p (f h)) A 0 :=
  dqm_of_patch H.zero H.version H.deriv H.localData hq

/-- Invert distance to truth without requiring pairwise identifiability. -/
theorem lift (hi : Function.Injective A) :
    ∃ C : ℝ, 0 < C ∧ ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∀ q ∈ Q, hellingerSq μ p q ≤ r^2 → ∃ y, ‖y‖ ≤ C*r ∧ f y = q := by
  obtain ⟨C,b,hC,hb,hinv⟩ := inverse_bound H.zero (H.dqm hq) hi (hq _ H.truth)
  obtain ⟨ρ,hρ,hl⟩ := H.cover _ hb
  refine ⟨C,hC,ρ,hρ,fun r hr hrρ q hq' hd ↦ ?_⟩
  obtain ⟨y,hy,rfl⟩ := hl q hq' (hd.trans (pow_le_pow_left₀ hr.le hrρ 2))
  exact ⟨y,hinv y hy (hq _ hq') r hr hd,rfl⟩

theorem rootBound (hi : Function.Injective A) : RootBound μ p Q := by
  obtain ⟨C,hC,ρ,hρ,hl⟩ := H.lift hq hi
  obtain ⟨δ,W,hδ,hw,_,_,hb⟩ := H.localData
  refine ⟨min ρ (δ/C),_,by positivity,hw.abs.mul_const (C^2),?_⟩
  intro r hr hr' q hq' hd
  obtain ⟨hrρ,hrδ⟩ := le_min_iff.mp hr'
  obtain ⟨y,hy,rfl⟩ := hl _ hr hrρ _ hq' hd
  have hy' : ‖y‖ ≤ δ := hy.trans (by rw [mul_comm]; exact (le_div_iff₀ hC).mp hrδ)
  filter_upwards [hb y hy'] with x hx
  have ht := hx.trans (mul_le_mul (le_abs_self _) (pow_le_pow_left₀ (norm_nonneg _) hy 2)
    (sq_nonneg _) (abs_nonneg _))
  change _ ≤ |W x| * C^2 * r^2
  nlinarith only [ht,sq_nonneg (√(f y x)-√(p x))]

theorem reach (u : E) (δ : ℝ) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∃ q ∈ Q, ‖scaled μ p n q - A u‖ < δ := by
  obtain ⟨b,_,hb,_,hQ,_⟩ := H.localData
  let ε := δ / (‖u‖+1)
  have hε : 0 < ε := by unfold ε; positivity
  let t := fun n : ℕ ↦ √(n : ℝ)
  have ht : Tendsto t atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hz : Tendsto (fun n ↦ (t n)⁻¹ • u) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp ht).smul_const u
  filter_upwards [hz.eventually (Metric.closedBall_mem_nhds (0:E) hb),
    hz.eventually ((H.dqm hq).isLittleO.bound hε),ht.eventually (eventually_gt_atTop 0)]
    with n hn he hp
  let v := (t n)⁻¹ • u
  have hv : t n • v = u := smul_inv_smul₀ hp.ne' _
  refine ⟨f v,hQ v (by simpa [v] using hn),?_⟩
  change ‖chord μ p (f v) - chord μ p (f 0) - A (v-0)‖ ≤ ε * ‖v-0‖ at he
  rw [H.origin,sub_zero,sub_zero] at he
  have h := mul_le_mul_of_nonneg_left he hp.le
  rw [← Real.norm_of_nonneg hp.le,← norm_smul,mul_left_comm,← norm_smul,hv,
    smul_sub,← map_smul,hv] at h
  refine h.trans_lt ?_
  have hε' : ε*(‖u‖+1) = δ := div_mul_cancel₀ _ (by positivity)
  linarith

variable (ev : X → Lp ℝ 2 μ →L[ℝ] ℝ)

/-- Projection followed by evaluation in a finite tangent frame is continuous
on L². No continuity of unrestricted evaluation is used. -/
theorem pointwise (hi : Function.Injective A)
    (he : ∀ᵐ x ∂μ, D x = (ev x).comp A) :
    PointwiseTangent μ p Q (fun q x ↦ ev x (chord μ p q)) := by
  obtain ⟨C,hC,ρ,hρ,hl⟩ := H.lift hq hi
  filter_upwards [H.deriv,he] with x hx hex
  have ht := hx.sub ((ev x).hasFDerivAt.comp 0 (H.dqm hq))
  rw [hex,sub_self] at ht
  intro ε hε
  have ht' := ht.isLittleO.bound (show 0 < √ε / C by positivity)
  obtain ⟨b,hb,hb'⟩ := Metric.mem_nhds_iff.mp ht'
  refine ⟨min ρ (b/(2*C)),by positivity,?_⟩
  intro r hr hr' q hq' hd
  obtain ⟨hrρ,hrb⟩ := le_min_iff.mp hr'
  obtain ⟨y,hy,rfl⟩ := hl _ hr hrρ _ hq' hd
  have hyb : ‖y‖ < b := by
    have hh := (le_div_iff₀ (by positivity : 0 < 2*C)).mp hrb
    nlinarith only [hy,hh,hb]
  have h := hb' (show y ∈ Metric.ball (0:E) b by simpa using hyb)
  simp only [Pi.sub_apply,Function.comp_apply, show chord μ p p = 0 by simpa only [H.zero] using H.origin,H.zero,sub_self,mul_zero,
    map_zero,sub_zero,zero_apply] at h
  have he' := h.trans (mul_le_mul_of_nonneg_left hy (by positivity))
  rw [← mul_assoc,div_mul_cancel₀ _ hC.ne'] at he'
  simpa only [Real.norm_eq_abs,sq_abs,mul_pow,sq_sqrt hε.le,residual] using
    pow_le_pow_left₀ (norm_nonneg _) he' 2

theorem dense : RootDense μ p Q (fun q x ↦ ev x (chord μ p q)) := by
  classical
  obtain ⟨δ,W,hδ,hw,hQ,hb⟩ := H.simultaneous
  obtain ⟨ρ,hρ,hl⟩ := H.cover δ hδ
  refine ⟨ρ,hρ,fun r hr hrρ ↦ ?_⟩
  let I := {y : E // ‖y‖ ≤ δ ∧ hellingerSq μ p (f y) ≤ r^2}
  let K := {q ∈ Q | hellingerSq μ p q ≤ r^2}
  let g (i : I) : K := ⟨f i.val,hQ _ i.property.1,i.property.2⟩
  have hg : Function.Surjective g := by
    rintro ⟨q,hq',hd⟩
    obtain ⟨y,hy,rfl⟩ := hl q hq' (hd.trans (pow_le_pow_left₀ hr.le hrρ 2))
    exact ⟨⟨y,hy,hd⟩,rfl⟩
  let : Nonempty I := ⟨⟨0,by simp [hδ.le],by simp [H.zero,hellingerSq,sq_nonneg]⟩⟩
  let c (i : I) := chord μ p (f i.val)
  obtain ⟨hc,hz⟩ := continuous_sections hq H.truth hw hQ hb (fun i : I ↦ i.val)
    continuous_subtype_val (fun i ↦ i.property.1)
  obtain ⟨u,hu⟩ := exists_dense_seq I
  choose y hy using hg
  have ht (t : K) : ∃ k : ℕ → ℕ, Tendsto (fun j ↦ u (k j)) atTop (𝓝 (y t)) := by
    obtain ⟨w,hw',ht'⟩ := mem_closure_iff_seq_limit.mp (hu (y t))
    choose k hk using hw'
    exact ⟨k,by simpa only [hk] using ht'⟩
  choose k hk using ht
  refine ⟨fun j ↦ g (u j),k,?_⟩
  filter_upwards [hz] with x hx
  intro t
  have h := ((hx.sub ((ev x).continuous.comp hc)).continuousAt.tendsto.comp (hk t))
  have he : f (y t).val = t.val := congrArg Subtype.val (hy t)
  simpa only [Function.comp_def,Pi.sub_apply,c,g,residual,he] using h

end FirstChart
end Asymptotics.Intrinsic
end
