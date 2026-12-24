module

public import Asymptotics.Intrinsic.Rays
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.AbsolutelyContinuousFun

set_option linter.style.header false

/-!
# Strict differentiability from integrated gradient energy

## Deviations

Gradients are supplied in square-integrable columns. Pointwise limits
of representatives only need to hold along each given sequence.
-/

@[expose] public section
open MeasureTheory Filter Topology Finset Asymptotics
namespace Asymptotics.Intrinsic

variable {X : Type*} [MeasurableSpace X] {μ : Measure X} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "L" => Lp ℝ 2 μ
variable {G : EuclideanSpace ℝ (Fin d) → Fin d → Lp ℝ 2 μ}
    {w : EuclideanSpace ℝ (Fin d) → Lp ℝ 2 μ}
    {A : EuclideanSpace ℝ (Fin d) →L[ℝ] Lp ℝ 2 μ}

noncomputable def traceEnergy (g : Fin d → Lp ℝ 2 μ) := ∑ i, ‖g i‖ ^ 2

def EnergyUpper (G : V → Fin d → Lp ℝ 2 μ) : Prop :=
  ∀ η : ℝ, 0 < η → ∀ᶠ z in 𝓝 (0 : V), traceEnergy (G z) ≤ traceEnergy (G 0) + η

def GradientRegular (G : V → Fin d → Lp ℝ 2 μ) : Prop :=
  ∀ z : ℕ → V, Tendsto z atTop (𝓝 0) → ∀ᵐ x ∂μ,
    0 < ∑ i, G 0 i x ^ 2 → ∀ i, Tendsto (fun n ↦ G (z n) i x) atTop (𝓝 (G 0 i x))

theorem EnergyUpper.continuous (h : EnergyUpper G) (hr : GradientRegular G) :
    ContinuousAt G 0 := by
  apply tendsto_pi_nhds.mpr
  intro i
  apply tendsto_nhds_iff_seq_tendsto.mpr
  intro z hz
  let W := fun (g : Fin d → L) x ↦ ∑ j, g j x ^ 2
  have hi (g : Fin d → L) : Integrable (W g) μ :=
    integrable_finsetSum _ fun j _ ↦ (Lp.memLp (g j)).integrable_sq
  have he (g : Fin d → L) : (∫ x, W g x ∂μ) = traceEnergy g := by
    unfold W traceEnergy
    rw [integral_finsetSum _ fun j _ ↦ (Lp.memLp (g j)).integrable_sq]
    simp only [norm_sq_integral]
  have hl (g : Fin d → L) (x : X) : g i x ^ 2 ≤ W g x :=
    single_le_sum (fun j _ ↦ sq_nonneg (g j x)) (mem_univ i)
  have hc : TraceComparison μ (W (G 0)) (fun n ↦ W (G (z n)))
      (fun n ↦ G (z n) i) (fun _ ↦ G 0 i) := by
    refine ⟨hi _,fun _ ↦ hi _,?_,fun n ↦ ae_of_all _ fun x ↦ ⟨hl _ _,hl _ _⟩,?_⟩
    · intro η hη
      simp only [he]
      exact hz.eventually (h η hη)
    filter_upwards [hr z hz] with x hx
    intro hp
    exact ⟨tendsto_finsetSum univ (fun j _ ↦ (hx hp j).pow 2),
      by simpa using (hx hp i).sub_const (G 0 i x)⟩
  exact tendsto_iff_norm_sub_tendsto_zero.mpr hc.strong

theorem energyUpper_of_continuous (h : ContinuousAt G 0) : EnergyUpper G := by
  intro η hη
  have ht : ContinuousAt (fun z ↦ traceEnergy (G z)) 0 := by
    unfold traceEnergy
    exact tendsto_finsetSum univ fun i _ ↦ ((tendsto_pi_nhds.mp h i).norm.pow 2)
  exact (ht.eventually (gt_mem_nhds (lt_add_of_pos_right _ hη))).mono fun _ he ↦ he.le

/-- A bounded second moment passes to an almost sure limit by truncating
at the square of the limit itself. -/
theorem limit_energy_le {u : ℕ → L} {v : L} {a : ℝ}
    (hl : ∀ᵐ x ∂μ, Tendsto (fun n ↦ u n x) atTop (𝓝 (v x)))
    (hu : ∀ᶠ n in atTop, ‖u n‖ ≤ a) : ‖v‖ ≤ a := by
  let f := fun n x ↦ min (u n x ^ 2) (v x ^ 2)
  have hi (n) : Integrable (f n) μ :=
    (Lp.memLp (u n)).integrable_sq.inf (Lp.memLp v).integrable_sq
  have hb (n) : ∀ᵐ x ∂μ, ‖f n x‖ ≤ v x ^ 2 := by
    refine ae_of_all _ fun x ↦ ?_
    unfold f
    rw [Real.norm_of_nonneg (le_min (sq_nonneg _) (sq_nonneg _))]
    exact min_le_right _ _
  have ht : Tendsto (fun n ↦ ∫ x, f n x ∂μ) atTop (𝓝 (∫ x, v x ^ 2 ∂μ)) := by
    apply tendsto_integral_of_dominated_convergence (fun x ↦ v x ^ 2)
      (fun n ↦ (hi n).aestronglyMeasurable) (Lp.memLp v).integrable_sq hb
    filter_upwards [hl] with x hx
    have hlim := (hx.pow 2).min (tendsto_const_nhds (x := v x ^ 2))
    rw [min_eq_left (le_refl (v x ^ 2))] at hlim
    exact hlim
  obtain ⟨n,hn⟩ := hu.exists
  apply le_of_sq_le_sq _ ((norm_nonneg _).trans hn)
  rw [norm_sq_integral]
  apply le_of_tendsto ht
  filter_upwards [hu] with m hm
  refine (integral_mono (hi m) (Lp.memLp (u m)).integrable_sq (fun x ↦ min_le_left _ _)).trans ?_
  rw [← norm_sq_integral]
  exact pow_le_pow_left₀ (norm_nonneg _) hm 2

noncomputable def step (n : ℕ) : ℝ := 1 / ((n : ℝ) + 1)

theorem step_limit : Tendsto step atTop (𝓝[≠] 0) :=
  tendsto_nhdsWithin_iff.mpr ⟨tendsto_one_div_add_atTop_nhds_zero_nat,
    Eventually.of_forall fun n ↦ ne_of_gt (show 0 < step n by unfold step; positivity)⟩

/-- The two-point error bound is tested on the affine residual. -/
def PairError (R : V → Lp ℝ 2 μ) (r a : ℝ) : Prop :=
  ∀ h k, ‖h‖ ≤ r → ‖k‖ ≤ r → ‖R h - R k‖ ≤ a * ‖h-k‖

variable {R : EuclideanSpace ℝ (Fin d) → Lp ℝ 2 μ}
    {f : EuclideanSpace ℝ (Fin d) → X → ℝ} {r a δ : ℝ}

theorem PairError.column (he : PairError R (2 * r) a) (hr : 0 < r)
    {z e : V} (hz : ‖z‖ ≤ r) (hne : ‖e‖ = 1)
    (hv : ∀ h, ⇑(R h) =ᵐ[μ] f h)
    {v : L} (hd : ∀ᵐ x ∂μ, HasDerivAt (fun t : ℝ ↦ f (z + t • e) x) (v x) 0) :
    ‖v‖ ≤ a := by
  let y := fun n ↦ z + step n • e
  let u := fun n ↦ (step n)⁻¹ • (R (y n) - R z)
  apply limit_energy_le (u := u)
  · have hu (n) : ∀ᵐ x ∂μ, u n x = (step n)⁻¹ * (f (y n) x - f z x) := by
      filter_upwards [Lp.coeFn_smul (step n)⁻¹ (R (y n) - R z), Lp.coeFn_sub (R (y n)) (R z),
        hv (y n),hv z] with x hx hy hx' hy'
      simp only [u,hx,Pi.smul_apply,hy,Pi.sub_apply,hx',hy',smul_eq_mul]
    filter_upwards [ae_all_iff.mpr hu, hd] with x hx hx'
    simpa [hx,y,Function.comp_def] using hx'.tendsto_slope_zero.comp step_limit
  filter_upwards [(tendsto_nhdsWithin_iff.mp step_limit).1.eventually (gt_mem_nhds hr)] with n hn
  have hp : 0 < step n := by unfold step; positivity
  have hy : ‖y n‖ ≤ 2 * r := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,hne,Real.norm_of_nonneg hp.le]
    linarith
  have hl := he (y n) z hy (by linarith)
  rw [show y n - z = step n • e by unfold y; abel,norm_smul,hne,Real.norm_of_nonneg hp.le] at hl
  unfold u
  rw [norm_smul,Real.norm_of_nonneg (inv_pos.mpr hp).le, inv_mul_le_iff₀ hp]
  linarith

noncomputable abbrev segmentLaw := (volume.restrict (Set.Ioc (0 : ℝ) 1))
open scoped Interval

/-- Swap the exceptional sets using the measurable convergence of countable
difference quotients. This avoids joint continuity in the observation. -/
theorem segment_ftc [SFinite μ] {F g : ℝ → X → ℝ}
    (hm : Measurable (Function.uncurry F)) (hg : Measurable (Function.uncurry g))
    (hac : ∀ᵐ x ∂μ, AbsolutelyContinuousOnInterval (fun t ↦ F t x) 0 1)
    (hd : ∀ᵐ t ∂segmentLaw, ∀ᵐ x ∂μ, HasDerivAt (fun s ↦ F s x) (g t x) t) :
    ∀ᵐ x ∂μ, F 1 x - F 0 x = ∫ t, g t x ∂segmentLaw := by
  let D := fun n (z : ℝ × X) ↦
    (step n)⁻¹ * (F (z.1 + step n) z.2 - F z.1 z.2)
  have hm' (n) : Measurable (D n) :=
    measurable_const.mul ((hm.comp ((measurable_fst.add measurable_const).prodMk
      measurable_snd)).sub hm)
  have ht : ∀ᵐ x ∂μ, ∀ᵐ t ∂segmentLaw, Tendsto (fun n ↦ D n (t,x)) atTop (𝓝 (g t x)) := by
    apply (Measure.ae_ae_comm (μ := segmentLaw) (ν := μ)
      (p := fun t x ↦ Tendsto (fun n ↦ D n (t,x)) atTop (𝓝 (g t x)))
      (measurableSet_tendsto_fun hm' hg)).mp
    exact hd.mono fun t h ↦ h.mono fun x hx ↦ hx.tendsto_slope_zero.comp step_limit
  filter_upwards [hac,ht] with x hx hl
  have he := hx.integral_deriv_eq_sub
  rw [intervalIntegral.integral_of_le (by norm_num : (0 : ℝ) ≤ 1)] at he
  refine he.symm.trans (integral_congr_ae ?_)
  filter_upwards [hl,ae_restrict_of_ae hx.ae_differentiableAt,
    ae_restrict_mem measurableSet_Ioc] with t hy hdiff ht'
  have hmem : t ∈ Set.uIcc (0 : ℝ) 1 := by
    rw [Set.uIcc_of_le (by norm_num : (0 : ℝ) ≤ 1)]
    exact ⟨ht'.1.le,ht'.2⟩
  exact tendsto_nhds_unique ((hdiff hmem).hasDerivAt.tendsto_slope_zero.comp step_limit) hy

/-- Jensen with an a.e. uniform bound on the integrated directional energy. -/
theorem segment_jensen [SFinite μ] {g : ℝ → X → ℝ} {v : L}
    (hg : Measurable (Function.uncurry g))
    (he : ∀ᵐ t ∂segmentLaw, Integrable (fun x ↦ g t x ^ 2) μ ∧ (∫ x, g t x ^ 2 ∂μ) ≤ a)
    (hf : ∀ᵐ x ∂μ, v x = ∫ t, g t x ∂segmentLaw) :
    ‖v‖ ^ 2 ≤ a := by
  let : IsProbabilityMeasure segmentLaw := ⟨by simp [segmentLaw, Real.volume_Ioc]⟩
  have hi : Integrable (fun z ↦ g z.1 z.2 ^ 2) (segmentLaw.prod μ) := by
    apply (integrable_prod_iff (hg.pow_const 2).aestronglyMeasurable).mpr
    refine ⟨he.mono fun _ h ↦ h.1,?_⟩
    have hm := StronglyMeasurable.integral_prod_right (ν := μ)
      (f := fun t x ↦ ‖g t x ^ 2‖) (hg.pow_const 2).stronglyMeasurable.norm
    refine (integrable_const a).mono' hm.aestronglyMeasurable ?_
    filter_upwards [he] with t ht
    simp only [Function.uncurry, Real.norm_eq_abs, abs_pow, sq_abs]
    rw [abs_of_nonneg (integral_nonneg fun _ ↦ sq_nonneg _)]
    exact ht.2
  obtain ⟨_,hh⟩ := low_edge (P := segmentLaw) (U := segmentLaw) (g := g)
    (s := fun _ ↦ v) hg hi measurePreserving_snd (Eventually.of_forall fun _ ↦ hf)
  refine hh.trans ?_
  rw [integral_prod _ hi]
  exact (integral_mono_ae hi.integral_prod_left (integrable_const a)
    (he.mono fun _ h ↦ h.2)).trans_eq (by simp)

/-- The actual sections represent the affine residual. Their derivatives
are the gradient increments. A different null set is allowed for each
trial and direction and for each segment. -/
structure SegmentGradient (R : V → Lp ℝ 2 μ) (G : V → Fin d → Lp ℝ 2 μ)
    (f : V → X → ℝ) (g : V → Fin d → X → ℝ) (δ : ℝ) : Prop where
  radius : 0 < δ
  version : ∀ z, ⇑(R z) =ᵐ[μ] f z
  columns : ∀ z j, ⇑(G z j) =ᵐ[μ] g z j
  joint : Measurable (Function.uncurry f)
  measurable : ∀ j, Measurable (fun z : V × X ↦ g z.1 j z.2)
  slope : ∀ z v : V, ‖z‖ ≤ δ → ∀ᵐ x ∂μ,
    HasDerivAt (fun t : ℝ ↦ f (z + t • v) x) (∑ j, v j * (g z j x - g 0 j x)) 0
  ac : ∀ h k : V, ‖h‖ ≤ δ → ‖k‖ ≤ δ → ∀ᵐ x ∂μ,
    AbsolutelyContinuousOnInterval (fun t : ℝ ↦ f (k + t • (h-k)) x) 0 1

variable {g : EuclideanSpace ℝ (Fin d) → Fin d → X → ℝ}

theorem SegmentGradient.column (H : SegmentGradient R G f g δ)
    (he : PairError R (2 * r) a) (hr : 0 < r) (hrδ : r ≤ δ) {z : V} (hz : ‖z‖ ≤ r)
    (j : Fin d) : ‖G z j - G 0 j‖ ≤ a := by
  let e : V := PiLp.single 2 j (1 : ℝ)
  have hne : ‖e‖ = 1 := by
    simp [e]
  apply he.column hr hz hne H.version
  filter_upwards [H.slope z e (hz.trans hrδ), H.columns z j, H.columns 0 j,
    Lp.coeFn_sub (G z j) (G 0 j)] with x hx hy hw hs
  rw [hs,Pi.sub_apply,hy,hw]
  simpa [e,PiLp.single_apply] using hx

theorem SegmentGradient.reverse (H : SegmentGradient R G f g δ)
    (he : PairError R (2 * r) a) (hr : 0 < r) (hrδ : r ≤ δ) {z : V} (hz : ‖z‖ ≤ r) :
    traceEnergy (G z - G 0) ≤ d * a ^ 2 := by
  simpa [traceEnergy] using (sum_le_sum (s := univ) fun j _ ↦
    pow_le_pow_left₀ (norm_nonneg _) (H.column he hr hrδ hz j) 2)

theorem SegmentGradient.direction (H : SegmentGradient R G f g δ) (z v : V) :
    let D := fun x ↦ ∑ j, v j * (g z j x - g 0 j x)
    Integrable (fun x ↦ D x ^ 2) μ ∧
      (∫ x, D x ^ 2 ∂μ) ≤ ‖v‖ ^ 2 * traceEnergy (G z - G 0) := by
  intro D
  let u := G z - G 0
  let B := fun x ↦ ∑ j, u j x ^ 2
  have hb : Integrable B μ :=
    integrable_finsetSum _ fun j _ ↦ (Lp.memLp (u j)).integrable_sq
  have he : (∫ x, B x ∂μ) = traceEnergy u := by
    unfold B traceEnergy
    rw [integral_finsetSum _ fun j _ ↦ (Lp.memLp (u j)).integrable_sq]
    simp only [norm_sq_integral]
  have hd : ∀ᵐ x ∂μ, D x ^ 2 ≤ ‖v‖ ^ 2 * B x := by
    have hv (j) : ⇑(u j) =ᵐ[μ] g z j - g 0 j :=
      (Lp.coeFn_sub (G z j) (G 0 j)).trans ((H.columns z j).sub (H.columns 0 j))
    filter_upwards [ae_all_iff.mpr hv] with x hx
    unfold D B
    simp only [hx,Pi.sub_apply,EuclideanSpace.norm_sq_eq,Real.norm_eq_abs,sq_abs]
    exact sum_mul_sq_le_sq_mul_sq _ _ _
  have hm (y : V) (j) : Measurable (g y j) :=
    (H.measurable j).comp (measurable_const.prodMk measurable_id)
  have hD : Measurable D :=
    Finset.measurable_fun_sum _ fun j _ ↦ measurable_const.mul ((hm z j).sub (hm 0 j))
  have hi : Integrable (fun x ↦ D x ^ 2) μ := by
    apply (hb.const_mul (‖v‖ ^ 2)).mono' (hD.pow_const 2).aestronglyMeasurable
    simpa only [Real.norm_eq_abs,abs_pow,sq_abs] using hd
  refine ⟨hi,(integral_mono_ae hi (hb.const_mul _) hd).trans_eq ?_⟩
  rw [integral_const_mul, he]

theorem SegmentGradient.forward [SFinite μ] (H : SegmentGradient R G f g δ)
    (hrδ : r ≤ δ) (ha : 0 ≤ a)
    (hm : ∀ z : V, ‖z‖ ≤ r → traceEnergy (G z - G 0) ≤ a ^ 2) :
    PairError R r a := by
  intro h k hh hk
  let v := h-k
  let z := fun t : ℝ ↦ k + t • v
  let D := fun t x ↦ ∑ j, v j * (g (z t) j x - g 0 j x)
  have hz : ∀ᵐ t ∂segmentLaw, ‖z t‖ ≤ r := by
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht
    rw [show z t = (1-t) • k + t • h by unfold z v; module]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul,Real.norm_of_nonneg (sub_nonneg.mpr ht.2),
      Real.norm_of_nonneg ht.1.le]
    nlinarith [mul_le_mul_of_nonneg_left hk (sub_nonneg.mpr ht.2),
      mul_le_mul_of_nonneg_left hh ht.1.le]
  have mz : Measurable z := by unfold z; fun_prop
  have md : Measurable (Function.uncurry D) := by
    apply Finset.measurable_fun_sum
    intro j _
    exact measurable_const.mul (((H.measurable j).comp
      ((mz.comp measurable_fst).prodMk measurable_snd)).sub
        ((H.measurable j).comp (measurable_const.prodMk measurable_snd)))
  have ft : ∀ᵐ x ∂μ, f (z 1) x - f (z 0) x = ∫ t, D t x ∂segmentLaw := by
    apply segment_ftc (F := fun t ↦ f (z t))
      (H.joint.comp ((mz.comp measurable_fst).prodMk measurable_snd)) md
      (H.ac h k (hh.trans hrδ) (hk.trans hrδ))
    filter_upwards [hz] with t ht
    filter_upwards [H.slope (z t) v (ht.trans hrδ)] with x hx
    rw [hasDerivAt_iff_tendsto_slope_zero] at hx ⊢
    simpa only [zero_add,zero_smul,add_zero,z,add_smul,add_assoc] using hx
  apply le_of_sq_le_sq _ (mul_nonneg ha (norm_nonneg _))
  refine (segment_jensen md ?_ ?_).trans (mul_pow a ‖h-k‖ 2).symm.le
  · filter_upwards [hz] with t ht
    obtain ⟨hi,he⟩ := H.direction (z t) v
    exact ⟨hi,he.trans ((mul_le_mul_of_nonneg_left (hm _ ht) (sq_nonneg _)).trans_eq
      (mul_comm _ _))⟩
  filter_upwards [ft,H.version h,H.version k,Lp.coeFn_sub (R h) (R k)] with x hx hy hw hs
  rw [hs,Pi.sub_apply,hy,hw]
  simpa [z,v,add_sub_cancel] using hx

theorem strict_iff_pairError :
    HasStrictFDerivAt w A 0 ↔ ∀ ε : ℝ, 0 < ε → ∃ r : ℝ, 0 < r ∧
      PairError (fun z ↦ w z - A z) r ε := by
  rw [hasStrictFDerivAt_iff_isLittleO]
  have he (h k : V) : w h - A h - (w k - A k) = w h - w k - A (h-k) := by
    rw [map_sub]
    abel
  constructor
  · intro hs ε hε
    obtain ⟨r,hr,h⟩ := Metric.eventually_nhds_iff.mp (hs.bound hε)
    refine ⟨r/2,half_pos hr,fun z y hz hy ↦ ?_⟩
    rw [he]
    apply h (y := (z,y))
    rw [Prod.dist_eq,dist_zero_right,dist_zero_right]
    exact max_lt (by linarith) (by linarith)
  intro h
  apply IsLittleO.of_bound
  intro ε hε
  obtain ⟨r,hr,hb⟩ := h ε hε
  have ht : ∀ᶠ z : V in 𝓝 0, ‖z‖ ≤ r := by
    simpa using (show ∀ᶠ z in 𝓝 (0 : V), z ∈ Metric.closedBall 0 r from
      Metric.closedBall_mem_nhds _ hr)
  filter_upwards [ht.prod_nhds ht] with z hz
  rw [← he]
  exact hb _ _ hz.1 hz.2

theorem SegmentGradient.continuous
    (H : SegmentGradient (fun z ↦ w z - A z) G f g δ)
    (hs : HasStrictFDerivAt w A 0) : ContinuousAt G 0 := by
  apply tendsto_pi_nhds.mpr
  intro i
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨r,hr,hb⟩ := strict_iff_pairError.mp hs (ε/2) (half_pos hε)
  let b := min (r/2) δ
  have hp : 0 < b := lt_min (half_pos hr) H.radius
  have he : PairError (fun z ↦ w z - A z) (2*b) (ε/2) := by
    have hle : 2*b ≤ r := by unfold b; linarith [min_le_left (r/2) δ]
    exact fun h k hh hk ↦ hb h k (hh.trans hle) (hk.trans hle)
  filter_upwards [Metric.closedBall_mem_nhds (0 : V) hp] with z hz
  rw [dist_eq_norm]
  exact (H.column he hp (min_le_right _ _) (by simpa using hz : ‖z‖ ≤ b) i).trans_lt
    (half_lt_self hε)

theorem SegmentGradient.strict [SFinite μ]
    (H : SegmentGradient (fun z ↦ w z - A z) G f g δ)
    (hc : ContinuousAt G 0) : HasStrictFDerivAt w A 0 := by
  apply strict_iff_pairError.mpr
  intro ε hε
  have ht : Tendsto (fun z ↦ traceEnergy (G z - G 0)) (𝓝 0) (𝓝 0) := by
    have hi (j : Fin d) : Tendsto (fun z ↦ ‖G z j - G 0 j‖ ^ 2) (𝓝 0) (𝓝 0) := by
      simpa using ((tendsto_pi_nhds.mp hc j).sub_const (G 0 j)).norm.pow 2
    simpa [traceEnergy] using tendsto_finsetSum univ (fun j _ ↦ hi j)
  obtain ⟨r,hr,hb⟩ := Metric.eventually_nhds_iff.mp
    (ht.eventually (gt_mem_nhds (show 0 < ε ^ 2 by positivity)))
  refine ⟨min (r/2) δ,lt_min (half_pos hr) H.radius,
    H.forward (min_le_right _ _) hε.le ?_⟩
  intro z hz
  exact (hb (y := z) (by rw [dist_zero_right]; exact
    (hz.trans (min_le_left _ _)).trans_lt (half_lt_self hr))).le

theorem SegmentGradient.strict_iff_continuous [SFinite μ]
    (H : SegmentGradient (fun z ↦ w z - A z) G f g δ) :
    HasStrictFDerivAt w A 0 ↔ ContinuousAt G 0 :=
  ⟨H.continuous,H.strict⟩

theorem SegmentGradient.strict_iff_energy [SFinite μ]
    (H : SegmentGradient (fun z ↦ w z - A z) G f g δ) (hr : GradientRegular G) :
    HasStrictFDerivAt w A 0 ↔ EnergyUpper G :=
  H.strict_iff_continuous.trans ⟨energyUpper_of_continuous,fun h ↦ h.continuous hr⟩

/-- Actual pointwise gradient continuity implies the sequential hypothesis
even though L² representatives need not share a common exceptional set. -/
theorem gradientRegular_of_versions
    (hv : ∀ z j, ⇑(G z j) =ᵐ[μ] g z j)
    (hc : ∀ᵐ x ∂μ, 0 < ∑ i, g 0 i x ^ 2 → ∀ j, ContinuousAt (fun z ↦ g z j x) 0) :
    GradientRegular G := by
  intro z hz
  filter_upwards [hc, ae_all_iff.mpr (hv 0),
    ae_all_iff.mpr fun n ↦ ae_all_iff.mpr (hv (z n))] with x hx h0 hn
  simp only [h0,hn]
  exact fun h j ↦ (hx h j).tendsto.comp hz

/-- Linearity of evaluation in the supplied coordinate gradient. -/
theorem affine_gradient (z v : V) (t : ℝ) (b : Fin d → ℝ) :
    ∑ j, (z + t • v) j * b j = (∑ j, z j * b j) + t * ∑ j, v j * b j := by
  simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,add_mul,mul_assoc,
    sum_add_distrib,mul_sum]

/-- Check the input on the original kernel, before subtracting its tangent. -/
theorem segmentGradient_of_chart
    (hδ : 0 < δ) (hw : ∀ z, ⇑(w z) =ᵐ[μ] f z)
    (hA : ∀ v, ⇑(A v) =ᵐ[μ] fun x ↦ ∑ j, v j * g 0 j x)
    (hg : ∀ z j, ⇑(G z j) =ᵐ[μ] g z j)
    (hm : Measurable (Function.uncurry f))
    (hj : ∀ j, Measurable (fun z : V × X ↦ g z.1 j z.2))
    (hd : ∀ z v : V, ‖z‖ ≤ δ → ∀ᵐ x ∂μ,
      HasDerivAt (fun t : ℝ ↦ f (z + t • v) x) (∑ j, v j * g z j x) 0)
    (hac : ∀ h k : V, ‖h‖ ≤ δ → ‖k‖ ≤ δ → ∀ᵐ x ∂μ,
      AbsolutelyContinuousOnInterval (fun t : ℝ ↦ f (k + t • (h-k)) x) 0 1) :
    SegmentGradient (fun z ↦ w z - A z) G (fun z x ↦ f z x - ∑ j, z j * g 0 j x) g δ := by
  refine ⟨hδ,?_,hg,?_,hj,?_,?_⟩
  · intro z
    exact (Lp.coeFn_sub (w z) (A z)).trans ((hw z).sub (hA z))
  · apply hm.sub
    apply Finset.measurable_fun_sum
    intro j _
    have h1 : Measurable (fun y : V × X ↦ y.1 j) :=
      (PiLp.continuous_apply 2 (fun _ : Fin d ↦ ℝ) j).measurable.comp measurable_fst
    have h2 : Measurable (fun y : V × X ↦ g 0 j y.2) :=
      (hj j).comp ((measurable_const (a := (0 : V))).prodMk measurable_snd)
    exact h1.mul h2
  · intro z v hz
    filter_upwards [hd z v hz] with x hx
    let b := fun j ↦ g 0 j x
    have ha := ((hasDerivAt_id' (0 : ℝ)).mul_const (∑ j, v j * b j)).const_add
      (∑ j, z j * b j)
    simpa only [Pi.sub_def,b,one_mul,mul_sub,sum_sub_distrib,affine_gradient] using hx.sub ha
  intro h k hh hk
  filter_upwards [hac h k hh hk] with x hx
  have hid : AbsolutelyContinuousOnInterval (fun t : ℝ ↦ t) 0 1 :=
    by
      apply LipschitzOnWith.absolutelyContinuousOnInterval (K := 1)
      exact LipschitzOnWith.of_dist_le_mul fun x _ y _ ↦ by simp
  have hc : AbsolutelyContinuousOnInterval (fun _ : ℝ ↦ ∑ j, k j * g 0 j x) 0 1 :=
    by
      apply LipschitzOnWith.absolutelyContinuousOnInterval (K := 0)
      exact LipschitzOnWith.of_dist_le_mul fun x _ y _ ↦ by simp
  have hl := hc.add (hid.const_mul (∑ j, (h-k) j * g 0 j x))
  simpa only [Pi.sub_def,Pi.add_def,affine_gradient,mul_comm] using hx.sub hl

end Asymptotics.Intrinsic
end
