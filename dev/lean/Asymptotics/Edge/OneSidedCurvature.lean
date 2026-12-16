module

public import Asymptotics.Confine.Basic

set_option linter.style.header false

/-!
# Uniform negative sample curvature from a one-sided envelope

A directional second derivative can have infinite negative expectation
when the endpoint score is too singular for finite information. The
positive part alone is dominated. First construct a real integrable
upper bound with negative mean at each direction. Then enlarge the
bound to a neighborhood, cover the compact direction set, and apply
the strong law simultaneously to the finitely many bounds.

## Deviations

The direction set is any compact metric set. The sphere is the
intended application. Feasibility is open for each observation, and
the directional Hessian is continuous on its feasible part. Both
feasibility and the real-valued Hessian (arbitrarily filled in outside
the support) must have measurable data sections. Only the upper bound
and feasibility at truth are needed almost everywhere. Concavity and
the identification of a global maximum require further hypotheses.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.OneSidedCurvature

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {ν : Measure X} [IsProbabilityMeasure ν] {P : Measure Ω}

/-- Under an integrable upper bound, the alternative to a finite integral
is a negative infinite expectation. In either case we can majorize a
strictly negative expectation by a finite, strictly negative one. -/
theorem negative_majorant {f u : X → ℝ} (hm : Measurable f) (hu : Integrable u ν)
    (hb : f ≤ᵐ[ν] u) (hneg : Integrable f ν → (∫ x, f x ∂ν) < 0) :
    ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧ f ≤ᵐ[ν] g ∧ (∫ x, g x ∂ν) < 0 := by
  by_cases hi : Integrable f ν
  · exact ⟨f,hm,hi,Eventually.of_forall fun _ ↦ le_rfl,hneg hi⟩
  let U := hu.aemeasurable.mk u
  have hU : Measurable U := hu.aemeasurable.measurable_mk
  have he : u =ᵐ[ν] U := hu.aemeasurable.ae_eq_mk
  have hUi : Integrable U ν := hu.congr he
  let d := U - f
  have hd : Measurable d := hU.sub hm
  have hd0 : 0 ≤ᵐ[ν] d := by
    filter_upwards [hb,he] with x hx he'
    exact sub_nonneg.mpr (hx.trans_eq he')
  have htop : (∫⁻ x, ENNReal.ofReal (d x) ∂ν) = ⊤ := by
    by_contra hn
    have hdi := (lintegral_ofReal_ne_top_iff_integrable hd.aestronglyMeasurable hd0).mp hn
    exact hi (by simpa only [d,sub_sub_cancel] using hUi.sub hdi)
  let t (n : ℕ) (x : X) := min (d x) (n : ℝ)
  have ht (n) : Measurable (t n) := hd.min measurable_const
  have ht0 (n) : 0 ≤ᵐ[ν] t n := hd0.mono fun _ hx ↦ le_min hx (Nat.cast_nonneg _)
  have hti (n) : Integrable (t n) ν := by
    refine (integrable_const (n : ℝ)).mono' (ht n).aestronglyMeasurable ?_
    filter_upwards [ht0 n] with x hx
    rw [Real.norm_eq_abs,abs_of_nonneg hx]
    exact min_le_right _ _
  have hn : ∃ n, (∫ x, U x ∂ν) < ∫ x, t n x ∂ν := by
    by_contra! h
    have hs (x : X) : ENNReal.ofReal (d x) = ⨆ n, ENNReal.ofReal (t n x) := by
      obtain ⟨n,hn⟩ := exists_nat_gt (d x)
      refine le_antisymm (le_iSup_of_le n ?_) (iSup_le fun i ↦ ENNReal.ofReal_le_ofReal
        (min_le_left _ _))
      simp [t,min_eq_left hn.le]
    simp_rw [hs] at htop
    rw [lintegral_iSup (fun n ↦ (ht n).ennreal_ofReal) (fun i j hij x ↦
      ENNReal.ofReal_le_ofReal (min_le_min le_rfl (Nat.cast_le.mpr hij)))] at htop
    have hle : (⊤ : ℝ≥0∞) ≤ ENNReal.ofReal (∫ x, U x ∂ν) := by
      rw [← htop]
      refine iSup_le fun n ↦ ?_
      rw [← ofReal_integral_eq_lintegral_ofReal (hti n) (ht0 n)]
      exact ENNReal.ofReal_le_ofReal (h n)
    exact ENNReal.ofReal_ne_top (top_unique hle)
  obtain ⟨n,hn⟩ := hn
  refine ⟨fun x ↦ U x - t n x,hU.sub (ht n),hUi.sub (hti n),?_,?_⟩
  · exact Eventually.of_forall fun x ↦ by
      change f x ≤ U x - min (U x - f x) (n : ℝ)
      linarith [min_le_left (U x - f x) (n : ℝ)]
  · rw [integral_sub hUi (hti n)]
    exact sub_neg.mpr hn


section Endpoint

variable {y : X → ℝ} {α c : ℝ}

omit [IsProbabilityMeasure ν] in
/-- The power CDF alone rules out a finite inverse-square moment,
including the borderline exponent two. Under integrability the moving
indicators divided by the squared cutoff would have vanishing means. -/
theorem inverse_square_not_integrable (hm : Measurable y)
    (hy : ∀ᵐ x ∂ν, 0 < y x) (hc : 0 < c) (ha : α ≤ 2)
    (ht : Tendsto (fun t : ℝ ↦ ν.real {x | y x ≤ t} / t ^ α) (𝓝[>] 0) (𝓝 c)) :
    ¬ Integrable (fun x ↦ (y x)⁻¹ ^ 2) ν := by
  intro hi
  let A (t : ℝ) := {x | y x ≤ t}
  let F (t : ℝ) := (A t).indicator (fun _ ↦ (t ^ 2)⁻¹)
  have hA (t) : MeasurableSet (A t) := measurableSet_le hm measurable_const
  have hF : Tendsto (fun t ↦ ∫ x, F t x ∂ν) (𝓝[>] 0) (𝓝 0) := by
    suffices Tendsto (fun t ↦ ∫ x, F t x ∂ν) (𝓝[>] 0) (𝓝 (∫ _ : X, (0 : ℝ) ∂ν)) by
      simpa using this
    refine tendsto_integral_filter_of_dominated_convergence (fun x ↦ (y x)⁻¹ ^ 2) ?_ ?_ hi ?_
    · exact Eventually.of_forall fun t ↦
        (measurable_const.indicator (hA t)).aestronglyMeasurable
    · refine Eventually.of_forall fun t ↦ ?_
      filter_upwards [hy] with x hx
      by_cases h : x ∈ A t
      · unfold F
        rw [indicator_of_mem h,Real.norm_eq_abs,abs_of_nonneg (by positivity),inv_pow]
        exact inv_anti₀ (by positivity) (pow_le_pow_left₀ hx.le h 2)
      · simp [F,h,sq_nonneg]
    · filter_upwards [hy] with x hx
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hx)] with t ht'
      exact (indicator_of_notMem (show x ∉ A t from not_le.mpr ht') _).symm
  have hev : ∀ᶠ t in 𝓝[>] (0 : ℝ),
      0 < t ∧ t < 1 ∧ c / 2 < ν.real (A t) / t ^ α ∧ (∫ x, F t x ∂ν) < c / 2 := by
    filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one),
      ht.eventually (lt_mem_nhds (half_lt_self hc)), hF.eventually_lt_const (half_pos hc)]
        with t h1 h2 h3 h4
    exact ⟨h1,h2,h3,h4⟩
  obtain ⟨t,ht0,ht1,hl,hu⟩ := hev.exists
  unfold F at hu
  rw [integral_indicator_const _ (hA t),smul_eq_mul,← div_eq_mul_inv,div_lt_iff₀
    (by positivity)] at hu
  rw [lt_div_iff₀ (Real.rpow_pos_of_pos ht0 _)] at hl
  have hpow : t ^ 2 ≤ t ^ α := by
    rw [← Real.rpow_two]
    exact Real.rpow_le_rpow_of_exponent_ge ht0 ht1.le ha
  exact hl.not_ge (hu.le.trans (mul_le_mul_of_nonneg_left hpow (half_pos hc).le))

omit [IsProbabilityMeasure ν] in
/-- The negative inverse-square term in an endpoint bound forces a
nonintegrable Hessian in every direction that moves the endpoint. -/
theorem not_integrable_of_pole {H B : X → ℝ} {u C : ℝ}
    (hm : Measurable y) (hy : ¬ Integrable (fun x ↦ (y x)⁻¹ ^ 2) ν)
    (hB : Integrable B ν) (hu : u ≠ 0) (hC : 0 < C)
    (hb : ∀ᵐ x ∂ν, H x ≤ B x - C * (u / y x) ^ 2) :
    ¬ Integrable H ν := by
  intro hi
  apply hy
  refine ((hB.sub hi).div_const (C * u ^ 2)).mono' (by fun_prop) ?_
  filter_upwards [hb] with x hx
  rw [Real.norm_eq_abs,abs_of_nonneg (sq_nonneg _),le_div_iff₀ (by positivity)]
  rw [div_eq_mul_inv,mul_pow] at hx
  simp only [Pi.sub_apply]
  linarith

omit [IsProbabilityMeasure ν] in
/-- A single integrable pole bound and the usual power CDF reduce the
directional population hypothesis to directions with stationary endpoint.
This applies to linear as well as constant upper envelopes. -/
theorem negative_test_of_power_edge {H B : X → ℝ} {u C : ℝ}
    (hm : Measurable y) (hy : ∀ᵐ x ∂ν, 0 < y x) (hc : 0 < c) (ha : α ≤ 2)
    (ht : Tendsto (fun t : ℝ ↦ ν.real {x | y x ≤ t} / t ^ α) (𝓝[>] 0) (𝓝 c))
    (hB : Integrable B ν) (hC : 0 < C)
    (hb : ∀ᵐ x ∂ν, H x ≤ B x - C * (u / y x) ^ 2)
    (hstat : u = 0 → Integrable H ν → (∫ x, H x ∂ν) < 0) :
    Integrable H ν → (∫ x, H x ∂ν) < 0 := by
  by_cases hu : u = 0
  · exact hstat hu
  exact fun hi ↦ False.elim ((not_integrable_of_pole hm
    (inverse_square_not_integrable hm hy hc ha ht) hB hu hC hb) hi)

end Endpoint

section Local

variable {Z : Type*} [MetricSpace Z] [SecondCountableTopology Z]

/-- A floor on the infeasible region keeps the extended supremum measurable.
Openness of feasibility gives lower semicontinuity after this extension,
without a limit requirement at the support boundary. -/
private theorem measurable_sup {K : Set Z} {D : X → Set Z} {L : X → Z → ℝ}
    [∀ x, DecidablePred (· ∈ D x)]
    {g : X → ℝ} (hg : Measurable g)
    (ho : ∀ x, IsOpen (D x)) (hmD : ∀ z ∈ K, MeasurableSet {x | z ∈ D x})
    (hm : ∀ z ∈ K, Measurable (fun x ↦ L x z))
    (hc : ∀ x, ContinuousOn (L x) (D x ∩ K)) {A : Set Z} (hA : A ⊆ K) :
    Measurable (fun x ↦ ⨆ z : A,
      ((if z.val ∈ D x then max (g x) (L x z) else g x : ℝ) : EReal)) := by
  classical
  let F (z : A) (x : X) := if z.val ∈ D x then max (g x) (L x z) else g x
  have hFm (z : A) : Measurable (F z) :=
    Measurable.ite (hmD z (hA z.prop)) (hg.max (hm z (hA z.prop))) hg
  have hsc (x : X) : LowerSemicontinuous (fun z : A ↦ (F z x : EReal)) := by
    intro z a ha
    by_cases hz : z.val ∈ D x
    · have he : ∀ᶠ y : A in 𝓝 z, y.val ∈ D x :=
        continuous_subtype_val.continuousAt.eventually ((ho x).mem_nhds hz)
      have hL : ContinuousAt (fun y : A ↦ L x y) z := by
        refine Tendsto.comp (hc x z ⟨hz,hA z.prop⟩)
          (tendsto_nhdsWithin_iff.mpr ⟨continuous_subtype_val.continuousAt,?_⟩)
        exact he.mono fun y hy ↦ ⟨hy,hA y.prop⟩
      have hG := continuous_coe_real_ereal.continuousAt.comp
        (continuousAt_const (y:=g x) |>.max hL)
      have hF : ContinuousAt (fun y : A ↦ (F y x : EReal)) z := by
        apply hG.congr_of_eventuallyEq
        filter_upwards [he] with y hy
        simp [F,hy]
      exact hF.lowerSemicontinuousAt a ha
    · have h : a < (g x : EReal) := by simpa [F,hz] using ha
      refine Eventually.of_forall fun y ↦ h.trans_le (EReal.coe_le_coe_iff.mpr ?_)
      unfold F
      split
      · exact le_max_left _ _
      · exact le_rfl
  have hi := measurable_iSup_of_lowerSemicontinuous
    (f:=fun z : A ↦ fun x ↦ (F z x : EReal))
    (fun z ↦ continuous_coe_real_ereal.measurable.comp (hFm z)) hsc
  change Measurable (fun x ↦ ⨆ z : A, (F z x : EReal))
  rw [show (fun x ↦ ⨆ z : A, (F z x : EReal)) = ⨆ z : A, fun x ↦ (F z x : EReal)
    from funext fun x ↦ (iSup_apply (β := fun _ : X ↦ EReal)
      (f:=fun z : A ↦ fun y ↦ (F z y : EReal)) (a:=x)).symm]
  exact hi

/-- A moving feasible set and a possibly infinite negative mean still
allow an integrable neighborhood envelope with strictly negative mean. -/
theorem local_envelope {K : Set Z} {D : X → Set Z} {L : X → Z → ℝ}
    {z : Z} (hz : z ∈ K) (hfeas : ∀ᵐ x ∂ν, z ∈ D x)
    (ho : ∀ x, IsOpen (D x)) (hmD : ∀ z ∈ K, MeasurableSet {x | z ∈ D x})
    (hm : ∀ z ∈ K, Measurable (fun x ↦ L x z))
    (hc : ∀ x, ContinuousOn (L x) (D x ∩ K))
    {u : X → ℝ} (hu : Integrable u ν)
    (hb : ∀ᵐ x ∂ν, ∀ y ∈ D x ∩ K, L x y ≤ u x)
    (hneg : Integrable (fun x ↦ L x z) ν → (∫ x, L x z ∂ν) < 0) :
    ∃ (U : Set Z) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ y ∈ K ∩ U, y ∈ D x → L x y ≤ g x) ∧
      (∫ x, g x ∂ν) < 0 := by
  classical
  obtain ⟨g,hg,hgi,hgz,hgap⟩ := negative_majorant (hm z hz) hu
    (by filter_upwards [hfeas,hb] with x hx hxb; exact hxb _ ⟨hx,hz⟩) hneg
  let F (x : X) (y : Z) := if y ∈ D x then max (g x) (L x y) else g x
  have hbound : ∀ᵐ x ∂ν, ∀ y ∈ K, F x y ≤ |u x| + |g x| := by
    filter_upwards [hb] with x hx y hy
    have hh : g x ≤ |u x| + |g x| := by linarith [le_abs_self (g x),abs_nonneg (u x)]
    unfold F
    split
    next hd =>
      exact max_le hh (by linarith [hx y ⟨hd,hy⟩,le_abs_self (u x),abs_nonneg (g x)])
    exact hh
  have hlim : ∀ᵐ x ∂ν, ∀ ε > (0 : ℝ), ∃ W ∈ 𝓝 z,
      ∀ y ∈ K ∩ id ⁻¹' W, F x y ≤ g x + ε := by
    filter_upwards [hfeas,hgz] with x hx hxg ε hε
    have hh := (hc x z ⟨hx,hz⟩) (Iio_mem_nhds (lt_add_of_le_of_pos hxg hε))
    obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
    refine ⟨V,hV,fun y hy ↦ ?_⟩
    have hge := le_add_of_nonneg_right (a:=g x) hε.le
    unfold F
    split
    next hd =>
      exact max_le hge (show L x y < g x + ε from hsub ⟨hy.2,hd,hy.1⟩).le
    exact hge
  obtain ⟨U,f,hU,hzU,hfm,hfi,hfb,hfn⟩ :=
    exists_integrable_measurable_sup_envelope (z:=z) (domain:=K) (embed:=id)
      (L:=F) (upper:=fun x ↦ |u x| + |g x|)
      (fun _ _ ↦ measurable_sup hg ho hmD hm hc inter_subset_left)
      hg hgi (hu.abs.add hgi.abs) hbound hlim hgap
  refine ⟨U,f,hU,hzU,hfm,hfi,?_,hfn⟩
  filter_upwards [hfb] with x hx y hy hd
  exact (le_max_right _ _).trans (show max (g x) (L x y) ≤ f x from by
    simpa only [F,ite_eq_left hd] using hx y hy)

end Local


variable {E V : Type*} [MetricSpace E] {p : E} {S : Set V}
  {D : X → Set E} {H : X → E → V → ℝ} {R : ℝ}

/-- Uniform negativity with measurable witnesses up to completion.
A fixed margin and radius work on events occurring eventually almost surely. -/
@[expose] def NegativeOn (s : IIDSample P ν) (p : E) (D : X → Set E)
    (H : X → E → V → ℝ) (A : Set V) : Prop :=
  ∃ r > (0 : ℝ), ∃ c > (0 : ℝ), ∃ G : ℕ → Set Ω,
    (∀ n, NullMeasurableSet (G n) P) ∧ (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧
    ∀ n ω, ω ∈ G n → ∀ q ∈ Metric.ball p r,
      (∀ i ∈ Finset.range n, q ∈ D (s.obs i ω)) → ∀ v ∈ A,
        (∑ i ∈ Finset.range n, H (s.obs i ω) q v) ≤ -(n : ℝ) * c

omit [IsProbabilityMeasure ν] in
theorem NegativeOn.mono {s : IIDSample P ν} {A B : Set V}
    (ha : NegativeOn s p D H A) (hb : B ⊆ A) : NegativeOn s p D H B := by
  obtain ⟨r,hr,c,hc,G,hG,ha,ht⟩ := ha
  exact ⟨r,hr,c,hc,G,hG,ha,fun n ω hw q hq hf v hv ↦ ht n ω hw q hq hf v (hb hv)⟩

omit [IsProbabilityMeasure ν] in
theorem NegativeOn.union {s : IIDSample P ν} {A B : Set V}
    (ha : NegativeOn s p D H A) (hb : NegativeOn s p D H B) :
    NegativeOn s p D H (A ∪ B) := by
  obtain ⟨r,hr,c,hc,G,hG,ha,ht⟩ := ha
  obtain ⟨r',hr',c',hc',G',hG',hb,ht'⟩ := hb
  refine ⟨min r r',lt_min hr hr',min c c',lt_min hc hc',fun n ↦ G n ∩ G' n,
    fun n ↦ (hG n).inter (hG' n),?_,?_⟩
  · filter_upwards [ha,hb] with ω hω hω'
    exact hω.and hω'
  rintro n ω ⟨hw,hw'⟩ q hq hf v (hv|hv)
  · exact (ht n ω hw q (Metric.ball_subset_ball (min_le_left _ _) hq) hf v hv).trans
      (mul_le_mul_of_nonpos_left (min_le_left _ _) (neg_nonpos.mpr (Nat.cast_nonneg n)))
  · exact (ht' n ω hw' q (Metric.ball_subset_ball (min_le_right _ _) hq) hf v hv).trans
      (mul_le_mul_of_nonpos_left (min_le_right _ _) (neg_nonpos.mpr (Nat.cast_nonneg n)))

omit [IsProbabilityMeasure ν] in
theorem NegativeOn.finite_union {s : IIDSample P ν} {ι : Type*} (F : Finset ι)
    (A : ι → Set V) (h : ∀ i, NegativeOn s p D H (A i)) :
    NegativeOn s p D H (⋃ i ∈ F, A i) := by
  classical
  induction F using Finset.induction_on with
  | empty =>
    refine ⟨1,one_pos,1,one_pos,fun _ ↦ univ,fun _ ↦ MeasurableSet.univ.nullMeasurableSet,?_,?_⟩
    · simp
    · simp
  | @insert i F hi ih =>
    rw [Finset.set_biUnion_insert]
    exact (h i).union ih

omit [IsProbabilityMeasure ν] in
theorem of_envelope (s : IIDSample P ν)
    (hr : 0 < R) {g : X → ℝ} (hm : Measurable g) (hi : Integrable g ν)
    (hn : (∫ x, g x ∂ν) < 0)
    (hb : ∀ᵐ x ∂ν, ∀ q ∈ Metric.ball p R, q ∈ D x → ∀ v ∈ S, H x q v ≤ g x) :
    NegativeOn s p D H S := by
  obtain ⟨c,hc,hcn⟩ := exists_between (neg_pos.mpr hn)
  let T := {ω | ∀ i, ∀ q ∈ Metric.ball p R, q ∈ D (s.obs i ω) →
    ∀ v ∈ S, H (s.obs i ω) q v ≤ g (s.obs i ω)}
  have hT : ∀ᵐ ω ∂P, ω ∈ T := by
    apply ae_all_iff.mpr
    intro i
    have he := hb
    rw [← (s.law i).map_eq] at he
    exact ae_of_ae_map (s.law i).aemeasurable he
  have hTm : NullMeasurableSet T P :=
    .of_compl (.of_null (mem_ae_iff.mp hT))
  have mm (n : ℕ) : AEMeasurable (empiricalMean s g n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  refine ⟨R,hr,c,hc,fun n ↦ T ∩ {ω | empiricalMean s g n ω < -c},
    fun n ↦ hTm.inter (nullMeasurableSet_lt (mm n) aemeasurable_const),?_,?_⟩
  · filter_upwards [hT,s.empiricalMean_tendsto_ae hm hi] with ω hw h
    exact (h.eventually_lt_const (show (∫ x, g x ∂ν) < -c by linarith)).mono
      fun _ ht ↦ ⟨hw,ht⟩
  rintro n ω ⟨hw,hg⟩ q hq hf v hv
  have hn' : 0 < n := Nat.pos_of_ne_zero (by
    rintro rfl
    simp [empiricalMean] at hg
    linarith)
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  have hle := Finset.sum_le_sum (s:=Finset.range n)
    (fun i hi ↦ hw i q hq (hf i hi) v hv)
  refine hle.trans ?_
  change empiricalMean s g n ω < -c at hg
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn0,mul_neg,← neg_mul] at hg
  exact hg.le


variable [MetricSpace V] [SecondCountableTopology E] [SecondCountableTopology V]

/-- Uniformly negative observed curvature on the feasible part of a fixed
ball. The expected directional derivative test is deliberately conditional
on integrability. The upper bound ensures a nonintegrable direction has
expectation minus infinity. No uniform population gap is assumed. -/
theorem uniform_negative_event (s : IIDSample P ν)
    (hS : IsCompact S) (hr : 0 < R) (hfeas : ∀ᵐ x ∂ν, p ∈ D x)
    (ho : ∀ x, IsOpen (D x))
    (hmD : ∀ q ∈ Metric.ball p R, MeasurableSet {x | q ∈ D x})
    (hm : ∀ q ∈ Metric.ball p R, ∀ v ∈ S, Measurable (fun x ↦ H x q v))
    (hc : ∀ x, ContinuousOn (fun z : E × V ↦ H x z.1 z.2)
      ((D x ∩ Metric.ball p R) ×ˢ S))
    {u : X → ℝ} (hu : Integrable u ν)
    (hb : ∀ᵐ x ∂ν, ∀ q ∈ D x ∩ Metric.ball p R, ∀ v ∈ S, H x q v ≤ u x)
    (hneg : ∀ v ∈ S, Integrable (fun x ↦ H x p v) ν → (∫ x, H x p v ∂ν) < 0) :
    NegativeOn s p D H S := by
  classical
  let K := Metric.ball p R ×ˢ S
  let A (x : X) : Set (E × V) := Prod.fst ⁻¹' D x
  let L (x : X) (z : E × V) := H x z.1 z.2
  have hcont (x : X) : ContinuousOn (L x) (A x ∩ K) :=
    (hc x).mono fun _ h ↦ ⟨⟨h.1,h.2.1⟩,h.2.2⟩
  have patch (v : S) : ∃ r > (0 : ℝ), NegativeOn s p D H (S ∩ Metric.ball v.val r) := by
    obtain ⟨U,g,hU,hz,hgm,hgi,hg,hgap⟩ :=
      local_envelope (K:=K) (D:=A) (z:=(p,v.val)) (L:=L)
        ⟨Metric.mem_ball_self hr,v.prop⟩ hfeas (fun x ↦ (ho x).preimage continuous_fst)
        (fun _ h ↦ hmD _ h.1) (fun _ h ↦ hm _ h.1 _ h.2) hcont hu
        (hb.mono fun _ hx _ h ↦ hx _ ⟨h.1,h.2.1⟩ _ h.2.2) (hneg _ v.prop)
    obtain ⟨r,hr',hsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds hz)
    refine ⟨r,hr',of_envelope s (lt_min hr hr') hgm hgi hgap ?_⟩
    filter_upwards [hg] with x hx q hq hd w hw
    have hq' : dist q p < min R r := hq
    have hqw : (q,w) ∈ U := by
      apply hsub
      rw [Metric.mem_ball,Prod.dist_eq]
      exact max_lt (lt_min_iff.mp hq').2 (Metric.mem_ball.mp hw.2)
    exact hx (q,w) ⟨⟨(lt_min_iff.mp hq').1,hw.1⟩,hqw⟩ hd
  choose r hr' hpatch using patch
  obtain ⟨F,hF⟩ := hS.elim_finite_subcover (fun v : S ↦ Metric.ball v.val (r v))
    (fun _ ↦ Metric.isOpen_ball)
    (fun v hv ↦ mem_iUnion.mpr ⟨⟨v,hv⟩,Metric.mem_ball_self (hr' _)⟩)
  apply (NegativeOn.finite_union F (fun v : S ↦ S ∩ Metric.ball v.val (r v)) hpatch).mono
  intro v hv
  obtain ⟨j,hj⟩ := mem_iUnion.mp (hF hv)
  obtain ⟨hjF,hjv⟩ := mem_iUnion.mp hj
  exact mem_iUnion.mpr ⟨j,mem_iUnion.mpr ⟨hjF,hv,hjv⟩⟩

omit [IsProbabilityMeasure ν] [MetricSpace V]
    [SecondCountableTopology E] [SecondCountableTopology V] in
theorem NegativeOn.eventually_ae {s : IIDSample P ν} (h : NegativeOn s p D H S) :
    ∃ r > (0 : ℝ), ∃ c > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ Metric.ball p r,
      (∀ i ∈ Finset.range n, q ∈ D (s.obs i ω)) → ∀ v ∈ S,
        (∑ i ∈ Finset.range n, H (s.obs i ω) q v) ≤ -(n : ℝ) * c := by
  obtain ⟨r,hr,c,hc,_,_,ha,ht⟩ := h
  exact ⟨r,hr,c,hc,ha.mono fun ω hω ↦ hω.mono fun n hn ↦ ht n ω hn⟩

end Asymptotics.OneSidedCurvature
end
