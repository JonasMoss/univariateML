module

public import Asymptotics.Local.Gaussian
public import Asymptotics.Confine.Basic

set_option linter.style.header false

/-!
# Consistent interior near-maximizers in finite dimension

`NearMaximizes` says that the fitted point lies in the domain and loses at
most `o_P(1)` total log-likelihood against every point of it. A consistent
near-maximizer has an `o_P(1)` root-`n` score (`normalized_fit_score_small`),
so the local score expansion of `LocalLikelihood.efficient_of_small_score`
applies (`efficient_near`). Exact maximizers are the special case treated by
`LocalLikelihood.mle_limit` and `LocalLikelihood.efficient`; an exact
maximizer is a near-maximizer (`MaximizesInProbability.near`), and a
near-maximizer meets the `1/n`-slack fit condition of the confinement
consistency theorems (`NearMaximizes.meanGap_le_inv`, `inv_natCast_slack`).
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.NearLocal

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- A global total-log-likelihood loss o_P(1), expressed through fixed
positive tolerance events; the fitted point must also lie in the domain. -/
@[expose] def NearMaximizes (sample : IIDSample P ν) (ℓ : X → E → ℝ) (D : Set E)
    (m : EstimatorSequence Ω E) : Prop :=
  ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
    ∀ q ∈ D, sampleLogLikelihood sample ℓ n ω q ≤
      sampleLogLikelihood sample ℓ n ω (m.estimate n ω) + ε)}) atTop (𝓝 0)

/-- Exact maximizers in probability are near-maximizers. Same fact as
`LocalLaw.nearMaximizes_of_maximizes`; `LocalRoot.near_of_exact` is an alias. -/
theorem _root_.Asymptotics.MaximizesInProbability.near {sample : IIDSample P ν}
    {ℓ : X → E → ℝ} {D : Set E} {m : EstimatorSequence Ω E}
    (h : MaximizesInProbability sample ℓ D m) : NearMaximizes sample ℓ D m := fun _ hε ↦
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun _ ↦ measure_mono
      fun _ hw h ↦ hw ⟨h.1, fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩)

/-- The deterministic slack `1/n` vanishes in probability. -/
theorem inv_natCast_slack :
    TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ)⁻¹) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine (tendsto_congr' (f₂ := fun _ ↦ (0 : ℝ≥0∞)) ?_).mpr tendsto_const_nhds
  filter_upwards [Metric.tendsto_nhds.mp (tendsto_inv_atTop_zero.comp
    tendsto_natCast_atTop_atTop : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0)) ε hε] with n hn
  have he : {x : Ω | ε ≤ dist ((n : ℝ)⁻¹) (0 : ℝ)} = ∅ := by
    ext w
    simpa using hn
  rw [he, measure_empty]

/-- A near-maximizer over `D` loses at most `1/n` in mean log-likelihood
against any `t ∈ D`, and lies in every `K ⊇ D`, with probability tending to
one: the fit condition of the slack consistency theorems. -/
theorem NearMaximizes.meanGap_le_inv {sample : IIDSample P ν} {ℓ : X → E → ℝ} {D K : Set E}
    {m : EstimatorSequence Ω E} (h : NearMaximizes sample ℓ D m) {t : E} (ht : t ∈ D)
    (hD : D ⊆ K) :
    Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ K ∧
      meanGap sample ℓ t n w (m.estimate n w) ≤ (n : ℝ)⁻¹)}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h 1 one_pos)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw hh
  apply hw
  refine ⟨hD hh.1, ?_⟩
  have hmul := mul_le_mul_of_nonneg_left (hh.2 t ht) (show 0 ≤ (n : ℝ)⁻¹ by positivity)
  unfold meanGap empiricalMean
  change (n : ℝ)⁻¹ * sampleLogLikelihood sample ℓ n w t -
    (n : ℝ)⁻¹ * sampleLogLikelihood sample ℓ n w (m.estimate n w) ≤ (n : ℝ)⁻¹
  linarith only [hmul]

/-- Consistency when every ball complement in the domain is excluded: the
confinement step of `consistent_of_positive_excludes` is vacuous for
`K = domain`. -/
theorem _root_.Asymptotics.consistent_of_ball_excludes {Θ : Type*} [NormedAddCommGroup Θ]
    [NormedSpace ℝ Θ] [MeasurableSpace Θ] [BorelSpace Θ]
    {C : ℕ → Ω → Θ → ℝ} {domain : Set Θ} {truth : Θ}
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hE : ∀ r > (0 : ℝ), ∃ δ > 0, Excludes P C (domain \ Metric.ball truth r) δ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      C n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate truth := by
  refine consistent_of_positive_excludes m (K := domain)
    ⟨1, one_pos, fun _ ↦ univ, by simp, by simp⟩ (fun ε hε ↦ ?_) hs hfit
  obtain ⟨δ, hδ, h⟩ := hE ε hε
  exact ⟨δ, hδ, h.mono (fun q hq ↦ ⟨hq.1, fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩)
    le_rfl⟩

/-- The empirical gradient at a near-maximizer is small after root-N
normalization, when the mean Hessian is bounded on a fixed neighborhood. -/
theorem normalized_fit_score_small {p : InteriorPoint E} {ℓ : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p.truth)
    (hfit : NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n ω ↦ normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω)
       atTop (fun _ ↦ 0) := by
  let K := Metric.closedBall p.truth h.radius
  let env := h.integrable_envelope.aemeasurable.mk h.envelope
  have hem : Measurable env := h.integrable_envelope.aemeasurable.measurable_mk
  have hei : Integrable env ν := h.integrable_envelope.congr h.integrable_envelope.aemeasurable.ae_eq_mk
  have heq : ∀ᵐ x ∂ν, h.envelope x = env x := h.integrable_envelope.aemeasurable.ae_eq_mk
  let A : Set Ω := {ω | ∀ i, h.envelope (sample.obs i ω) = env (sample.obs i ω)}
  have hA : P Aᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have ht : ∀ᵐ x ∂(Measure.map (sample.obs i) P), h.envelope x = env x := by rw [sample.law i |>.map_eq]; exact heq
    exact ae_of_ae_map (sample.law i).aemeasurable ht
  let B (n : ℕ) (ω : Ω) (θ : E) := (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, H (sample.obs i ω) θ
  let C := 1+|∫ x, env x ∂ν|
  have hC : 0 < C := by dsimp [C]; positivity
  let G (n : ℕ) : Set Ω := {ω | empiricalMean sample env n ω < C}
  have hgood₀ : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact (nullMeasurableSet_lt
        ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hem.comp_aemeasurable
          (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹) aemeasurable_const)
    · filter_upwards [sample.empiricalMean_tendsto_ae hem hei] with ω hω
      exact hω.eventually_lt_const (by dsimp [C]; linarith [le_abs_self (∫ x,env x ∂ν)])
  have hgood : Tendsto (fun n ↦ P (G n ∩ A)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hgood₀
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact (measure_union_le _ _).trans_eq (by rw [hA,add_zero])
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let d := min (h.radius/4) (ε/(4*C))
  have hd : 0 < d := lt_min (by positivity [h.radius_pos]) (by positivity)
  have hdr : d ≤ h.radius/4 := min_le_left _ _
  have hdC : C*d ≤ ε/4 := by
    have hh := min_le_right (h.radius/4) (ε/(4*C))
    have he := (le_div_iff₀ (show 0 < 4*C by positivity)).mp hh
    change d*(4*C) ≤ ε at he
    linarith only [he]
  let δ := ε*d/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hn := ((tendstoInMeasure_iff_dist.mp hcons) (h.radius/2) (half_pos h.radius_pos))
  have hc := hfit δ hδ
  have hbad (n : ℕ) : {ω | ε ≤ ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω - 0‖}
      ⊆ ({ω | h.radius/2 ≤ dist (m.estimate n ω) p.truth} ∪
        (G n ∩ A)ᶜ) ∪
        {ω | ¬ (m.estimate n ω ∈ p.domain ∧ ∀ q ∈ p.domain,
          sampleLogLikelihood sample ℓ n ω q ≤ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)+δ)}
      ∨ n = 0 := by
    by_cases hn0 : n = 0
    · exact Or.inr hn0
    left
    intro ω hω
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at hh
    obtain ⟨⟨hclose,hbound⟩,hmax⟩ := hh
    have hevent : ω ∈ G n ∩ A := by simpa using hbound
    let y := m.estimate n ω
    let S (z : E) := ∑ i ∈ Finset.range n, g (sample.obs i ω) z
    let F := sampleLogLikelihood sample ℓ n ω
    have hnp : 0 < (n:ℝ) := by exact_mod_cast Nat.pos_of_ne_zero hn0
    have hsq : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnp
    have hsq1 : 1 ≤ Real.sqrt (n:ℝ) := by
      rw [← Real.sqrt_one]
      exact Real.sqrt_le_sqrt (by exact_mod_cast Nat.one_le_iff_ne_zero.mpr hn0)
    let t := d/Real.sqrt (n:ℝ)
    have ht : 0 < t := div_pos hd hsq
    have ht' : t ≤ d := (div_le_iff₀ hsq).2 (by nlinarith)
    let L := Metric.closedBall y t
    have hLK : L ⊆ K := by
      intro z hz
      apply Metric.mem_closedBall.mpr
      have hz' := Metric.mem_closedBall.mp hz
      have hh := dist_triangle z y p.truth
      change dist y p.truth < h.radius/2 at hclose
      linarith
    have hB (z : E) (hz : z ∈ L) : ‖B n ω z‖ ≤ C := by
      have he : ∀ i, h.envelope (sample.obs i ω) = env (sample.obs i ω) := hevent.2
      have hh : ‖B n ω z‖ ≤ empiricalMean sample env n ω := by
        rw [show B n ω z = (n:ℝ)⁻¹ • ∑ i ∈ Finset.range n, H (sample.obs i ω) z from rfl, norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hnp.le),empiricalMean,smul_eq_mul]
        apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr hnp.le)
        apply (norm_sum_le _ _).trans
        exact Finset.sum_le_sum fun i _ ↦ (h.bound _ _ (hLK hz)).trans_eq (he i)
      exact hh.trans hevent.1.le
    have hSc (z : E) (hz : z ∈ L) : HasFDerivWithinAt S (∑ i ∈ Finset.range n, H (sample.obs i ω) z) L z :=
      (HasFDerivAt.fun_sum fun i _ ↦ h.deriv_gradient _ _ (hLK hz)).hasFDerivWithinAt
    have hSN (z : E) (hz : z ∈ L) : ‖∑ i ∈ Finset.range n, H (sample.obs i ω) z‖ ≤ (n:ℝ)*C := by
      have he : (∑ i ∈ Finset.range n, H (sample.obs i ω) z) = (n:ℝ) • B n ω z := by
        simp [B,smul_smul,hnp.ne']
      rw [he,norm_smul,Real.norm_of_nonneg hnp.le]
      gcongr
      exact hB z hz
    have hyL : y ∈ L := Metric.mem_closedBall_self ht.le
    have hSbound (z : E) (hz : z ∈ L) : ‖S z-S y‖ ≤ (n:ℝ)*C*t :=
      (Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hSc hSN
        (convex_closedBall _ _) hyL hz).trans (by
          gcongr
          exact Metric.mem_closedBall.mp hz)
    let G (z : E) := F z-⟪S y,z⟫
    have hGd (z : E) (hz : z ∈ L) :
        HasFDerivWithinAt G (innerSL ℝ (S z-S y)) L z := by
      have hF : HasFDerivAt F (innerSL ℝ (S z)) z := by
        rw [show S z = ∑ i ∈ Finset.range n, g (sample.obs i ω) z from rfl,map_sum]
        exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ (hLK hz)
      rw [map_sub]
      exact (hF.sub (innerSL ℝ (S y)).hasFDerivAt).hasFDerivWithinAt
    have hGn (z : E) (hz : z ∈ L) : ‖innerSL ℝ (S z-S y)‖ ≤ (n:ℝ)*C*t := by
      rw [innerSL_apply_norm]
      exact hSbound z hz
    have hnorm : 0 < ‖S y‖ := by
      by_contra hh
      have he : S y = 0 := norm_eq_zero.mp (le_antisymm (le_of_not_gt hh) (norm_nonneg _))
      change ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • S y - 0‖ at hω
      simp [he] at hω
      linarith
    let u := ‖S y‖⁻¹ • S y
    have hu : ‖u‖ = 1 := by
      simp [u,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hnorm.le),hnorm.ne']
    let z := y+t • u
    have hzL : z ∈ L := by
      rw [Metric.mem_closedBall,dist_eq_norm]
      simp [z,norm_smul,hu,Real.norm_of_nonneg ht.le]
    have hmove := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hGd hGn
      (convex_closedBall _ _) hyL hzL
    have hdist : ‖z-y‖ = t := by
      simp [z,norm_smul,hu,Real.norm_of_nonneg ht.le]
    rw [hdist,Real.norm_eq_abs] at hmove
    have hinner : ⟪S y,z⟫-⟪S y,y⟫ = t*‖S y‖ := by
      simp only [z,inner_add_right,real_inner_smul_right,add_sub_cancel_left,u]
      rw [real_inner_self_eq_norm_sq]
      field_simp [hnorm.ne']
    have hobj := hmax.2 z (h.ball_subset (hLK hzL))
    change F z ≤ F y+δ at hobj
    change |F z-⟪S y,z⟫-(F y-⟪S y,y⟫)| ≤ _ at hmove
    have hlin := (abs_le.mp hmove).1
    have hscale : (n:ℝ)*C*t*t = C*d*d := by
      dsimp [t]
      field_simp [hsq.ne']
      rw [Real.sq_sqrt hnp.le] <;> ring
    have hnorm' : ε ≤ ‖S y‖/Real.sqrt (n:ℝ) := by
      change ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • S y-0‖ at hω
      simpa [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hsq.le),div_eq_mul_inv,mul_comm] using hω
    have hdprod := mul_le_mul_of_nonneg_left hnorm' hd.le
    have hdt : d*(‖S y‖/Real.sqrt (n:ℝ)) = t*‖S y‖ := by dsimp [t]; ring
    rw [hdt] at hdprod
    have hdc := mul_le_mul_of_nonneg_right hdC hd.le
    dsimp [δ] at hobj
    rw [hscale] at hlin
    nlinarith only [hlin,hinner,hobj,hdprod,hdc,mul_pos hε hd]
  have htend : Tendsto (fun n ↦ P {ω | h.radius/2 ≤ dist (m.estimate n ω) p.truth} + P (G n ∩ A)ᶜ + P {ω | ¬ (m.estimate n ω ∈ p.domain ∧ ∀ q ∈ p.domain, sampleLogLikelihood sample ℓ n ω q ≤ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)+δ)}) atTop (𝓝 0) := by
    simpa using (hn.add hgood).add hc
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    htend (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
  exact (measure_mono ((hbad n).resolve_right hn'.ne')).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

open Matrix
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

theorem efficient_near {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (m : EstimatorSequence Ω E)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x, H x p.truth ∂ν) = -operator J)
    (hscore : Measurable (fun x ↦ g x p.truth))
    (hsquare : ∀ t : E, MemLp (fun x ↦ ⟪g x p.truth, t⟫) 2 ν)
    (hcenter : ∀ t : E, (∫ x, ⟪g x p.truth, t⟫ ∂ν) = 0)
    (hvariance : ∀ t : E, Var[fun x ↦ ⟪g x p.truth, t⟫; ν] = ⟪operator J t, t⟫)
    (hcons : Consistent P m.estimate p.truth)
    (hfit : NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J :=
  h.efficient_of_small_score m hJ hmean hscore hsquare hcenter hvariance hcons
    (normalized_fit_score_small h sample m hcons hfit)

/-- Near-maximization of a larger domain implies near-maximization of an
open subdomain that contains the consistent limit. -/
theorem near_restrict {ℓ : X → E → ℝ} {D A : Set E} {p : E}
    (hA : IsOpen A) (hp : p ∈ A) (hsub : A ⊆ D) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p)
    (hfit : NearMaximizes sample ℓ D m) : NearMaximizes sample ℓ A m := by
  intro ε hε
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hA.mem_nhds hp)
  have hnear := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hh := hfit ε hε
  have ht : Tendsto (fun n ↦ P {w | r ≤ dist (m.estimate n w) p} +
    P {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) atTop (𝓝 0) := by simpa using hnear.add hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) p} ∪
    {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at h
  exact hw ⟨hball (Metric.mem_ball.mpr h.1),fun q hq ↦ h.2.2 q (hsub hq)⟩

/-- The exact-maximizer version of `near_restrict`. -/
theorem _root_.Asymptotics.MaximizesInProbability.restrict {Θ : Type*} [NormedAddCommGroup Θ]
    [NormedSpace ℝ Θ] [MeasurableSpace Θ] {ℓ : X → Θ → ℝ} {D A : Set Θ} {p : Θ}
    {sample : IIDSample P ν} {m : EstimatorSequence Ω Θ}
    (hfit : MaximizesInProbability sample ℓ D m) (hA : IsOpen A) (hp : p ∈ A) (hsub : A ⊆ D)
    (hcons : Consistent P m.estimate p) : MaximizesInProbability sample ℓ A m := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hA.mem_nhds hp)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ((tendstoInMeasure_iff_dist.mp hcons) r hr).add hfit)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) p} ∪ {w | ¬ (m.estimate n w ∈ D ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n w) D (m.estimate n w))}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at h
  exact hw ⟨hball (Metric.mem_ball.mpr h.1), h.2.2.on_subset hsub⟩

end Asymptotics.NearLocal

-- Former namespace of `NearMaximizes`, still used by `Confine.Slice`.
namespace Asymptotics.FiniteNear
export Asymptotics.NearLocal (NearMaximizes)
end Asymptotics.FiniteNear

end
