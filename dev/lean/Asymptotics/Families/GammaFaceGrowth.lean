module

public import Asymptotics.Families.GammaFaceCross

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace Matrix ENNReal

namespace Asymptotics.GammaFace

noncomputable section

open TrGamma (Growth growthProfile)

/-- A common polynomial envelope for the cubic seam remainder. -/
def cubicEnvelope (C : ℝ) (y : ℝ) (p : Nuisance) : ℝ :=
  let k := p 0
  let Y := poweredObs y p
  (k+|k-1/2| * k)*k^3/4+|k-1/2| * k^3/3+2*C+k^2/12+
    ((Y+k*Y)*Y^3/4+k*Y^3/3)

theorem cubicEnvelope_nonneg {C : ℝ} (hC : 0 ≤ C) (y : ℝ) {p : Nuisance}
    (hp : p ∈ TrGamma.domain) : 0 ≤ cubicEnvelope C y p := by
  unfold cubicEnvelope poweredObs
  positivity [hp.1]

theorem cubic_remainder :
    ∃ C ≥ 0, ∀ y (p : Nuisance), p ∈ TrGamma.domain → ∀ t, 0 ≤ t → t ≤ 1 →
      |logDensity y (WithLp.toLp 2 ![p 0,p 1,p 2,t])-
        TrGamma.logDensity y p-t*transverseScore y p-t^2*transverseQuadratic y p| ≤
          t^3*cubicEnvelope C y p := by
  obtain ⟨C,hC,hR⟩ := GammaRatioSeam.ratio_cubic_bound
  refine ⟨C,hC,?_⟩
  intro y p hp t ht ht1
  let Y := poweredObs y p
  have h1 := hR (p 0) t hp.1.le ht ht1
  have h2 := GammaRatioSeam.kernel_cubic_bound hp.1.le
    (show 0 ≤ Y from (exp_pos _).le) ht ht1
  have he : nuisance (WithLp.toLp 2 ![p 0,p 1,p 2,t]) = p := by
    ext i; fin_cases i <;> rfl
  unfold logDensity
  rw [he]
  change |TrGamma.logDensity y p+GammaRatioSeam.ratioExt (p 0) t+
    GammaRatioSeam.kernelExt (p 0) Y t-TrGamma.logDensity y p-
    t*transverseScore y p-t^2*transverseQuadratic y p| ≤ _
  have heq : TrGamma.logDensity y p+GammaRatioSeam.ratioExt (p 0) t+
    GammaRatioSeam.kernelExt (p 0) Y t-TrGamma.logDensity y p-
    t*transverseScore y p-t^2*transverseQuadratic y p =
    (GammaRatioSeam.ratioExt (p 0) t-t*(p 0*(p 0-1)/2)+
      t^2*(p 0*(p 0-1)*(2*p 0-1)/12))+
    (GammaRatioSeam.kernelExt (p 0) Y t-t*(Y^2/2-p 0*Y)-
      t^2*(p 0*Y^2/2-Y^3/3)) := by
    unfold transverseScore transverseQuadratic
    dsimp [Y]
    ring
  rw [heq]
  exact (abs_add_le _ _).trans ((add_le_add h1 h2).trans_eq (by unfold cubicEnvelope; ring))

theorem growth_inputs {S : Set Nuisance} (hS : IsCompact S) (hSD : S ⊆ TrGamma.domain) :
    ∃ B > 0, Growth S B (fun _ p ↦ p 0) ∧ Growth S B (fun _ p ↦ p 1) ∧
      Growth S B (fun _ p ↦ (p 2)⁻¹) ∧ Growth S B (fun y p ↦ y-log (p 2)) ∧
      Growth S B (fun y p ↦ poweredObs y p) := by
  have hc (i : Fin 3) : Continuous (fun p : Nuisance ↦ p i) := PiLp.continuous_apply 2 _ i
  have hl : ContinuousOn (fun p : Nuisance ↦ log (p 2)) S :=
    (hc 2).continuousOn.log (fun p hp ↦ (hSD hp).2.2.ne')
  obtain ⟨D,hD⟩ := hS.bddAbove_image (hc 1).continuousOn
  obtain ⟨E,hE⟩ := hS.bddAbove_image hl.abs
  let B := max 1 D
  let A := max 0 E
  have hB : 0 < B := one_pos.trans_le (le_max_left _ _)
  have hpow (p : Nuisance) (hp : p ∈ S) : p 1 ≤ B :=
    (hD (mem_image_of_mem _ hp)).trans (le_max_right _ _)
  have hln (p : Nuisance) (hp : p ∈ S) : |log (p 2)| ≤ A :=
    (hE (mem_image_of_mem _ hp)).trans (le_max_right _ _)
  exact ⟨B,hB,Growth.coeff hS (hc 0).continuousOn,Growth.coeff hS (hc 1).continuousOn,
    Growth.coeff hS ((hc 2).continuousOn.inv₀ (fun p hp ↦ (hSD hp).2.2.ne')),
    Growth.obs.sub (Growth.coeff hS hl),
    Growth.exp_argument (le_max_left _ _) hSD hpow hln hB⟩

theorem growth_abs {S : Set Nuisance} {B : ℝ} {f : ℝ → Nuisance → ℝ}
    (h : Growth S B f) : Growth S B (fun y p ↦ |f y p|) := by
  obtain ⟨C,hC,N,hN⟩ := h
  exact ⟨C,hC,N,fun y p hp ↦ by simpa using hN y p hp⟩

theorem seam_growth {S : Set Nuisance} (hS : IsCompact S) (hSD : S ⊆ TrGamma.domain)
    (C : ℝ) :
    ∃ B > 0, ∃ D ≥ 0, ∃ N : ℕ, ∀ y p, p ∈ S →
      ‖mixedScore y p‖ ≤ D*(growthProfile B y)^N ∧
      |transverseQuadratic y p| ≤ D*(growthProfile B y)^N ∧
      |cubicEnvelope C y p| ≤ D*(growthProfile B y)^N := by
  obtain ⟨B,hB,gk,ga,gbi,gz,gY⟩ := growth_inputs hS hSD
  let gconst (c : ℝ) := Growth.const (S := S) (B := B) c
  have gmix (i : Fin 3) : Growth S B (fun y p ↦ mixedScore y p i) := by
    fin_cases i
    · exact (gY.neg.add gk).sub (gconst (1/2))
    · exact ((gY.sub gk).mul gY).mul gz
    · simpa [mixedScore,div_eq_mul_inv] using (((ga.mul gbi).neg.mul (gY.sub gk)).mul gY)
  have gQ : Growth S B transverseQuadratic := by
    have hg := ((gk.mul (gY.pow 2)).mul (gconst (1/2))).sub
      ((gY.pow 3).mul (gconst (1/3)))
    have hk := (((gk.mul (gk.sub (gconst 1))).mul
      (((gconst 2).mul gk).sub (gconst 1))).mul (gconst (1/12)))
    change Growth S B (fun y p ↦ p 0*poweredObs y p^2/2-poweredObs y p^3/3-
      p 0*(p 0-1)*(2*p 0-1)/12)
    simpa [div_eq_mul_inv] using hg.sub hk
  have gC : Growth S B (cubicEnvelope C) := by
    have gka := growth_abs (gk.sub (gconst (1/2)))
    have gA := (((gk.add (gka.mul gk)).mul (gk.pow 3)).mul (gconst (1/4))).add
      (((gka.mul (gk.pow 3)).mul (gconst (1/3))))
    have gA' := (gA.add (gconst (2*C))).add ((gk.pow 2).mul (gconst (1/12)))
    have gY' := (((gY.add (gk.mul gY)).mul (gY.pow 3)).mul (gconst (1/4))).add
      (((gk.mul (gY.pow 3)).mul (gconst (1/3))))
    change Growth S B (fun y p ↦ (p 0+|p 0-1/2| * p 0)*p 0^3/4+
      |p 0-1/2| * p 0^3/3+2*C+p 0^2/12+
      ((poweredObs y p+p 0*poweredObs y p)*poweredObs y p^3/4+p 0*poweredObs y p^3/3))
    simpa [div_eq_mul_inv] using gA'.add gY'
  obtain ⟨Dm,hDm,Nm,hm⟩ := TrGamma.growth_uniform_fin gmix
  obtain ⟨Dq,hDq,Nq,hq⟩ := gQ
  obtain ⟨Dc,hDc,Nc,hc⟩ := gC
  refine ⟨B,hB,3*Dm+Dq+Dc,by positivity,Nm+Nq+Nc,?_⟩
  intro y p hp
  let Z := growthProfile B y
  have hZ := TrGamma.growthProfile_one_le B y
  have hm' : ‖mixedScore y p‖ ≤ 3*Dm*Z^Nm := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have hh (i : Fin 3) : ‖mixedScore y p i‖^2 ≤ (Dm*Z^Nm)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      rw [Real.norm_eq_abs]
      exact hm i y p hp
    nlinarith only [hh 0,hh 1,hh 2,sq_nonneg (Dm*Z^Nm)]
  refine ⟨hm'.trans ?_,(hq y p hp).trans ?_,(hc y p hp).trans ?_⟩
  · exact mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (by omega)) (by positivity) (by positivity)
  · exact mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (by omega)) (by positivity) (by positivity)
  · exact mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (by omega)) (by positivity) (by positivity)

theorem continuous_mixedScore (p : Nuisance) : Continuous (fun y ↦ mixedScore y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp only [poweredObs,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two] <;> fun_prop

theorem continuous_quadratic (p : Nuisance) : Continuous (fun y ↦ transverseQuadratic y p) := by
  unfold transverseQuadratic poweredObs
  fun_prop

theorem continuousOn_mixedScore (y : ℝ) :
    ContinuousOn (mixedScore y) TrGamma.domain := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  have hc (i : Fin 3) : ContinuousOn (fun p : Nuisance ↦ p i) TrGamma.domain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have hl := (hc 2).log (fun p hp ↦ hp.2.2.ne')
  have hz := (continuousOn_const (c := y)).sub hl
  have hY := continuous_exp.comp_continuousOn ((hc 1).mul hz)
  fin_cases i
  · exact (hY.neg.add (hc 0)).sub continuousOn_const
  · exact ((hY.sub (hc 0)).mul hY).mul hz
  · exact (((hc 1).div (hc 2) (fun p hp ↦ hp.2.2.ne')).neg.mul
      (hY.sub (hc 0))).mul hY

theorem continuousOn_quadratic (y : ℝ) :
    ContinuousOn (transverseQuadratic y) TrGamma.domain := by
  have hc (i : Fin 3) : ContinuousOn (fun p : Nuisance ↦ p i) TrGamma.domain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have hz := (continuousOn_const (c := y)).sub ((hc 2).log (fun p hp ↦ hp.2.2.ne'))
  have hY := continuous_exp.comp_continuousOn ((hc 1).mul hz)
  have hk := hc 0
  exact (((hk.mul (hY.pow 2)).div_const 2).sub ((hY.pow 3).div_const 3)).sub
    (((hk.mul (hk.sub continuousOn_const)).mul ((hk.const_mul 2).sub continuousOn_const)).div_const 12)

section Uniform

variable {Ω X E F : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
  [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

theorem uniform_near (sample : IIDSample P ν) {p : E} {r : ℝ} (hr : 0 < r)
    {f : X → E → F}
    (hc : ∀ x, ContinuousOn (f x) (Metric.closedBall p r))
    (hm : ∀ q ∈ Metric.closedBall p r, Measurable (fun x ↦ f x q))
    {B : X → ℝ} (hBi : Integrable B ν)
    (hb : ∀ x q, q ∈ Metric.closedBall p r → ‖f x q‖ ≤ B x)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ρ ≤ r ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧
        ∀ q, dist q p ≤ ρ → ‖empiricalMean sample (fun x ↦ f x q) n ω-
          ∫ x, f x p ∂ν‖ ≤ ε := by
  let K := Metric.closedBall p r
  let : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_closedBall p r)
  let : Nonempty K := ⟨⟨p,Metric.mem_closedBall_self hr.le⟩⟩
  let t : K := ⟨p,Metric.mem_closedBall_self hr.le⟩
  let g (x : X) (q : K) := f x q
  let M (q : K) := ∫ x, g x q ∂ν
  let v (x : X) : C(K,F) := ⟨g x,(hc x).domRestrict⟩
  have hMc : Continuous M := continuous_of_dominated (bound := B)
    (fun q ↦ (hm q q.prop).aestronglyMeasurable)
    (fun q ↦ ae_of_all _ fun x ↦ hb x q q.prop) hBi
    (ae_of_all _ fun x ↦ (hc x).domRestrict)
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr fun q ↦ hm q q.prop
  have hvi : Integrable v ν := hBi.mono' hv.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x) ((norm_nonneg _).trans (hb x p t.prop))).mpr fun q ↦ hb x q q.prop)
  let w : C(K,F) := ⟨M,hMc⟩
  have he (q : K) : (∫ x, v x ∂ν) q = w q := by
    let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q
    exact (ev.integral_comp_comm hvi).symm
  have heq : (∫ x, v x ∂ν) = w := ContinuousMap.ext he
  have hLLN := sample.empiricalMean_tendsto_ae hv hvi
  obtain ⟨ρ,hρ,hnear⟩ := Metric.continuousAt_iff.mp (hMc.continuousAt (x := t)) (ε/2) (half_pos hε)
  let R := min (ρ/2) r
  let G (n : ℕ) : Set Ω := {ω | 0 < n ∧ ‖empiricalMean sample v n ω-w‖ < ε/2}
  refine ⟨R,lt_min (half_pos hρ) hr,min_le_right _ _,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have hh : AEMeasurable (fun ω ↦ ‖empiricalMean sample v n ω-w‖) P := by
          exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
            (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const w).norm
        simpa [G,hn] using (nullMeasurableSet_lt hh (aemeasurable_const (b := ε/2)))
      · simp [G,hn]
    · filter_upwards [hLLN] with ω hω
      rw [heq] at hω
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hω _ (half_pos hε)]
        with n hn ht
      exact ⟨hn,by simpa [dist_eq_norm] using ht⟩
  · intro n ω hw
    refine ⟨hw.1,?_⟩
    intro q hq
    let q' : K := ⟨q,Metric.mem_closedBall.mpr (hq.trans (min_le_right _ _))⟩
    have hq' : dist q' t < ρ := hq.trans_lt ((min_le_left _ _).trans_lt (half_lt_self hρ))
    have hpop : ‖M q'-M t‖ < ε/2 := by simpa [dist_eq_norm] using hnear hq' 
    have hmean : ‖empiricalMean sample (fun x ↦ f x q) n ω-M q'‖ < ε/2 := by
      let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q'
      have heval : ev (empiricalMean sample v n ω-w) =
          empiricalMean sample (fun x ↦ f x q) n ω-M q' := by
        unfold empiricalMean
        simp only [map_sub,map_smul,map_sum]
        rfl
      rw [← heval]
      exact (ContinuousMap.norm_coe_le_norm _ q').trans_lt hw.2
    change ‖empiricalMean sample (fun x ↦ f x q) n ω-M t‖ ≤ ε
    have hsplit : empiricalMean sample (fun x ↦ f x q) n ω-M t =
        (empiricalMean sample (fun x ↦ f x q) n ω-M q')+(M q'-M t) := by abel
    rw [hsplit]
    exact (norm_add_le _ _).trans (by linarith)

end Uniform


section Taylor

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] {P : Measure Ω} {ν : Measure X}

theorem mean_derivative (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {S : Set E}
    (hd : ∀ x q, q ∈ S → HasFDerivAt (L x) (innerSL ℝ (g x q)) q)
    (n : ℕ) (ω : Ω) {q : E} (hq : q ∈ S) :
    HasFDerivAt (fun q ↦ empiricalMean sample (fun x ↦ L x q) n ω)
      (innerSL ℝ (empiricalMean sample (fun x ↦ g x q) n ω)) q := by
  unfold empiricalMean
  rw [map_smul,map_sum]
  exact (HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ hd _ _ hq).const_smul (n:ℝ)⁻¹

theorem mean_gradient_derivative (sample : IIDSample P ν) {g : X → E → E}
    {H : X → E → E →L[ℝ] E} {S : Set E}
    (hd : ∀ x q, q ∈ S → HasFDerivAt (g x) (H x q) q)
    (n : ℕ) (ω : Ω) {q : E} (hq : q ∈ S) :
    HasFDerivAt (fun q ↦ empiricalMean sample (fun x ↦ g x q) n ω)
      (empiricalMean sample (fun x ↦ H x q) n ω) q := by
  unfold empiricalMean
  exact (HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ hd _ _ hq).const_smul (n:ℝ)⁻¹

theorem mean_first_order (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {p q : E} {r ε : ℝ} (hr : 0 ≤ r) (hε : 0 ≤ ε)
    (hq : q ∈ Metric.closedBall p r)
    (hd : ∀ x w, w ∈ Metric.closedBall p r →
      HasFDerivAt (L x) (innerSL ℝ (g x w)) w)
    (n : ℕ) (ω : Ω) (A : E)
    (hb : ∀ w ∈ Metric.closedBall p r,
      ‖empiricalMean sample (fun x ↦ g x w) n ω-A‖ ≤ ε) :
    |empiricalMean sample (fun x ↦ L x q) n ω-
      empiricalMean sample (fun x ↦ L x p) n ω-⟪A,q-p⟫_ℝ| ≤ ε*‖q-p‖ := by
  let F (w : E) := empiricalMean sample (fun x ↦ L x w) n ω-⟪A,w⟫_ℝ
  have hD (w : E) (hw : w ∈ Metric.closedBall p r) :
      HasFDerivWithinAt F
        (innerSL ℝ (empiricalMean sample (fun x ↦ g x w) n ω-A))
        (Metric.closedBall p r) w := by
    have h := (mean_derivative sample hd n ω hw).sub (innerSL ℝ A).hasFDerivAt
    rw [← map_sub] at h
    exact h.hasFDerivWithinAt
  have hB (w : E) (hw : w ∈ Metric.closedBall p r) :
      ‖innerSL ℝ (empiricalMean sample (fun x ↦ g x w) n ω-A)‖ ≤ ε := by
    rw [innerSL_apply_norm]
    exact hb w hw
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hD hB
    (convex_closedBall p r) (Metric.mem_closedBall_self hr) hq
  rw [Real.norm_eq_abs] at h
  have he : F q-F p =
      empiricalMean sample (fun x ↦ L x q) n ω-
        empiricalMean sample (fun x ↦ L x p) n ω-⟪A,q-p⟫_ℝ := by
    unfold F
    rw [inner_sub_right]
    ring
  rwa [he] at h

theorem mean_second_order (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E} {p q : E} {r ε : ℝ}
    (hr : 0 ≤ r) (hε : 0 ≤ ε) (hq : q ∈ Metric.closedBall p r)
    (hd : ∀ x w, w ∈ Metric.closedBall p r →
      HasFDerivAt (L x) (innerSL ℝ (g x w)) w)
    (hg : ∀ x w, w ∈ Metric.closedBall p r → HasFDerivAt (g x) (H x w) w)
    (n : ℕ) (ω : Ω) (J : E →L[ℝ] E)
    (hb : ∀ w ∈ Metric.closedBall p r,
      ‖empiricalMean sample (fun x ↦ H x w) n ω-J‖ ≤ ε) :
    |empiricalMean sample (fun x ↦ L x q) n ω-
      empiricalMean sample (fun x ↦ L x p) n ω-
      ⟪empiricalMean sample (fun x ↦ g x p) n ω,q-p⟫_ℝ-
      ⟪J (q-p),q-p⟫_ℝ/2| ≤ ε*‖q-p‖^2 := by
  let d := q-p
  let A := empiricalMean sample (fun x ↦ g x p) n ω
  let F (w : E) := empiricalMean sample (fun x ↦ g x w) n ω-J w
  have hD (w : E) (hw : w ∈ Metric.closedBall p r) :
      HasFDerivWithinAt F (empiricalMean sample (fun x ↦ H x w) n ω-J)
        (Metric.closedBall p r) w :=
    ((mean_gradient_derivative sample hg n ω hw).sub J.hasFDerivAt).hasFDerivWithinAt
  have hgrad (w : E) (hw : w ∈ Metric.closedBall p r) :
      ‖empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p)‖ ≤ ε*‖w-p‖ := by
    have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hD hb
      (convex_closedBall p r) (Metric.mem_closedBall_self hr) hw
    have he : F w-F p =
        empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p) := by
      simp only [F,A,map_sub]
      abel
    rwa [he] at h
  let line (t : ℝ) := p+t • d
  have hline (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : line t ∈ Metric.closedBall p r := by
    have he : line t = (1-t) • p+t • q := by
      dsimp [line,d]
      rw [smul_sub,sub_smul,one_smul]
      abel
    rw [he]
    exact convex_closedBall p r (Metric.mem_closedBall_self hr) hq
      (sub_nonneg.mpr ht.2) ht.1 (by ring)
  let l (t : ℝ) := empiricalMean sample (fun x ↦ L x (line t)) n ω-
    t*⟪A,d⟫_ℝ-t^2*⟪J d,d⟫_ℝ/2
  have hd' (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt l
        (⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ)
        (Icc 0 1) t := by
    have hl : HasDerivAt line d t := by
      exact ((hasDerivAt_id t).smul_const d).const_add p |>.congr_deriv (by simp)
    have h := (mean_derivative sample hd n ω (hline t ht)).comp_hasDerivAt t hl
    have h' := (h.sub ((hasDerivAt_id t).mul_const ⟪A,d⟫_ℝ)).sub
      ((((hasDerivAt_id t).pow 2).mul_const ⟪J d,d⟫_ℝ).div_const 2)
    apply h'.hasDerivWithinAt.congr_deriv
    simp only [line,add_sub_cancel_left,map_smul,inner_sub_left,real_inner_smul_left,
      one_mul,id_eq, Nat.cast_ofNat,pow_one,innerSL_apply_apply]
    ring
  have hb' (t : ℝ) (ht : t ∈ Ico (0:ℝ) 1) :
      ‖⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ‖ ≤
        ε*‖q-p‖^2 := by
    have hh := hgrad (line t) (hline t ⟨ht.1,ht.2.le⟩)
    have hnorm : ‖line t-p‖ ≤ ‖d‖ := by
      change ‖p+t • d-p‖ ≤ ‖d‖
      rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
      exact mul_le_of_le_one_left (norm_nonneg _) ht.2.le
    calc
      _ ≤ ‖empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p)‖*‖d‖ :=
        norm_inner_le_norm _ _
      _ ≤ ε*‖d‖*‖d‖ := mul_le_mul_of_nonneg_right
        (hh.trans (mul_le_mul_of_nonneg_left hnorm hε)) (norm_nonneg _)
      _ = _ := by unfold d; ring
  have h := norm_image_sub_le_of_norm_deriv_le_segment_01' hd' hb'
  have he1 : line 1 = q := by simp [line,d,add_comm p q]
  have he0 : line 0 = p := by simp [line]
  rw [Real.norm_eq_abs] at h
  simpa [l,he1,he0,d,A,sub_eq_add_neg,add_assoc,add_comm,add_left_comm] using h

end Taylor


def seamParam (q : Nuisance) (t : ℝ) : Parameter := WithLp.toLp 2 ![q 0,q 1,q 2,t]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem mean_cubic_remainder {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) {q : Nuisance} {t : ℝ}
    (n : ℕ) (ω : Ω) {B : ℝ → ℝ}
    (h : ∀ y, |logDensity y (seamParam q t)-TrGamma.logDensity y q-
      t*transverseScore y q-t^2*transverseQuadratic y q| ≤ t^3*B y)
    : |empiricalMean sample (fun y ↦ logDensity y (seamParam q t)) n ω-
        empiricalMean sample (fun y ↦ TrGamma.logDensity y q) n ω-
        t*empiricalMean sample (fun y ↦ transverseScore y q) n ω-
        t^2*empiricalMean sample (fun y ↦ transverseQuadratic y q) n ω| ≤
      t^3*empiricalMean sample B n ω := by
  let f (y : ℝ) := logDensity y (seamParam q t)-TrGamma.logDensity y q-
    t*transverseScore y q-t^2*transverseQuadratic y q
  have he : empiricalMean sample f n ω =
      empiricalMean sample (fun y ↦ logDensity y (seamParam q t)) n ω-
        empiricalMean sample (fun y ↦ TrGamma.logDensity y q) n ω-
        t*empiricalMean sample (fun y ↦ transverseScore y q) n ω-
        t^2*empiricalMean sample (fun y ↦ transverseQuadratic y q) n ω := by
    unfold empiricalMean f
    simp only [smul_eq_mul,Finset.sum_sub_distrib,← Finset.mul_sum]
    ring
  rw [← he]
  unfold empiricalMean
  simp only [smul_eq_mul,abs_mul,abs_of_nonneg (by positivity : 0 ≤ (n:ℝ)⁻¹)]
  have hh := (Finset.abs_sum_le_sum_abs (s := Finset.range n) (f := fun i ↦ f (sample.obs i ω))).trans
    (Finset.sum_le_sum (s := Finset.range n) (fun i _ ↦ h (sample.obs i ω)))
  have hm := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
  rw [← Finset.mul_sum] at hm
  nlinarith only [hm]

/-- Joint ordinary-scale relative Taylor control at every gamma truth.
This avoids imposing a common two-sided neighborhood in the inverse
shape: only the feasible t≥0 path is used. -/
theorem joint_mean_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Nuisance} (hp : p ∈ TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧
        ∀ q : Nuisance, dist q p ≤ r → ∀ t ∈ Icc (0:ℝ) r,
        |empiricalMean sample (fun y ↦ logDensity y (seamParam q t)) n ω-
          empiricalMean sample (fun y ↦ TrGamma.logDensity y p) n ω-
          ⟪empiricalMean sample (fun y ↦ TrGamma.score y p) n ω,q-p⟫_ℝ-
          t*empiricalMean sample (fun y ↦ transverseScore y p) n ω+
          ⟪op (TrGamma.information p) (q-p),q-p⟫_ℝ/2-
          t*⟪(∫ y, mixedScore y p ∂TrGamma.law p),q-p⟫_ℝ-
          t^2*(∫ y, transverseQuadratic y p ∂TrGamma.law p)| ≤
            ε*(‖q-p‖^2+t^2) := by
  let := TrGamma.law_isProbabilityMeasure hp
  let h := TrGamma.localLikelihood hp
  let K := Metric.closedBall p h.radius
  have hK : K ⊆ TrGamma.domain := h.ball_subset
  let e := ε/4
  have he : 0 < e := by dsimp [e]; positivity
  obtain ⟨C,hC,hCubic⟩ := cubic_remainder
  obtain ⟨B,hB,D,hD,N,hgrowth⟩ := seam_growth (isCompact_closedBall p h.radius) hK C
  let W := fun y ↦ D*(growthProfile B y)^N
  have hWi : Integrable W (TrGamma.law p) := (TrGamma.growthProfile_pow_integrable hp hB N).const_mul D
  have hWm : Measurable W := by unfold W growthProfile; fun_prop
  obtain ⟨r1,hr1,hr1',G1,hG1,h1⟩ := uniform_near sample h.radius_pos
    h.continuous_hessian h.measurable_hessian h.integrable_envelope h.bound he
  obtain ⟨r2,hr2,hr2',G2,hG2,h2⟩ := uniform_near sample h.radius_pos
    (f := mixedScore) (fun y ↦ (continuousOn_mixedScore y).mono hK)
    (fun q _ ↦ (continuous_mixedScore q).measurable) hWi
    (fun y q hq ↦ (hgrowth y q hq).1) he
  obtain ⟨r3,hr3,hr3',G3,hG3,h3⟩ := uniform_near sample h.radius_pos
    (f := transverseQuadratic) (fun y ↦ (continuousOn_quadratic y).mono hK)
    (fun q _ ↦ (continuous_quadratic q).measurable) hWi
    (fun y q hq ↦ by rw [Real.norm_eq_abs]; exact (hgrowth y q hq).2.1) he
  let M := (∫ y, W y ∂TrGamma.law p)+1
  have hM : 0 < M := by
    dsimp [M]
    have hWnon (y : ℝ) : 0 ≤ W y := by positivity [TrGamma.growthProfile_one_le B y]
    have hh : 0 ≤ ∫ y, W y ∂TrGamma.law p := integral_nonneg hWnon
    linarith
  let G4 (n : ℕ) : Set Ω := {ω | empiricalMean sample W n ω < M}
  have hG4 : Tendsto (fun n ↦ P (G4 n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have hm : AEMeasurable (empiricalMean sample W n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hWm.comp_aemeasurable
          (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      exact nullMeasurableSet_lt hm aemeasurable_const
    · filter_upwards [sample.empiricalMean_tendsto_ae hWm hWi] with ω hw
      exact hw.eventually (Iio_mem_nhds (lt_add_one _))
  let r := min r1 (min r2 (min r3 (min 1 (e/M))))
  let G (n : ℕ) := G1 n ∩ G2 n ∩ G3 n ∩ G4 n
  have hr : 0 < r := lt_min hr1 (lt_min hr2 (lt_min hr3 (lt_min one_pos (div_pos he hM))))
  refine ⟨r,hr,G,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using ((hG1.add hG2).add hG3).add hG4) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      dsimp [G]
      simp only [compl_inter]
      exact (measure_union_le _ _).trans (add_le_add
        ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)
  · intro n ω hw
    have hn := (h1 n ω hw.1.1.1).1
    refine ⟨hn,?_⟩
    intro q hdist t ht
    have hrr1 : r ≤ r1 := min_le_left _ _
    have hrr2 : r ≤ r2 := (min_le_right _ _).trans (min_le_left _ _)
    have hrr3 : r ≤ r3 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
    have hrr4 : r ≤ 1 := (min_le_right _ _).trans ((min_le_right _ _).trans
      ((min_le_right _ _).trans (min_le_left _ _)))
    have hrr5 : r ≤ e/M := (min_le_right _ _).trans ((min_le_right _ _).trans
      ((min_le_right _ _).trans (min_le_right _ _)))
    have hrh : r ≤ h.radius := hrr1.trans hr1'
    have hq : q ∈ Metric.closedBall p r := Metric.mem_closedBall.mpr hdist
    have hqp : q ∈ K := Metric.mem_closedBall.mpr (hdist.trans hrh)
    have hqD := hK hqp
    have hA := mean_second_order sample hr.le he.le hq
      (fun y w hw ↦ h.deriv_log y w ((Metric.closedBall_subset_closedBall hrh) hw))
      (fun y w hw ↦ h.deriv_gradient y w ((Metric.closedBall_subset_closedBall hrh) hw))
      n ω (-(op (TrGamma.information p))) (fun w hw' ↦ by
        rw [← TrGamma.mean_hessian hp]
        exact (h1 n ω hw.1.1.1).2 w ((Metric.mem_closedBall.mp hw').trans hrr1))
    have hB' := mean_first_order sample hr.le he.le hq
      (fun y w hw ↦ transverse_hasFDerivAt (hK ((Metric.closedBall_subset_closedBall hrh) hw)) y)
      n ω (∫ y, mixedScore y p ∂TrGamma.law p) (fun w hw' ↦
        (h2 n ω hw.1.1.2).2 w ((Metric.mem_closedBall.mp hw').trans hrr2))
    have hC' := (h3 n ω hw.1.2).2 q (hdist.trans hrr3)
    have hD' := mean_cubic_remainder sample (q := q) (t := t) n ω
      (B := W) (fun y ↦ (hCubic y q hqD t ht.1 (ht.2.trans hrr4)).trans
        (mul_le_mul_of_nonneg_left ((le_abs_self _).trans (hgrowth y q hqp).2.2)
          (pow_nonneg ht.1 3)))
    have hD'' : t^3*empiricalMean sample W n ω ≤ e*t^2 := by
      have hm := hw.2
      change empiricalMean sample W n ω < M at hm
      have htm : t*M ≤ e := (le_div_iff₀ hM).mp (ht.2.trans hrr5)
      calc
        _ ≤ t^3*M := mul_le_mul_of_nonneg_left hm.le (pow_nonneg ht.1 3)
        _ = (t*M)*t^2 := by ring
        _ ≤ _ := mul_le_mul_of_nonneg_right htm (sq_nonneg _)
    -- Combine the gamma second-order remainder, the mixed first-order
    -- remainder, the quadratic coefficient error, and the cubic term.
    simp only [ContinuousLinearMap.neg_apply,inner_neg_left] at hA
    rw [Real.norm_eq_abs] at hC'
    let R0 := empiricalMean sample (fun y ↦ TrGamma.logDensity y q) n ω-
      empiricalMean sample (fun y ↦ TrGamma.logDensity y p) n ω-
      ⟪empiricalMean sample (fun y ↦ TrGamma.score y p) n ω,q-p⟫_ℝ+
      ⟪op (TrGamma.information p) (q-p),q-p⟫_ℝ/2
    let R1 := empiricalMean sample (fun y ↦ transverseScore y q) n ω-
      empiricalMean sample (fun y ↦ transverseScore y p) n ω-
      ⟪(∫ y, mixedScore y p ∂TrGamma.law p),q-p⟫_ℝ
    let R2 := empiricalMean sample (fun y ↦ transverseQuadratic y q) n ω-
      ∫ y, transverseQuadratic y p ∂TrGamma.law p
    let R3 := empiricalMean sample (fun y ↦ logDensity y (seamParam q t)) n ω-
      empiricalMean sample (fun y ↦ TrGamma.logDensity y q) n ω-
      t*empiricalMean sample (fun y ↦ transverseScore y q) n ω-
      t^2*empiricalMean sample (fun y ↦ transverseQuadratic y q) n ω
    have h0 : |R0| ≤ e*‖q-p‖^2 := by simpa [R0,neg_div,sub_neg_eq_add] using hA
    have hR1 : |R1| ≤ e*‖q-p‖ := hB'
    have hR2 : |R2| ≤ e := hC'
    have hR3 : |R3| ≤ e*t^2 := hD'.trans hD''
    have heq : empiricalMean sample (fun y ↦ logDensity y (seamParam q t)) n ω-
          empiricalMean sample (fun y ↦ TrGamma.logDensity y p) n ω-
          ⟪empiricalMean sample (fun y ↦ TrGamma.score y p) n ω,q-p⟫_ℝ-
          t*empiricalMean sample (fun y ↦ transverseScore y p) n ω+
          ⟪op (TrGamma.information p) (q-p),q-p⟫_ℝ/2-
          t*⟪(∫ y, mixedScore y p ∂TrGamma.law p),q-p⟫_ℝ-
          t^2*(∫ y, transverseQuadratic y p ∂TrGamma.law p) =
        R0+t*R1+t^2*R2+R3 := by
      dsimp [R0,R1,R2,R3]; ring
    rw [heq]
    calc
      _ ≤ |R0+t*R1+t^2*R2|+|R3| := abs_add_le _ _
      _ ≤ |R0+t*R1|+|t^2*R2|+|R3| := by linarith [abs_add_le (R0+t*R1) (t^2*R2)]
      _ ≤ |R0|+|t*R1|+|t^2*R2|+|R3| := by linarith [abs_add_le R0 (t*R1)]
      _ ≤ ε*(‖q-p‖^2+t^2) := by
        rw [abs_mul,abs_mul,abs_of_nonneg ht.1,abs_of_nonneg (sq_nonneg t)]
        have hmul1 := mul_le_mul_of_nonneg_left hR1 ht.1
        have hmul2 := mul_le_mul_of_nonneg_left hR2 (sq_nonneg t)
        have hsq := mul_nonneg he.le (sq_nonneg (t-‖q-p‖))
        dsimp [e] at *
        nlinarith only [h0,hR3,hmul1,hmul2,hsq,mul_nonneg hε.le (sq_nonneg t),
          mul_nonneg hε.le (sq_nonneg ‖q-p‖)]


theorem seamParam_eta (w : Parameter) : seamParam (nuisance w) (w 3) = w := by
  ext i; fin_cases i <;> rfl

theorem nuisance_seamParam (p : Nuisance) (t : ℝ) : nuisance (seamParam p t) = p := by
  ext i; fin_cases i <;> rfl

theorem nuisance_sub (x y : Parameter) : nuisance (x-y) = nuisance x-nuisance y := by
  ext i; fin_cases i <;> rfl

theorem norm_sq_split (w : Parameter) : ‖w‖^2 = ‖nuisance w‖^2+(w 3)^2 := by
  rw [EuclideanSpace.norm_sq_eq,EuclideanSpace.norm_sq_eq,Fin.sum_univ_four,Fin.sum_univ_three]
  simp only [Real.norm_eq_abs,sq_abs]
  rfl

theorem norm_nuisance_le (w : Parameter) : ‖nuisance w‖ ≤ ‖w‖ := by
  apply (sq_le_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
  rw [norm_sq_split]
  linarith [sq_nonneg (w 3)]

theorem info_top {p : Nuisance} (i j : Fin 3) :
    information p (Fin.castSucc i) (Fin.castSucc j) = TrGamma.information p i j := by
  fin_cases i <;> fin_cases j <;> rfl

theorem info_mixed {p : Nuisance} (hp : p ∈ TrGamma.domain) (i : Fin 3) :
    information p (Fin.castSucc i) 3 = -(∫ y, mixedScore y p i ∂TrGamma.law p) := by
  let := TrGamma.law_isProbabilityMeasure hp
  have hI : information p (Fin.castSucc i) 3 =
      (∫ y, faceScore y p (Fin.castSucc i)*faceScore y p 3 ∂TrGamma.law p) := by
    rw [information,covariance_eq_sub (faceScore_memLp hp _) (faceScore_memLp hp _),
      faceScore_coord_mean hp,zero_mul,sub_zero]
    rfl
  rw [hI, mixed_information_identity hp]
  have he (y : ℝ) : faceScore y p (Fin.castSucc i)*faceScore y p 3 =
      transverseScore y p*TrGamma.score y p i := by
    fin_cases i <;> change _ = _ <;> first | rfl | exact mul_comm _ _
  simp_rw [he,neg_neg]

theorem info_symm (p : Nuisance) (i j : Fin 4) : information p i j = information p j i :=
  covariance_comm _ _

theorem info_transverse {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    information p 3 3 = -2*(∫ y, transverseQuadratic y p ∂TrGamma.law p) := by
  let := TrGamma.law_isProbabilityMeasure hp
  rw [information,covariance_eq_sub (faceScore_memLp hp _) (faceScore_memLp hp _),
    faceScore_coord_mean hp,zero_mul,sub_zero]
  change (∫ y, transverseScore y p*transverseScore y p ∂TrGamma.law p) = _
  simp_rw [← pow_two]
  rw [transverse_square_mean hp,transverse_quadratic_mean hp]
  ring

theorem quad_split {p : Nuisance} (hp : p ∈ TrGamma.domain) (w : Parameter) :
    ⟪op (information p) w,w⟫_ℝ =
      ⟪op (TrGamma.information p) (nuisance w),nuisance w⟫_ℝ-
      2*(w 3)*⟪(∫ y, mixedScore y p ∂TrGamma.law p),nuisance w⟫_ℝ-
      2*(w 3)^2*(∫ y, transverseQuadratic y p ∂TrGamma.law p) := by
  have hInt : Integrable (fun y ↦ mixedScore y p) (TrGamma.law p) := by
    obtain ⟨B,hB,D,hD,N,hg⟩ := seam_growth (isCompact_singleton (x := p))
      (by simpa using hp : {p} ⊆ TrGamma.domain) 0
    exact ((TrGamma.growthProfile_pow_integrable hp hB N).const_mul D).mono'
      (continuous_mixedScore p).aestronglyMeasurable (ae_of_all _ fun y ↦ (hg y p (mem_singleton p)).1)
  have hcoord (i : Fin 3) : (∫ y, mixedScore y p ∂TrGamma.law p) i =
      ∫ y, mixedScore y p i ∂TrGamma.law p := by
    let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
    exact (pr.integral_comp_comm hInt).symm
  rw [real_inner_comm w (op (information p) w),Matrix.inner_toEuclideanCLM,
    real_inner_comm (nuisance w) (op (TrGamma.information p) (nuisance w)),Matrix.inner_toEuclideanCLM]
  simp only [Matrix.mulVec,dotProduct,Fin.sum_univ_four,Fin.sum_univ_three,PiLp.inner_apply,
    Real.inner_apply,hcoord]
  have htop (i j : Fin 3) := info_top (p := p) i j
  have hmix (i : Fin 3) := info_mixed hp i
  have h00 : information p 0 0 = TrGamma.information p 0 0 := htop 0 0
  have h01 : information p 0 1 = TrGamma.information p 0 1 := htop 0 1
  have h02 : information p 0 2 = TrGamma.information p 0 2 := htop 0 2
  have h10 : information p 1 0 = TrGamma.information p 1 0 := htop 1 0
  have h11 : information p 1 1 = TrGamma.information p 1 1 := htop 1 1
  have h12 : information p 1 2 = TrGamma.information p 1 2 := htop 1 2
  have h20 : information p 2 0 = TrGamma.information p 2 0 := htop 2 0
  have h21 : information p 2 1 = TrGamma.information p 2 1 := htop 2 1
  have h22 : information p 2 2 = TrGamma.information p 2 2 := htop 2 2
  have h03 : information p 0 3 = -(∫ y, mixedScore y p 0 ∂TrGamma.law p) := hmix 0
  have h13 : information p 1 3 = -(∫ y, mixedScore y p 1 ∂TrGamma.law p) := hmix 1
  have h23 : information p 2 3 = -(∫ y, mixedScore y p 2 ∂TrGamma.law p) := hmix 2
  rw [h00,h01,h02,h10,h11,h12,h20,h21,h22,h03,h13,h23,info_symm p 3 0,
    info_symm p 3 1,info_symm p 3 2,h03,h13,h23,info_transverse hp]
  change _ = w 0*(TrGamma.information p 0 0*w 0+TrGamma.information p 0 1*w 1+
      TrGamma.information p 0 2*w 2)+
    w 1*(TrGamma.information p 1 0*w 0+TrGamma.information p 1 1*w 1+
      TrGamma.information p 1 2*w 2)+
    w 2*(TrGamma.information p 2 0*w 0+TrGamma.information p 2 1*w 1+
      TrGamma.information p 2 2*w 2)-
    2*w 3*((∫ y, mixedScore y p 0 ∂TrGamma.law p)*w 0+
      (∫ y, mixedScore y p 1 ∂TrGamma.law p)*w 1+
      (∫ y, mixedScore y p 2 ∂TrGamma.law p)*w 2)-
    2*(w 3)^2*(∫ y, transverseQuadratic y p ∂TrGamma.law p)
  ring

theorem empiricalScore_split {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Nuisance} (sample : IIDSample P (TrGamma.law p)) (n : ℕ) (ω : Ω) (w : Parameter) :
    ⟪empiricalMean sample (fun y ↦ faceScore y p) n ω,w⟫_ℝ =
      ⟪empiricalMean sample (fun y ↦ TrGamma.score y p) n ω,nuisance w⟫_ℝ+
        w 3*empiricalMean sample (fun y ↦ transverseScore y p) n ω := by
  have h (y : ℝ) : ⟪faceScore y p,w⟫_ℝ =
      ⟪TrGamma.score y p,nuisance w⟫_ℝ+w 3*transverseScore y p := by
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_four,Fin.sum_univ_three]
    change TrGamma.score y p 0*w 0+TrGamma.score y p 1*w 1+TrGamma.score y p 2*w 2+
      transverseScore y p*w 3 = TrGamma.score y p 0*w 0+TrGamma.score y p 1*w 1+
        TrGamma.score y p 2*w 2+w 3*transverseScore y p
    ring
  unfold empiricalMean
  simp only [real_inner_smul_left,sum_inner, h,Finset.sum_add_distrib,← Finset.mul_sum,smul_eq_mul]
  ring

theorem local_joint_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Nuisance} (hp : p ∈ TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧
        ∀ w ∈ domain, ‖w-seamParam p 0‖ ≤ r →
          |empiricalMean sample (fun y ↦ logDensity y w) n ω-
            empiricalMean sample (fun y ↦ logDensity y (seamParam p 0)) n ω-
            ⟪empiricalMean sample (fun y ↦ faceScore y p) n ω,w-seamParam p 0⟫_ℝ+
            ⟪op (information p) (w-seamParam p 0),w-seamParam p 0⟫_ℝ/2| ≤
              ε*‖w-seamParam p 0‖^2 := by
  obtain ⟨r,hr,G,hG,hE⟩ := joint_mean_event hp sample hε
  refine ⟨r,hr,G,hG,?_⟩
  intro n ω hw
  obtain ⟨hn,hE'⟩ := hE n ω hw
  refine ⟨hn,?_⟩
  intro w hwd hw
  let d := w-seamParam p 0
  have hd : nuisance d = nuisance w-p := by rw [nuisance_sub,nuisance_seamParam]
  have ht : d 3 = w 3 := by change w 3-0=w 3; ring
  have hq : dist (nuisance w) p ≤ r := by
    rw [dist_eq_norm,← hd]
    exact (norm_nuisance_le d).trans hw
  have htr : w 3 ≤ r := (le_abs_self (w 3)).trans
    (by rw [← ht]; simpa [Real.norm_eq_abs] using (PiLp.norm_apply_le d 3).trans hw)
  have h := hE' (nuisance w) hq (w 3) ⟨hwd.2,htr⟩
  rw [seamParam_eta] at h
  have htruth (y : ℝ) : logDensity y (seamParam p 0) = TrGamma.logDensity y p := by
    rw [logDensity_face y _ (by rfl),nuisance_seamParam]
  simp_rw [htruth]
  rw [empiricalScore_split sample n ω d,quad_split hp d,hd,ht,norm_sq_split d,hd,ht]
  convert h using 1 <;> ring


end
end Asymptotics.GammaFace
