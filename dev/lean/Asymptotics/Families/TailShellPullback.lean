module
public import Asymptotics.Families.PeelingLocal
public import Asymptotics.Families.EmpiricalLinear
public import Asymptotics.Families.C1Held
import all Asymptotics.Families.TailShell
import all Asymptotics.Families.PeelingLocal
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Chaining
variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem centeredSum_inner (sample : IIDSample P ν) (score : X → E)
    (hmean : ∀ v, (∫ x,⟪score x,v⟫ ∂ν)=0) (v : E) (n : ℕ) (w : Ω) :
    centeredSum sample (fun x ↦ ⟪score x,v⟫) n w=⟪normalizedScore sample score n w,v⟫ := by
  unfold centeredSum empiricalProcess normalizedScore
  rw [hmean v]
  simp only [sub_zero,real_inner_smul_left,smul_eq_mul,sum_inner]

theorem normalizedScore_bounded (sample : IIDSample P ν) {score : X → E}
    {I : Matrix (Fin d) (Fin d) ℝ} (hs : ScoreMoments ν score I) :
    BoundedInProbability P (normalizedScore sample score) := by
  have h := boundedInProbability_of_limit (hs.inverse_information_clt sample)
  intro η hη
  obtain ⟨R,hR,hR'⟩ := h η hη
  refine ⟨‖op I‖*R,by positivity,?_⟩
  filter_upwards [hR'] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  have hmid (x : E) : op I (op I⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hs.posDef.isUnit),map_one]
    rfl
  change ‖op I‖*R<‖normalizedScore sample score n w‖ at hw
  change R<‖op I⁻¹ (normalizedScore sample score n w)‖
  have hb := (op I).le_opNorm (op I⁻¹ (normalizedScore sample score n w))
  rw [hmid] at hb
  by_contra! hbad
  linarith [mul_le_mul_of_nonneg_left hbad (norm_nonneg (op I))]

theorem shellResidual_pullback {p : E} {t : F} {f : F → E} {A : F →L[ℝ] E}
    (ht : f t=p) (ℓ : X → E → ℝ) (score : X → E) (h : F) (x : X) :
    shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t h x =
      shellResidual ℓ score p (f (t+h)-p) x+⟪score x,f (t+h)-p-A h⟫ := by
  unfold shellResidual
  change ℓ x (f (t+h))-ℓ x (f t)-⟪A.adjoint (score x),h⟫=_
  rw [ContinuousLinearMap.adjoint_inner_left,ht,add_sub_cancel]
  simp only [inner_sub_right]
  ring

theorem quadratic_difference_bound (J : E →L[ℝ] E) (a b : E) :
    |⟪J a,a⟫-⟪J b,b⟫|≤‖J‖*‖a-b‖*(‖a‖+‖b‖) := by
  have he : ⟪J a,a⟫-⟪J b,b⟫=⟪J (a-b),a⟫+⟪J b,a-b⟫ := by
    rw [map_sub,inner_sub_left,inner_sub_right]
    ring
  rw [he]
  calc
    _ ≤ |⟪J (a-b),a⟫|+|⟪J b,a-b⟫| := abs_add_le _ _
    _ ≤ ‖J‖*‖a-b‖*‖a‖+‖J‖*‖b‖*‖a-b‖ := add_le_add
      ((abs_real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _)))
      ((abs_real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _)))
    _ = _ := by ring

/-- A differentiable, full-rank chart can parameterize an arbitrary held
slice of a local likelihood. Only differentiability at the truth is needed,
because likelihood remainders are already uniform relative to the shell. -/
theorem pullback_peeling {p : InteriorPoint E} {ℓ : X → E → ℝ} {score : X → E}
    {J : E ≃L[ℝ] E} {I : Matrix (Fin d) (Fin d) ℝ}
    (H : ShellTailLocalLikelihood ν p ℓ score J) (hs : ScoreMoments ν score I)
    (hJ : (J : E →L[ℝ] E)=op I)
    (sample : IIDSample P ν) (hTail : ShellTailBound sample H)
    (hInt : ∀ h : E, ‖h‖≤H.radius → Integrable (shellResidual ℓ score p.truth h) ν)
    (t : InteriorPoint F) (f : F → E) (A : F →L[ℝ] E) (hA : Function.Injective A)
    (ht : f t.truth=p.truth) (hf : HasFDerivAt f A t.truth) :
    ∃ H' : PeelingLocalLikelihood ν t (fun x u ↦ ℓ x (f u)) (fun x ↦ A.adjoint (score x))
      (Held.matrixEquiv (Held.information_posDef hA hs.posDef)), PeelingBound sample H' := by
  let K := ‖A‖+1
  have hK : 0<K := by dsimp [K];positivity
  have hK1 : 1≤K := by dsimp [K];linarith [norm_nonneg A]
  let Δ (h : F) := f (t.truth+h)-p.truth
  let R (h : F) := Δ h-A h
  have hsmall (e : ℝ) (he : 0<e) : ∃ δ>0, ∀ h : F, ‖h‖<δ → ‖R h‖≤e*‖h‖ := by
    obtain ⟨δ,hδ,h⟩ := Metric.mem_nhds_iff.mp ((hasFDerivAt_iff_isLittleO_nhds_zero.mp hf).bound he)
    refine ⟨δ,hδ,fun z hz ↦ ?_⟩
    have hh := h (show z∈Metric.ball 0 δ from by rw [Metric.mem_ball,dist_zero_right];exact hz)
    change ‖f (t.truth+z)-f t.truth-A z‖≤e*‖z‖ at hh
    rw [ht] at hh
    exact hh
  obtain ⟨r,hr,hR⟩ := hsmall 1 one_pos
  obtain ⟨s,hs0,hsball⟩ := Metric.isOpen_iff.mp t.isOpen_domain t.truth t.truth_mem
  let ρ := min (r/2) (min (s/2) (H.radius/K))
  have hρ : 0<ρ := lt_min (half_pos hr) (lt_min (half_pos hs0) (div_pos H.radius_pos hK))
  have hball : Metric.closedBall t.truth ρ⊆t.domain := by
    intro q hq
    apply hsball
    exact (Metric.mem_closedBall.mp hq).trans_lt (((min_le_right _ _).trans (min_le_left _ _)).trans_lt (by linarith))
  have hΔ (h : F) (hh : ‖h‖≤ρ) : ‖Δ h‖≤K*‖h‖ := by
    have hr' := hR h (hh.trans_lt ((min_le_left _ _).trans_lt (by linarith)))
    have he : Δ h=R h+A h := by dsimp [R];abel
    rw [he]
    calc
      _ ≤ ‖R h‖+‖A h‖ := norm_add_le _ _
      _ ≤ 1*‖h‖+‖A‖*‖h‖ := add_le_add hr' (A.le_opNorm _)
      _ = _ := by dsimp [K];ring
  have hΔH (h : F) (hh : ‖h‖≤ρ) : ‖Δ h‖≤H.radius :=
    (hΔ h hh).trans (by
      have h := hh.trans ((min_le_right _ _).trans (min_le_right _ _))
      have he := (le_div_iff₀ hK).mp h
      simpa [mul_comm] using he)
  let I' := Held.information A I
  let hs' := Held.scoreMoments_restrict hs A hA
  let J' := Held.matrixEquiv hs'.posDef
  have hi (h j : F) : ⟪J' h,j⟫=⟪J (A h),A j⟫ := by
    change ⟪(J' : F →L[ℝ] F) h,j⟫=⟪(J : E →L[ℝ] E) (A h),A j⟫
    rw [Held.matrixEquiv_operator,Held.information_operator,ContinuousLinearMap.comp_apply,
      ContinuousLinearMap.adjoint_inner_left,hJ]
    rfl
  have hmean : ∀ ε>0, ∃ δ>0, ∀ h : F, ‖h‖≤ρ → ‖h‖<δ →
      |(∫ x,shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t.truth h x ∂ν)+⟪J' h,h⟫/2|≤ε*‖h‖^2 := by
    intro ε hε
    obtain ⟨δ₁,hδ₁,hM⟩ := H.mean_expansion (ε/(2*K^2)) (by positivity)
    let C := ‖(J : E →L[ℝ] E)‖*(K+‖A‖)+1
    have hC : 0<C := by dsimp [C];positivity
    obtain ⟨δ₂,hδ₂,hR⟩ := hsmall (ε/C) (by positivity)
    refine ⟨min (δ₁/K) δ₂,lt_min (div_pos hδ₁ hK) hδ₂,fun h hh hd ↦ ?_⟩
    have hD : ‖Δ h‖<δ₁ := (hΔ h hh).trans_lt (by
      have h := (lt_div_iff₀ hK).mp (hd.trans_le (min_le_left _ _))
      simpa [mul_comm] using h)
    have hI := H.centered (R h)
    have he : (∫ x,shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t.truth h x ∂ν)=
        ∫ x,shellResidual ℓ score p.truth (Δ h) x ∂ν := by
      simp_rw [shellResidual_pullback ht]
      change (∫ x,shellResidual ℓ score p.truth (Δ h) x+⟪score x,R h⟫ ∂ν)=_
      rw [integral_add (hInt _ (hΔH h hh)) ((hs.square_integrable _).integrable (by norm_num)),hI,add_zero]
    rw [he,hi]
    let M := ∫ x,shellResidual ℓ score p.truth (Δ h) x ∂ν
    have hQ := quadratic_difference_bound (J : E →L[ℝ] E) (Δ h) (A h)
    have hab : |⟪J (Δ h),Δ h⟫-⟪J (A h),A h⟫|≤ε*‖h‖^2 := by
      apply hQ.trans
      have hr := hR h (hd.trans_le (min_le_right _ _))
      have hb := add_le_add (hΔ h hh) (A.le_opNorm h)
      calc
        _ ≤ ‖(J : E →L[ℝ] E)‖*(ε/C*‖h‖)*(K*‖h‖+‖A‖*‖h‖) :=
          mul_le_mul (mul_le_mul_of_nonneg_left hr (norm_nonneg _)) hb (by positivity) (by positivity)
        _ = (ε/C)*(C-1)*‖h‖^2 := by dsimp [C];ring
        _ ≤ ε*‖h‖^2 := by
          have h := mul_le_mul_of_nonneg_left (show C-1≤C by linarith) (show 0≤ε/C by positivity)
          have he : ε/C*C=ε := by field_simp
          rw [he] at h
          exact mul_le_mul_of_nonneg_right h (sq_nonneg _)
    have hm := H.mean_expansion (ε/(2*K^2)) (by positivity)
    have h0 := hM (Δ h) (hΔH h hh) hD
    have h1 : |M+⟪J (Δ h),Δ h⟫/2|≤ε/2*‖h‖^2 := by
      apply h0.trans
      have hn := pow_le_pow_left₀ (norm_nonneg _) (hΔ h hh) 2
      have hprod := mul_le_mul_of_nonneg_left hn (show 0≤ε/(2*K^2) by positivity)
      calc
        _ ≤ ε/(2*K^2)*(K*‖h‖)^2 := hprod
        _ = _ := by field_simp [hK.ne']
    change |M+⟪J (A h),A h⟫/2|≤_
    have he' : M+⟪J (A h),A h⟫/2 =
        (M+⟪J (Δ h),Δ h⟫/2)+(⟪J (A h),A h⟫-⟪J (Δ h),Δ h⟫)/2 := by ring
    rw [he']
    apply (abs_add_le _ _).trans
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),abs_sub_comm]
    linarith
  have hLp : MemLp (fun x ↦ A.adjoint (score x)) 2 ν := by
    apply (H.score_lp.norm.const_mul ‖A.adjoint‖).mono' hs'.measurable_score.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by
      exact A.adjoint.le_opNorm _
  let H' : PeelingLocalLikelihood ν t (fun x u ↦ ℓ x (f u)) (fun x ↦ A.adjoint (score x)) J' :=
    ⟨ρ,hρ,hball,hs'.measurable_score,hLp,hs'.centered,hmean,
      fun x y ↦ by rw [hi,hi];exact H.symmetric _ _,
      fun x hx ↦ by rw [hi]; exact H.positive _ (fun he ↦ hx (hA (he.trans (map_zero A).symm)))⟩
  refine ⟨H',?_⟩
  intro ε hε η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨S,hS,hStail⟩ := normalizedScore_bounded sample hs (η/2) hη2
  obtain ⟨δ₁,hδ₁,hδ₁H,hB⟩ := H.peeling sample hTail (ε/(2*K^2)) (by positivity) (η/2) hη2
  obtain ⟨δ₂,hδ₂,hR⟩ := hsmall (ε/(2*(S+1))) (by positivity)
  let δ := min ρ (min (δ₁/K) (δ₂/2))
  have hδ : 0<δ := lt_min hρ (lt_min (div_pos hδ₁ hK) (half_pos hδ₂))
  refine ⟨δ,hδ,min_le_left _ _,?_⟩
  filter_upwards [hStail,eventually_gt_atTop (0:ℕ)] with n hn hn0
  let Bad₁ := {w | ¬∀ h : E, ‖h‖≤δ₁ → sqrt (n:ℝ)*|empiricalProcess sample (shellResidual ℓ score p.truth) n h w|≤
    ε/(2*K^2)*(1+‖sqrt (n:ℝ) • h‖^2)}
  let Bad₂ := {w | S<‖normalizedScore sample score n w‖}
  have hsub : {w | ¬∀ h : F, ‖h‖≤δ → sqrt (n:ℝ)*|empiricalProcess sample
      (shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t.truth) n h w|≤
      ε*(1+‖sqrt (n:ℝ) • h‖^2)}⊆Bad₁∪Bad₂ := by
    intro w hw
    by_contra hb
    apply hw
    intro h hh
    have hb₁ : ∀ g : E, ‖g‖≤δ₁ → sqrt (n:ℝ)*|empiricalProcess sample (shellResidual ℓ score p.truth) n g w|≤
      ε/(2*K^2)*(1+‖sqrt (n:ℝ) • g‖^2) := not_not.mp (fun he ↦ hb (Or.inl he))
    have hb₂ : ‖normalizedScore sample score n w‖≤S := le_of_not_gt (fun he ↦ hb (Or.inr he))
    have hhρ := hh.trans (min_le_left _ _)
    have hD : ‖Δ h‖≤δ₁ := (hΔ h hhρ).trans (by
      have he := (le_div_iff₀ hK).mp (hh.trans ((min_le_right _ _).trans (min_le_left _ _)))
      simpa [mul_comm] using he)
    have hr : ‖R h‖≤ε/(2*(S+1))*‖h‖ := hR h (hh.trans_lt (((min_le_right _ _).trans (min_le_right _ _)).trans_lt (by linarith)))
    have he : empiricalProcess sample (shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t.truth) n h w =
        empiricalProcess sample (shellResidual ℓ score p.truth) n (Δ h) w+
          ⟪normalizedScore sample score n w,R h⟫ := by
      rw [← centeredSum_empirical,← centeredSum_empirical]
      change centeredSum sample (fun x ↦ shellResidual (fun x q ↦ ℓ x (f q)) (fun x ↦ A.adjoint (score x)) t.truth h x) n w=_
      simp_rw [shellResidual_pullback ht]
      change centeredSum sample (fun x ↦ shellResidual ℓ score p.truth (Δ h) x+⟪score x,R h⟫) n w=_
      rw [centeredSum_add sample (hInt _ (hΔH h hhρ)) ((hs.square_integrable _).integrable (by norm_num)),
        centeredSum_inner sample score H.centered]
    rw [he]
    let v := ‖sqrt (n:ℝ) • h‖
    have hv : 0≤v := norm_nonneg _
    have hscaled : ‖sqrt (n:ℝ) • Δ h‖≤K*v := by
      rw [norm_smul,show v=sqrt (n:ℝ)*‖h‖ by simp [v,norm_smul,abs_of_nonneg (sqrt_nonneg _)]]
      rw [Real.norm_of_nonneg (sqrt_nonneg _),mul_left_comm]
      exact mul_le_mul_of_nonneg_left (hΔ h hhρ) (sqrt_nonneg _)
    have h1 := hb₁ (Δ h) hD
    have h1' : sqrt (n:ℝ)*|empiricalProcess sample (shellResidual ℓ score p.truth) n (Δ h) w|≤ε/2*(1+v^2) := by
      apply h1.trans
      have hn := pow_le_pow_left₀ (norm_nonneg _) hscaled 2
      have hKsq : 1≤K^2 := by nlinarith [sq_nonneg (K-1)]
      have h := mul_le_mul_of_nonneg_left (show 1+‖sqrt (n:ℝ) • Δ h‖^2≤K^2*(1+v^2) by nlinarith [hn]) (show 0≤ε/(2*K^2) by positivity)
      calc
        _ ≤ ε/(2*K^2)*(K^2*(1+v^2)) := h
        _ = _ := by field_simp [hK.ne']
    have h2' : sqrt (n:ℝ)*|⟪normalizedScore sample score n w,R h⟫|≤ε/2*(1+v^2) := by
      have hb := (abs_real_inner_le_norm (normalizedScore sample score n w) (R h)).trans
        (mul_le_mul hb₂ hr (norm_nonneg _) hS)
      have hmul := mul_le_mul_of_nonneg_left hb (sqrt_nonneg (n:ℝ))
      have he : sqrt (n:ℝ)*(S*(ε/(2*(S+1))*‖h‖))=(S/(S+1))*(ε/2)*v := by
        dsimp [v]
        rw [norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)]
        field_simp [show S+1≠0 by positivity]
      rw [he] at hmul
      apply hmul.trans
      have hS1 : S/(S+1)≤1 := (div_le_one (by positivity)).mpr (by linarith)
      have hV : v≤1+v^2 := by nlinarith [sq_nonneg (v-1/2)]
      have h : S/(S+1)*(ε/2)*v≤1*(ε/2)*v :=
        mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hS1 (by positivity)) hv
      linarith [mul_le_mul_of_nonneg_left hV (show 0≤ε/2 by positivity)]
    exact (mul_le_mul_of_nonneg_left (abs_add_le _ _) (sqrt_nonneg _)).trans (by rw [mul_add];linarith)
  refine ((measure_mono hsub).trans (measure_union_le _ _)).trans_lt ?_
  have h := ENNReal.add_lt_add (hB n hn0) hn
  exact h.trans_le (by simp [ENNReal.add_halves])
end Asymptotics.Chaining
end
