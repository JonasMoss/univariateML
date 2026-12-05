module

public import Asymptotics.Families.RateupHyperFaceScore
import all Asymptotics.Families.RateupHyperFaceScore
public import Asymptotics.Basic.Empirical
public import Asymptotics.Basic.Gaussian
public import Asymptotics.Families.RateupJointFunctional
import Mathlib.Probability.Distributions.Binomial

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace
open scoped ENNReal unitInterval
namespace Asymptotics.RateupHyperLAN
open RateupHyperFaceScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def infoP (m : ℕ) (p : ℝ) := (m:ℝ)/(p*(1-p))
noncomputable def infoT (m : ℕ) := (m:ℝ)*((m:ℝ)-1)/2

noncomputable def partialScore {m : ℕ} {p : I} (sample : IIDSample P (binomial m p))
    (n : ℕ) (w : Ω) : ℝ×ℝ :=
  ((sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, scoreP m p (sample.obs i w),
   (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, scoreT m p (sample.obs i w))

noncomputable def localContrast {m : ℕ} {p : I} (sample : IIDSample P (binomial m p))
    (n : ℕ) (w : Ω) (h : ℝ×ℝ) :=
  ∑ i ∈ Finset.range n, (logCell m (sample.obs i w) (p+h.1/sqrt (n:ℝ),h.2/sqrt (n:ℝ))-
      logCell m (sample.obs i w) (p,0))

noncomputable def localQuad {m : ℕ} {p : I} (sample : IIDSample P (binomial m p))
    (n : ℕ) (w : Ω) (h : ℝ×ℝ) :=
  (partialScore sample n w).1*h.1+(partialScore sample n w).2*h.2-
    (infoP m p*h.1^2+infoT m*h.2^2)/2

theorem obs_support {m : ℕ} {p : I} (sample : IIDSample P (binomial m p)) :
    ∀ᵐ w ∂P, ∀ i, sample.obs i w≤m := by
  rw [ae_all_iff]
  intro i
  exact ae_le_of_hasLaw_binomial (sample.law i)

theorem empirical_quad {m : ℕ} {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) :
    ∀ᵐ w ∂P,
      Tendsto (fun n ↦ empiricalMean sample (quadPP m p) n w) atTop (𝓝 (infoP m p)) ∧
      Tendsto (fun n ↦ empiricalMean sample (quadPT m p) n w) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ empiricalMean sample (quadTT m p) n w) atTop (𝓝 (infoT m)) := by
  obtain ⟨h1,h2,h3⟩ := quad_moments m p hp hp1
  filter_upwards [sample.empiricalMean_tendsto_ae (f:=quadPP m p) (Measurable.of_discrete) (integrable_binomial _),
    sample.empiricalMean_tendsto_ae (f:=quadPT m p) (Measurable.of_discrete) (integrable_binomial _),
    sample.empiricalMean_tendsto_ae (f:=quadTT m p) (Measurable.of_discrete) (integrable_binomial _)] with w e1 e2 e3
  rw [h1] at e1
  rw [h2] at e2
  rw [h3] at e3
  exact ⟨e1,e2,e3⟩

/-- Finite-sample cubic remainder, in a whole local chart window. -/
theorem sample_remainder {m : ℕ} {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) :
    ∃ A>0, ∀ (n : ℕ), 0<n → ∀ w, (∀ i, sample.obs i w≤m) → ∀ h : ℝ×ℝ,
      A*‖h‖/sqrt (n:ℝ)≤1/2 →
      |localContrast sample n w h-
       ((partialScore sample n w).1*h.1+(partialScore sample n w).2*h.2-
        (empiricalMean sample (quadPP m p) n w*h.1^2+
         2*empiricalMean sample (quadPT m p) n w*h.1*h.2+
         empiricalMean sample (quadTT m p) n w*h.2^2)/2)|
       ≤6*(m:ℝ)*(A*‖h‖)^3/sqrt (n:ℝ) := by
  obtain ⟨A,hA,hrem⟩ := cell_remainder (m:=m) hp hp1
  refine ⟨A,hA,?_⟩
  intro n hn w hw h hh
  let s := sqrt (n:ℝ)
  have hs : 0<s := sqrt_pos_of_pos (by exact_mod_cast hn)
  have hs2 : s^2=(n:ℝ) := sq_sqrt (by positivity)
  let k : ℝ×ℝ := (h.1/s,h.2/s)
  have hk : ‖k‖=‖h‖/s := by
    have he : k=s⁻¹ • h := by ext <;> simp [k,div_eq_inv_mul,smul_eq_mul]
    rw [he]
    rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),div_eq_inv_mul]
  have hh' : A*‖k‖≤1/2 := by rw [hk,← mul_div_assoc]; exact hh
  have H (i : ℕ) : |logCell m (sample.obs i w) (p+k.1,k.2)-logCell m (sample.obs i w) (p,0)-
      (scoreP m p (sample.obs i w)*k.1+scoreT m p (sample.obs i w)*k.2)+cellQuad m p (sample.obs i w) k/2|
      ≤6*(m:ℝ)*(A*‖k‖)^3 := hrem _ (hw i) k hh'
  have hb := (Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦
    logCell m (sample.obs i w) (p+k.1,k.2)-logCell m (sample.obs i w) (p,0)-
      (scoreP m p (sample.obs i w)*k.1+scoreT m p (sample.obs i w)*k.2)+cellQuad m p (sample.obs i w) k/2)).trans
      (Finset.sum_le_sum fun i _ ↦ H i)
  have hR : (∑ _i ∈ Finset.range n,6*(m:ℝ)*(A*‖k‖)^3)=6*(m:ℝ)*(A*‖h‖)^3/s := by
    rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul,hk]
    field_simp [hs.ne']
    rw [← hs2]
    try rw [sqrt_sq hs.le]
    ring
  rw [hR] at hb
  convert hb using 1
  · unfold localContrast partialScore empiricalMean cellQuad
    dsimp only [k]
    change _ = _
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_div,← Finset.sum_mul,
      ← Finset.mul_sum,smul_eq_mul]
    change |(_ : ℝ)|=|(_ : ℝ)|
    congr 1
    generalize (∑ i ∈ Finset.range n, logCell m (sample.obs i w) (↑p+h.1/s,h.2/s))=L
    generalize (∑ i ∈ Finset.range n, logCell m (sample.obs i w) (↑p,0))=L₀
    rw [← hs2]
    try rw [sqrt_sq hs.le]
    field_simp [hs.ne']
    ring

/-- Actual smooth finite-cell contrast has a uniform quadratic
expansion on every compact root-n window, almost surely. -/
theorem uniform_LAN {m : ℕ} {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) :
    ∀ᵐ w ∂P, ∀ R>0, ∀ ε>0, ∀ᶠ n in atTop, ∀ h : ℝ×ℝ, ‖h‖≤R →
      |localContrast sample n w h-localQuad sample n w h|<ε := by
  obtain ⟨A,hA,hrem⟩ := sample_remainder hp hp1 sample
  filter_upwards [obs_support sample,empirical_quad hp hp1 sample] with w hw hq
  intro R hR ε hε
  let U (n : ℕ) := empiricalMean sample (quadPP m p) n w-infoP m p
  let V (n : ℕ) := empiricalMean sample (quadPT m p) n w
  let W (n : ℕ) := empiricalMean sample (quadTT m p) n w-infoT m
  have hU : Tendsto U atTop (𝓝 0) := by simpa [U] using hq.1.sub (tendsto_const_nhds (x:=infoP m p))
  have hV : Tendsto V atTop (𝓝 0) := hq.2.1
  have hW : Tendsto W atTop (𝓝 0) := by simpa [W] using hq.2.2.sub (tendsto_const_nhds (x:=infoT m))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hi : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hs
  have hr : Tendsto (fun n : ℕ ↦ A*R/sqrt (n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using hi.const_mul (A*R)
  have hb : Tendsto (fun n : ℕ ↦ 6*(m:ℝ)*(A*R)^3/sqrt (n:ℝ)+
      (|U n|+2*|V n|+|W n|)*R^2/2) atTop (𝓝 0) := by
    have H := ((hU.abs.add (hV.abs.const_mul 2)).add hW.abs).mul_const (R^2)
    have H' := (hi.const_mul (6*(m:ℝ)*(A*R)^3)).add (H.div_const 2)
    simpa [div_eq_mul_inv] using H'
  filter_upwards [eventually_gt_atTop (0:ℕ),hr.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2)),
    hb.eventually (Iio_mem_nhds hε)] with n hn hsmall hbound h hh
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have hsmall' : A*‖h‖/sqrt (n:ℝ)≤1/2 :=
    ((div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hA.le) hs'.le)).trans hsmall.le
  have H := hrem n hn w hw h hsmall'
  have h₁ : |h.1|≤R := (show |h.1|≤‖h‖ by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _).trans hh
  have h₂ : |h.2|≤R := (show |h.2|≤‖h‖ by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _).trans hh
  have hs₁ : h.1^2≤R^2 := by rw [← sq_abs h.1]; exact pow_le_pow_left₀ (abs_nonneg _) h₁ 2
  have hs₂ : h.2^2≤R^2 := by rw [← sq_abs h.2]; exact pow_le_pow_left₀ (abs_nonneg _) h₂ 2
  have hp₁ : |U n*h.1^2|≤|U n| *R^2 := by rw [abs_mul,abs_of_nonneg (sq_nonneg h.1)]; gcongr
  have hp₂ : |2*V n*h.1*h.2|≤2*|V n| *R^2 := by
    rw [abs_mul,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2),pow_two]
    calc
      _ ≤ 2*|V n| *R*R := by gcongr
      _ = _ := by ring
  have hp₃ : |W n*h.2^2|≤|W n| *R^2 := by rw [abs_mul,abs_of_nonneg (sq_nonneg h.2)]; gcongr
  have hdiff : |(U n*h.1^2+2*V n*h.1*h.2+W n*h.2^2)/2|≤
      (|U n|+2*|V n|+|W n|)*R^2/2 := by
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]
    apply div_le_div_of_nonneg_right _ (by norm_num)
    calc
      _ ≤ |U n*h.1^2+2*V n*h.1*h.2|+|W n*h.2^2| := abs_add_le _ _
      _ ≤ |U n*h.1^2|+|2*V n*h.1*h.2|+|W n*h.2^2| := add_le_add_left (abs_add_le _ _) _
      _ ≤ _ := by linarith only [hp₁,hp₂,hp₃]
  have he : localContrast sample n w h-localQuad sample n w h =
      (localContrast sample n w h-
       ((partialScore sample n w).1*h.1+(partialScore sample n w).2*h.2-
        (empiricalMean sample (quadPP m p) n w*h.1^2+
         2*empiricalMean sample (quadPT m p) n w*h.1*h.2+
         empiricalMean sample (quadTT m p) n w*h.2^2)/2))-
      (U n*h.1^2+2*V n*h.1*h.2+W n*h.2^2)/2 := by
    unfold localQuad U V W
    ring
  rw [he]
  refine (abs_sub _ _).trans_lt ?_
  apply lt_of_le_of_lt _ hbound
  apply add_le_add _ hdiff
  apply H.trans
  gcongr

local notation "E" => EuclideanSpace ℝ (Fin 2)
noncomputable def vecScore (m : ℕ) (p : ℝ) (x : ℕ) : E :=
  WithLp.toLp 2 ![scoreP m p x,scoreT m p x]
noncomputable def info (m : ℕ) (p : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![infoP m p,infoT m]

theorem infoP_pos {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : 0<p) (hp1 : p<1) :
    0 < infoP m p := by unfold infoP; positivity
theorem infoT_pos {m : ℕ} (hm : 2≤m) : 0 < infoT m := by
  unfold infoT
  have h : (2:ℝ)≤m := by exact_mod_cast hm
  exact div_pos (mul_pos (by linarith) (by linarith)) (by norm_num)

theorem projection_eq (m : ℕ) (p : ℝ) (x : ℕ) (t : E) :
    ⟪vecScore m p x,t⟫=scoreP m p x*t 0+scoreT m p x*t 1 := by
  simp [vecScore,PiLp.inner_apply,Fin.sum_univ_two,mul_comm]

theorem score_moments {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1) :
    ScoreMoments (binomial m p) (vecScore m p) (info m p) := by
  obtain ⟨hP,hT,hPP,hPT,hTT⟩ := information_entries m p hp hp1
  have hint (f : ℕ→ℝ) : Integrable f (binomial m p) := integrable_binomial f
  have hcenter (t : E) : (∫ x,⟪vecScore m p x,t⟫ ∂binomial m p)=0 := by
    simp_rw [projection_eq]
    rw [integral_add (hint _) (hint _),integral_mul_const,integral_mul_const,hP,hT]
    ring
  refine ⟨?_,Measurable.of_discrete,?_,hcenter,?_⟩
  · rw [info,Matrix.posDef_diagonal_iff]
    intro i
    fin_cases i
    · exact infoP_pos hm hp hp1
    · exact infoT_pos hm
  · intro t
    exact (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr (hint _)
  · intro t
    rw [variance_of_integral_eq_zero Measurable.of_discrete.aemeasurable (hcenter t)]
    simp_rw [projection_eq,show ∀ x : ℕ, (scoreP m p x*t 0+scoreT m p x*t 1)^2=
      scoreP m p x^2*(t 0)^2+2*t 0*t 1*(scoreP m p x*scoreT m p x)+scoreT m p x^2*(t 1)^2 by intro x; ring]
    rw [integral_add (hint _) (hint _),integral_add (hint _) (hint _),
      integral_mul_const,integral_const_mul,integral_mul_const,hPP,hPT,hTT]
    rw [real_inner_comm t ((Matrix.toEuclideanCLM (𝕜:=ℝ) (info m p)) t),Matrix.inner_toEuclideanCLM]
    simp [info,infoP,infoT,Matrix.mulVec_diagonal,dotProduct,Fin.sum_univ_two]
    ring

/-- The two information-normalized score coordinates have independent
Gaussian limits. -/
theorem score_CLT {m : ℕ} (hm : 2≤m) {p : I} (hp : 0<(p:ℝ)) (hp1 : (p:ℝ)<1)
    (sample : IIDSample P (binomial m p)) :
    TendstoInDistribution
      (fun n w ↦ ((partialScore sample n w).1/infoP m p,(partialScore sample n w).2/infoT m))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal)) := by
  have hA := infoP_pos hm hp hp1
  have hB := infoT_pos hm
  have H := (score_moments hm hp hp1).inverse_information_clt sample
  have H' := H.continuous_comp (g:=fun v : E ↦ (v 0,v 1))
    ((PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1))
  have hinv : (info m p)⁻¹=Matrix.diagonal ![1/infoP m p,1/infoT m] := by
    apply Matrix.inv_eq_right_inv
    rw [info,Matrix.diagonal_mul_diagonal]
    ext i j
    fin_cases i <;> fin_cases j <;> simp [hA.ne',hB.ne']
  have he (n : ℕ) (w : Ω) : (fun v : E ↦ (v 0,v 1))
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (info m p)⁻¹ (normalizedScore sample (vecScore m p) n w)) =
      ((partialScore sample n w).1/infoP m p,(partialScore sample n w).2/infoT m) := by
    rw [hinv]
    unfold normalizedScore partialScore
    ext <;> simp [Matrix.mulVec_diagonal,vecScore,PiLp.smul_apply,Finset.sum_apply,← Finset.mul_sum] <;> ring
  have H'' := H'.congr (fun n ↦ ae_of_all _ fun w ↦ he n w) (ae_of_all _ fun _ ↦ rfl)
  rw [hinv] at H''
  have hmap := RateupJointFunctional.diagonal_pair (1/infoP m p) (1/infoT m) (by positivity) (by positivity)
  refine ⟨H''.forall_aemeasurable, aemeasurable_id,?_⟩
  have Hlim : (⟨(multivariateGaussian (0:E) (Matrix.diagonal ![1/infoP m p,1/infoT m])).map
      (fun v : E ↦ (v 0,v 1)),inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨(gaussianReal 0 (1/infoP m p).toNNReal).prod (gaussianReal 0 (1/infoT m).toNNReal),inferInstance⟩ :=
    Subtype.ext hmap
  simp only [Measure.map_id]
  simpa only [Function.comp_id,Hlim] using H''.tendsto

end Asymptotics.RateupHyperLAN
end
