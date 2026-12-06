module

public import UnivariateML.Family.Base8bBBinom
import all UnivariateML.Family.Base8bBBinom
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Families.FiniteCommon
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
public import Asymptotics.Local.Gaussian
public import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix InnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.BetaBinomialHeld

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
def domain : Set Parameter := {p | 0<p 0 ∧ 0<p 1}
theorem domain_open : IsOpen domain := (isOpen_lt continuous_const (pr 0).continuous).inter
  (isOpen_lt continuous_const (pr 1).continuous)
def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter := ⟨domain,domain_open,p,hp⟩

noncomputable def rising (n : ℕ) (a : ℝ) : ℝ := ∏ j ∈ Finset.range n, (a+(j:ℝ))

theorem rising_pos (n : ℕ) {a : ℝ} (ha : 0<a) : 0<rising n a := Finset.prod_pos fun _ _ ↦ by positivity

noncomputable def mass (N : ℕ) (p : Parameter) (k : Fin (N+1)) : ℝ :=
  (N.choose k.val:ℝ)*(rising k.val (p 0)*rising (N-k.val) (p 1))/rising N (p 0+p 1)

theorem mass_pos {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    0 < mass N p k := by
  unfold mass
  have h : 0 < (N.choose k.val:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))
  exact div_pos (mul_pos h (mul_pos (rising_pos _ hp.1) (rising_pos _ hp.2)))
    (rising_pos _ (add_pos hp.1 hp.2))

theorem normalized {N : ℕ} {p : Parameter} (hp : p ∈ domain) :
    ∑ k : Fin (N+1), mass N p k = 1 := by
  have h := UnivariateML.Base8bBBinom.cell_sum N hp.1 hp.2
  convert h using 1
  change (∑ k : Fin (N+1), UnivariateML.Base8bBBinom.cell N (k:ℕ) (p 0) (p 1)) = _
  exact Fin.sum_univ_eq_sum_range (fun k ↦ UnivariateML.Base8bBBinom.cell N k (p 0) (p 1)) (N+1)

noncomputable def law (N : ℕ) (p : Parameter) : Measure (Fin (N+1)) :=
  Measure.sum (fun k : Fin (N+1) ↦ ENNReal.ofReal (mass N p k) • Measure.dirac k)

theorem law_probability {N : ℕ} {p : Parameter} (hp : p ∈ domain) : IsProbabilityMeasure (law N p) := by
  have h := hasSum_fintype (mass N p)
  rw [normalized hp] at h
  exact h.isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)

theorem singleton {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    (law N p).real {k} = mass N p k := by
  rw [law,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos hp k).le]

noncomputable def logDensity (N : ℕ) (k : Fin (N+1)) (p : Parameter) : ℝ := Real.log (mass N p k)

theorem mass_analytic {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    AnalyticAt ℝ (fun q ↦ mass N q k) p := by
  have h (n : ℕ) (f : Parameter → ℝ) (hf : AnalyticAt ℝ f p) :
      AnalyticAt ℝ (fun q ↦ rising n (f q)) p := by
    induction n with
    | zero => simpa [rising] using analyticAt_const
    | succ n ih =>
      simp only [rising,Finset.prod_range_succ]
      exact ih.mul (hf.add analyticAt_const)
  have h0 : AnalyticAt ℝ (fun q : Parameter ↦ q 0) p := (pr 0).analyticAt p
  have h1 : AnalyticAt ℝ (fun q : Parameter ↦ q 1) p := (pr 1).analyticAt p
  unfold mass
  exact (analyticAt_const.mul ((h _ _ h0).mul (h _ _ h1))).div (h _ _ (h0.add h1))
    (rising_pos _ (add_pos hp.1 hp.2)).ne'

theorem logDensity_analytic {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    AnalyticAt ℝ (logDensity N k) p :=
  (analyticAt_log (mass_pos hp k)).comp (f := fun q : Parameter ↦ mass N q k) (x := p) (mass_analytic hp k)

noncomputable def score (N : ℕ) (k : Fin (N+1)) (p : Parameter) : Parameter :=
  gradient (logDensity N k) p
noncomputable def hessian (N : ℕ) (k : Fin (N+1)) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  fderiv ℝ (score N k) p

theorem logDensity_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    HasFDerivAt (logDensity N k) (innerSL ℝ (score N k p)) p := by
  have h := (logDensity_analytic hp k).differentiableAt.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ Parameter ((toDual ℝ Parameter).symm (fderiv ℝ (logDensity N k) p)) v = _
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem score_analytic {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    AnalyticAt ℝ (score N k) p :=
  ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.analyticAt _).comp (logDensity_analytic hp k).fderiv

theorem score_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    HasFDerivAt (score N k) (hessian N k p) p :=
  (score_analytic hp k).differentiableAt.hasFDerivAt

theorem hessian_continuousOn {N : ℕ} (k : Fin (N+1)) : ContinuousOn (hessian N k) domain :=
  fun _ hp ↦ (score_analytic hp k).fderiv.continuousAt.continuousWithinAt

theorem finite_integrable {N : ℕ} {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E] {ν : Measure (Fin (N+1))}
    [IsFiniteMeasure ν] (f : Fin (N+1) → E) : Integrable f ν := by
  apply (integrable_const (∑ k, ‖f k‖)).mono'
  · exact Measurable.of_discrete.aestronglyMeasurable
  · exact ae_of_all _ fun k ↦ Finset.single_le_sum (fun j _ ↦ norm_nonneg (f j)) (Finset.mem_univ k)

theorem localLikelihood_exists {N : ℕ} {p : Parameter} (hp : p ∈ domain) :
    Nonempty (LocalLikelihood (ν := law N p) (interior p hp) (logDensity N) (score N) (hessian N)) := by
  letI := law_probability (N := N) hp
  obtain ⟨R,hR,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (domain_open.mem_nhds hp)
  have hbound (k : Fin (N+1)) : ∃ C : ℝ, ∀ q ∈ Metric.closedBall p R, ‖hessian N k q‖ ≤ C := by
    obtain ⟨C,hC⟩ := (isCompact_closedBall p R).bddAbove_image ((hessian_continuousOn k).mono hsub).norm
    exact ⟨C,fun q hq ↦ hC ⟨q,hq,rfl⟩⟩
  choose C hC using hbound
  exact ⟨⟨R,hR,hsub,fun k q hq ↦ logDensity_deriv (hsub hq) k,
    fun k q hq ↦ score_deriv (hsub hq) k,fun k ↦ (hessian_continuousOn k).mono hsub,
    fun _ _ ↦ Measurable.of_discrete,C,finite_integrable C,fun k q hq ↦ hC k q hq⟩⟩


def zeroCell (N : ℕ) : Fin (N+1) := ⟨0,by omega⟩
def oneCell (N : ℕ) (hN : 2 ≤ N) : Fin (N+1) := ⟨1,by omega⟩
def twoCell (N : ℕ) (hN : 2 ≤ N) : Fin (N+1) := ⟨2,by omega⟩

noncomputable def adjusted (N : ℕ) (p : Parameter) (k : Fin (N+1)) : ℝ :=
  mass N p k / (N.choose k.val:ℝ)

theorem adjusted_eq {N : ℕ} {p : Parameter} (k : Fin (N+1)) :
    adjusted N p k = rising k.val (p 0)*rising (N-k.val) (p 1)/rising N (p 0+p 1) := by
  have hc : 0 < (N.choose k.val:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))
  unfold adjusted mass
  field_simp [hc.ne']

theorem adjusted_pos {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    0 < adjusted N p k := by
  rw [adjusted_eq]
  exact div_pos (mul_pos (rising_pos _ hp.1) (rising_pos _ hp.2)) (rising_pos _ (add_pos hp.1 hp.2))

theorem ratios {N : ℕ} (hN : 2 ≤ N) {p : Parameter} (hp : p ∈ domain) :
    adjusted N p (oneCell N hN)/adjusted N p (zeroCell N) = p 0/(p 1+(N:ℝ)-1) ∧
    adjusted N p (twoCell N hN)/adjusted N p (oneCell N hN) = (p 0+1)/(p 1+(N:ℝ)-2) := by
  have hp0 : 0 < p 0 := hp.1
  have hp1 : 0 < p 1 := hp.2
  have hN' : (2:ℝ) ≤ N := by exact_mod_cast hN
  have hD := (rising_pos N (add_pos hp0 hp1)).ne'
  have hR1 := (rising_pos (N-1) hp1).ne'
  have hR2 := (rising_pos (N-2) hp1).ne'
  have h1 : rising N (p 1) = rising (N-1) (p 1)*(p 1+(N:ℝ)-1) := by
    conv_lhs => rw [show N=N-1+1 by omega]
    rw [show rising (N-1+1) (p 1) = rising (N-1) (p 1)*(p 1+((N-1:ℕ):ℝ)) by
      simp [rising,Finset.prod_range_succ],Nat.cast_sub (by omega : 1≤N)]
    push_cast
    ring
  have h2 : rising (N-1) (p 1) = rising (N-2) (p 1)*(p 1+(N:ℝ)-2) := by
    conv_lhs => rw [show N-1=N-2+1 by omega]
    rw [show rising (N-2+1) (p 1) = rising (N-2) (p 1)*(p 1+((N-2:ℕ):ℝ)) by
      simp [rising,Finset.prod_range_succ],Nat.cast_sub hN]
    push_cast
    ring
  constructor
  · rw [adjusted_eq,adjusted_eq]
    change rising 1 (p 0)*rising (N-1) (p 1)/rising N (p 0+p 1) /
      (rising 0 (p 0)*rising (N-0) (p 1)/rising N (p 0+p 1)) = _
    simp only [Nat.sub_zero]
    rw [h1]
    have he0 : rising 0 (p 0)=1 := by simp [rising]
    have he1 : rising 1 (p 0)=p 0 := by simp [rising]
    rw [he0,he1]
    field_simp [hD,hR1,show p 1+(N:ℝ)-1 ≠ 0 by linarith]
  · rw [adjusted_eq,adjusted_eq]
    change rising 2 (p 0)*rising (N-2) (p 1)/rising N (p 0+p 1) /
      (rising 1 (p 0)*rising (N-1) (p 1)/rising N (p 0+p 1)) = _
    rw [h2]
    have he1 : rising 1 (p 0)=p 0 := by simp [rising]
    have he2 : rising 2 (p 0)=p 0*(p 0+1) := by norm_num [rising,Finset.prod_range_succ] <;> ring
    rw [he1,he2]
    field_simp [hD,hR2,hp0.ne',show p 1+(N:ℝ)-2 ≠ 0 by linarith]

noncomputable def recover (N : ℕ) (u v : ℝ) : Parameter :=
  WithLp.toLp 2 ![u*(v+1)/(v-u),(v+1)/(v-u)-N+1]

theorem recover_eq {N : ℕ} (hN : 2 ≤ N) {p : Parameter} (hp : p ∈ domain) :
    recover N (p 0/(p 1+(N:ℝ)-1)) ((p 0+1)/(p 1+(N:ℝ)-2)) = p := by
  have hp0 : 0 < p 0 := hp.1
  have hp1 : 0 < p 1 := hp.2
  have hN' : (2:ℝ) ≤ N := by exact_mod_cast hN
  let B := p 1+(N:ℝ)-1
  have hB : 0 < B := by dsimp [B]; linarith
  have hB1 : 0 < B-1 := by dsimp [B]; linarith
  have hd : (p 0+1)/(B-1)-p 0/B = (B+p 0)/(B*(B-1)) := by
    field_simp [hB.ne',hB1.ne']; ring
  have he : ((p 0+1)/(B-1)+1)/((p 0+1)/(B-1)-p 0/B)=B := by
    rw [hd]
    field_simp [hB.ne',hB1.ne',show B+p 0 ≠ 0 by positivity]
    ring
  have hB2 : p 1+(N:ℝ)-2=B-1 := by dsimp [B]; ring
  rw [hB2]
  change recover N (p 0/B) ((p 0+1)/(B-1))=p
  ext i
  fin_cases i
  · change (p 0/B)*((p 0+1)/(B-1)+1)/((p 0+1)/(B-1)-p 0/B)=p 0
    rw [mul_div_assoc,he,div_mul_cancel₀ _ hB.ne']
  · change ((p 0+1)/(B-1)+1)/((p 0+1)/(B-1)-p 0/B)-N+1=p 1
    rw [he]
    dsimp [B]
    ring


theorem integral_eq_sum {N : ℕ} {p : Parameter} (hp : p ∈ domain)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
    (f : Fin (N+1) → E) :
    (∫ k, f k ∂law N p) = ∑ k, mass N p k • f k := by
  unfold law
  rw [integral_sum_dirac_eq_tsum (fun _ ↦ ENNReal.ofReal_ne_top)]
  · rw [tsum_fintype]
    simp only [ENNReal.toReal_ofReal (mass_pos hp _).le]
  · exact (hasSum_fintype _).summable

theorem mass_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    HasFDerivAt (fun q ↦ mass N q k) (mass N p k • innerSL ℝ (score N k p)) p := by
  have he : (fun q ↦ Real.exp (logDensity N k q)) =ᶠ[𝓝 p] fun q ↦ mass N q k := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact Real.exp_log (mass_pos hq k)
  have h := (logDensity_deriv hp k).exp
  unfold logDensity at h
  rw [Real.exp_log (mass_pos hp k)] at h
  exact h.congr_of_eventuallyEq he.symm

theorem score_center {N : ℕ} {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ k, ⟪score N k p,v⟫_ℝ ∂law N p) = 0 := by
  have h := HasFDerivAt.fun_sum (u := Finset.univ) fun k (_ : k ∈ (Finset.univ : Finset (Fin (N+1)))) ↦
    mass_deriv hp k
  have he : (fun q ↦ ∑ k : Fin (N+1), mass N q k) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) :=
    (show ∀ᶠ q in 𝓝 p, q ∈ domain from domain_open.mem_nhds hp).mono fun q hq ↦ normalized hq
  have hz := (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)
  have hv := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f v) hz
  rw [integral_eq_sum hp]
  simpa [ContinuousLinearMap.sum_apply,smul_apply] using hv

theorem score_coord_center {N : ℕ} {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    (∫ k, score N k p i ∂law N p) = 0 := by
  let v : Parameter := EuclideanSpace.single i 1
  have h := score_center (N := N) hp v
  have he (k : Fin (N+1)) : ⟪score N k p,v⟫_ℝ = score N k p i := by
    simp [v,EuclideanSpace.inner_single_right]
  simpa only [he] using h

theorem score_sum_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain) :
    (∑ k : Fin (N+1), mass N p k • score N k p) = 0 := by
  ext i
  have h := score_coord_center (N := N) hp i
  rw [integral_eq_sum hp] at h
  change pr i (∑ k : Fin (N+1), mass N p k • score N k p) = 0
  rw [map_sum]
  exact h

theorem weighted_score_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    HasFDerivAt (fun q ↦ mass N q k • score N k q)
       (mass N p k • hessian N k p +
          (mass N p k • innerSL ℝ (score N k p)).smulRight (score N k p)) p := by
  have h := (mass_deriv hp k).smul (score_deriv hp k)
  exact h

theorem weighted_sum_deriv_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain) :
    (∑ k : Fin (N+1), (mass N p k • hessian N k p +
          (mass N p k • innerSL ℝ (score N k p)).smulRight (score N k p))) = 0 := by
  have h := HasFDerivAt.fun_sum (u := Finset.univ) fun k (_ : k ∈ (Finset.univ : Finset (Fin (N+1)))) ↦
    weighted_score_deriv hp k
  have he : (fun q ↦ ∑ k : Fin (N+1), mass N q k • score N k q) =ᶠ[𝓝 p] fun _ ↦ (0:Parameter) :=
    (show ∀ᶠ q in 𝓝 p, q ∈ domain from domain_open.mem_nhds hp).mono fun q hq ↦ score_sum_zero hq
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

noncomputable def information (N : ℕ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ score N k p i,fun k ↦ score N k p j;law N p]

theorem score_memLp {N : ℕ} {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun k ↦ score N k p i) 2 (law N p) := by
  letI := law_probability (N := N) hp
  exact (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
    (finite_integrable _)

theorem score_projection_memLp {N : ℕ} {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun k ↦ ⟪score N k p,v⟫_ℝ) 2 (law N p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_variance {N : ℕ} {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun k ↦ ⟪score N k p,v⟫_ℝ;law N p] = ⟪op (information N p) v,v⟫_ℝ := by
  letI := law_probability (N := N) hp
  have h := score_memLp (N := N) hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information N p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i)) (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem line_deriv (p v : Parameter) : HasDerivAt (fun t : ℝ ↦ p+t • v) v 0 := by
  simpa using (((hasDerivAt_id (0:ℝ)).smul_const v).const_add p)

theorem ratio_score_deriv_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ k : Fin (N+1), ⟪score N k p,v⟫_ℝ = c)
    (i j : Fin (N+1)) :
    deriv (fun t : ℝ ↦ adjusted N (p+t • v) i / adjusted N (p+t • v) j) 0 = 0 := by
  have hi : (N.choose i.val:ℝ) ≠ 0 := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp i.isLt)).ne'
  have hj : (N.choose j.val:ℝ) ≠ 0 := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp j.isLt)).ne'
  have hline : p+(0:ℝ) • v=p := by simp
  have hdi := ((mass_deriv hp i).comp_hasDerivAt_of_eq 0 (line_deriv p v) hline.symm).div_const (N.choose i.val:ℝ)
  have hdj := ((mass_deriv hp j).comp_hasDerivAt_of_eq 0 (line_deriv p v) hline.symm).div_const (N.choose j.val:ℝ)
  have hden : mass N (p+(0:ℝ) • v) j/(N.choose j.val:ℝ) ≠ 0 := by
    rw [hline]
    exact (adjusted_pos hp j).ne'
  have h' := hdi.div hdj hden
  have hd : HasDerivAt (fun t : ℝ ↦ adjusted N (p+t • v) i / adjusted N (p+t • v) j) _ 0 := h'
  rw [hd.deriv]
  simp only [Function.comp_apply,hline,smul_apply,h i,h j,smul_eq_mul]
  field_simp [hi,hj,(mass_pos hp j).ne']
  change mass N p i * (N.choose j.val:ℝ) * (⟪score N i p,v⟫_ℝ - ⟪score N j p,v⟫_ℝ) = _
  rw [h i,h j]
  ring

theorem score_projection_constant {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain)
    {v : Parameter} {c : ℝ} (h : ∀ k : Fin (N+1), ⟪score N k p,v⟫_ℝ = c) : v = 0 := by
  have hp0 : 0 < p 0 := hp.1
  have hp1 : 0 < p 1 := hp.2
  have hN' : (2:ℝ)≤N := by exact_mod_cast hN
  have hnear : ∀ᶠ t : ℝ in 𝓝 0, p+t • v ∈ domain := by
    have hh := (line_deriv p v).continuousAt
    exact hh (by simpa using domain_open.mem_nhds hp)
  have hR1 : (fun t : ℝ ↦ adjusted N (p+t • v) (oneCell N hN)/adjusted N (p+t • v) (zeroCell N)) =ᶠ[𝓝 0]
    fun t ↦ (p 0+t*v 0)/(p 1+t*v 1+(N:ℝ)-1) := by
      filter_upwards [hnear] with t ht
      exact (ratios hN ht).1
  have hR2 : (fun t : ℝ ↦ adjusted N (p+t • v) (twoCell N hN)/adjusted N (p+t • v) (oneCell N hN)) =ᶠ[𝓝 0]
    fun t ↦ (p 0+t*v 0+1)/(p 1+t*v 1+(N:ℝ)-2) := by
      filter_upwards [hnear] with t ht
      exact (ratios hN ht).2
  have h1 := ratio_score_deriv_zero hp h (oneCell N hN) (zeroCell N)
  have h2 := ratio_score_deriv_zero hp h (twoCell N hN) (oneCell N hN)
  rw [hR1.deriv_eq] at h1
  rw [hR2.deriv_eq] at h2
  have hd0 := ((hasDerivAt_id (0:ℝ)).mul_const (v 0)).const_add (p 0)
  have hd1 := ((hasDerivAt_id (0:ℝ)).mul_const (v 1)).const_add (p 1)
  have hr1 := hd0.div ((hd1.add_const (N:ℝ)).sub_const 1) (by simp; linarith)
  have hr2 := (hd0.add_const 1).div ((hd1.add_const (N:ℝ)).sub_const 2) (by simp; linarith)
  have H1 : HasDerivAt (fun t : ℝ ↦ (p 0+t*v 0)/(p 1+t*v 1+(N:ℝ)-1)) _ 0 := hr1
  have H2 : HasDerivAt (fun t : ℝ ↦ (p 0+t*v 0+1)/(p 1+t*v 1+(N:ℝ)-2)) _ 0 := hr2
  rw [H1.deriv] at h1
  rw [H2.deriv] at h2
  simp only [id_eq,zero_mul,add_zero,one_mul] at h1 h2
  have h1' := (div_eq_zero_iff.mp h1).resolve_right (pow_ne_zero _ (by linarith))
  have h2' := (div_eq_zero_iff.mp h2).resolve_right (pow_ne_zero _ (by linarith))
  have hv : v 1 = -v 0 := by linarith
  rw [hv] at h1'
  have he : (p 1+(N:ℝ)-1+p 0)*v 0 = 0 := by linear_combination h1'
  have hz := (mul_eq_zero.mp he).resolve_left (by linarith)
  ext i
  fin_cases i
  · exact hz
  · change v 1=0; linarith

theorem information_posDef {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain) :
    (information N p).PosDef := by
  letI := law_probability (N := N) hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score N k p,v⟫_ℝ;law N p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : Fin (N+1)) : ⟪score N k p,v⟫_ℝ = ∫ x, ⟪score N x p,v⟫_ℝ ∂law N p := by
    apply he
    intro hz
    have hh := singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos hp k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hN hp h))

theorem scoreMoments {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law N p) (fun k ↦ score N k p) (information N p) := by
  letI := law_probability (N := N) hp
  exact ⟨information_posDef hN hp,Measurable.of_discrete,score_projection_memLp hp,score_center hp,score_variance hp⟩

theorem mean_hessian {N : ℕ} {p : Parameter} (hp : p ∈ domain) :
    (∫ k, hessian N k p ∂law N p) = -op (information N p) := by
  letI := law_probability (N := N) hp
  rw [integral_eq_sum hp]
  apply ContinuousLinearMap.ext
  intro v
  ext i
  have h := congrArg (fun f : Parameter →L[ℝ] Parameter ↦ pr i (f v)) (weighted_sum_deriv_zero (N := N) hp)
  simp only [ContinuousLinearMap.sum_apply,map_sum,add_apply,map_add,smul_apply,map_smul,
    ContinuousLinearMap.smulRight_apply,ContinuousLinearMap.zero_apply,map_zero,smul_eq_mul] at h
  have hc (i j : Fin 2) : information N p i j = ∑ k : Fin (N+1),
      mass N p k*(score N k p i*score N k p j) := by
    unfold information
    rw [covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_center hp i,score_coord_center hp j,zero_mul,sub_zero,integral_eq_sum hp]
    rfl
  have hsum (j : Fin 2) :
      (∑ k : Fin (N+1), mass N p k*(score N k p i*score N k p j)*v j) =
      information N p i j*v j := by rw [← Finset.sum_mul,hc]
  have H (j : Fin (N+1)) :
      mass N p j*⟪score N j p,v⟫_ℝ*score N j p i =
      mass N p j*(score N j p i*score N j p 0)*v 0+
      mass N p j*(score N j p i*score N j p 1)*v 1 := by
    simp [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two]
    ring
  change (∑ k : Fin (N+1), (mass N p k*(hessian N k p v) i +
      mass N p k*⟪score N k p,v⟫_ℝ*score N k p i)) = 0 at h
  simp_rw [H,Finset.sum_add_distrib] at h
  rw [hsum 0,hsum 1] at h
  change pr i ((∑ k : Fin (N+1), mass N p k • hessian N k p) v) = _
  rw [ContinuousLinearMap.sum_apply,map_sum]
  simp only [smul_apply,map_smul,smul_eq_mul]
  rw [show ((-op (information N p)) v) i = -((op (information N p)) v) i by rfl,
    show ((op (information N p)) v) i = ((information N p)*ᵥv.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  linarith


noncomputable def firstMasses (N : ℕ) (hN : 2≤N) (p : Parameter) : ℝ × ℝ × ℝ :=
  (adjusted N p (zeroCell N),adjusted N p (oneCell N hN),adjusted N p (twoCell N hN))

noncomputable def recoverMasses (N : ℕ) (q : ℝ × ℝ × ℝ) : Parameter :=
  recover N (q.2.1/q.1) (q.2.2/q.2.1)

theorem recover_mass {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain) :
    recoverMasses N (firstMasses N hN p) = p := by
  unfold recoverMasses firstMasses
  dsimp only
  rw [(ratios hN hp).1,(ratios hN hp).2]
  exact recover_eq hN hp

theorem recover_continuousAt {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain) :
    ContinuousAt (recoverMasses N) (firstMasses N hN p) := by
  have h0 : (firstMasses N hN p).1 ≠ 0 := (adjusted_pos hp _).ne'
  have h1 : (firstMasses N hN p).2.1 ≠ 0 := (adjusted_pos hp _).ne'
  have hd : (firstMasses N hN p).2.2/(firstMasses N hN p).2.1 -
      (firstMasses N hN p).2.1/(firstMasses N hN p).1 ≠ 0 := by
    change adjusted N p (twoCell N hN)/adjusted N p (oneCell N hN) -
      adjusted N p (oneCell N hN)/adjusted N p (zeroCell N) ≠ 0
    rw [(ratios hN hp).1,(ratios hN hp).2]
    have hp0 : 0 < p 0 := hp.1
    have hp1 : 0 < p 1 := hp.2
    have hN' : (2:ℝ)≤N := by exact_mod_cast hN
    have he : (p 0+1)/(p 1+(N:ℝ)-2)-p 0/(p 1+(N:ℝ)-1) =
        (p 0+p 1+N-1)/((p 1+(N:ℝ)-2)*(p 1+(N:ℝ)-1)) := by
      field_simp [show p 1+(N:ℝ)-2 ≠ 0 by linarith,show p 1+(N:ℝ)-1 ≠ 0 by linarith]
      ring
    rw [he]
    exact (div_pos (by linarith) (mul_pos (by linarith) (by linarith))).ne'
  unfold recoverMasses recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_fin_one] <;>
    fun_prop (disch := assumption)

theorem adjusted_diff_le {N : ℕ} (p q : Parameter) (k : Fin (N+1)) :
    |adjusted N q k-adjusted N p k| ≤ |mass N q k-mass N p k| := by
  unfold adjusted
  rw [← sub_div,abs_div,abs_of_nonneg (show (0:ℝ) ≤ N.choose k.val from Nat.cast_nonneg _)]
  have h : (1:ℝ) ≤ (N.choose k.val:ℝ) := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))
  exact div_le_self (abs_nonneg _) h

theorem mass_separation {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain)
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ q ∈ domain, ε ≤ dist q p →
      ∃ j : Fin (N+1), δ ≤ |mass N q j-mass N p j| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt hN hp) ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have hd : dist (firstMasses N hN q) (firstMasses N hN p) < δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨(adjusted_diff_le p q _).trans_lt (hn _),
      (adjusted_diff_le p q _).trans_lt (hn _),(adjusted_diff_le p q _).trans_lt (hn _)⟩
  have hh := h hd
  rw [recover_mass hN hq,recover_mass hN hp] at hh
  exact (not_lt_of_ge hdist) hh

theorem exp_logDensity {N : ℕ} {p : Parameter} (hp : p ∈ domain) (k : Fin (N+1)) :
    Real.exp (logDensity N k p) = mass N p k := Real.exp_log (mass_pos hp k)

theorem excludes_away {N : ℕ} (hN : 2≤N) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap sample (logDensity N) p)
        {q | q ∈ domain ∧ ε ≤ dist q p} δ := by
  letI := law_probability (N := N) hp
  obtain ⟨d,hd,hsep⟩ := mass_separation hN hp hε
  have hnorm (q : Parameter) (hq : q ∈ domain) :
      ∑ k : Fin (N+1), FiniteCommon.mass (logDensity N) q k = 1 := by
    simp_rw [FiniteCommon.mass,exp_logDensity hq]
    exact normalized hq
  have hI : (∑ k : Fin (N+1), FiniteCommon.mass (logDensity N) p k * logDensity N k p)
      = ∫ k, logDensity N k p ∂law N p := by
    rw [integral_eq_sum hp]
    simp_rw [FiniteCommon.mass,exp_logDensity hp,smul_eq_mul]
  have hF (k : Fin (N+1)) :
      (∫ x : Fin (N+1), if x=k then (1:ℝ) else 0 ∂law N p) =
        FiniteCommon.mass (logDensity N) p k := by
    rw [integral_eq_sum hp,FiniteCommon.mass,exp_logDensity hp]
    simp [smul_eq_mul]
  obtain ⟨δ,hδ,h⟩ := excludes_finite (P := P) (Finset.univ : Finset (Fin (N+1)))
    (fun j ↦ {q | q ∈ domain ∧ d ≤ |mass N q j-mass N p j|})
    (fun j _ ↦ by
      obtain ⟨δ,hδ,h⟩ := FiniteCommon.excludes_mass sample hnorm hp (finite_integrable _)
        hI hF j hd
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,by
        simpa only [FiniteCommon.mass,exp_logDensity hq.1,exp_logDensity hp] using hq.2⟩) le_rfl⟩)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro q hq
  obtain ⟨j,hj⟩ := hsep q hq.1 hq.2
  exact mem_iUnion.2 ⟨j,mem_iUnion.2 ⟨Finset.mem_univ _,hq.1,hj⟩⟩

theorem confined {N : ℕ} (hN : 2≤N) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (R : ℝ) (hR : 0<R) :
    ∃ δ>0, Excludes P (meanGap sample (logDensity N) p) (domain \ Metric.closedBall p R) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hN hp sample R hR
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩) le_rfl⟩

theorem mle_limit {N : ℕ} (hN : 2≤N) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (logDensity N) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information N p) := by
  letI := law_probability (N := N) hp
  obtain ⟨H⟩ := localLikelihood_exists (N := N) hp
  have hcomp (ε : ℝ) (hε : 0<ε) : ∃ δ>0, Excludes P (meanGap sample (logDensity N) p)
      (Metric.closedBall p H.radius ∩ {q | ε ≤ dist q p}) δ := by
    obtain ⟨δ,hδ,h⟩ := excludes_away hN hp sample ε hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨H.ball_subset hq.1,hq.2⟩) le_rfl⟩
  have hc : Consistent P m.estimate p := by
    apply consistent_of_positive_excludes m (K := Metric.closedBall p H.radius)
      (slack := fun _ _ ↦ 0) (confined hN hp sample H.radius H.radius_pos) hcomp
      (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hω hfit
    apply hω
    exact ⟨hfit.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))⟩
  have hs := scoreMoments hN hp
  exact ⟨hc,(H.efficient m hs.posDef (mean_hessian hp) hs.measurable_score hs.square_integrable
    hs.centered hs.variance hc hm.tendsto_failure_isMaxOn).2⟩

theorem held_mle_limit {N : ℕ} (hN : 2≤N) {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law N p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity N x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information N p).submatrix e e) := by
  letI := law_probability (N := N) hp
  obtain ⟨H⟩ := localLikelihood_exists (N := N) hp
  have hcomp (ε : ℝ) (hε : 0<ε) : ∃ δ>0, Excludes P (meanGap sample (logDensity N) p)
      (Metric.closedBall p H.radius ∩ {q | ε ≤ dist q p}) δ := by
    obtain ⟨δ,hδ,h⟩ := excludes_away hN hp sample ε hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨H.ball_subset hq.1,hq.2⟩) le_rfl⟩
  exact Held.coordinate_mle_limit_confined H (mean_hessian hp) (scoreMoments hN hp)
    (confined hN hp sample H.radius H.radius_pos) hcomp e m hm

end Asymptotics.BetaBinomialHeld
