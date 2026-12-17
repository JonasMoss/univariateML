module

public import Asymptotics.Families.NIGQuasiUnimodal
public import Asymptotics.Families.BurrLocal
import all UnivariateML.Family.NIGExponent
import all UnivariateML.Family.NIGFaces
import Mathlib.Topology.Instances.Real.Lemmas
import Mathlib.MeasureTheory.Integral.Lebesgue.Add

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIGExponent UnivariateML.NIGCollapse UnivariateML.NIGBessel
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGDistinctEscape

theorem closedCone_density_continuous {a b d : ℝ} (ha : 0≤a) (hd : 0<d) :
    Continuous (density a b d) := by
  apply continuous_iff_continuousAt.mpr
  intro y
  exact UnivariateML.NIGFaces.bounded_shape_face ha hd
    tendsto_const_nhds tendsto_const_nhds tendsto_const_nhds tendsto_id
    (Eventually.of_forall fun _ ↦ ha)

theorem observationDensity_continuous {p : Param} (hp : p∈feasible) :
    Continuous (observationDensity p) :=
  (closedCone_density_continuous ((abs_nonneg _).trans hp.2.le) hp.1).comp
    (continuous_id.sub continuous_const)

theorem igDensity_continuous {h t : ℝ} (hh : 0<h) (ht : 0≤t) :
    Continuous (UnivariateML.NIGFaces.igDensity h t) := by
  let F := UnivariateML.NIGFaces.igDensity h t
  have hnon (y : ℝ) : 0≤F y := by unfold F UnivariateML.NIGFaces.igDensity; split_ifs <;> positivity
  apply continuous_iff_continuousAt.mpr
  intro y
  rcases lt_trichotomy y 0 with hy|rfl|hy
  · have hEq : F =ᶠ[𝓝 y] fun _ ↦ 0 := by
      filter_upwards [Iio_mem_nhds hy] with z hz
      simp [F,UnivariateML.NIGFaces.igDensity,not_lt_of_ge hz.le]
    exact continuousAt_const.congr_of_eventuallyEq hEq
  · have hzero : F 0=0 := by simp [F,UnivariateML.NIGFaces.igDensity]
    change Tendsto F (𝓝 0) (𝓝 (F 0))
    rw [hzero]
    let C := (h/(2*π))*exp (2*√(2*h*t))*24/h^4
    have hC : 0≤C := by dsimp [C]; positivity
    have hbound (z : ℝ) : F z≤√(C*|z|) := by
      by_cases hz : 0<z
      · have hprod : 0<h/z := div_pos hh hz
        have hpow := Real.pow_div_factorial_le_exp (h/z) hprod.le 4
        norm_num at hpow
        have hexp : exp (-(h/z))≤24*z^4/h^4 := by
          rw [exp_neg]
          have hv : 0<(h/z)^4/24 := by positivity
          have h := inv_anti₀ hv hpow
          convert h using 1 <;> field_simp [hh.ne',hz.ne']
        have hpen : exp (-(2*t*z))≤1 := exp_le_one_iff.mpr (by nlinarith [mul_nonneg ht hz.le])
        have hsq : F z^2≤C*z := by
          unfold F UnivariateML.NIGFaces.igDensity
          rw [if_pos hz,mul_pow,sq_sqrt (by positivity)]
          have he : exp (√(2*h*t)-h/(2*z)-t*z)^2 =
              exp (2*√(2*h*t))*exp (-(h/z))*exp (-(2*t*z)) := by
            rw [pow_two,← exp_add,← exp_add,← exp_add]
            congr 1
            ring
          rw [he]
          calc
            _ ≤ h/(2*π*z^3)*(exp (2*√(2*h*t))*(24*z^4/h^4)*1) := by gcongr
            _ = C*z := by dsimp [C]; field_simp [hh.ne',hz.ne']
        rw [abs_of_pos hz,le_sqrt (hnon z) (mul_nonneg hC hz.le)]
        exact hsq
      · unfold F UnivariateML.NIGFaces.igDensity
        rw [if_neg hz]
        exact sqrt_nonneg _
    have H : Continuous (fun z : ℝ ↦ √(C*|z|)) := by fun_prop
    have Hlim : Tendsto (fun z : ℝ ↦ √(C*|z|)) (𝓝 0) (𝓝 0) := by
      simpa only [abs_zero,mul_zero,sqrt_zero] using (H.continuousAt (x:=(0:ℝ))).tendsto
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds Hlim
      (Eventually.of_forall hnon) (Eventually.of_forall hbound)
  · have he : F =ᶠ[𝓝 y] fun z ↦ √(h/(2*π*z^3))*exp (√(2*h*t)-h/(2*z)-t*z) := by
      filter_upwards [Ioi_mem_nhds hy] with z hz
      simp [F,UnivariateML.NIGFaces.igDensity,show 0<z from hz]
    have hc : ContinuousAt (fun z : ℝ ↦ √(h/(2*π*z^3))*exp (√(2*h*t)-h/(2*z)-t*z)) y := by
      have h1 : 2*π*y^3≠0 := by positivity
      have h2 : 2*y≠0 := by positivity
      fun_prop (disch := assumption)
    exact hc.congr_of_eventuallyEq he

/-- A positive competitive escaping subsequence on four distinct points
has a globally continuous density trace. -/
theorem continuous_law_trace {x : Fin 4→ℝ} (hx : Function.Injective x)
    {i j : Fin 4} (hij : x i<x j) {u : ℕ→Param} {ε : ℝ} (he : 0<ε)
    (hp : ∀ᶠ k in atTop,u k∈feasible)
    (hL : ∀ᶠ k in atTop,ε≤joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ→ℕ, StrictMono φ ∧ ∃ L>0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧
      ∃ f : ℝ→ℝ, Continuous f ∧
        (∀ y, Tendsto (fun k ↦ observationDensity (u (φ k)) y) atTop (𝓝 (f y))) ∧
        L=∏ i,f (x i) := by
  obtain ⟨φ,hφ,L,hpos,hl,ht⟩ := competitive_escape_subsequence x hij
    (strict_mass_safe (by decide : 4≤4) hx) he hp hL hescape
  refine ⟨φ,hφ,L,hpos,hl,?_⟩
  cases ht with
  | normal κ c hκ hd hL =>
    exact ⟨_,by fun_prop,hd,hL⟩
  | boundedShape a b d z ha hb hd hα hβ hδ hμ hpoint hL =>
    exact ⟨_,(closedCone_density_continuous ha hd).comp (continuous_id.sub continuous_const),hpoint,hL⟩
  | inverseGaussian s h t z hs hh ht _ _ _ hd hL =>
    exact ⟨_,(igDensity_continuous hh ht).comp (continuous_const.mul (continuous_id.sub continuous_const)),hd,hL⟩
  | halfMass z a b v hm ha hb hα hβ hδ hμ hv hL hU =>
    have := multiplicity_le_one hx z
    omega
  | thirdMass z s T hs hside hm hα hδ hμ hh hT ht hr hL =>
    have := multiplicity_le_one hx z
    omega

theorem continuous_trace_unique {f g : ℝ→ℝ} (hf : Continuous f) (hg : Continuous g)
    (h : ∀ r : ℚ, f r=g r) : f=g := by
  apply Rat.denseRange_cast.equalizer hf hg
  funext r
  exact h r

/-- Fatou bounds the mass of any pointwise limit of fitted densities. -/
theorem trace_subprobability {u : ℕ→Param} (hu : ∀ n,u n∈feasible)
    {f : ℝ→ℝ} (hf : ∀ y,Tendsto (fun n ↦ observationDensity (u n) y) atTop (𝓝 (f y))) :
    (∀ y,0≤f y) ∧ (∫⁻ y, ENNReal.ofReal (f y))≤1 := by
  constructor
  · intro y
    exact le_of_tendsto_of_tendsto tendsto_const_nhds (hf y) (Eventually.of_forall fun n ↦ (observationDensity_pos (hu n) y).le)
  · have hm (n : ℕ) : Measurable (fun y ↦ ENNReal.ofReal (observationDensity (u n) y)) :=
      (observationDensity_measurable (u n) (hu n)).ennreal_ofReal
    have hi (n : ℕ) : ∫⁻ y, ENNReal.ofReal (observationDensity (u n) y)=1 := by
      have hprob := observationLaw_probability (hu n)
      have hh := hprob.measure_univ
      rwa [observationLaw,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at hh
    have hlim (y : ℝ) : liminf (fun n ↦ ENNReal.ofReal (observationDensity (u n) y)) atTop =
        ENNReal.ofReal (f y) := (ENNReal.continuous_ofReal.continuousAt.tendsto.comp (hf y)).liminf_eq
    have h := lintegral_liminf_le (μ:=volume) (u:=atTop) hm
    simp_rw [hlim,hi,liminf_const] at h
    exact h

/-- Any continuous rational-point trace controls the upper limit of the
joint likelihood on *every* distinct four-observation block. The choice
of a competitive subsequence may depend on the block, but its density
limit cannot differ from the common continuous trace. -/
theorem common_trace_block_upper {u : ℕ→Param} (hu : ∀ᶠ n in atTop,u n∈feasible)
    (hescape : escaping u) {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ y,0≤f y)
    (hRat : ∀ r : ℚ,Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (f r)))
    (x : Fin 4→ℝ) (hx : Function.Injective x) (ε : ℝ) (he : 0<ε) :
    ∀ᶠ n in atTop, joint x (u n)≤(∏ i,f (x i))+ε := by
  by_contra! h
  obtain ⟨φ,hφ,hfφ⟩ := extraction_of_frequently_atTop h
  have hescφ : escaping (u∘φ) := by
    rintro ⟨p,hp,ψ,hψ,hlim⟩
    exact hescape ⟨p,hp,φ∘ψ,hφ.comp hψ,hlim⟩
  have hpos : 0<(∏ i,f (x i))+ε :=
    add_pos_of_nonneg_of_pos (Finset.prod_nonneg (fun i _ ↦ hn _)) he
  have hL : ∀ᶠ k in atTop,(∏ i,f (x i))+ε≤joint x ((u∘φ) k) :=
    Eventually.of_forall fun k ↦ (hfφ k).le
  have hi : x 0≠x 1 := fun e ↦ (by decide : (0:Fin 4)≠1) (hx e)
  obtain ⟨i,j,hij⟩ : ∃ i j : Fin 4,x i<x j := by
    rcases lt_or_gt_of_ne hi with h|h
    · exact ⟨0,1,h⟩
    · exact ⟨1,0,h⟩
  obtain ⟨ψ,hψ,L,hLp,hlim,g,hg,hpoint,hprod⟩ :=
    continuous_law_trace hx hij hpos (hφ.tendsto_atTop.eventually hu) hL hescφ
  have heq : f=g := continuous_trace_unique hf hg fun r ↦
    tendsto_nhds_unique ((hRat r).comp (hφ.tendsto_atTop.comp hψ.tendsto_atTop)) (hpoint r)
  have hlower : (∏ i,f (x i))+ε≤L :=
    le_of_tendsto_of_tendsto tendsto_const_nhds hlim (hψ.tendsto_atTop.eventually hL)
  rw [← heq] at hprod
  linarith

/-- A fixed interior NIG truth has an exponential envelope on both tails. -/
theorem observationDensity_exp_bound {p : Param} (hp : p∈feasible) :
    ∃ C c : ℝ, 0<C ∧ 0<c ∧ ∀ x, observationDensity p x≤C*exp (-c*|x|) := by
  rcases p with ⟨α,β,δ,μ⟩
  have hd : 0<δ := hp.1
  have hb : |β|<α := hp.2
  have ha : 0<α := (abs_nonneg _).trans_lt hb
  let c := α-|β|
  let A := δ/(π*δ^2)+√(α*δ^2/(2*π*δ^3))
  let C := A*exp (δ*√(α^2-β^2)+c*|μ|)
  have hA : 0<A := add_pos_of_pos_of_nonneg (by positivity) (sqrt_nonneg _)
  have hc : 0<c := sub_pos.mpr hb
  refine ⟨C,c, mul_pos hA (exp_pos _),hc,fun x ↦ ?_⟩
  let y := x-μ
  have hq := qpos hd y
  have hq2 : (q δ y)^2=δ^2+y^2 := sq_sqrt (by positivity)
  have hqd : δ≤q δ y := by nlinarith [sq_nonneg y]
  have hqy : |y|≤q δ y := by nlinarith [sq_abs y,sq_nonneg δ]
  have hpref : prefactor α δ (q δ y)≤A := by
    refine (prefactor_bounds ha hd hq).2.2.trans (add_le_add ?_ (sqrt_le_sqrt ?_))
    · apply div_le_div_of_nonneg_left hd.le (by positivity)
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hqd 2) pi_pos.le
    · apply div_le_div_of_nonneg_left (by positivity) (by positivity)
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hqd 3) (by positivity)
  have hE : c*|y|-δ*√(α^2-β^2)≤exponent α β δ y := by
    unfold exponent c
    have h1 := mul_le_mul_of_nonneg_left hqy ha.le
    have h2 := le_abs_self (β*y)
    rw [abs_mul] at h2
    linarith
  have hxy : |x|≤|y|+|μ| := by
    have h := abs_add_le y μ
    simpa [y] using h
  have hexp : exp (-exponent α β δ y)≤exp (δ*√(α^2-β^2)+c*|μ|)*exp (-c*|x|) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    have h := mul_le_mul_of_nonneg_left hxy hc.le
    linarith
  change prefactor α δ (q δ y)*exp (-exponent α β δ y)≤_
  exact (mul_le_mul hpref hexp (exp_nonneg _) hA.le).trans_eq (by dsimp [C]; ring)

theorem observation_abs_pow_integrable {p : Param} (hp : p∈feasible) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x|^k) (observationLaw p) := by
  obtain ⟨C,c,hC,hc,hbound⟩ := observationDensity_exp_bound hp
  rw [observationLaw,integrable_withDensity_iff_integrable_smul'
    (observationDensity_measurable p hp).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply ((Asymptotics.Burr.integrable_abs_pow_exp k hc).const_mul C).mono'
    (((observationDensity_measurable p hp).ennreal_ofReal.ennreal_toReal.mul (by fun_prop : Measurable (fun x : ℝ ↦ |x|^k))).aestronglyMeasurable) (ae_of_all _ fun x ↦ ?_)
  change ‖(ENNReal.ofReal (observationDensity p x)).toReal*|x|^k‖ ≤ _
  rw [ENNReal.toReal_ofReal (observationDensity_pos hp x).le,
    Real.norm_of_nonneg (mul_nonneg (observationDensity_pos hp x).le (pow_nonneg (abs_nonneg _) _))]
  have h := mul_le_mul_of_nonneg_right (hbound x) (pow_nonneg (abs_nonneg x) k)
  convert h using 1 <;> ring

theorem observationLog_integrable {p : Param} (hp : p∈feasible) :
    Integrable (fun x ↦ log (observationDensity p x)) (observationLaw p) := by
  rcases p with ⟨α,β,δ,μ⟩
  let p : Param := (α,β,δ,μ)
  have hd : 0<δ := hp.1
  have hb : |β|<α := hp.2
  have ha : 0<α := (abs_nonneg _).trans_lt hb
  letI := observationLaw_probability hp
  obtain ⟨C,c,hC,hc,hbound⟩ := observationDensity_exp_bound hp
  let A := |log δ|+|log π|+2*(δ+|μ|)+α*δ+(α+|β|)*|μ|+|log C|
  let B := 2+α+|β|
  have hA : 0≤A := by dsimp [A]; positivity
  have hB : 0≤B := by dsimp [B]; positivity
  have hh (x : ℝ) : |log (observationDensity p x)|≤A+B*|x| := by
    let y := x-μ
    have hq := qpos hd y
    have hq2 : (q δ y)^2=δ^2+y^2 := sq_sqrt (by positivity)
    have hqU : q δ y≤δ+|y| := by
      unfold q
      rw [sqrt_le_left (by positivity)]
      nlinarith [sq_abs y,mul_nonneg hd.le (abs_nonneg y)]
    have hy : |y|≤|x|+|μ| := by
      simpa [y,sub_eq_add_neg,abs_neg] using abs_add_le x (-μ)
    have hlogU : log (observationDensity p x)≤log C := by
      apply log_le_log (observationDensity_pos hp x)
      exact (hbound x).trans (by
        have hh := exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg hc.le (abs_nonneg x)))
        simpa using mul_le_mul_of_nonneg_left hh hC.le)
    have hP : δ/(π*(q δ y)^2)≤prefactor α δ (q δ y) := by
      unfold prefactor
      have hh := mul_le_mul_of_nonneg_left (scaled_small_bounds (mul_pos ha hq).le).1 hd.le
      exact div_le_div_of_nonneg_right (by simpa only [mul_one] using hh) (by positivity)
    have hlow : log (δ/(π*(q δ y)^2)*exp (-exponent α β δ y))≤log (observationDensity p x) :=
      log_le_log (by positivity) (mul_le_mul_of_nonneg_right hP (exp_nonneg _))
    rw [log_mul (by positivity) (exp_pos _).ne',log_div hd.ne' (by positivity),
      log_mul pi_ne_zero (pow_ne_zero _ hq.ne'),log_pow,log_exp] at hlow
    have hE : exponent α β δ y≤α*δ+(α+|β|)*|y| := by
      unfold exponent
      have h1 := mul_le_mul_of_nonneg_left hqU ha.le
      have h2 := neg_abs_le (β*y)
      rw [abs_mul] at h2
      linarith [mul_nonneg hd.le (sqrt_nonneg (α^2-β^2))]
    have hlogq := log_le_sub_one_of_pos hq
    apply abs_le.mpr
    dsimp [A,B]
    constructor
    · norm_num at hlow
      have hh := mul_le_mul_of_nonneg_left hy (show 0≤α+|β| by positivity)
      linarith only [hlow,hE,hlogq,hqU,hy,neg_abs_le (log δ),le_abs_self (log π),abs_nonneg (log C),hh]
    · have h1 : 0≤α*δ := mul_nonneg ha.le hd.le
      have h2 : 0≤(α+|β|)*|μ| := by positivity
      have h3 : 0≤(2+α+|β|)*|x| := by positivity
      linarith only [hlogU,le_abs_self (log C),abs_nonneg (log δ),abs_nonneg (log π),
        hd.le,abs_nonneg μ,h1,h2,h3]
  apply ((integrable_const A).add ((observation_abs_pow_integrable hp 1).const_mul B)).mono'
    (by exact (Real.measurable_log.comp (observationDensity_measurable p hp)).aestronglyMeasurable)
  filter_upwards with x
  simpa [Real.norm_eq_abs] using hh x

end Asymptotics.NIGDistinctEscape
