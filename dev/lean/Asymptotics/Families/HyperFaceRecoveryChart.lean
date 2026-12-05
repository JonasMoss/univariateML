module

public import Asymptotics.Families.HyperLargePopulationChart
public import Asymptotics.Families.FiniteSupportCompetitiveRate
import Mathlib.Tactic

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open scoped ENNReal
namespace Asymptotics.HyperFaceRecoveryChart

open HyperLargePopulationChart

/-- Rational inverse of the first two normalized adjacent mass ratios.
Unlike a square-root label inverse, this inverse is regular at the
fixed-draw binomial face. -/
noncomputable def den (d : ℕ) (x y : ℝ) :=
  x*((d:ℝ)-1)*(1+y) - (y*((d:ℝ)-2)-1)*(1+x)

noncomputable def invPopulation (d : ℕ) (x y : ℝ) :=
  (x-y)/den d x y

noncomputable def markedFraction (d : ℕ) (x y : ℝ) :=
  x*(1-((d:ℝ)-1)*invPopulation d x y)/(1+x)

theorem den_diagonal (d : ℕ) (x : ℝ) : den d x x=(1+x)^2 := by
  unfold den
  ring

theorem chart_inverse {d : ℕ} {p t : ℝ}
    (h0 : 0<1-p-((d:ℝ)-1)*t)
    (h1 : 0<1-p-((d:ℝ)-2)*t)
    (hd : den d (odds d 0 p t) (odds d 1 p t) ≠ 0)
    (hx : 1+odds d 0 p t ≠ 0) :
    invPopulation d (odds d 0 p t) (odds d 1 p t)=t ∧
    markedFraction d (odds d 0 p t) (odds d 1 p t)=p := by
  let x := odds d 0 p t
  let y := odds d 1 p t
  have hx0 : x*(1-p-((d:ℝ)-1)*t)=p := by
    dsimp [x,odds]
    norm_num
    exact div_mul_cancel₀ _ h0.ne'
  have hy0 : y*(1-p-((d:ℝ)-2)*t)=p-t := by
    dsimp [y,odds]
    norm_num
    rw [show (d:ℝ)-1-1=(d:ℝ)-2 by ring]
    exact div_mul_cancel₀ _ h1.ne'
  have he : den d x y*t=x-y := by
    unfold den
    linear_combination -(1+y)*hx0+(1+x)*hy0
  have ht : invPopulation d x y=t := by
    apply (div_eq_iff hd).mpr
    linarith
  refine ⟨ht,?_⟩
  unfold markedFraction
  rw [ht]
  apply (div_eq_iff hx).mpr
  linarith only [hx0]

theorem invPopulation_differentiable {d : ℕ} {x : ℝ} (hx : x≠ -1) :
    DifferentiableAt ℝ (fun z : ℝ×ℝ ↦ invPopulation d z.1 z.2) (x,x) := by
  have hd : den d x x≠0 := by
    rw [den_diagonal]
    exact pow_ne_zero _ (by intro he; apply hx; linarith)
  unfold invPopulation den at *
  fun_prop (disch := exact hd)

theorem markedFraction_differentiable {d : ℕ} {x : ℝ} (hx : x≠ -1) :
    DifferentiableAt ℝ (fun z : ℝ×ℝ ↦ markedFraction d z.1 z.2) (x,x) := by
  have hd : den d x x≠0 := by
    rw [den_diagonal]
    exact pow_ne_zero _ (by intro he; apply hx; linarith)
  have hx' : 1+x≠0 := by intro he; apply hx; linarith
  unfold markedFraction invPopulation den at *
  fun_prop (disch := first | exact hd | exact hx')

/-- A differentiable change of coordinates preserves root-n tightness;
no limit distribution or measurability of the maps is needed for this
outer-probability conclusion. -/
theorem differentiable_tight {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [NormedAddCommGroup F] [NormedSpace ℝ F]
    {P : Measure Ω} {x : E} {m : ℕ→Ω→E} {f : E→F}
    (hf : DifferentiableAt ℝ f x)
    (hm : BoundedInProbability P (rootNError m x)) :
    BoundedInProbability P (rootNError (fun n w ↦ f (m n w)) (f x)) := by
  obtain ⟨D,hD⟩ := hf
  have he := (Asymptotics.isLittleO_iff.mp hD.isLittleO) (show (0:ℝ)<1 by norm_num)
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp he
  intro η hη
  obtain ⟨R,hR,hR'⟩ := hm η hη
  refine ⟨(1+‖D‖)*R,by positivity,?_⟩
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hR',hs.eventually (eventually_gt_atTop (R/δ))] with n hn hn'
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  by_contra h
  have hb : ‖rootNError m x n w‖≤R := le_of_not_gt h
  rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)] at hb
  have hdist : ‖m n w-x‖<δ := by
    by_contra! hd
    have hh := mul_le_mul_of_nonneg_left hd (sqrt_nonneg (n:ℝ))
    have hlt := (div_lt_iff₀ hδ).mp hn'
    nlinarith only [hh,hlt,hb]
  have hr := hball (show m n w ∈ Metric.ball x δ by simpa [Metric.mem_ball,dist_eq_norm] using hdist)
  change ‖f (m n w)-f x-D (m n w-x)‖≤1*‖m n w-x‖ at hr
  have hl : ‖f (m n w)-f x‖≤(1+‖D‖)*‖m n w-x‖ := by
    calc
      _ ≤ ‖f (m n w)-f x-D (m n w-x)‖+‖D (m n w-x)‖ := by simpa only [add_comm] using norm_le_insert' (f (m n w)-f x) (D (m n w-x))
      _ ≤ _ := by linarith [D.le_opNorm (m n w-x)]
  change (1+‖D‖)*R < ‖rootNError (fun n w ↦ f (m n w)) (f x) n w‖ at hw
  rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)] at hw
  have hA := mul_le_mul_of_nonneg_left hl (sqrt_nonneg (n:ℝ))
  have hB := mul_le_mul_of_nonneg_left hb (show 0≤1+‖D‖ by positivity)
  nlinarith only [hA,hB,hw]

theorem pair_tight {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [NormedAddCommGroup F] [NormedSpace ℝ F]
    {P : Measure Ω} {x : E} {y : F} {m : ℕ→Ω→E} {f : ℕ→Ω→F}
    (hm : BoundedInProbability P (rootNError m x))
    (hf : BoundedInProbability P (rootNError f y)) :
    BoundedInProbability P (rootNError (fun n w ↦ (m n w,f n w)) (x,y)) := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hR'⟩ := hm (η/2) hη2
  obtain ⟨S,hS,hS'⟩ := hf (η/2) hη2
  refine ⟨max R S,hR.trans (le_max_left _ _),?_⟩
  filter_upwards [hR',hS'] with n hn hm
  have hsub : {w | max R S < ‖rootNError (fun n w ↦ (m n w,f n w)) (x,y) n w‖} ⊆
      {w | R < ‖rootNError m x n w‖} ∪ {w | S < ‖rootNError f y n w‖} := by
    intro w hw
    change max R S < max ‖rootNError m x n w‖ ‖rootNError f y n w‖ at hw
    rcases lt_max_iff.mp hw with h|h
    · exact Or.inl ((le_max_left _ _).trans_lt h)
    · exact Or.inr ((le_max_right _ _).trans_lt h)
  calc
    _ ≤ P (_ ∪ _) := measure_mono hsub
    _ ≤ P {w | R < ‖rootNError m x n w‖}+P {w | S < ‖rootNError f y n w‖} := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hn hm
    _ = η := ENNReal.add_halves η

/-- Regular recovery in the binomial chart from only three fitted cells.
The formula is applicable to the fixed-margin branch or the ordered
all-free branch after its finite-margin recovery. -/
noncomputable def cellOdds (d : ℕ) (z : ℝ×ℝ×ℝ) : ℝ×ℝ :=
  (z.2.1/((d:ℝ)*z.1),2*z.2.2/(((d:ℝ)-1)*z.2.1))

theorem cellOdds_differentiable {d : ℕ} (hd : 2≤d) {z : ℝ×ℝ×ℝ}
    (h0 : 0<z.1) (h1 : 0<z.2.1) : DifferentiableAt ℝ (cellOdds d) z := by
  have hd0 : (0:ℝ)<d := by exact_mod_cast (show 0<d by omega)
  have hd1 : (1:ℝ)<d := by exact_mod_cast (show 1<d by omega)
  unfold cellOdds
  fun_prop (disch := positivity)

theorem binomial_odds {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    cellOdds d ((binomial d p).real {0},(binomial d p).real {1},(binomial d p).real {2}) =
      ((p:ℝ)/(1-p),(p:ℝ)/(1-p)) := by
  have hd0 : (0:ℝ)<d := by exact_mod_cast (show 0<d by omega)
  have hd1 : (1:ℝ)<d := by exact_mod_cast (show 1<d by omega)
  have h : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  have hc : 2*(d.choose 2:ℝ)=(d:ℝ)*(d-1) := by
    have he := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq d 1)
    norm_num [Nat.cast_sub (show 1≤d by omega)] at he
    linarith
  unfold cellOdds
  simp only [binomial_real_singleton,Nat.choose_zero_right,Nat.choose_one_right,Nat.cast_one,
    pow_zero,one_mul, Nat.sub_zero, pow_one]
  have hpow1 : (1-(p:ℝ))^d=(1-p)^(d-1)*(1-p) := by
    nth_rw 1 [show d=(d-1)+1 by omega]
    rw [pow_succ]
  have hpow2 : (1-(p:ℝ))^(d-1)=(1-p)^(d-2)*(1-p) := by
    rw [show d-1=d-2+1 by omega,pow_succ]
  apply Prod.ext
  · change (d:ℝ)*(p:ℝ)*(1-p)^(d-1)/((d:ℝ)*(1-p)^d)=(p:ℝ)/(1-p)
    rw [hpow1]
    field_simp [hd0.ne',h.ne',pow_ne_zero _ h.ne']
  · change 2*((d.choose 2:ℝ)*(p:ℝ)^2*(1-p)^(d-2))/
      (((d:ℝ)-1)*((d:ℝ)*(p:ℝ)*(1-p)^(d-1)))=(p:ℝ)/(1-p)
    rw [hpow2]
    field_simp [hd0.ne',h.ne',hp.1.ne',pow_ne_zero _ h.ne',show (d:ℝ)-1≠0 by linarith]
    exact hc

theorem recovery_binomial {d : ℕ} (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    invPopulation d ((p:ℝ)/(1-p)) ((p:ℝ)/(1-p))=0 ∧
    markedFraction d ((p:ℝ)/(1-p)) ((p:ℝ)/(1-p))=p := by
  have h : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  have hx : 0≤(p:ℝ)/(1-p) := div_nonneg hp.1.le h.le
  have hd : den d ((p:ℝ)/(1-p)) ((p:ℝ)/(1-p))≠0 := by
    rw [den_diagonal]
    positivity
  have hh := chart_inverse (d:=d) (p:=(p:ℝ)) (t:=0)
    (by simpa using h) (by simpa using h)
    (by simpa only [odds_face] using hd)
    (by rw [odds_face]; positivity)
  simpa only [odds_face] using hh

/-- Root-n tightness of the inverse-population and marked-fraction
recovery statistics at a binomial truth. No assumed coefficient
consistency, LAN, or differentiable likelihood is used. -/
theorem recovered_chart_rate {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) (D : Set (ProbabilityMeasure ℕ))
    (ht : (⟨binomial d p,inferInstance⟩:ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0)) :
    let z := fun n w ↦ cellOdds d ((fit n w:Measure ℕ).real {0},
      (fit n w:Measure ℕ).real {1},(fit n w:Measure ℕ).real {2})
    BoundedInProbability P (rootNError (fun n w ↦ invPopulation d (z n w).1 (z n w).2) 0) ∧
    BoundedInProbability P (rootNError (fun n w ↦ markedFraction d (z n w).1 (z n w).2) (p:ℝ)) := by
  have h (k : ℕ) (hk : k≤d) := FiniteSupportCompetitiveRate.binomial_cell_tight d p hp s D ht fit hm hk
  have h0 : 0<(binomial d p).real {0} := by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (show 0≤d by omega))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have h1 : 0<(binomial d p).real {1} := by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (show 1≤d by omega))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hc := pair_tight (h 0 (by omega)) (pair_tight (h 1 (by omega)) (h 2 hd))
  have hz := differentiable_tight (cellOdds_differentiable hd h0 h1) hc
  rw [binomial_odds hd p hp] at hz
  have hx : (p:ℝ)/(1-p)≠ -1 := ne_of_gt (by
    have hh : 0≤(p:ℝ)/(1-p) := div_nonneg hp.1.le (sub_pos.mpr hp.2).le
    linarith)
  have he := recovery_binomial (d:=d) p hp
  have hA := differentiable_tight (invPopulation_differentiable (d:=d) hx) hz
  have hB := differentiable_tight (markedFraction_differentiable (d:=d) hx) hz
  rw [he.1] at hA
  rw [he.2] at hB
  exact ⟨hA,hB⟩

theorem physical_recovery {K N d : ℕ} (hd : 2≤d) (hK : 2≤K)
    (hN : K+d≤N) :
    let z := cellOdds d (UnivariateML.Hypergeometric.mass K N d 0,
      UnivariateML.Hypergeometric.mass K N d 1,UnivariateML.Hypergeometric.mass K N d 2)
    invPopulation d z.1 z.2=(N:ℝ)⁻¹ ∧ markedFraction d z.1 z.2=(K:ℝ)/N := by
  have hNr : 0<(N:ℝ) := by exact_mod_cast (show 0<N by omega)
  have hKr : 1<(K:ℝ) := by exact_mod_cast (show 1<K by omega)
  have hdR : 1<(d:ℝ) := by exact_mod_cast (show 1<d by omega)
  have hN' : (K:ℝ)+d≤N := by exact_mod_cast hN
  let p := (K:ℝ)/N
  let t := (N:ℝ)⁻¹
  have h0 : 0<1-p-((d:ℝ)-1)*t := by
    dsimp [p,t]
    rw [show 1-(K:ℝ)/N-((d:ℝ)-1)*(N:ℝ)⁻¹=((N:ℝ)-K-d+1)/N by field_simp; ring]
    exact div_pos (by linarith) hNr
  have h1 : 0<1-p-((d:ℝ)-2)*t := by
    dsimp [p,t]
    rw [show 1-(K:ℝ)/N-((d:ℝ)-2)*(N:ℝ)⁻¹=((N:ℝ)-K-d+2)/N by field_simp; ring]
    exact div_pos (by linarith) hNr
  have hp : 0<p := by dsimp [p]; positivity
  have ht : 0<t := by dsimp [t]; positivity
  have hpt : 0<p-t := by
    dsimp [p,t]
    rw [show (K:ℝ)/N-(N:ℝ)⁻¹=((K:ℝ)-1)/N by field_simp]
    positivity
  let x := odds d 0 p t
  let y := odds d 1 p t
  have hex : x=p/(1-p-((d:ℝ)-1)*t) := by simp [x,odds]
  have hey : y=(p-t)/(1-p-((d:ℝ)-2)*t) := by
    simp only [y,odds,Nat.cast_one,one_mul]
    congr 1
    ring
  have hx : 0<x := by rw [hex]; exact div_pos hp h0
  have hy : 0<y := by rw [hey]; exact div_pos hpt h1
  have hxy : y≤x := by
    rw [hex,hey]
    exact (div_le_div_of_nonneg_left hpt.le h0 (by linarith)).trans
      (div_le_div_of_nonneg_right (by linarith) h0.le)
  have hden : 0<den d x y := by
    unfold den
    have hh : 0≤(d:ℝ)*(x-y) := mul_nonneg (by linarith) (sub_nonneg.mpr hxy)
    nlinarith [mul_nonneg hx.le hy.le]
  have he := chart_inverse h0 h1 hden.ne' (show 1+x≠0 by positivity)
  have e0 := odds_actual hN (j:=0) (by omega) (by omega)
  have e1 := odds_actual hN (j:=1) (by omega) (by omega)
  have hmass0 : 0<UnivariateML.Hypergeometric.mass K N d 0 :=
    (HypergeometricCells.mass_pos_iff _ _ _ _).mpr (by unfold UnivariateML.Hypergeometric.Compatible; omega)
  have hmass1 : 0<UnivariateML.Hypergeometric.mass K N d 1 :=
    (HypergeometricCells.mass_pos_iff _ _ _ _).mpr (by unfold UnivariateML.Hypergeometric.Compatible; omega)
  have hz : cellOdds d (UnivariateML.Hypergeometric.mass K N d 0,
      UnivariateML.Hypergeometric.mass K N d 1,UnivariateML.Hypergeometric.mass K N d 2)=(x,y) := by
    apply Prod.ext
    · change UnivariateML.Hypergeometric.mass K N d 1/((d:ℝ)*UnivariateML.Hypergeometric.mass K N d 0)=x
      norm_num at e0
      apply (div_eq_iff (mul_pos (show 0<(d:ℝ) by linarith) hmass0).ne').mpr
      have hh := (div_eq_iff hmass0.ne').mp e0
      change _ = (d:ℝ)*x*_ at hh
      nlinarith only [hh]
    · change 2*UnivariateML.Hypergeometric.mass K N d 2/
          (((d:ℝ)-1)*UnivariateML.Hypergeometric.mass K N d 1)=y
      norm_num at e1
      have hh := (div_eq_iff hmass1.ne').mp e1
      change _ = (((d:ℝ)-1)/2)*y*_ at hh
      apply (div_eq_iff (mul_pos (show 0<(d:ℝ)-1 by linarith) hmass1).ne').mpr
      nlinarith only [hh]
  rw [hz]
  exact he

end Asymptotics.HyperFaceRecoveryChart
end
