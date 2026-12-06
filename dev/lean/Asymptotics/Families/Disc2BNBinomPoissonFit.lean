module

public import Asymptotics.Families.Disc2BNBinomPoissonZero
public import Asymptotics.Families.RateupMeshTransfer
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.Disc2BNBinomPoissonZero
import all Asymptotics.Face.NBinomUnconditional
import all Asymptotics.Families.PoissonCornerCellConsistency
import all Asymptotics.Families.RateupHyperFaceScore
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2BNBinomPoissonFit
open Disc2BNBinomPoissonZero (zeroPoly stepPoly cellPoly)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "NB" => Face.NBinom.logDensity

noncomputable def productCoeff (M : ℝ) (k : ℕ) :=
  M^3/6-M^2/2+∑ j∈Finset.range k,((j:ℝ)^2-j*M)

theorem product_poly (M : ℝ) (k : ℕ) :
    productCoeff M k=(k:ℝ)^3/3+(-1/2-M/2)*(k:ℝ)^2+(1/6+M/2)*k+M^3/6-M^2/2 := by
  unfold productCoeff
  rw [Finset.sum_sub_distrib,← Finset.sum_mul,← RateupHyperFaceScore.squareSum_nat,
    RateupHyperFaceScore.sum_nat_cast]
  unfold RateupHyperFaceScore.squareSum
  rw [RateupHyperFaceScore.falling_two,RateupHyperFaceScore.falling_three]
  ring

theorem product_moments {μ : ℝ} (hμ : 0<μ) :
    Integrable (productCoeff μ) (poissonMeasure μ.toNNReal) ∧
    (∫ k,productCoeff μ k ∂poissonMeasure μ.toNNReal)=0 := by
  have he : productCoeff μ=fun k : ℕ ↦ 0*(k:ℝ)^4+(1/3)*(k:ℝ)^3+
      (-1/2-μ/2)*(k:ℝ)^2+(1/6+μ/2)*k+(μ^3/6-μ^2/2) := by
    ext k; rw [product_poly]; ring
  rw [he]
  refine ⟨Face.NBinom.poly_integrable _ _ _ _ _ _,?_⟩
  rw [Face.NBinom.poly_integral,Real.coe_toNNReal _ hμ.le]
  ring

theorem cellPoly_split (M c w : ℝ) (k : ℕ) :
    cellPoly M c w k=cellPoly M c 0 k+w*productCoeff M k := by
  have hstep (j : ℕ) : stepPoly M c w j=stepPoly M c 0 j+w*((j:ℝ)^2-j*M) := by unfold stepPoly; ring
  unfold cellPoly productCoeff
  simp_rw [hstep,Finset.sum_add_distrib,← Finset.mul_sum]
  unfold zeroPoly
  ring

theorem neglog_remainder {M c : ℝ} (hM : 0<M) (hc : 0<c) (hsmall : M*c≤1/2) :
    |log (1-M*c)/c+M+M^2*c/2+M^3*c^2/3|≤2*M^4*c^3 := by
  have h0 : 0≤M*c := by positivity
  have H := Real.abs_log_sub_add_sum_range_le (x:=M*c)
    (show |M*c|<1 by rw [abs_of_nonneg h0]; linarith) 3
  rw [abs_of_nonneg h0] at H
  norm_num [Finset.sum_range_succ] at H
  have H' : (M*c)^4/(1-M*c)≤2*(M*c)^4 := by
    apply (div_le_iff₀ (show 0<1-M*c by linarith)).mpr
    nlinarith [mul_nonneg (pow_nonneg h0 4) (show 0≤1-2*M*c by linarith)]
  have h := H.trans H'
  have he : log (1-M*c)/c+M+M^2*c/2+M^3*c^2/3=
      ((M*c)^3/3+(M*c)^2/2+M*c+log (1-M*c))/c := by field_simp; ring
  rw [he,abs_div,abs_of_pos hc]
  apply (div_le_iff₀ hc).mpr
  convert h using 1 <;> ring

/-- Matching the first ratio and sum of inverse labels with a negative
binomial removes the common two-dimensional likelihood terms. -/
theorem nb_cell_remainder {M c B : ℝ} (hM : 0<M) (hMB : M≤B) (hc : 0≤c)
    (hsmall : M*c≤1/2) (k : ℕ) :
    |NB k (WithLp.toLp 2 ![M/(1-M*c),c])-cellPoly M c 0 k|≤
      (2*B^4+(k:ℝ)^4/3)*c^3 := by
  have hden : 0<1-M*c := by linarith
  have he : ∑ j∈Finset.range k,log ((j:ℝ)+1)=log (k.factorial:ℝ) := by
    induction k with
    | zero => simp
    | succ k ih =>
      rw [Finset.sum_range_succ,ih,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,
        log_mul (by positivity : (k:ℝ)+1≠0) (by positivity : (k.factorial:ℝ)≠0)]
      ring
  rcases hc.eq_or_lt with hz|hc'
  · simp only [← hz, mul_zero,sub_zero,div_one,zero_pow (by decide : (3:ℕ)≠0),mul_zero,abs_nonpos_iff]
    unfold Face.NBinom.logDensity cellPoly zeroPoly stepPoly
    simp [Finset.sum_sub_distrib,he]
    ring
  have hlog : NB k (WithLp.toLp 2 ![M/(1-M*c),c])=
      log (1-M*c)/c+(k:ℝ)*log M-log (k.factorial:ℝ)+∑ j∈Finset.range k,log (1+j*c) := by
    unfold Face.NBinom.logDensity
    change (if c=0 then (k:ℝ)*log (M/(1-M*c))-log (k.factorial:ℝ)-M/(1-M*c) else
      (k:ℝ)*log (M/(1-M*c))-log (k.factorial:ℝ)+∑ j∈Finset.range k,log (1+j*c)-
        ((k:ℝ)+c⁻¹)*log (1+c*(M/(1-M*c))))=_
    rw [if_neg hc'.ne',show 1+c*(M/(1-M*c))=(1-M*c)⁻¹ by field_simp [hden.ne',show 1-c*M≠0 by rw [mul_comm c M]; exact hden.ne'] <;> ring,
      log_inv,log_div hM.ne' hden.ne']
    ring
  let e (j : ℕ) := log (1+(j:ℝ)*c)-(j:ℝ)*c+((j:ℝ)*c)^2/2
  have hE (j : ℕ) := Face.NBinom.log_quadratic_remainder (show 0≤(j:ℝ)*c by positivity)
  have he0 : 0≤∑ j∈Finset.range k,e j := Finset.sum_nonneg fun j _ ↦ (hE j).1
  have he1 : ∑ j∈Finset.range k,e j≤(k:ℝ)^4*c^3/3 := by
    calc
      _≤∑ j∈Finset.range k,((k:ℝ)*c)^3/3 := by
        apply Finset.sum_le_sum
        intro j hj
        apply (hE j).2.trans
        gcongr
        exact_mod_cast (Finset.mem_range.mp hj).le
      _= _ := by simp; ring
  have hident : NB k (WithLp.toLp 2 ![M/(1-M*c),c])-cellPoly M c 0 k=
      (log (1-M*c)/c+M+M^2*c/2+M^3*c^2/3)+∑ j∈Finset.range k,e j := by
    rw [hlog]
    unfold cellPoly zeroPoly stepPoly e
    simp only [mul_zero,add_zero,Finset.sum_add_distrib,Finset.sum_sub_distrib]
    simp only [mul_pow,← Finset.sum_mul,Finset.sum_const,Finset.card_range,nsmul_eq_mul,he,← Finset.sum_div]
    ring
  rw [hident]
  have H := neglog_remainder hM hc' hsmall
  have H' : 2*M^4*c^3≤2*B^4*c^3 := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hM.le hMB 4) (by norm_num)) (by positivity)
  refine (abs_add_le _ _).trans ?_
  rw [abs_of_nonneg he0]
  linarith only [H,H',he1]

theorem finite_comparison {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ r a b : ℝ,0<r → 0<a → r≤b →
      let M := r*b/(a+r+b)
      let c := r⁻¹+b⁻¹
      M≤B → c≤1 → M*c≤1/2 → ∀ k : ℕ,
      |BNBinomOrdered.logDensity k (r,a,b)-
        NB k (WithLp.toLp 2 ![M/(1-M*c),c])-(r⁻¹*b⁻¹)*productCoeff M k|≤
        (D+(k:ℝ)^4*(3+B^3)/3+(k:ℝ)^3*B^2/2)*c^3 := by
  obtain ⟨D,hD,hC⟩ := Disc2BNBinomPoissonZero.cell_expansion hB
  refine ⟨D+2*B^4,by positivity,?_⟩
  intro r a b hr ha hrb M c hM hc hMc k
  have hb : 0<b := hr.trans_le hrb
  have hc0 : 0≤c := by unfold c; positivity
  have hm : 0<M := by unfold M; positivity
  have H := hC r a b hr ha hrb hM hc hMc k
  have H' := nb_cell_remainder hm hM hc0 hMc k
  have he : BNBinomOrdered.logDensity k (r,a,b)-NB k (WithLp.toLp 2 ![M/(1-M*c),c])-
      (r⁻¹*b⁻¹)*productCoeff M k=
      (BNBinomOrdered.logDensity k (r,a,b)-cellPoly M c (r⁻¹*b⁻¹) k)-
      (NB k (WithLp.toLp 2 ![M/(1-M*c),c])-cellPoly M c 0 k) := by
    rw [cellPoly_split M c (r⁻¹*b⁻¹) k]
    ring
  rw [he]
  apply (abs_sub _ _).trans
  change |BNBinomOrdered.logDensity k (r,a,b)-cellPoly M c (r⁻¹*b⁻¹) k|≤_ at H
  linarith only [H,H']


abbrev Parameter := ℝ×ℝ×ℝ

/-- The first coordinate is the mean of the matching NB law, rather
than the finite beta-NB expectation. The other two are reciprocal
shape labels, ordered so the first original shape is the smaller. -/
def domain : Set Parameter := {p | 0<p.1 ∧ 0≤p.2.2 ∧ p.2.2≤p.2.1}

noncomputable def effective (p : Parameter) : V := WithLp.toLp 2 ![p.1,p.2.1+p.2.2]
noncomputable def M (p : Parameter) := p.1/(1+p.1*(p.2.1+p.2.2))
noncomputable def physical (p : Parameter) : BNBinomOrdered.Parameter :=
  (p.2.1⁻¹,(p.1*p.2.1*p.2.2)⁻¹,p.2.2⁻¹)

noncomputable def logDensity (k : ℕ) (p : Parameter) :=
  if p.2.2=0 then NB k (effective p) else BNBinomOrdered.logDensity k (physical p)

noncomputable def mass (p : Parameter) (k : ℕ) := exp (logDensity k p)

theorem effective_mem {p : Parameter} (hp : p∈domain) : effective p∈Face.NBinom.domain :=
  ⟨hp.1,add_nonneg (hp.2.1.trans hp.2.2) hp.2.1⟩

theorem physical_mem {p : Parameter} (hp : p∈domain) (hv : p.2.2≠0) :
    physical p∈BNBinomOrdered.domain := by
  have hv' := lt_of_le_of_ne hp.2.1 hv.symm
  have hu := hv'.trans_le hp.2.2
  have hθ : 0<p.1 := hp.1
  exact ⟨inv_pos.mpr hu,inv_pos.mpr (by positivity),
    (inv_le_inv₀ hu hv').mpr hp.2.2⟩

theorem physical_M {p : Parameter} (hp : p∈domain) (hv : p.2.2≠0) :
    (physical p).1*(physical p).2.2/((physical p).2.1+(physical p).1+(physical p).2.2)=M p := by
  have hv' := lt_of_le_of_ne hp.2.1 hv.symm
  have hu := hv'.trans_le hp.2.2
  have hθ : 0<p.1 := hp.1
  have hD : 0<1+p.1*(p.2.1+p.2.2) := by positivity
  have hd : 0<(physical p).2.1+(physical p).1+(physical p).2.2 := by
    have h := physical_mem hp hv; exact add_pos (add_pos h.2.1 h.1) (h.1.trans_le h.2.2)
  unfold physical M at *
  dsimp only at *
  field_simp [hθ.ne',hu.ne',hv,hD.ne',hd.ne']
  <;> ring

theorem M_mean {p : Parameter} (hp : p∈domain) :
    M p/(1-M p*(p.2.1+p.2.2))=p.1 := by
  have hθ : 0<p.1 := hp.1
  have hc : 0≤p.2.1+p.2.2 := add_nonneg (hp.2.1.trans hp.2.2) hp.2.1
  have hD : 0<1+p.1*(p.2.1+p.2.2) := by positivity
  have he : 1-M p*(p.2.1+p.2.2)=(1+p.1*(p.2.1+p.2.2))⁻¹ := by unfold M; field_simp; ring
  rw [he]
  unfold M
  field_simp

theorem M_pos {p : Parameter} (hp : p∈domain) : 0<M p := by
  have hθ : 0<p.1 := hp.1
  have hc : 0≤p.2.1+p.2.2 := add_nonneg (hp.2.1.trans hp.2.2) hp.2.1
  unfold M; positivity

theorem M_bound {p : Parameter} (hp : p∈domain) : M p≤p.1 := by
  have hθ : 0<p.1 := hp.1
  have hc : 0≤p.2.1+p.2.2 := add_nonneg (hp.2.1.trans hp.2.2) hp.2.1
  unfold M
  apply (div_le_iff₀ (by positivity : 0<1+p.1*(p.2.1+p.2.2))).mpr
  nlinarith [mul_nonneg (sq_nonneg p.1) hc]

theorem mass_normalized {p : Parameter} (hp : p∈domain) : HasSum (mass p) 1 := by
  change HasSum (fun k ↦ exp (logDensity k p)) 1
  by_cases hv : p.2.2=0
  · simp_rw [logDensity,if_pos hv]
    exact Face.NBinom.mass_normalized (effective_mem hp)
  · simp_rw [logDensity,if_neg hv,BNBinomOrdered.exp_logDensity (physical_mem hp hv)]
    exact BNBinomOrdered.mass_normalized (physical_mem hp hv)

theorem truth_mass {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    mass (μ,0,0) k=(poissonMeasure μ.toNNReal).real {k} := by
  rw [poissonMeasure_real_singleton]
  unfold mass logDensity effective Face.NBinom.logDensity
  norm_num [exp_sub,exp_nat_mul,exp_log hμ,exp_log (by positivity : (0:ℝ)<k.factorial),Real.coe_toNNReal _ hμ.le]
  rw [exp_neg]
  ring

theorem chart_ratios {p : Parameter} (hp : p∈domain) :
    mass p 1/mass p 0=M p ∧
      2*mass p 2/mass p 1=BNBinomPoissonCorner.step (M p) p.2.1 p.2.2 1 := by
  by_cases hv : p.2.2=0
  · have h1 := Face.NBinom.mass_ratio_one (effective_mem hp)
    have h2 := Face.NBinom.mass_ratio_two (effective_mem hp)
    change (exp (NB 1 (effective p)))/(exp (NB 0 (effective p)))=_ at h1
    change (exp (NB 2 (effective p)))/(exp (NB 1 (effective p)))=_ at h2
    have he : (effective p) 0=p.1 := rfl
    have he' : (effective p) 1=p.2.1+p.2.2 := rfl
    rw [he,he'] at h1 h2
    simp only [mass,logDensity,hv,if_true]
    constructor
    · unfold M; rw [h1]; ring
    · rw [show 2*exp (NB 2 (effective p))/exp (NB 1 (effective p))=
        2*(exp (NB 2 (effective p))/exp (NB 1 (effective p))) by ring,h2]
      unfold BNBinomPoissonCorner.step M
      simp [hv]
      have hθ : 0<p.1 := hp.1
      have hu : 0≤p.2.1 := hp.2.1.trans hp.2.2
      field_simp (disch := positivity) <;> ring
  · have hp' := physical_mem hp hv
    have h1 := BNBinomOrdered.step_eq hp' 0
    have h2 := BNBinomOrdered.step_eq hp' 1
    simp only [Nat.cast_zero,zero_add,add_zero,one_mul,BNBinomOrdered.step] at h1
    rw [physical_M hp hv] at h1
    have h3 := BNBinomPoissonCorner.step_actual hp'.1 hp'.2.1 (hp'.1.trans_le hp'.2.2) 1
    rw [physical_M hp hv] at h3
    simp only [physical,inv_inv] at h3
    norm_num at h2
    change BNBinomOrdered.step (physical p) 1=BNBinomPoissonCorner.step (M p) p.2.1 p.2.2 1 at h3
    simp only [mass,logDensity,hv,if_false,BNBinomOrdered.exp_logDensity hp']
    refine ⟨h1,?_⟩
    rw [← h3]
    exact h2

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    Consistent P (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ) := by
  have hμ' : 0<μ.toNNReal := Real.toNNReal_pos.mpr hμ
  have hf : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,mass (z.estimate n w) (s.obs i w))<
      ∏ i∈Finset.range n,(poissonMeasure μ.toNNReal).real {s.obs i w}}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw h
    have H : sampleLogLikelihood s logDensity n w (μ,0,0)≤
        sampleLogLikelihood s logDensity n w (z.estimate n w) :=
      h.2 (show (μ,0,0)∈domain from ⟨hμ,le_rfl,le_rfl⟩)
    unfold sampleLogLikelihood at H
    change (∏ i∈Finset.range n,mass (z.estimate n w) (s.obs i w))<
      ∏ i∈Finset.range n,(poissonMeasure μ.toNNReal).real {s.obs i w} at hw
    simp_rw [← truth_mass hμ] at hw
    unfold mass at hw
    rw [← exp_sum,← exp_sum] at hw
    exact (not_lt_of_ge (exp_le_exp.mpr H)) hw
  obtain ⟨h1,h2⟩ := PoissonCornerCellConsistency.bnbinom_chart_consistent μ.toNNReal hμ' s
    (fun n w k ↦ mass (z.estimate n w) k) (fun n w ↦ ⟨fun _ ↦ (exp_pos _).le,mass_normalized (hz n w)⟩) hf
    (fun n w ↦ M (z.estimate n w)) (fun n w ↦ (z.estimate n w).2.1) (fun n w ↦ (z.estimate n w).2.2)
    (fun n w ↦ by
      let p := z.estimate n w
      have hp := hz n w
      have hc : 0≤p.2.1+p.2.2 := add_nonneg (hp.2.1.trans hp.2.2) hp.2.1
      have hθ : 0<p.1 := hp.1
      refine ⟨M_pos hp,hp.2.1.trans hp.2.2,hp.2.1,?_,(chart_ratios hp).1,(chart_ratios hp).2⟩
      unfold M
      rw [div_mul_eq_mul_div]
      exact (div_le_one (by positivity)).mpr (by linarith))
  rw [Real.coe_toNNReal _ hμ.le] at h1
  have H := PoissonCornerCellConsistency.pair_consistent h1 h2
  let g (q : ℝ×ℝ) : V := WithLp.toLp 2 ![q.1/(1-q.1*q.2),q.2]
  have hg : ContinuousAt g (μ,0) := by
    unfold g
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    fin_cases i
    · change ContinuousAt (fun q : ℝ×ℝ ↦ q.1/(1-q.1*q.2)) (μ,0)
      fun_prop (disch := simp)
    · exact continuous_snd.continuousAt
  have HC := PoissonCornerCellConsistency.continuous_consistent (f:=g) hg H
  have he (n : ℕ) (w : Ω) : g (M (z.estimate n w),(z.estimate n w).2.1+(z.estimate n w).2.2)=effective (z.estimate n w) := by
    ext i; fin_cases i
    · exact M_mean (hz n w)
    · rfl
  have h0 : g (μ,0)=Face.NBinom.truth μ := by ext i; fin_cases i <;> simp [g,Face.NBinom.truth]
  simp_rw [he,h0] at HC
  exact HC


noncomputable def envelope (B D : ℝ) (k : ℕ) :=
  D+(k:ℝ)^4*(3+B^3)/3+(k:ℝ)^3*B^2/2+(1+B^2)*(B^2/2+B+(k:ℝ)^2/2)

theorem envelope_integrable (μ B D : ℝ) : Integrable (envelope B D) (poissonMeasure μ.toNNReal) := by
  have H := Face.NBinom.poly_integrable μ.toNNReal ((3+B^3)/3) (B^2/2) ((1+B^2)/2) 0
    (D+(1+B^2)*(B^2/2+B))
  convert H using 1
  ext k
  unfold envelope
  ring

theorem product_difference {M μ B : ℝ} (hM : 0<M) (hμ : 0<μ) (hMB : M≤B) (hμB : μ≤B) (k : ℕ) :
    |productCoeff M k-productCoeff μ k|≤|M-μ| *(B^2/2+B+(k:ℝ)^2/2) := by
  have hB : 0<B := hM.trans_le hMB
  have he : productCoeff M k-productCoeff μ k=(M-μ)*
      ((M^2+M*μ+μ^2)/6-(M+μ)/2-((k:ℝ)^2-k)/2) := by
    rw [product_poly,product_poly]
    ring
  rw [he,abs_mul]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  have h1 : (M^2+M*μ+μ^2)/6≤B^2/2 := by
    have H := pow_le_pow_left₀ hM.le hMB 2
    have H' := pow_le_pow_left₀ hμ.le hμB 2
    have H'' := mul_le_mul hMB hμB hμ.le hB.le
    nlinarith only [H,H',H'']
  have h2 : (M+μ)/2≤B := by linarith
  have h3 : 0≤((k:ℝ)^2-k)/2 := by
    rcases Nat.eq_zero_or_pos k with h|h
    · simp [h]
    · have H : (1:ℝ)≤k := by exact_mod_cast h
      nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) k) (sub_nonneg.mpr H)]
  have H := (abs_sub ((M^2+M*μ+μ^2)/6-(M+μ)/2) (((k:ℝ)^2-k)/2)).trans (add_le_add (abs_sub ((M^2+M*μ+μ^2)/6) ((M+μ)/2)) le_rfl)
  rw [abs_of_nonneg (by positivity : 0≤(M^2+M*μ+μ^2)/6),
    abs_of_nonneg (by positivity : 0≤(M+μ)/2),abs_of_nonneg h3] at H
  linarith [Nat.cast_nonneg (α:=ℝ) k]

theorem chart_comparison {μ : ℝ} (hμ : 0<μ) :
    ∃ D : ℝ,0≤D ∧ ∀ p∈domain,∀ R : ℝ,
      0≤R → R≤min 1 (1/(2*(μ+1))) →
      |p.1-μ|≤R → p.2.1+p.2.2≤R → ∀ k : ℕ,
      |logDensity k p-NB k (effective p)-(p.2.1*p.2.2)*productCoeff μ k|≤
        envelope (μ+1) D k*R^3 := by
  let B := μ+1
  have hB : 0<B := by unfold B; positivity
  obtain ⟨D,hD,hcomp⟩ := finite_comparison hB
  refine ⟨D,hD,?_⟩
  intro p hp R hR hsmall hθ hc k
  let c := p.2.1+p.2.2
  let w := p.2.1*p.2.2
  have hθ0 : 0<p.1 := hp.1
  have hu : 0≤p.2.1 := hp.2.1.trans hp.2.2
  have hv : 0≤p.2.2 := hp.2.1
  have hc0 : 0≤c := add_nonneg hu hv
  have hw : 0≤w := mul_nonneg hu hv
  have hwc : w≤c^2 := by unfold w c; nlinarith [sq_nonneg p.2.1,sq_nonneg p.2.2,hw]
  have hR1 := hsmall.trans (min_le_left _ _)
  have hθB : p.1≤B := by unfold B; linarith [(abs_le.mp hθ).2]
  have hM := M_pos hp
  have hMB := (M_bound hp).trans hθB
  have hc1 : c≤1 := hc.trans hR1
  have hMc : M p*c≤1/2 := by
    have H := mul_le_mul hMB hc hc0 hB.le
    have H' := (le_div_iff₀ (show 0<2*B by positivity)).mp (hsmall.trans (min_le_right _ _))
    dsimp [B] at H H'
    linarith
  have hEnv : 0≤envelope B D k := by unfold envelope; positivity
  by_cases hz : p.2.2=0
  · rw [logDensity,if_pos hz]
    have he : w=0 := by unfold w; rw [hz,mul_zero]
    change |NB k (effective p)-NB k (effective p)-w*productCoeff μ k|≤_
    rw [he]
    simp
    exact mul_nonneg hEnv (by positivity)
  have hp' := physical_mem hp hz
  have H := hcomp (physical p).1 (physical p).2.1 (physical p).2.2 hp'.1 hp'.2.1 hp'.2.2
  dsimp only at H
  rw [physical_M hp hz] at H
  have H' : (physical p).1⁻¹=p.2.1 := by simp [physical]
  have H'' : (physical p).2.2⁻¹=p.2.2 := by simp [physical]
  rw [H',H''] at H
  have H₁ := H hMB hc1 hMc k
  rw [show M p/(1-M p*c)=p.1 from M_mean hp] at H₁
  rw [logDensity,if_neg hz]
  change |BNBinomOrdered.logDensity k (physical p)-NB k (effective p)-w*productCoeff μ k|≤_
  have he : BNBinomOrdered.logDensity k (physical p)-NB k (effective p)-w*productCoeff μ k=
      (BNBinomOrdered.logDensity k (physical p)-NB k (effective p)-w*productCoeff (M p) k)+
      w*(productCoeff (M p) k-productCoeff μ k) := by ring
  rw [he]
  have hMdiff : |M p-μ|≤(1+B^2)*R := by
    have hD : 0<1+p.1*c := by positivity
    have H : p.1-M p≤B^2*R := by
      unfold M
      change p.1-p.1/(1+p.1*c)≤B^2*R
      have he : p.1-p.1/(1+p.1*c)=p.1^2*c/(1+p.1*c) := by field_simp; ring
      rw [he]
      have H : p.1^2*c/(1+p.1*c)≤p.1^2*c := by
        apply (div_le_iff₀ hD).mpr
        nlinarith [mul_nonneg (sq_nonneg p.1) (mul_nonneg hc0 (mul_nonneg hθ0.le hc0))]
      exact H.trans (mul_le_mul (pow_le_pow_left₀ hθ0.le hθB 2) hc hc0 (by positivity))
    have he : M p-μ=(M p-p.1)+(p.1-μ) := by ring
    rw [he]
    have H' := (abs_add_le (M p-p.1) (p.1-μ)).trans (add_le_add (by rwa [abs_of_nonpos (sub_nonpos.mpr (M_bound hp)),neg_sub]) hθ)
    linarith
  have hF := product_difference hM hμ hMB (show μ≤B by unfold B; linarith) k
  have hF' : |w*(productCoeff (M p) k-productCoeff μ k)|≤
      (1+B^2)*(B^2/2+B+(k:ℝ)^2/2)*R^3 := by
    rw [abs_mul,abs_of_nonneg hw]
    calc
      _≤w*(|M p-μ| *(B^2/2+B+(k:ℝ)^2/2)) := mul_le_mul_of_nonneg_left hF hw
      _≤R^2*((1+B^2)*R*(B^2/2+B+(k:ℝ)^2/2)) := by
        apply mul_le_mul (hwc.trans (pow_le_pow_left₀ hc0 hc 2)) _ (by positivity) (by positivity)
        exact mul_le_mul_of_nonneg_right hMdiff (by positivity)
      _=_ := by ring
  have hG : |BNBinomOrdered.logDensity k (physical p)-NB k (effective p)-w*productCoeff (M p) k|≤
      (D+(k:ℝ)^4*(3+B^3)/3+(k:ℝ)^3*B^2/2)*R^3 := by
    apply H₁.trans
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hc0 hc 3) (by positivity)
  refine (abs_add_le _ _).trans ?_
  unfold envelope
  linarith only [hG,hF']


open Face

noncomputable def X (μ : ℝ) (p : Parameter) (n : ℕ) : V :=
  scale n • (effective p-Face.NBinom.truth μ)

noncomputable def contrastAt {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal)) (n : ℕ) (w : Ω) (p : Parameter) :=
  sampleLogLikelihood s logDensity n w (μ,0,0)-sampleLogLikelihood s logDensity n w p

noncomputable def totalEnvelope (μ D : ℝ) (k : ℕ) :=
  envelope (μ+1) D k+Face.NBinom.remainderEnvelope μ k

theorem sample_bound {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {D : ℝ} (hD : 0≤D)
    (hcomp : ∀ p∈domain,∀ R : ℝ,0≤R → R≤min 1 (1/(2*(μ+1))) →
      |p.1-μ|≤R → p.2.1+p.2.2≤R → ∀ k : ℕ,
      |logDensity k p-NB k (effective p)-(p.2.1*p.2.2)*productCoeff μ k|≤envelope (μ+1) D k*R^3)
    {n : ℕ} (hn : 0<n) (w : Ω) {p : Parameter} (hp : p∈domain)
    (hsmall : ‖effective p-Face.NBinom.truth μ‖≤min (min 1 (μ/2)) (1/(2*(μ+1)))) :
    |contrastAt s n w p-criterion (Face.NBinom.information μ)
      (normalizedScore s (Face.NBinom.score μ) n w) (X μ p n)|≤
      ‖X μ p n‖^2*(Face.NBinom.hessianError s n w+|empiricalMean s (productCoeff μ) n w|+
        ‖effective p-Face.NBinom.truth μ‖*empiricalMean s (totalEnvelope μ D) n w) := by
  let R := ‖effective p-Face.NBinom.truth μ‖
  let c := p.2.1+p.2.2
  let b := p.2.1*p.2.2
  let h := X μ p n
  have hsc := scale_pos n
  have hsc2 : (scale n)^2=(n:ℝ) := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hR : 0≤R := norm_nonneg _
  have hnorm : ‖h‖=scale n*R := by unfold h X R; rw [norm_smul,Real.norm_of_nonneg hsc.le]
  have hd : |p.1-μ|≤R := PiLp.norm_apply_le (effective p-Face.NBinom.truth μ) 0
  have hc0 : 0≤c := add_nonneg (hp.2.1.trans hp.2.2) hp.2.1
  have hc : c≤R := by
    have H := PiLp.norm_apply_le (effective p-Face.NBinom.truth μ) 1
    change ‖c-0‖≤R at H
    rw [sub_zero,Real.norm_of_nonneg hc0] at H
    exact H
  have hb : 0≤b := mul_nonneg (hp.2.1.trans hp.2.2) hp.2.1
  have hb' : b≤R^2 := by
    have H : b≤c^2 := by unfold b c; nlinarith [sq_nonneg p.2.1,sq_nonneg p.2.2,hb]
    exact H.trans (pow_le_pow_left₀ hc0 hc 2)
  have heq : localMap (Face.NBinom.truth μ) n h=effective p := by
    unfold h X
    rw [localMap_apply,smul_smul,inv_mul_cancel₀ hsc.ne',one_smul,add_comm,sub_add_cancel]
  have hloc : h∈localDomain Face.NBinom.domain (Face.NBinom.truth μ) n := by
    change localMap (Face.NBinom.truth μ) n h∈Face.NBinom.domain
    rw [heq]
    exact effective_mem hp
  have hsmall' : ‖h‖/scale n≤min 1 (μ/2) := by rw [hnorm,mul_div_cancel_left₀ _ hsc.ne']; exact hsmall.trans (min_le_left _ _)
  have H := Face.NBinom.sample_remainder hμ s hn w h hloc hsmall'
  rw [hnorm,mul_div_cancel_left₀ _ hsc.ne'] at H
  have htruth (k : ℕ) : logDensity k (μ,0,0)=NB k (Face.NBinom.truth μ) := by simp [logDensity,effective,Face.NBinom.truth]
  let L := sampleLogLikelihood s logDensity n w p
  let N := sampleLogLikelihood s NB n w (effective p)
  let F := empiricalMean s (productCoeff μ) n w
  let E₁ := empiricalMean s (envelope (μ+1) D) n w
  let E₂ := empiricalMean s (Face.NBinom.remainderEnvelope μ) n w
  have Hdiff : |L-N-(n:ℝ)*b*F|≤(n:ℝ)*R^3*E₁ := by
    have he : (n:ℝ)*b*F=b*∑ i∈Finset.range n,productCoeff μ (s.obs i w) := by
      unfold F empiricalMean
      rw [smul_eq_mul]; field_simp [hnR.ne']
    rw [he]
    unfold L N sampleLogLikelihood
    rw [Finset.mul_sum,← Finset.sum_sub_distrib,← Finset.sum_sub_distrib]
    have H' := Finset.abs_sum_le_sum_abs (s:=Finset.range n)
      (f:=fun i ↦ logDensity (s.obs i w) p-NB (s.obs i w) (effective p)-b*productCoeff μ (s.obs i w))
    apply H'.trans
    have heR : R≤min 1 (1/(2*(μ+1))) := le_min (hsmall.trans ((min_le_left _ _).trans (min_le_left _ _)))
      (hsmall.trans (min_le_right _ _))
    have H'' := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hcomp p hp R hR heR hd hc (s.obs i w))
    apply H''.trans_eq
    rw [← Finset.sum_mul]
    unfold E₁ empiricalMean
    rw [smul_eq_mul]; field_simp [hnR.ne']
  have Hdiff' : |L-N|≤(n:ℝ)*R^2*|F|+(n:ℝ)*R^3*E₁ := by
    have he : L-N=(L-N-(n:ℝ)*b*F)+(n:ℝ)*b*F := by ring
    rw [he]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul,abs_of_pos hnR,abs_of_nonneg hb]
    have H' := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hb' hnR.le) (abs_nonneg F)
    linarith only [Hdiff,H']
  let Q := criterion (Face.NBinom.information μ) (normalizedScore s (Face.NBinom.score μ) n w) h
  have he : contrastAt s n w p-Q=(contrast s NB (Face.NBinom.truth μ) n w h-Q)-(L-N) := by
    unfold contrastAt contrast L N
    rw [heq]
    unfold sampleLogLikelihood
    simp_rw [htruth]
    ring
  change |contrastAt s n w p-Q|≤_
  rw [he]
  apply (abs_sub _ _).trans
  have H₀ : |contrast s NB (Face.NBinom.truth μ) n w h-Q|≤
      (n:ℝ)*R^2*(Face.NBinom.hessianError s n w+R*E₂) := by
    have H' := H
    rw [mul_pow,hsc2] at H'
    exact H'
  rw [hnorm,mul_pow,hsc2]
  have heEnv : empiricalMean s (totalEnvelope μ D) n w=E₁+E₂ := by
    unfold totalEnvelope E₁ E₂ empiricalMean
    simp only [Finset.sum_add_distrib,smul_add]
  rw [heEnv]
  linarith only [H₀,Hdiff']


/-- Uniform relative LAN on a physical collar, including both NB
boundary labels and arbitrarily asymmetric finite shape paths. -/
theorem relative_event {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {ε : ℝ} (hε : 0<ε) :
    ∃ r>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ p∈domain,‖effective p-Face.NBinom.truth μ‖≤r →
        |contrastAt s n w p-criterion (Face.NBinom.information μ)
          (normalizedScore s (Face.NBinom.score μ) n w) (X μ p n)|≤ε*‖X μ p n‖^2 := by
  obtain ⟨D,hD,hcomp⟩ := chart_comparison hμ
  let F := empiricalMean s (productCoeff μ)
  let E := empiricalMean s (totalEnvelope μ D)
  let H := Face.NBinom.hessianError s
  let m := ∫ k,totalEnvelope μ D k ∂poissonMeasure μ.toNNReal
  let B := |m|+1
  have hB : 0<B := by unfold B; positivity
  have hF : TendstoInMeasure P F atTop (fun _ ↦ 0) := by
    have hh := s.empiricalMean_tendsto_ae Measurable.of_discrete (product_moments hμ).1
    rw [(product_moments hμ).2] at hh
    exact tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable) hh
  have hE : TendstoInMeasure P E atTop (fun _ ↦ m) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae Measurable.of_discrete ((envelope_integrable μ (μ+1) D).add
        (Face.NBinom.quadratic_moments hμ).2.2.2.1))
  have hH := Face.NBinom.hessian_error_lln hμ s
  have hF' := tendstoInMeasure_iff_norm.mp hF (ε/4) (by positivity)
  have hH' := tendstoInMeasure_iff_norm.mp hH (ε/4) (by positivity)
  have hE' := tendstoInMeasure_iff_norm.mp hE 1 one_pos
  let A (n : ℕ) := {w | ε/4≤‖H n w-0‖}
  let C (n : ℕ) := {w | ε/4≤‖F n w-0‖}
  let T (n : ℕ) := {w | 1≤‖E n w-m‖}
  let G (n : ℕ) := (A n∪C n∪T n)ᶜ
  let r := min (min (min 1 (μ/2)) (1/(2*(μ+1)))) (ε/(2*B))
  have hr : 0<r := lt_min (lt_min (lt_min one_pos (half_pos hμ)) (by positivity)) (by positivity)
  refine ⟨r,hr,G,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hH'.add hF').add hE') (Eventually.of_forall fun _ ↦ bot_le) ?_
    exact Eventually.of_forall fun n ↦ by
      unfold G
      rw [compl_compl]
      exact (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
  intro n w hn hw p hp hpR
  have hw' : w∉A n∪C n∪T n := hw
  simp only [mem_union,not_or,A,C,T,mem_setOf_eq,sub_zero,Real.norm_eq_abs,not_le] at hw'
  have hH0 : H n w<ε/4 := (le_abs_self _).trans_lt hw'.1.1
  have hF0 : |F n w|<ε/4 := hw'.1.2
  have hE0 : E n w≤B := by unfold B; linarith [(abs_lt.mp hw'.2).2,le_abs_self m]
  have hR : ‖effective p-Face.NBinom.truth μ‖≤min (min 1 (μ/2)) (1/(2*(μ+1))) :=
    hpR.trans (min_le_left _ _)
  have Hbound := sample_bound hμ s hD hcomp hn w hp hR
  refine Hbound.trans ?_
  rw [mul_comm ε]
  apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
  change H n w+|F n w|+‖effective p-Face.NBinom.truth μ‖*E n w≤ε
  have hR' : ‖effective p-Face.NBinom.truth μ‖≤ε/(2*B) := hpR.trans (min_le_right _ _)
  have H' := mul_le_mul_of_nonneg_left hE0 (norm_nonneg (effective p-Face.NBinom.truth μ))
  have H'' := (le_div_iff₀ (show 0<2*B by positivity)).mp hR'
  nlinarith only [hH0,hF0,H',H'']

theorem rootN_tight {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    BoundedInProbability P (rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ)) := by
  let κ := (Face.NBinom.positiveInformation hμ).curvature
  have hκ : 0<κ := (Face.NBinom.positiveInformation hμ).positive
  let U := normalizedScore s (Face.NBinom.score μ)
  let Y := rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ)
  have ht := boundedInProbability_of_limit (Face.NBinom.score_clt hμ s)
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s (show 0<κ/4 by positivity)
  have hcons := tendstoInMeasure_iff_norm.mp (consistent hμ s z hz hfit) r hr
  let C (n : ℕ) := {w | r≤‖effective (z.estimate n w)-Face.NBinom.truth μ‖}
  let F (n : ℕ) := {w | ¬(z.estimate n w∈domain ∧
    IsMaxOn (sampleLogLikelihood s logDensity n w) domain (z.estimate n w))}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (C n)+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hcons).add hfit
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K,hK,hKt⟩ := ht (η/2) hη2
  refine ⟨4*K/κ,by positivity,?_⟩
  filter_upwards [hKt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n htail hbad' hn
  let A := {w | K<‖U n w‖}
  have hU : P (A∪((G n)ᶜ∪C n∪F n))<η := by
    calc
      _≤P A+(P (G n)ᶜ+P (C n)+P (F n)) :=
        (measure_union_le _ _).trans (add_le_add_right
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A∪((G n)ᶜ∪C n∪F n)) ?_).trans_lt hU
  intro w hw
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,C,F,mem_setOf_eq,not_lt,not_le] at hnot
  let p := z.estimate n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have H := hrel n w hn hnot.2.1.1 p (hz n w) hnot.2.1.2.le
  rw [he] at H
  have hmax : contrastAt s n w p≤0 := sub_nonpos.mpr
    (hnot.2.2.2 (show (μ,0,0)∈domain from ⟨hμ,le_rfl,le_rfl⟩))
  have hquad := (Face.NBinom.positiveInformation hμ).lower (Y n w)
  have hlin := (real_inner_le_norm (U n w) (Y n w)).trans
    (mul_le_mul_of_nonneg_right hnot.1 (norm_nonneg _))
  have herror := (abs_le.mp H).1
  have hpos : 0<‖Y n w‖ := (show 0≤4*K/κ by positivity).trans_lt hw
  have H' := mul_lt_mul_of_pos_right ((div_lt_iff₀ hκ).mp hw) hpos
  change κ*‖Y n w‖^2≤_ at hquad
  unfold criterion at herror
  change _≤contrastAt s n w p-(⟪Face.NBinom.information μ (Y n w),Y n w⟫_ℝ/2-⟪U n w,Y n w⟫_ℝ) at herror
  nlinarith only [hmax,hquad,hlin,herror,H']


def cone : Set V := {h | 0≤h 1}

theorem cone_eq {μ : ℝ} (hμ : 0<μ) :
    cone=tangent Face.NBinom.domain (Face.NBinom.truth μ) := by
  rw [Face.NBinom.tangent_eq hμ]
  ext h
  simp [cone,Face.NBinom.normal_inner]

theorem trial_window {μ : ℝ} (hμ : 0<μ) {S : ℝ} (hS : 0<S) :
    ∀ᶠ n : ℕ in atTop,∀ h∈cone,‖h‖≤S →
      ∃ p∈domain,X μ p n=h := by
  have hs : Tendsto scale atTop atTop := by
    refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  filter_upwards [hs.eventually (eventually_gt_atTop (S/μ))] with n hn h hh hnorm
  let p : Parameter := (μ+(scale n)⁻¹*h 0,(scale n)⁻¹*h 1,0)
  have hp : p∈domain := by
    have h0 : |h 0|≤S := (PiLp.norm_apply_le h 0).trans hnorm
    have H : S/scale n<μ := (div_lt_iff₀ (scale_pos n)).mpr (by
      have H := (div_lt_iff₀ hμ).mp hn
      simpa [mul_comm] using H)
    have H' := mul_le_mul_of_nonneg_left (abs_le.mp h0).1 (inv_nonneg.mpr (scale_pos n).le)
    refine ⟨?_,le_rfl,mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh⟩
    change 0<μ+(scale n)⁻¹*h 0
    rw [div_eq_inv_mul] at H
    linarith
  refine ⟨p,hp,?_⟩
  unfold X effective Face.NBinom.truth
  ext i; fin_cases i
  · change scale n*(μ+(scale n)⁻¹*h 0-μ)=h 0
    field_simp [(scale_pos n).ne'] <;> ring
  · change scale n*((scale n)⁻¹*h 1+0-0)=h 1
    field_simp [(scale_pos n).ne'] <;> ring

theorem approximate_fit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    let Y := rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ)
    let U := normalizedScore s (Face.NBinom.score μ)
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(Y n w∈cone ∧
      ∀ v∈cone,‖v‖≤S → criterion (Face.NBinom.information μ) (U n w) (Y n w)≤
        criterion (Face.NBinom.information μ) (U n w) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let Y := rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ)
  let U := normalizedScore s (Face.NBinom.score μ)
  let Q (n : ℕ) (w : Ω) := criterion (Face.NBinom.information μ) (U n w)
  have ht := rootN_tight hμ s z hz hfit
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  let δ := ε/(4*T^2)
  have hδ : 0<δ := by unfold δ; positivity
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s hδ
  let A (n : ℕ) := {w | R<‖Y n w‖}
  let B (n : ℕ) := {w | ¬(z.estimate n w∈domain ∧
    IsMaxOn (sampleLogLikelihood s logDensity n w) domain (z.estimate n w))}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)) atTop (𝓝 0) := by simpa only [add_zero] using hG.add hfit
  have hs : Tendsto scale atTop atTop := by
    refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  filter_upwards [hRt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ),
    hs.eventually (eventually_gt_atTop (T/r)),trial_window hμ hS] with n htail hbad' hn hsmall htrial
  have hU : P (A n∪((G n)ᶜ∪B n))<η := by
    calc
      _≤P (A n)+(P (G n)ᶜ+P (B n)) :=
        (measure_union_le _ _).trans (add_le_add_right (measure_union_le _ _) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A n∪((G n)ᶜ∪B n)) ?_).trans_lt hU
  intro w hfail
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,B,mem_setOf_eq,not_lt] at hnot
  have H (p : Parameter) (hp : p∈domain) (hnorm : ‖X μ p n‖≤T) :
      |contrastAt s n w p-Q n w (X μ p n)|≤ε/4 := by
    have he : ‖X μ p n‖=scale n*‖effective p-Face.NBinom.truth μ‖ := by
      unfold X; rw [norm_smul,Real.norm_of_nonneg (scale_pos n).le]
    have hnear : ‖effective p-Face.NBinom.truth μ‖≤r := by
      have H := (div_lt_iff₀ hr).mp hsmall
      rw [he] at hnorm
      exact (le_of_lt (lt_of_mul_lt_mul_left (lt_of_le_of_lt hnorm (by simpa [mul_comm] using H)) (scale_pos n).le))
    have H := hrel n w hn hnot.2.1 p hp hnear
    refine H.trans ?_
    calc
      _≤δ*T^2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) hδ.le
      _=ε/4 := by unfold δ; field_simp
  let p := z.estimate n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have hX : ‖X μ p n‖≤T := by rw [he]; exact hnot.1.trans (by dsimp [T]; linarith [le_max_left R S])
  have HX := H p (hz n w) hX
  rw [he] at HX
  apply hfail
  constructor
  · change 0≤(Y n w) 1
    change 0≤sqrt (n:ℝ)*(p.2.1+p.2.2-0)
    have hp := hz n w
    rw [sub_zero]
    positivity [hp.2.1,hp.2.1.trans hp.2.2]
  · intro v hv hvs
    obtain ⟨p',hp',he'⟩ := htrial v hv hvs
    have hnorm' : ‖X μ p' n‖≤T := by rw [he']; exact hvs.trans (by dsimp [T]; linarith [le_max_right R S])
    have HV := H p' hp' hnorm'
    rw [he'] at HV
    have hopt : contrastAt s n w p≤contrastAt s n w p' := sub_le_sub_left (hnot.2.2.2 hp') _
    change Q n w (Y n w)≤Q n w v+ε
    linarith [(abs_le.mp HX).1,(abs_le.mp HV).2]

theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    TendstoInDistribution (rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ))
      atTop (Face.NBinom.coneProjection μ) (fun _ ↦ P)
      (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ)) := by
  let Y := rootNError (fun n w ↦ effective (z.estimate n w)) (Face.NBinom.truth μ)
  let U := normalizedScore s (Face.NBinom.score μ)
  let I := Face.NBinom.positiveInformation hμ
  have hC : IsClosed cone := by rw [cone_eq hμ]; exact isClosed_closure
  have h0 : (0:V)∈cone := by simp [cone]
  have hconv : Convex ℝ cone := by rw [cone_eq hμ]; exact tangent_convex _ _ Face.NBinom.domain_convex (Face.NBinom.truth_mem hμ)
  have hb : Continuous (Face.NBinom.coneProjection μ) := by
    unfold Face.NBinom.coneProjection
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i; fin_cases i <;> simp <;> fun_prop
  apply RateupMeshTransfer.mesh_limit hC (fun _ ↦ cone)
    (Eventually.of_forall fun _ ↦ subset_rfl)
    (fun y hy ε hε ↦ Eventually.of_forall fun _ ↦ ⟨y,hy,by simpa using hε⟩)
    (continuous_criterion (Face.NBinom.information μ)) U Y (Face.NBinom.score_clt hμ s)
  · intro n
    have hc : Continuous effective := by
      unfold effective
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      apply continuous_pi
      intro i; fin_cases i <;> simp <;> fun_prop
    exact (((hc.measurable.comp (z.measurable_estimate n)).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable
  · exact rootN_tight hμ s z hz hfit
  · exact approximate_fit hμ s z hz hfit
  · exact hb.measurable
  · refine ae_of_all _ fun g x hx hmin ↦ ?_
    have H := argmax_spec hC h0 I g
    have H' := argmax_unique hconv I H.1 hx H.2 hmin
    have Hb : argmax hC h0 I g=Face.NBinom.coneProjection μ g := by
      rw [← Face.NBinom.coneProjection_argmax hμ]
      congr 1
      exact cone_eq hμ
    rw [← H',Hb]


noncomputable def ofPhysical (p : BNBinomOrdered.Parameter) : Parameter :=
  (p.1*p.2.2/p.2.1,p.1⁻¹,p.2.2⁻¹)

theorem ofPhysical_rep {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain) :
    ofPhysical p∈domain ∧ (ofPhysical p).2.2≠0 ∧ physical (ofPhysical p)=p := by
  have hr : 0<p.1 := hp.1
  have ha : 0<p.2.1 := hp.2.1
  have hb : 0<p.2.2 := hr.trans_le hp.2.2
  refine ⟨⟨by unfold ofPhysical; positivity,inv_nonneg.mpr hb.le,
    (inv_le_inv₀ hb hr).mpr hp.2.2⟩,inv_ne_zero hb.ne',?_⟩
  ext <;> simp [physical,ofPhysical]
  field_simp [hr.ne',ha.ne',hb.ne']

noncomputable def firstRatio (q : V) : ℝ×ℝ := (q 0/(1+q 0*q 1),q 1)
noncomputable def firstRatioD (μ : ℝ) : V→L[ℝ](ℝ×ℝ) :=
  (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0-
    μ^2 • PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).prod
      (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1)

theorem firstRatio_deriv (μ : ℝ) :
    HasFDerivAt firstRatio (firstRatioD μ) (Face.NBinom.truth μ) := by
  let pr (i : Fin 2) := PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i
  have h0 := (pr 0).hasFDerivAt (x:=Face.NBinom.truth μ)
  have h1 := (pr 1).hasFDerivAt (x:=Face.NBinom.truth μ)
  have hD := (h0.mul h1).const_add 1
  have hi := (hasDerivAt_inv (show (1+pr 0 (Face.NBinom.truth μ)*pr 1 (Face.NBinom.truth μ))≠0 by simp [pr,Face.NBinom.truth])).comp_hasFDerivAt (Face.NBinom.truth μ) hD
  have H := (h0.mul hi).prodMk h1
  convert H using 1
  · funext q; ext <;> simp [firstRatio,pr,div_eq_mul_inv,add_comm]
  · ext v <;> simp [pr,firstRatioD,Face.NBinom.truth,pow_two] <;> ring

theorem first_ratio_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (z : EstimatorSequence Ω Parameter) (hz : ∀ n w,z.estimate n w∈domain)
    (hfit : MaximizesInProbability s logDensity domain z) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      (sqrt (n:ℝ)*(M (z.estimate n w)-μ),sqrt (n:ℝ)*((z.estimate n w).2.1+(z.estimate n w).2.2)))
      atTop (firstRatioD μ ∘ Face.NBinom.coneProjection μ) (fun _ ↦ P)
      (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ)) := by
  have H := mle_limit hμ s z hz hfit
  have hc : Continuous effective := by
    unfold effective
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i; fin_cases i <;> simp <;> fun_prop
  let a : EstimatorSequence Ω V := ⟨fun n w ↦ effective (z.estimate n w),fun n ↦ hc.measurable.comp (z.measurable_estimate n)⟩
  have hm : Measurable firstRatio := by unfold firstRatio; fun_prop
  have Hd := Reparam.delta_method (m:=a) (firstRatio_deriv μ) hm H
  convert Hd using 1
  funext n w
  unfold rootNError Function.comp a firstRatio effective Face.NBinom.truth M
  ext <;> simp [smul_eq_mul]

#print axioms mle_limit
#print axioms first_ratio_limit
end Asymptotics.Disc2BNBinomPoissonFit
end
