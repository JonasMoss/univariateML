module

public import Asymptotics.Families.Disc2BBinomCellLAN
import all Asymptotics.Families.Disc2BBinomPoissonExpansion
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Families.Disc2BBinomNormalizer
import all Asymptotics.Families.Disc2HyperPoissonModel
import all Asymptotics.Face.NBinomUnconditional
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal unitInterval
namespace Asymptotics.Disc2BBinomPoissonModel
open BetaBinomialPoissonEffective
open Disc2BBinomWeightTaylor (cut clamp)
open Disc2BBinomPoissonExpansion (X Y)
open Disc2BBinomNormalizer (Z)
abbrev Label := ℝ×ℝ×ℝ
local notation "E" => EuclideanSpace ℝ (Fin 3)

def valid (p : Label) : Prop :=
  0<p.1 ∧ 0≤p.2.1 ∧ 0≤p.2.2 ∧ p.1*p.2.2<1 ∧
    (p.2.2=0 ∨ ∃ N : ℕ,0<N ∧ p.2.2=(N:ℝ)⁻¹)

def cell (Q : ProbabilityMeasure ℕ) (k : ℕ) : ℝ := (Q:Measure ℕ).real {k}

def good (Q : ProbabilityMeasure ℕ) : Prop := ∀ k≤3,0<cell Q k

/-- Intrinsic normalized law model: all actual regular beta-binomial, NB,
binomial and Poisson laws have the displayed support and adjacent ratio.
No expansion, optimizer rate or statistical limit is included here. -/
def Represents (p : Label) (Q : ProbabilityMeasure ℕ) : Prop :=
  valid p ∧ (∀ k : ℕ,0<cell Q k ↔ p.2.2*(k:ℝ)≤1) ∧
    ∀ j : ℕ,p.2.2*((j:ℝ)+1)≤1 →
      ((j:ℝ)+1)*(cell Q (j+1)/cell Q j)=scaledRatio p.1 p.2.1 p.2.2 j

def model : Set (ProbabilityMeasure ℕ) := {Q | ∃ p,Represents p Q}

noncomputable def effective (p : Label) : E :=
  WithLp.toLp 2 ![p.1,(effectiveChart p.1 p.2.1 p.2.2).2.1,(effectiveChart p.1 p.2.1 p.2.2).2.2]

theorem finite_rep {N : ℕ} (hN : 0<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    Represents ((N:ℝ)*a/(a+b),a⁻¹,(N:ℝ)⁻¹) (BetaBinomialAtoms.law N a b ha hb) := by
  have hn : 0<(N:ℝ) := by exact_mod_cast hN
  have hm : 0<(N:ℝ)*a/(a+b) := by positivity
  refine ⟨⟨hm,by positivity,by positivity,?_,Or.inr ⟨N,hN,rfl⟩⟩,?_,?_⟩
  · change (N:ℝ)*a/(a+b)*(N:ℝ)⁻¹<1
    rw [show (N:ℝ)*a/(a+b)*(N:ℝ)⁻¹=a/(a+b) by field_simp]
    exact (div_lt_one (by positivity)).mpr (by linarith)
  · intro k
    change 0<(BetaBinomialAtoms.law N a b ha hb:Measure ℕ).real {k} ↔ (N:ℝ)⁻¹*k≤1
    rw [BetaBinomialAtoms.law_mass,inv_mul_eq_div,div_le_one hn]
    constructor
    · intro hk
      by_contra! H
      have H' : N<k := by exact_mod_cast H
      simp [UnivariateML.Discrete4BBinom.mass,Nat.choose_eq_zero_of_lt H'] at hk
    · intro hk
      exact UnivariateML.Discrete4BBinom.mass_pos (by exact_mod_cast hk) ha hb
  · intro j hj
    change (N:ℝ)⁻¹*((j:ℝ)+1)≤1 at hj
    rw [inv_mul_eq_div,div_le_one hn] at hj
    have hj' : j<N := by exact_mod_cast hj
    simp only [cell,BetaBinomialAtoms.law_mass]
    exact (Disc2BBinomPoissonExpansion.physical_ratio hj' ha hb).symm

noncomputable def nbLaw (m u : ℝ) (hm : 0<m) (hu : 0≤u) : ProbabilityMeasure ℕ :=
  Lattice.countLaw (Face.NBinom.mass (WithLp.toLp 2 ![m,u])) (fun _ ↦ (exp_pos _).le)
    (Face.NBinom.mass_normalized (show WithLp.toLp 2 ![m,u]∈Face.NBinom.domain from ⟨hm,hu⟩))

theorem nb_cell (m u : ℝ) (hm : 0<m) (hu : 0≤u) (k : ℕ) :
    cell (nbLaw m u hm hu) k=Face.NBinom.mass (WithLp.toLp 2 ![m,u]) k := Lattice.countLaw_mass _ _ _ _

theorem nb_rep {m u : ℝ} (hm : 0<m) (hu : 0≤u) :
    Represents (m,u,0) (nbLaw m u hm hu) := by
  refine ⟨⟨hm,hu,le_rfl,by simp,Or.inl rfl⟩,?_,?_⟩
  · intro k; rw [nb_cell]; simp [Face.NBinom.mass,exp_pos]
  · intro j _
    simp only [nb_cell,Face.NBinom.mass,← exp_sub]
    have H : Face.NBinom.logDensity (j+1) (WithLp.toLp 2 ![m,u])-
        Face.NBinom.logDensity j (WithLp.toLp 2 ![m,u])=
        log m-log ((j:ℝ)+1)+log (1+(j:ℝ)*u)-log (1+m*u) := by
      unfold Face.NBinom.logDensity
      dsimp only [WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one]
      by_cases h : u=0
      · simp [h,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,log_mul (by positivity : (j:ℝ)+1≠0) (by positivity : (j.factorial:ℝ)≠0)]
        ring
      · simp only [if_neg h]
        rw [Finset.sum_range_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,
          log_mul (by positivity : (j:ℝ)+1≠0) (by positivity : (j.factorial:ℝ)≠0)]
        push_cast
        simp_rw [mul_comm u]
        ring
    rw [H,exp_sub,exp_add,exp_sub,exp_log hm,exp_log (by positivity : 0<(j:ℝ)+1),
      exp_log (by positivity : 0<1+(j:ℝ)*u),exp_log (by positivity : 0<1+m*u)]
    unfold scaledRatio
    simp
    field_simp

theorem poisson_rep {μ : ℝ≥0} (hμ : 0<μ) :
    Represents ((μ:ℝ),0,0) (Disc2HyperPoissonModel.truth μ) := by
  have hμR : 0<(μ:ℝ) := hμ
  refine ⟨⟨hμR,le_rfl,le_rfl,by simp,Or.inl rfl⟩,?_,?_⟩
  · intro k
    change 0<(poissonMeasure μ).real {k} ↔ (0:ℝ)*k≤1
    rw [poissonMeasure_real_singleton]
    simp [show 0<exp (-(μ:ℝ))*(μ:ℝ)^k/(k.factorial:ℝ) by positivity]
  · intro j _
    change ((j:ℝ)+1)*((poissonMeasure μ).real {j+1}/(poissonMeasure μ).real {j})=
      scaledRatio (μ:ℝ) 0 0 j
    rw [poissonMeasure_real_singleton,poissonMeasure_real_singleton]
    simp [scaledRatio,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,pow_succ]
    field_simp [hμR.ne',exp_ne_zero] <;> ring

theorem bin_rep {N : ℕ} (hN : 0<N) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    Represents ((N:ℝ)*(p:ℝ),0,(N:ℝ)⁻¹) ⟨binomial N p,inferInstance⟩ := by
  have hn : 0<(N:ℝ) := by exact_mod_cast hN
  have hq : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  refine ⟨⟨by positivity [hp.1],le_rfl,by positivity,?_,Or.inr ⟨N,hN,rfl⟩⟩,?_,?_⟩
  · change (N:ℝ)*(p:ℝ)*(N:ℝ)⁻¹<1
    rw [show (N:ℝ)*(p:ℝ)*(N:ℝ)⁻¹=(p:ℝ) by field_simp]
    exact hp.2
  · intro k
    change 0<(binomial N p).real {k} ↔ (N:ℝ)⁻¹*k≤1
    rw [binomial_real_singleton,inv_mul_eq_div,div_le_one hn]
    constructor
    · intro hk
      by_contra! H
      rw [Nat.choose_eq_zero_of_lt (by exact_mod_cast H : N<k)] at hk
      simp at hk
    · intro hk
      have H : (0:ℝ)<N.choose k := by exact_mod_cast Nat.choose_pos (by exact_mod_cast hk : k≤N)
      positivity [hp.1,hq]
  · intro j hj
    change (N:ℝ)⁻¹*((j:ℝ)+1)≤1 at hj
    rw [inv_mul_eq_div,div_le_one hn] at hj
    have hj' : j<N := by exact_mod_cast hj
    change ((j:ℝ)+1)*((binomial N p).real {j+1}/(binomial N p).real {j})=
      scaledRatio ((N:ℝ)*(p:ℝ)) 0 (N:ℝ)⁻¹ j
    rw [binomial_real_singleton,binomial_real_singleton]
    have hch : (0:ℝ)<N.choose j := by exact_mod_cast Nat.choose_pos hj'.le
    have H := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq N j)
    push_cast [Nat.cast_sub hj'.le] at H
    have hpow : (1-(p:ℝ))^(N-j)=(1-(p:ℝ))^(N-(j+1))*(1-(p:ℝ)) := by
      conv_lhs => rw [show N-j=N-(j+1)+1 by omega,pow_succ]
    rw [hpow,pow_succ]
    simp [scaledRatio]
    field_simp [hn.ne',hp.1.ne',hq.ne',hch.ne',
      (pow_pos hp.1 j).ne',(pow_pos hq (N-(j+1))).ne']
    rw [show 1+ -(p:ℝ)=1-(p:ℝ) by ring]
    field_simp [hq.ne']
    nlinarith only [H]


theorem normalized_rep {p : Label} {Q : ProbabilityMeasure ℕ} (hp : Represents p Q)
    (hsmall : p.1*p.2.2*(1+p.2.1)≤1/2) (k : ℕ) :
    let q := effectiveChart p.1 p.2.1 p.2.2
    cell Q k=cut p.1 q.2.1 q.2.2 k/Z p.1 q.2.1 q.2.2 := by
  intro q
  have hm := hp.1.1
  have hu := hp.1.2.1
  have ht := hp.1.2.2.1
  have h0 : 0<cell Q 0 := (hp.2.1 0).mpr (by simp)
  have hmass (k : ℕ) : cell Q k=cell Q 0*cut p.1 q.2.1 q.2.2 k := by
    by_cases hk : p.2.2*(k:ℝ)≤1
    · induction k with
      | zero => simp [cut,Disc2BBinomWeightTaylor.p0]
      | succ k ih =>
        have hk' : p.2.2*(k:ℝ)≤1 := by
          exact (mul_le_mul_of_nonneg_left (by exact_mod_cast Nat.le_succ k) ht).trans hk
        have he := hp.2.2 k (by simpa using hk)
        have hkpos := (hp.2.1 k).mpr hk'
        have Hstep := (Disc2BBinomWeightTaylor.physical_factor hm hu ht hsmall k).1 hk'
        have hc : cut p.1 q.2.1 q.2.2 (k+1)=cut p.1 q.2.1 q.2.2 k*
            (scaledRatio p.1 p.2.1 p.2.2 k/((k:ℝ)+1)) := by
          unfold cut Disc2BBinomWeightTaylor.p0
          rw [Finset.prod_range_succ,Hstep]
        rw [hc,← mul_assoc,← ih hk',← he]
        field_simp [hkpos.ne',show (k:ℝ)+1≠0 by positivity]
    · have hQ : cell Q k=0 := by
        have hh := mt (hp.2.1 k).mp hk
        exact le_antisymm (not_lt.mp hh) measureReal_nonneg
      have hcut : cut p.1 q.2.1 q.2.2 k=0 := by
        rcases hp.1.2.2.2.2 with ht0|⟨N,hN,hNt⟩
        · simp [ht0] at hk
        · have hN' : 0<(N:ℝ) := by exact_mod_cast hN
          rw [hNt,inv_mul_eq_div] at hk
          have H : N<k := by exact_mod_cast (lt_of_not_ge ((div_le_one hN').not.mp hk))
          unfold cut Disc2BBinomWeightTaylor.p0
          apply Finset.prod_eq_zero (i:=N) (Finset.mem_range.mpr H)
          exact (Disc2BBinomWeightTaylor.physical_factor hm hu ht hsmall N).2 (by rw [hNt,inv_mul_cancel₀ hN'.ne'])
      simp [hQ,hcut]
  have hsum := Disc2NegHyperShift.cells_sum Q
  change HasSum (cell Q) 1 at hsum
  rw [show cell Q=(fun k ↦ cell Q 0*cut p.1 q.2.1 q.2.2 k) from funext hmass] at hsum
  have H := hsum.tsum_eq
  rw [tsum_mul_left] at H
  change cell Q 0*Z p.1 q.2.1 q.2.2=1 at H
  have hzero : cell Q 0=(Z p.1 q.2.1 q.2.2)⁻¹ := eq_inv_of_mul_eq_one_left H
  rw [hmass k,hzero]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem competitive_of_mle {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,cell (fit n w) (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure μ).real {s.obs i w}}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  have H := h (show Disc2HyperPoissonModel.truth μ∈model from ⟨_,poisson_rep hμ⟩)
  change (∏ i : Fin n,(poissonMeasure μ).real {s.obs i w})≤∏ i : Fin n,cell (fit n w) (s.obs i w) at H
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ cell (fit n w) (s.obs i w)),
    Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (poissonMeasure μ).real {s.obs i w})] at H
  exact (not_lt_of_ge H) hw

theorem cells_consistent {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) (k : ℕ) :
    Consistent P (fun n w ↦ cell (fit n w) k) ((poissonMeasure μ).real {k}) := by
  exact PoissonCornerCellConsistency.cell_consistent μ hμ s (fun n w ↦ cell (fit n w))
    (fun n w ↦ ⟨fun _ ↦ measureReal_nonneg,Disc2NegHyperShift.cells_sum _⟩)
    (competitive_of_mle hμ s fit hfit) k

theorem good_event {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬good (fit n w)}) atTop (𝓝 0) := by
  have hp (k : ℕ) : 0<(poissonMeasure μ).real {k} := by rw [poissonMeasure_real_singleton]; positivity
  have H (k : ℕ) := (tendstoInMeasure_iff_norm.mp (cells_consistent hμ s fit hfit k)) _ (hp k)
  let A (k n : ℕ) := {w | (poissonMeasure μ).real {k}≤‖cell (fit n w) k-(poissonMeasure μ).real {k}‖}
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ((H 0).add (H 1)).add ((H 2).add (H 3)))
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono (t:=(A 0 n∪A 1 n)∪(A 2 n∪A 3 n)) ?_).trans
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _)))
  intro w hw
  by_contra hh
  simp only [A,mem_union,mem_setOf_eq,not_or,not_le,Real.norm_eq_abs] at hh
  apply hw
  intro j hj
  have he : j=0 ∨ j=1 ∨ j=2 ∨ j=3 := by omega
  rcases he with rfl|rfl|rfl|rfl
  · linarith [(abs_lt.mp hh.1.1).1]
  · linarith [(abs_lt.mp hh.1.2).1]
  · linarith [(abs_lt.mp hh.2.1).1]
  · linarith [(abs_lt.mp hh.2.2).1]

noncomputable def ratios (Q : ProbabilityMeasure ℕ) : ℝ×ℝ×ℝ :=
  (cell Q 1/cell Q 0,2*cell Q 2/cell Q 1,3*cell Q 3/cell Q 2)

theorem ratios_eq {p : Label} {Q : ProbabilityMeasure ℕ} (hp : Represents p Q) (hg : good Q) :
    ratios Q=ratioTriple p.1 p.2.1 p.2.2 := by
  have h3 := (hp.2.1 3).mp (hg 3 le_rfl)
  have H (j : ℕ) (hj : j≤2) := hp.2.2 j (by
    change p.2.2*(3:ℝ)≤1 at h3
    exact (mul_le_mul_of_nonneg_left (by exact_mod_cast (show j+1≤3 by omega)) hp.1.2.2.1).trans h3)
  unfold ratios ratioTriple
  have h0 := H 0 (by omega); have h1 := H 1 (by omega); have h2 := H 2 (by omega)
  norm_num at h0 h1 h2
  rw [← h0,← h1,← h2]
  ring

theorem recover_eq {p : Label} {Q : ProbabilityMeasure ℕ} (hp : Represents p Q) (hg : good Q)
    (he : (ratios Q).2.2-(ratios Q).2.1-1≠0) :
    effectiveRecover (ratios Q)=effectiveChart p.1 p.2.1 p.2.2 := by
  have h3 := (hp.2.1 3).mp (hg 3 le_rfl)
  have hD (j : ℕ) (hj : j≤2) : denominator p.1 p.2.1 p.2.2 j≠0 := by
    have hJ : p.2.2*((j:ℝ)+1)≤1 := by
      exact (mul_le_mul_of_nonneg_left (by exact_mod_cast (show j+1≤3 by omega)) hp.1.2.2.1).trans h3
    have hP := hp.1
    unfold denominator
    have H := mul_nonneg (mul_nonneg hP.1.le hP.2.1) (sub_nonneg.mpr hJ)
    nlinarith [hP.2.2.2.1]
  rw [ratios_eq hp hg] at he ⊢
  exact effectiveRecover_eq hp.1.1 (by simpa using hD 0 (by omega)) (by simpa using hD 1 (by omega)) (by simpa using hD 2 (by omega)) he

theorem ratios_consistent {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ratios (fit n w)) ((μ:ℝ),(μ:ℝ),(μ:ℝ)) := by
  let p (k : ℕ) := (poissonMeasure μ).real {k}
  have hp k : 0<p k := by unfold p; rw [poissonMeasure_real_singleton]; positivity
  have h := cells_consistent hμ s fit hfit
  let f (x : ℝ×ℝ×ℝ×ℝ) := (x.2.1/x.1,2*x.2.2.1/x.2.1,3*x.2.2.2/x.2.2.1)
  have hc : ContinuousAt f (p 0,p 1,p 2,p 3) := by unfold f; fun_prop (disch := exact (hp _).ne')
  have H := PoissonCornerCellConsistency.continuous_consistent hc (PoissonCornerCellConsistency.pair_consistent (h 0)
    (PoissonCornerCellConsistency.pair_consistent (h 1) (PoissonCornerCellConsistency.pair_consistent (h 2) (h 3))))
  have he : f (p 0,p 1,p 2,p 3)=((μ:ℝ),(μ:ℝ),(μ:ℝ)) := by
    have hμR : 0<(μ:ℝ) := hμ
    simp [f,p,poissonMeasure_real_singleton]
    field_simp [hμR.ne',exp_ne_zero] <;> norm_num <;> ring
  rw [he] at H
  exact H

theorem effective_consistent {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ effectiveChart (z n w).1 (z n w).2.1 (z n w).2.2) ((μ:ℝ),0,0) := by
  have hμR : 0<(μ:ℝ) := hμ
  have H := ratios_consistent hμ s fit hfit
  have hrec := PoissonCornerCellConsistency.continuous_consistent (effectiveRecover_continuous hμR) H
  rw [effectiveRecover_poisson] at hrec
  have hE := PoissonCornerCellConsistency.continuous_consistent
    (f:=fun q : ℝ×ℝ×ℝ ↦ q.2.2-q.2.1-1) (by fun_prop) H
  have hE' : Consistent P (fun n w ↦ (ratios (fit n w)).2.2-(ratios (fit n w)).2.1-1) (-1:ℝ) := by simpa using hE
  have hE'' := tendstoInMeasure_iff_norm.mp hE' 1 one_pos
  have hg := good_event hμ s fit hfit
  rw [Consistent,tendstoInMeasure_iff_norm] at hrec ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ((hrec ε hε).add hE'').add hg)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  let A := {w | ε≤‖effectiveRecover (ratios (fit n w))-((μ:ℝ),0,0)‖}
  let B := {w | (1:ℝ)≤‖(ratios (fit n w)).2.2-(ratios (fit n w)).2.1-1-(-1)‖}
  let C := {w | ¬good (fit n w)}
  refine (measure_mono (t:=(A∪B)∪C) ?_).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hn
  simp only [mem_union,not_or,A,B,C,mem_setOf_eq,not_le,not_not] at hn
  have he : (ratios (fit n w)).2.2-(ratios (fit n w)).2.1-1≠0 := by
    intro h
    rw [h,zero_sub,neg_neg,norm_one] at hn
    exact (lt_irrefl _ hn.1.2)
  change ε≤‖effectiveChart (z n w).1 (z n w).2.1 (z n w).2.2-((μ:ℝ),0,0)‖ at hw
  rw [← recover_eq ((hz n w).resolve_right (not_not_intro hn.2)) hn.2 he] at hw
  exact (not_lt_of_ge hw) hn.1.1


#print axioms effective_consistent
#print axioms normalized_rep
#print axioms finite_rep
#print axioms poisson_rep
#print axioms bin_rep
end Asymptotics.Disc2BBinomPoissonModel
end
