module

public import Asymptotics.Families.GrowingSizeCone
public import Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.CMPAtoms
import all Asymptotics.Families.CMBAtoms
import all Asymptotics.Families.DiscreteGrowingSizeFace
import all UnivariateML.Family.CMP
import all UnivariateML.Family.Discrete3CMB
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal InnerProductSpace Matrix
open Matrix RealInnerProductSpace

namespace Asymptotics.CMBGrowingFace
noncomputable section
open DiscreteGrowingSizeFace
local notation "V" => EuclideanSpace ℝ (Fin 2)

def truth (η : ℝ) : V := !₂[η,0]
def size (p : V) : ℕ := ⌊(p 1)⁻¹⌋₊
def naturalRate (ν : ℝ) (p : V) : ℝ := p 0-ν*log (size p:ℝ)

def fitLaw (ν : ℝ) (hν : 0<ν) (p : V) : Measure ℕ :=
  if p 1=0 then (CMPAtoms.law (p 0) ν (show (p 0,ν)∈UnivariateML.CMP.domain from Or.inl hν):Measure ℕ)
  else CMBAtoms.lawNat (size p) (naturalRate ν p) ν

instance (ν : ℝ) (hν : 0<ν) (p : V) : IsProbabilityMeasure (fitLaw ν hν p) := by
  unfold fitLaw
  split <;> infer_instance

def mass (ν : ℝ) (hν : 0<ν) (k : ℕ) (p : V) : ℝ :=
  (fitLaw ν hν p : Measure ℕ).real {k}

theorem size_eq {p : V} {N : ℕ} (h : p 1=(N:ℝ)⁻¹) : size p=N := by
  rw [size,h,inv_inv,Nat.floor_natCast]

theorem mass_nonneg (ν : ℝ) (hν : 0<ν) (k : ℕ) (p : V) : 0≤mass ν hν k p :=
  measureReal_nonneg

theorem normalized (ν : ℝ) (hν : 0<ν) (p : V) : HasSum (fun k ↦ mass ν hν k p) 1 := by
  have h := DiscreteCommon.hasSum_integral_mass (fun k ↦ mass ν hν k p)
    (ν:=(fitLaw ν hν p:Measure ℕ)) (fun _ ↦ rfl) (f:=fun _ ↦ (1:ℝ)) (integrable_const 1)
  simpa using h

theorem truth_mass (ν : ℝ) (hν : 0<ν) (η : ℝ) (k : ℕ) :
    mass ν hν k (truth η)=CMPAtoms.cellMass η ν k := by
  unfold mass fitLaw
  rw [if_pos (by rfl : truth η 1=0)]
  exact CMPAtoms.law_mass η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν) k

theorem truth_positive (ν : ℝ) (hν : 0<ν) (η : ℝ) (k : ℕ) :
    0<mass ν hν k (truth η) := by
  rw [truth_mass]
  exact div_pos (exp_pos _) (UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν))

theorem truth_law_density (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    (fitLaw ν hν (truth η):Measure ℕ)=(Measure.count:Measure ℕ).withDensity
      (fun k ↦ ENNReal.ofReal (mass ν hν k (truth η))) := by
  apply Measure.ext_of_singleton
  intro k
  rw [withDensity_apply _ (measurableSet_singleton k),lintegral_singleton,Measure.count_singleton,mul_one]
  exact (ENNReal.ofReal_toReal (measure_ne_top _ _)).symm

theorem truth_power_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) (m : ℕ) :
    Integrable (fun k : ℕ ↦ ((k:ℝ)+1)^m) (fitLaw ν hν (truth η):Measure ℕ) := by
  rw [truth_law_density,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),integrable_count_iff]
  let Z := ∑' j,UnivariateML.CMP.weight η ν j
  have hZ : 0<Z := UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν)
  have hs := (UnivariateML.CMP.summable_weight (η:=η+m) (Or.inl hν)).div_const Z
  refine hs.of_nonneg_of_le (fun _ ↦ norm_nonneg _) ?_
  intro k
  have hk : 0<(k:ℝ)+1 := by positivity
  have he : ((k:ℝ)+1)^m≤exp ((m:ℝ)*k) := by
    rw [← Real.exp_log hk,← Real.exp_nat_mul]
    apply exp_le_exp.mpr
    have hh := log_le_sub_one_of_pos hk
    nlinarith [mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg (α:=ℝ) m)]
  rw [ENNReal.toReal_ofReal (mass_nonneg ν hν _ _),smul_eq_mul,
    Real.norm_of_nonneg (mul_nonneg (mass_nonneg ν hν _ _) (by positivity)),truth_mass]
  change UnivariateML.CMP.weight η ν k/Z*((k:ℝ)+1)^m≤UnivariateML.CMP.weight (η+m) ν k/Z
  calc
    _≤UnivariateML.CMP.weight η ν k/Z*exp ((m:ℝ)*k) :=
      mul_le_mul_of_nonneg_left he (by unfold UnivariateML.CMP.weight; positivity)
    _=_ := by
      unfold UnivariateML.CMP.weight
      rw [div_mul_eq_mul_div,← exp_add]
      congr 2
      ring

theorem truth_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    Integrable (fun k ↦ log (mass ν hν k (truth η))) (fitLaw ν hν (truth η):Measure ℕ) := by
  let Z := ∑' j,UnivariateML.CMP.weight η ν j
  have hZ : 0<Z := UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν)
  have he (k : ℕ) : log (mass ν hν k (truth η))=η*k-ν*UnivariateML.CMP.logFactorial k-log Z := by
    rw [truth_mass]
    change log (exp (η*k-ν*UnivariateML.CMP.logFactorial k)/Z)=_
    rw [log_div (exp_ne_zero _) hZ.ne',log_exp]
  simp_rw [he]
  have hI : Integrable (fun k : ℕ ↦ (k:ℝ)) (fitLaw ν hν (truth η):Measure ℕ) := by
    refine (truth_power_integrable ν hν η 1).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ ?_)
    rw [norm_of_nonneg (Nat.cast_nonneg _)]
    simp
  have hF : Integrable (fun k ↦ UnivariateML.CMP.logFactorial k) (fitLaw ν hν (truth η):Measure ℕ) := by
    refine (truth_power_integrable ν hν η 2).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ ?_)
    have hh := NbinomRegular.log_factorial_bound k
    unfold UnivariateML.CMP.logFactorial
    rw [norm_of_nonneg hh.1]
    exact hh.2.trans (pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) 2)
  exact ((hI.const_mul η).sub (hF.const_mul ν)).sub (integrable_const _)

def cellTriple (ν : ℝ) (hν : 0<ν) (p : V) : ℝ×ℝ×ℝ :=
  (mass ν hν 0 p,mass ν hν 1 p,mass ν hν 2 p)

def recover (ν : ℝ) (w : ℝ×ℝ×ℝ) : V :=
  !₂[log (w.2.1/w.1),1-2*(w.1*w.2.2/(w.2.1)^2)^(ν⁻¹)]

theorem cmp_recover (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    recover ν (cellTriple ν hν (truth η))=truth η := by
  let Z := ∑' j,UnivariateML.CMP.weight η ν j
  have hZ : 0<Z := UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν)
  have h0 : mass ν hν 0 (truth η)=Z⁻¹ := by
    rw [truth_mass]; simp [CMPAtoms.cellMass,UnivariateML.CMP.weight,UnivariateML.CMP.logFactorial,Z]
  have h1 : mass ν hν 1 (truth η)=exp η/Z := by
    rw [truth_mass]; simp [CMPAtoms.cellMass,UnivariateML.CMP.weight,UnivariateML.CMP.logFactorial,Z]
  have h2 : mass ν hν 2 (truth η)=exp (η*2-ν*log 2)/Z := by
    rw [truth_mass]; unfold CMPAtoms.cellMass UnivariateML.CMP.weight UnivariateML.CMP.logFactorial
    norm_num [Nat.factorial,Z,UnivariateML.CMP.weight,UnivariateML.CMP.logFactorial]
  unfold recover cellTriple
  simp only [h0,h1,h2]
  ext i
  fin_cases i
  · change log ((exp η/Z)/Z⁻¹)=η
    rw [show (exp η/Z)/Z⁻¹=exp η by field_simp,log_exp]
  · change 1-2*(Z⁻¹*(exp (η*2-ν*log 2)/Z)/(exp η/Z)^2)^(ν⁻¹)=0
    have he : Z⁻¹*(exp (η*2-ν*log 2)/Z)/(exp η/Z)^2=exp (-ν*log 2) := by
      rw [exp_sub,show η*2=η+η by ring,exp_add]
      field_simp [hZ.ne',exp_ne_zero]
      rw [exp_neg]
      field_simp [exp_ne_zero]
    rw [he,Real.rpow_def_of_pos (exp_pos _),log_exp,show (-ν*log 2)*ν⁻¹=-(log 2) by field_simp <;> ring,
      exp_neg,exp_log (by norm_num : 0<(2:ℝ))]
    norm_num

theorem finite_recover (ν : ℝ) (hν : 0<ν) {p : V} {N : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹) :
    recover ν (cellTriple ν hν p)=p := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have ht0 : p 1≠0 := ht ▸ (inv_pos.mpr hN0).ne'
  let a : Fin (N+1) := ⟨0,by omega⟩
  let b : Fin (N+1) := ⟨1,by omega⟩
  let u := p 0-ν*log (N:ℝ)
  let Z := ∑ j : Fin (N+1),UnivariateML.Discrete3CMB.weight N u ν j
  have hZ : 0<Z := Finset.sum_pos (fun j _ ↦ exp_pos _) ⟨a,Finset.mem_univ _⟩
  have hmass (k : ℕ) (hk : k≤N) : mass ν hν k p =
      CMBAtoms.cellMass N u ν ⟨k,by omega⟩ := by
    unfold mass fitLaw
    rw [if_neg ht0]
    have hsize := size_eq ht
    unfold naturalRate
    rw [hsize]
    exact CMBAtoms.lawNat_mass N u ν ⟨k,by omega⟩
  have h0 : mass ν hν 0 p=Z⁻¹ := by
    rw [hmass 0 (Nat.zero_le _)]
    unfold CMBAtoms.cellMass UnivariateML.Discrete3CMB.weight UnivariateML.Discrete3CMB.height
    simp only [Fin.val_mk,Nat.cast_zero]
    change exp (u*0+ν*log (N.choose 0:ℝ))/Z=_
    simp
  have h1 : mass ν hν 1 p=exp (p 0)/Z := by
    rw [hmass 1 hN]
    unfold CMBAtoms.cellMass UnivariateML.Discrete3CMB.weight UnivariateML.Discrete3CMB.height
    simp only [Fin.val_mk,Nat.cast_one]
    change exp (u*1+ν*log (N.choose 1:ℝ))/Z=_
    rw [Nat.choose_one_right]
    congr 2
    dsimp [u]
    ring
  unfold recover cellTriple
  simp only [h0,h1]
  ext i
  fin_cases i
  · change log ((exp (p 0)/Z)/Z⁻¹)=p 0
    rw [show (exp (p 0)/Z)/Z⁻¹=exp (p 0) by field_simp,log_exp]
  · by_cases h : N=1
    · have hm : mass ν hν 2 p=0 := by
        unfold mass fitLaw
        rw [if_neg ht0,size_eq ht]
        exact CMBAtoms.lawNat_mass_zero (by omega) _ _
      rw [hm]
      change 1-2*(Z⁻¹*0/(exp (p 0)/Z)^2)^(ν⁻¹)=p 1
      rw [mul_zero,zero_div,Real.zero_rpow (inv_pos.mpr hν).ne',mul_zero,sub_zero,ht,h]
      norm_num
    · have hc : 2≤N := by omega
      have h2 : mass ν hν 2 p=exp (2*u+ν*log (N.choose 2:ℝ))/Z := by
        rw [hmass 2 hc]
        unfold CMBAtoms.cellMass UnivariateML.Discrete3CMB.weight UnivariateML.Discrete3CMB.height
        change exp (u*2+ν*log (N.choose 2:ℝ))/Z=_
        congr 1
        ring_nf
      have hchoose : 2*(N.choose 2:ℝ)=(N:ℝ)*((N:ℝ)-1) := by
        have hx := congrArg (fun k : ℕ ↦ (k:ℝ)) (Nat.choose_succ_right_eq N 1)
        simp only [Nat.cast_mul,Nat.cast_add,Nat.cast_one,Nat.choose_one_right,Nat.cast_sub hN] at hx
        linarith
      have hC : 0<(N.choose 2:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hc)
      have hN1 : 1<(N:ℝ) := by exact_mod_cast hc
      have hbase : 0<((1-p 1)/2) := by
        rw [ht]
        exact half_pos (sub_pos.mpr (inv_lt_one_of_one_lt₀ hN1))
      have hlog : log (N.choose 2:ℝ)-2*log (N:ℝ)=log ((1-p 1)/2) := by
        rw [show 2*log (N:ℝ)=log ((N:ℝ)^2) by rw [log_pow]; norm_num,← log_div hC.ne' (pow_ne_zero 2 hN0.ne')]
        congr 1
        rw [ht]
        field_simp
        nlinarith only [hchoose]
      have he : Z⁻¹*(exp (2*u+ν*log (N.choose 2:ℝ))/Z)/(exp (p 0)/Z)^2 =
          exp (ν*log ((1-p 1)/2)) := by
        rw [show 2*u+ν*log (N.choose 2:ℝ)= (p 0+p 0)+ν*(log (N.choose 2:ℝ)-2*log (N:ℝ)) by
          dsimp [u];ring,hlog,exp_add,exp_add]
        field_simp [hZ.ne',exp_ne_zero]
      rw [h2]
      change 1-2*(Z⁻¹*(exp (2*u+ν*log (N.choose 2:ℝ))/Z)/(exp (p 0)/Z)^2)^(ν⁻¹)=p 1
      rw [he,rpow_def_of_pos (exp_pos _),log_exp,show (ν*log ((1-p 1)/2))*ν⁻¹=log ((1-p 1)/2) by
        field_simp,exp_log hbase]
      ring

theorem recover_eq (ν : ℝ) (hν : 0<ν) {p : V} (hp : p∈latticeDomain) :
    recover ν (cellTriple ν hν p)=p := by
  rcases hp with h|⟨N,hN,h⟩
  · have he : p=truth (p 0) := by ext i; fin_cases i <;> first | rfl | exact h
    rw [he]
    exact cmp_recover ν hν _
  · exact finite_recover ν hν hN h

theorem recover_continuousAt (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    ContinuousAt (recover ν) (cellTriple ν hν (truth η)) := by
  have h0 := (truth_positive ν hν η 0)
  have h1 := (truth_positive ν hν η 1)
  have h2 := (truth_positive ν hν η 2)
  have ha : (cellTriple ν hν (truth η)).1≠0 := h0.ne'
  have hb : (cellTriple ν hν (truth η)).2.1≠0 := h1.ne'
  have hc : 0<(cellTriple ν hν (truth η)).1*(cellTriple ν hν (truth η)).2.2/
      (cellTriple ν hν (truth η)).2.1^2 := by unfold cellTriple; positivity
  unfold recover
  fun_prop (disch := first | assumption | positivity | exact hc.ne')

theorem mass_separation (ν : ℝ) (hν : 0<ν) (η : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ p∈latticeDomain, ε≤dist p (truth η) →
      ∃ j∈Finset.range 3,δ≤|mass ν hν j p-mass ν hν j (truth η)| := by
  obtain ⟨d,hd,h⟩ := Metric.continuousAt_iff.mp (recover_continuousAt ν hν η) ε hε
  refine ⟨d,hd,?_⟩
  intro p hp hdist
  by_contra! hn
  have he : dist (cellTriple ν hν p) (cellTriple ν hν (truth η))<d := by
    simp only [cellTriple,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by simp),hn 1 (by simp),hn 2 (by simp)⟩
  have hh := h he
  rw [recover_eq ν hν hp,cmp_recover ν hν η] at hh
  exact hdist.not_gt hh

theorem consistent (ν : ℝ) (hν : 0<ν) (η : ℝ) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (fitLaw ν hν (truth η)))
    (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m) :
    Consistent P m.estimate (truth η) :=
  product_consistent_of_mass_recovery (Or.inl rfl) (truth_positive ν hν η) (fun _ ↦ rfl)
    (truth_integrable ν hν η) (fun p _ ↦ ⟨fun k ↦ mass_nonneg ν hν k p,normalized ν hν p⟩)
    (Finset.range 3) (fun _ hε ↦ mass_separation ν hν η hε) s m hm

def statistic (ν : ℝ) (k : ℕ) : V := !₂[(k:ℝ),-ν*(k:ℝ)*((k:ℝ)-1)/2]
def mean (ν : ℝ) (hν : 0<ν) (η : ℝ) : V :=
  ∫ k,statistic ν k ∂fitLaw ν hν (truth η)
def score (ν : ℝ) (hν : 0<ν) (η : ℝ) (k : ℕ) : V :=
  statistic ν k-mean ν hν η
def information (ν : ℝ) (hν : 0<ν) (η : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ statistic ν k i,fun k ↦ statistic ν k j;fitLaw ν hν (truth η)]

theorem statistic_memLp (ν : ℝ) (hν : 0<ν) (η : ℝ) (i : Fin 2) :
    MemLp (fun k ↦ statistic ν k i) 2 (fitLaw ν hν (truth η)) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  have hν0 := hν.le
  refine ((truth_power_integrable ν hν η 4).const_mul (1+ν^2)).mono'
    Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ ?_)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hk : 0≤(k:ℝ) := Nat.cast_nonneg k
  have hk1 : 1≤(k:ℝ)+1 := by linarith
  have hB : |statistic ν k i|≤(1+ν)*((k:ℝ)+1)^2 := by
    fin_cases i
    · change |(k:ℝ)|≤_
      rw [abs_of_nonneg hk]
      nlinarith [mul_nonneg hν0 (sq_nonneg ((k:ℝ)+1)),sq_nonneg (k:ℝ)]
    · change |-ν*(k:ℝ)*((k:ℝ)-1)/2|≤_
      rw [abs_div,abs_mul,abs_mul,abs_neg,abs_of_nonneg hν0,abs_of_nonneg hk,abs_of_pos (by norm_num : 0<(2:ℝ))]
      have hh : |(k:ℝ)-1|≤(k:ℝ)+1 := abs_le.mpr ⟨by linarith,by linarith⟩
      have hm := mul_le_mul_of_nonneg_left hh (mul_nonneg hν0 hk)
      nlinarith [mul_nonneg hν0 hk,mul_nonneg hν0 (sq_nonneg (k:ℝ)),sq_nonneg ((k:ℝ)+1)]
  -- use the sharper constant for the squared bound directly
  fin_cases i
  · change (k:ℝ)^2≤(1+ν^2)*((k:ℝ)+1)^4
    have he : (k:ℝ)^2≤((k:ℝ)+1)^2 := pow_le_pow_left₀ hk (by linarith) 2
    have h4 : ((k:ℝ)+1)^2≤((k:ℝ)+1)^4 := pow_le_pow_right₀ hk1 (by decide)
    exact he.trans (h4.trans (le_mul_of_one_le_left (by positivity) (by linarith [sq_nonneg ν])))
  · change (-ν*(k:ℝ)*((k:ℝ)-1)/2)^2≤(1+ν^2)*((k:ℝ)+1)^4
    have hh : |(k:ℝ)-1|≤(k:ℝ)+1 := abs_le.mpr ⟨by linarith,by linarith⟩
    have hk2 : (k:ℝ)^2≤((k:ℝ)+1)^2 := pow_le_pow_left₀ hk (by linarith) 2
    have hkk : ((k:ℝ)-1)^2≤((k:ℝ)+1)^2 := by
      rw [← sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hh 2
    have hmul := mul_le_mul hk2 hkk (sq_nonneg _) (sq_nonneg _)
    have h := mul_le_mul_of_nonneg_left hmul (sq_nonneg ν)
    nlinarith only [h,show 0≤((k:ℝ)+1)^4 by positivity,
      show 0≤ν^2*((k:ℝ)^2*((k:ℝ)-1)^2) by positivity]

theorem statistic_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    Integrable (statistic ν) (fitLaw ν hν (truth η)) := by
  apply (integrable_piLp_iff (q:=2)).mpr
  intro i
  exact (statistic_memLp ν hν η i).integrable (by norm_num)

theorem mean_coord (ν : ℝ) (hν : 0<ν) (η : ℝ) (i : Fin 2) :
    mean ν hν η i=∫ k,statistic ν k i ∂fitLaw ν hν (truth η) := by
  unfold mean
  exact ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).integral_comp_comm
    (statistic_integrable ν hν η)).symm

theorem score_memLp (ν : ℝ) (hν : 0<ν) (η : ℝ) (i : Fin 2) :
    MemLp (fun k ↦ score ν hν η k i) 2 (fitLaw ν hν (truth η)) :=
  (statistic_memLp ν hν η i).sub (memLp_const _)

theorem score_projection_memLp (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :
    MemLp (fun k ↦ ⟪score ν hν η k,v⟫_ℝ) 2 (fitLaw ν hν (truth η)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp ν hν η i).mul_const (v i)

theorem stat_projection_memLp (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :
    MemLp (fun k ↦ ⟪statistic ν k,v⟫_ℝ) 2 (fitLaw ν hν (truth η)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (statistic_memLp ν hν η i).mul_const (v i)

theorem raw_projection_constant (ν : ℝ) (hν : 0<ν) {v : V} {c : ℝ}
    (h : ∀ k : ℕ, ⟪statistic ν k,v⟫_ℝ=c) : v=0 := by
  have h0 := h 0
  have h1 := h 1
  have h2 := h 2
  simp [statistic,PiLp.inner_apply,Fin.sum_univ_two] at h0 h1 h2
  have hv0 : v 0=0 := by linarith
  have hv1 : v 1=0 := by
    have hh : ν*v 1=0 := by nlinarith
    exact (mul_eq_zero.mp hh).resolve_left hν.ne'
  ext i
  fin_cases i <;> assumption

theorem stat_variance (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :
    Var[fun k ↦ ⟪statistic ν k,v⟫_ℝ;fitLaw ν hν (truth η)] =
      ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information ν hν η) v,v⟫_ℝ := by
  have h := statistic_memLp ν hν η
  rw [← covariance_self (stat_projection_memLp ν hν η v).aemeasurable,
    real_inner_comm v (Matrix.toEuclideanCLM (𝕜:=ℝ) (information ν hν η) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef (ν : ℝ) (hν : 0<ν) (η : ℝ) : (information ν hν η).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun k ↦ ⟪statistic ν k,v⟫_ℝ;fitLaw ν hν (truth η)] by
    rw [stat_variance ν hν η v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (stat_projection_memLp ν hν η v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪statistic ν k,v⟫_ℝ = ∫ x,⟪statistic ν x,v⟫_ℝ ∂fitLaw ν hν (truth η) := by
    apply he
    intro hz
    have hh := truth_positive ν hν η k
    unfold mass at hh
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact lt_irrefl _ hh
  exact hx (congrArg WithLp.ofLp (raw_projection_constant ν hν h))

/-- The actual finite-size weights written in the inverse-size chart. -/
def admissibleCount (t : ℝ) (k : ℕ) : Prop :=
  ∀ j∈Finset.range k,0<1-t*(j:ℝ)

def fallLog (ν t : ℝ) (k : ℕ) : ℝ :=
  ν*∑ j∈Finset.range k,log (1-t*(j:ℝ))

def cutWeight (ν : ℝ) (p : V) (k : ℕ) : ℝ := by
  classical
  exact if admissibleCount (p 1) k then UnivariateML.CMP.weight (p 0) ν k*exp (fallLog ν (p 1) k) else 0

def Z (ν : ℝ) (p : V) := ∑' k,cutWeight ν p k

theorem cutWeight_nonneg (ν : ℝ) (p : V) (k : ℕ) : 0≤cutWeight ν p k := by
  unfold cutWeight UnivariateML.CMP.weight
  split <;> positivity

theorem fallLog_nonpos {ν t : ℝ} (hν : 0≤ν) (ht : 0≤t) {k : ℕ}
    (hk : admissibleCount t k) : fallLog ν t k≤0 := by
  unfold fallLog
  apply mul_nonpos_of_nonneg_of_nonpos hν
  exact Finset.sum_nonpos fun j hj ↦ log_nonpos (hk j hj).le (by nlinarith [mul_nonneg ht (Nat.cast_nonneg (α:=ℝ) j)])

theorem cutWeight_le {ν : ℝ} (hν : 0≤ν) {p : V} (ht : 0≤p 1) (k : ℕ) :
    cutWeight ν p k≤UnivariateML.CMP.weight (p 0) ν k := by
  unfold cutWeight
  split
  · have h := exp_le_one_iff.mpr (fallLog_nonpos hν ht ‹_›)
    exact mul_le_of_le_one_right (exp_pos _).le h
  · exact (exp_pos _).le

theorem cutWeight_summable {ν : ℝ} (hν : 0<ν) {p : V} (ht : 0≤p 1) :
    Summable (cutWeight ν p) :=
  (UnivariateML.CMP.summable_weight (η:=p 0) (Or.inl hν)).of_nonneg_of_le
    (cutWeight_nonneg ν p) (cutWeight_le hν.le ht)

theorem cutWeight_zero (ν : ℝ) (p : V) : cutWeight ν p 0=1 := by
  have h : admissibleCount (p 1) 0 := by simp [admissibleCount]
  simp [cutWeight,h,fallLog,UnivariateML.CMP.weight,UnivariateML.CMP.logFactorial]

theorem Z_pos {ν : ℝ} (hν : 0<ν) {p : V} (ht : 0≤p 1) : 0<Z ν p :=
  (cutWeight_summable hν ht).tsum_pos (cutWeight_nonneg ν p) 0 (by rw [cutWeight_zero]; norm_num)

theorem admissible_iff {N k : ℕ} (hN : 0<N) :
    admissibleCount ((N:ℝ)⁻¹) k ↔ k≤N := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  constructor
  · intro h
    by_contra! he
    have hh := h N (Finset.mem_range.mpr he)
    rw [inv_mul_cancel₀ hN0.ne',sub_self] at hh
    exact (lt_irrefl _ hh)
  · intro h j hj
    have h' : (j:ℝ)<N := by exact_mod_cast (Finset.mem_range.mp hj).trans_le h
    have hh := (div_lt_one hN0).mpr h'
    rw [div_eq_mul_inv,mul_comm] at hh
    linarith

theorem finite_fallLog {N k : ℕ} (hN : 0<N) (hk : k≤N) (ν : ℝ) :
    fallLog ν ((N:ℝ)⁻¹) k =
      ν*(log (N.choose k:ℝ)+UnivariateML.CMP.logFactorial k-(k:ℝ)*log (N:ℝ)) := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have hpos (j : ℕ) (hj : j∈Finset.range k) : 0<1-(N:ℝ)⁻¹*(j:ℝ) :=
    (admissible_iff hN).mpr hk j hj
  have hchoose : 0<(N.choose k:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
  have hfac : 0<(k.factorial:ℝ) := by positivity
  have he : (∏ j∈Finset.range k, (1-(N:ℝ)⁻¹*(j:ℝ))) =
      (N.choose k:ℝ)*(k.factorial:ℝ)/(N:ℝ)^k := by
    have h : (∏ j∈Finset.range k, ((N:ℝ)-(j:ℝ)))=(N.choose k:ℝ)*(k.factorial:ℝ) := by
      have hh := congrArg (fun n : ℕ ↦ (n:ℝ)) (Nat.descFactorial_eq_factorial_mul_choose N k)
      simp only [Nat.descFactorial_eq_prod_range,Nat.cast_mul,Nat.cast_prod] at hh
      rw [mul_comm,← hh]
      exact Finset.prod_congr rfl fun j hj ↦ (Nat.cast_sub ((Finset.mem_range.mp hj).le.trans hk)).symm
    calc
      _ = ∏ j∈Finset.range k, ((N:ℝ)-(j:ℝ))/(N:ℝ) := by
        apply Finset.prod_congr rfl
        intro j hj
        field_simp <;> ring
      _ = _ := by rw [Finset.prod_div_distrib,Finset.prod_const,Finset.card_range,h]
  unfold fallLog
  rw [← log_prod (fun j hj ↦ (hpos j hj).ne'),he,
    log_div (mul_ne_zero hchoose.ne' hfac.ne') (pow_ne_zero _ hN0.ne'),
    log_mul hchoose.ne' hfac.ne',log_pow]
  rfl

theorem cutWeight_finite {ν : ℝ} {p : V} {N : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹)
    (k : Fin (N+1)) :
    cutWeight ν p k.val=UnivariateML.Discrete3CMB.weight N (p 0-ν*log (N:ℝ)) ν k := by
  unfold cutWeight
  rw [ht,if_pos ((admissible_iff hN).mpr (Nat.lt_succ_iff.mp k.isLt)),finite_fallLog hN (Nat.lt_succ_iff.mp k.isLt)]
  unfold UnivariateML.Discrete3CMB.weight UnivariateML.Discrete3CMB.height UnivariateML.CMP.weight
  rw [← exp_add]
  congr 1
  ring

theorem cutWeight_beyond {ν : ℝ} {p : V} {N k : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹)
    (hk : N<k) : cutWeight ν p k=0 := by
  unfold cutWeight
  rw [ht,if_neg (fun h ↦ (not_le.mpr hk) ((admissible_iff hN).mp h))]

theorem Z_finite {ν : ℝ} {p : V} {N : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹) :
    Z ν p=∑ k : Fin (N+1),UnivariateML.Discrete3CMB.weight N (p 0-ν*log (N:ℝ)) ν k := by
  unfold Z
  rw [tsum_eq_sum (s:=Finset.range (N+1)) (fun k hk ↦ cutWeight_beyond hN ht (by
    simpa [Finset.mem_range] using hk))]
  rw [← Fin.sum_univ_eq_sum_range]
  exact Finset.sum_congr rfl fun k _ ↦ cutWeight_finite hN ht k

theorem mass_cutWeight (ν : ℝ) (hν : 0<ν) {p : V} (hp : p∈latticeDomain) (k : ℕ) :
    mass ν hν k p=cutWeight ν p k/Z ν p := by
  rcases hp with h|⟨N,hN,ht⟩
  · have he : ∀ k, cutWeight ν p k=UnivariateML.CMP.weight (p 0) ν k := by
      intro k
      unfold cutWeight
      rw [h]
      have hh : admissibleCount 0 k := by simp [admissibleCount]
      rw [if_pos hh]
      simp [fallLog]
    unfold Z
    simp_rw [he]
    unfold mass fitLaw
    rw [if_pos h]
    exact CMPAtoms.law_mass _ _ (show (p 0,ν)∈UnivariateML.CMP.domain from Or.inl hν) _
  · have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    have ht0 : p 1≠0 := ht ▸ (inv_pos.mpr hN0).ne'
    unfold mass fitLaw
    rw [if_neg ht0]
    unfold naturalRate
    rw [size_eq ht,Z_finite hN ht]
    by_cases hk : k≤N
    · let i : Fin (N+1) := ⟨k,by omega⟩
      rw [show k=i.val from rfl,CMBAtoms.lawNat_mass,cutWeight_finite hN ht]
      rfl
    · rw [CMBAtoms.lawNat_mass_zero (lt_of_not_ge hk),cutWeight_beyond hN ht (lt_of_not_ge hk),zero_div]

theorem admissible_near_truth (η : ℝ) (k : ℕ) :
    ∀ᶠ p : V in 𝓝 (truth η), admissibleCount (p 1) k := by
  unfold admissibleCount
  classical
  apply (Filter.eventually_all_finset _).mpr
  intro j hj
  have hc : Continuous (fun p : V ↦ 1-p 1*(j:ℝ)) := by fun_prop
  exact hc.continuousAt.eventually (lt_mem_nhds (by change (0:ℝ)<1-0*(j:ℝ); simp))

theorem cutWeight_continuousAt (ν η : ℝ) (k : ℕ) :
    ContinuousAt (fun p : V ↦ cutWeight ν p k) (truth η) := by
  have he : (fun p : V ↦ cutWeight ν p k) =ᶠ[𝓝 (truth η)]
      (fun p ↦ UnivariateML.CMP.weight (p 0) ν k*exp (fallLog ν (p 1) k)) := by
    filter_upwards [admissible_near_truth η k] with p hp
    simp [cutWeight,hp]
  apply ContinuousAt.congr_of_eventuallyEq _ he
  have hc : ContinuousAt (fun p : V ↦ fallLog ν (p 1) k) (truth η) := by
    unfold fallLog
    apply continuousAt_const.mul
    have hs : ∀ l : ℕ, ContinuousAt (fun p : V ↦ ∑ j∈Finset.range l, log (1-p 1*(j:ℝ))) (truth η) := by
      intro l
      induction l with
      | zero => simpa using (continuousAt_const : ContinuousAt (fun _ : V ↦ (0:ℝ)) (truth η))
      | succ l ih =>
        simp only [Finset.sum_range_succ]
        exact ih.add (ContinuousAt.log (by fun_prop) (by change (1:ℝ)-0*(l:ℝ)≠0; simp))
    exact hs k
  exact (show ContinuousAt (fun p : V ↦ UnivariateML.CMP.weight (p 0) ν k) (truth η) by
    unfold UnivariateML.CMP.weight; fun_prop).mul (Real.continuous_exp.continuousAt.comp hc)

theorem Z_tendsto (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    Tendsto (Z ν) (𝓝[latticeDomain] (truth η)) (𝓝 (Z ν (truth η))) := by
  unfold Z
  apply tendsto_tsum_of_dominated_convergence (UnivariateML.CMP.summable_weight (η:=η+1) (Or.inl hν))
  · intro k
    exact (cutWeight_continuousAt ν η k).tendsto.mono_left nhdsWithin_le_nhds
  · have he : ∀ᶠ p : V in 𝓝[latticeDomain] (truth η), p 0<η+1 :=
      (show Continuous (fun p : V ↦ p 0) by fun_prop).continuousAt.tendsto.eventually
        (Iio_mem_nhds (by change η<η+1; linarith)) |>.filter_mono nhdsWithin_le_nhds
    filter_upwards [he,self_mem_nhdsWithin] with p hp hD
    intro k
    rw [Real.norm_of_nonneg (cutWeight_nonneg ν p k)]
    refine (cutWeight_le hν.le (lattice_nonneg hD) k).trans ?_
    unfold UnivariateML.CMP.weight
    exact exp_le_exp.mpr (sub_le_sub_right (mul_le_mul_of_nonneg_right hp.le (Nat.cast_nonneg _)) _)

theorem mass_tendsto (ν : ℝ) (hν : 0<ν) (η : ℝ) (k : ℕ) :
    Tendsto (mass ν hν k) (𝓝[latticeDomain] (truth η))
      (𝓝 (mass ν hν k (truth η))) := by
  have hD : truth η∈latticeDomain := Or.inl rfl
  rw [mass_cutWeight ν hν hD k]
  apply Tendsto.congr' _ ((cutWeight_continuousAt ν η k).tendsto.mono_left nhdsWithin_le_nhds |>.div
    (Z_tendsto ν hν η) (Z_pos hν (lattice_nonneg hD)).ne')
  filter_upwards [self_mem_nhdsWithin] with p hp
  exact (mass_cutWeight ν hν hp k).symm

end
end Asymptotics.CMBGrowingFace
end
