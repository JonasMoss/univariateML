module

public import Asymptotics.Families.CMBGrowingLimit
public import Asymptotics.Families.BinomialPoissonRecovery
import all Asymptotics.Families.CMBGrowingFace
import all Asymptotics.Families.CMBAtoms
import all Asymptotics.Families.CMPAtoms
import all Asymptotics.Face.NBinomUnconditional
import all UnivariateML.Family.Discrete3CMB
import all UnivariateML.Family.CMP
import Mathlib.Data.Nat.Choose.Sum
import Mathlib.MeasureTheory.Function.Floor
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped ENNReal NNReal unitInterval Matrix

namespace Asymptotics.BinomialPoissonLimit
noncomputable section
open Face FaceHessianCommon DiscreteGrowingSizeFace CMBGrowingFace
local notation "V" => EuclideanSpace ℝ (Fin 2)

def probability (η : ℝ) : I :=
  ⟨exp η/(1+exp η),by positivity,(div_le_one (by positivity)).mpr (by linarith)⟩

theorem probability_interior (η : ℝ) : (probability η:ℝ)∈Ioo 0 1 := by
  change 0<exp η/(1+exp η) ∧ exp η/(1+exp η)<1
  exact ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩

theorem probability_covers (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    probability (log ((p:ℝ)/(1-(p:ℝ))))=p := by
  apply Subtype.ext
  change exp (log ((p:ℝ)/(1-(p:ℝ))))/(1+exp (log ((p:ℝ)/(1-(p:ℝ)))))=p
  rw [exp_log (div_pos hp.1 (sub_pos.mpr hp.2))]
  field_simp [ne_of_gt (sub_pos.mpr hp.2)]
  ring

theorem weight_eq (N : ℕ) (η : ℝ) (k : Fin (N+1)) :
    UnivariateML.Discrete3CMB.weight N η 1 k=(N.choose k.val:ℝ)*(exp η)^k.val := by
  unfold UnivariateML.Discrete3CMB.weight UnivariateML.Discrete3CMB.height
  rw [one_mul,exp_add,exp_log (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))),mul_comm,
    mul_comm η,exp_nat_mul]

theorem partition_eq (N : ℕ) (η : ℝ) :
    (∑ k : Fin (N+1),UnivariateML.Discrete3CMB.weight N η 1 k)=(1+exp η)^N := by
  simp_rw [weight_eq]
  rw [Fin.sum_univ_eq_sum_range (fun k ↦ (N.choose k:ℝ)*(exp η)^k) (N+1)]
  rw [show 1+exp η=exp η+1 by ring,add_pow]
  apply Finset.sum_congr rfl
  intro k hk
  simp
  ring

theorem finite_law_eq (N : ℕ) (η : ℝ) :
    CMBAtoms.lawNat N η 1=binomial N (probability η) := by
  apply Measure.ext_of_singleton
  intro k
  apply (ENNReal.toReal_eq_toReal_iff' (measure_ne_top _ _) (measure_ne_top _ _)).mp
  change (CMBAtoms.lawNat N η 1).real {k}=(binomial N (probability η)).real {k}
  by_cases hk : k≤N
  · let i : Fin (N+1) := ⟨k,by omega⟩
    rw [show k=i.val from rfl,CMBAtoms.lawNat_mass,binomial_real_singleton]
    unfold CMBAtoms.cellMass
    rw [weight_eq,partition_eq]
    change (N.choose k:ℝ)*(exp η)^k/(1+exp η)^N =
      (N.choose k:ℝ)*(exp η/(1+exp η))^k*(1-exp η/(1+exp η))^(N-k)
    rw [show 1-exp η/(1+exp η)=1/(1+exp η) by field_simp; ring,div_pow,div_pow,one_pow]
    rw [mul_div_assoc, mul_assoc, div_mul_div_comm, ← pow_add, Nat.add_sub_of_le hk, mul_one]
  · rw [CMBAtoms.lawNat_mass_zero (lt_of_not_ge hk),binomial_real_singleton,Nat.choose_eq_zero_of_lt (lt_of_not_ge hk)]
    simp

theorem face_law_eq (η : ℝ) :
    fitLaw 1 one_pos (truth η)=poissonMeasure (exp η).toNNReal := by
  have hweight (k : ℕ) : UnivariateML.CMP.weight η 1 k=(exp η)^k/(k.factorial:ℝ) := by
    unfold UnivariateML.CMP.weight UnivariateML.CMP.logFactorial
    rw [one_mul,exp_sub,exp_log (by positivity : 0<(k.factorial:ℝ)),mul_comm η,exp_nat_mul]
  have hsum := hasSum_one_poissonMeasure (exp η).toNNReal
  have hsum' : HasSum (fun k : ℕ ↦ UnivariateML.CMP.weight η 1 k) (exp (exp η)) := by
    have h := hsum.mul_left (exp (exp η))
    convert h using 1
    · ext k
      rw [hweight,Real.coe_toNNReal _ (exp_pos _).le]
      rw [← mul_div_assoc,← mul_assoc,← exp_add,add_neg_cancel,exp_zero,one_mul]
    · ring
  apply Measure.ext_of_singleton
  intro k
  apply (ENNReal.toReal_eq_toReal_iff' (measure_ne_top _ _) (measure_ne_top _ _)).mp
  change mass 1 one_pos k (truth η)=(poissonMeasure (exp η).toNNReal).real {k}
  rw [truth_mass,CMPAtoms.cellMass,hsum'.tsum_eq,hweight,poissonMeasure_real_singleton,
    Real.coe_toNNReal _ (exp_pos _).le,exp_neg]
  ring

/-- Every positive integer size and interior probability is represented by
a finite point in the inverse-size chart. -/
theorem finite_covers {N : ℕ} (hN : 0<N) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ q∈latticeDomain, q 1=(N:ℝ)⁻¹ ∧ fitLaw 1 one_pos q=binomial N p := by
  let q : V := !₂[log ((p:ℝ)/(1-(p:ℝ)))+log (N:ℝ),(N:ℝ)⁻¹]
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  refine ⟨q,Or.inr ⟨N,hN,rfl⟩,rfl,?_⟩
  unfold fitLaw
  rw [ite_eq_right (show q 1≠0 from inv_ne_zero hN0.ne'),size_eq (show q 1=(N:ℝ)⁻¹ from rfl)]
  have he : naturalRate 1 q=log ((p:ℝ)/(1-(p:ℝ))) := by
    unfold naturalRate
    rw [size_eq (show q 1=(N:ℝ)⁻¹ from rfl)]
    change log ((p:ℝ)/(1-(p:ℝ)))+log (N:ℝ)-1*log (N:ℝ)=_
    ring
  rw [he,finite_law_eq,probability_covers p hp]


/-- Change from the full mean/inverse-size chart into the natural-rate
chart. It is continuous near each positive-rate Poisson law, though
not at the degenerate endpoint laws. -/
def chart (z : ℝ×ℝ) : V := !₂[log (z.1/(1-z.1*z.2)),z.2]

def interiorChart : Set (ℝ×ℝ) := {z | 0<z.1 ∧ z.1*z.2<1}

theorem chart_measurable : Measurable chart := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · change Measurable (fun z : ℝ×ℝ ↦ log (z.1/(1-z.1*z.2)))
    fun_prop
  · exact measurable_snd

theorem chart_covers {z : ℝ×ℝ} (hz : z∈BinomialPoissonRecovery.domain)
    (hi : z∈interiorChart) :
    chart z∈latticeDomain ∧ fitLaw 1 one_pos (chart z)=BinomialPoissonRecovery.fitLaw z := by
  rcases hz.2 with ht | ⟨N,hN,ht,hbound⟩
  · have hq : chart z=truth (log z.1) := by
      ext i
      fin_cases i <;> simp [chart,truth,ht]
    refine ⟨Or.inl (show z.2=0 from ht),?_⟩
    rw [hq,face_law_eq,exp_log hi.1]
    simp [BinomialPoissonRecovery.fitLaw,ht]
  · let p : I := ⟨z.1*z.2,by rw [ht]; exact mul_nonneg hz.1 (by positivity),hi.2.le⟩
    have hp : (p:ℝ)∈Ioo 0 1 := ⟨by change 0<z.1*z.2; rw [ht]; exact mul_pos hi.1 (by positivity),hi.2⟩
    have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    have hz' : z=((N:ℝ)*(p:ℝ),(N:ℝ)⁻¹) := by
      apply Prod.ext
      · change z.1=(N:ℝ)*(z.1*z.2)
        rw [ht]
        field_simp
      · exact ht
    have he : naturalRate 1 (chart z)=log ((p:ℝ)/(1-(p:ℝ))) := by
      unfold naturalRate
      rw [size_eq (show (chart z) 1=(N:ℝ)⁻¹ from ht)]
      change log (z.1/(1-z.1*z.2))-1*log (N:ℝ)=log ((z.1*z.2)/(1-z.1*z.2))
      rw [one_mul,← log_div (div_pos hi.1 (sub_pos.mpr hi.2)).ne' hN0.ne']
      congr 1
      rw [ht]
      field_simp [show 1-z.1*(N:ℝ)⁻¹≠0 by rw [← ht]; exact (sub_pos.mpr hi.2).ne']
    refine ⟨Or.inr ⟨N,hN,ht⟩,?_⟩
    unfold fitLaw
    rw [ite_eq_right (show (chart z) 1≠0 by change z.2≠0; rw [ht]; exact inv_ne_zero hN0.ne'),
      size_eq (show (chart z) 1=(N:ℝ)⁻¹ from ht),he,finite_law_eq,probability_covers p hp]
    conv_rhs => rw [hz']
    exact (BinomialPoissonRecovery.covers hN p).2.symm

theorem lattice_law_in_full {q : V} (hq : q∈latticeDomain) :
    ∃ z∈BinomialPoissonRecovery.domain,
      fitLaw 1 one_pos q=BinomialPoissonRecovery.fitLaw z := by
  rcases hq with ht | ⟨N,hN,ht⟩
  · refine ⟨(exp (q 0),0),⟨(exp_pos _).le,Or.inl rfl⟩,?_⟩
    have he : q=truth (q 0) := by ext i; fin_cases i <;> simp [truth,ht]
    conv_lhs => rw [he,face_law_eq]
    simp [BinomialPoissonRecovery.fitLaw]
  · let p := probability (naturalRate 1 q)
    refine ⟨((N:ℝ)*(p:ℝ),(N:ℝ)⁻¹),(BinomialPoissonRecovery.covers hN p).1,?_⟩
    unfold fitLaw
    have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    rw [ite_eq_right (by rw [ht]; exact inv_ne_zero hN0.ne'),size_eq ht,finite_law_eq,
      (BinomialPoissonRecovery.covers hN p).2]

theorem interiorChart_open : IsOpen interiorChart := by
  exact (isOpen_lt continuous_const continuous_fst).inter
    (isOpen_lt (continuous_fst.mul continuous_snd) continuous_const)

theorem chart_truth (η : ℝ) : chart (exp η,0)=truth η := by
  ext i
  fin_cases i <;> simp [chart,truth]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (η : ℝ) (s : IIDSample P (fitLaw 1 one_pos (truth η)))

theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass 1 one_pos) latticeDomain m) :
    let info := matrixInformation (information_posDef 1 one_pos η)
    let b := argmax halfspace_closed halfspace_zero info
    Consistent P m.estimate (truth η) ∧
    TendstoInDistribution (rootNError m.estimate (truth η)) atTop
      (b ∘ (J 1 one_pos η : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1 one_pos η)⁻¹) :=
  CMBGrowingFace.mle_limit 1 one_pos η s m hm

theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass 1 one_pos) latticeDomain m)
    (hf : ProductMaximizes s (mass 1 one_pos) nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood s (L 1 one_pos) n w (m.estimate n w)-
      sampleLogLikelihood s (L 1 one_pos) n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw :=
  CMBGrowingFace.profile_lr 1 one_pos η s m f hm hf

/-- Exact transfer from the full mean chart, including both endpoint
probabilities and the zero-rate Poisson, to the local natural chart.
Consistency of the full fit removes those degeneracies in probability. -/
def transformed (m : EstimatorSequence Ω (ℝ×ℝ)) : EstimatorSequence Ω V :=
  ⟨fun n w ↦ chart (m.estimate n w),
    fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩

def fullSample : IIDSample P (poissonMeasure (exp η).toNNReal) :=
  ⟨s.obs,s.independent,fun i ↦ by rw [← face_law_eq η]; exact s.law i⟩

theorem full_consistent (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
      BinomialPoissonRecovery.domain m) :
    Consistent P m.estimate (exp η,0) := by
  have hr : 0<(exp η).toNNReal := by exact Real.toNNReal_pos.mpr (exp_pos _)
  have h := BinomialPoissonRecovery.consistent (exp η).toNNReal hr (fullSample η s) m hm
  simpa [Real.coe_toNNReal _ (exp_pos _).le] using h

theorem transformed_maximizes (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
      BinomialPoissonRecovery.domain m) :
    ProductMaximizes s (mass 1 one_pos) latticeDomain (transformed m) := by
  have ht : (exp η,0)∈interiorChart := by simp [interiorChart,exp_pos]
  obtain ⟨r,hr,hsub⟩ := Metric.isOpen_iff.mp interiorChart_open (exp η,0) ht
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) (exp η,0)<r}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using
      (tendstoInMeasure_iff_dist.mp (full_consistent η s m hm)) r hr
  unfold ProductMaximizes at hm ⊢
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | ¬(m.estimate n w∈BinomialPoissonRecovery.domain ∧
      IsMaxOn (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w)
        BinomialPoissonRecovery.domain (m.estimate n w))} ∪ (H n)ᶜ) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra he
  have hgood : ¬¬(m.estimate n w∈BinomialPoissonRecovery.domain ∧
    IsMaxOn (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w)
       BinomialPoissonRecovery.domain (m.estimate n w)) := fun h ↦ he (Or.inl h)
  have hnear : ¬w∈(H n)ᶜ := fun h ↦ he (Or.inr h)
  have hmax : m.estimate n w∈BinomialPoissonRecovery.domain ∧
      IsMaxOn (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w)
        BinomialPoissonRecovery.domain (m.estimate n w) := not_not.mp hgood
  have hi : m.estimate n w∈interiorChart := hsub (by
    change dist (m.estimate n w) (exp η,0)<r
    exact not_not.mp hnear)
  obtain ⟨hdom,hlaw⟩ := chart_covers hmax.1 hi
  apply hw
  refine ⟨hdom,?_⟩
  intro q hq
  obtain ⟨z,hz,hzlaw⟩ := lattice_law_in_full hq
  have heq (k : ℕ) : mass 1 one_pos k q=BinomialPoissonRecovery.mass k z :=
    congrArg (fun μ : Measure ℕ ↦ μ.real {k}) hzlaw
  have hceq (k : ℕ) : mass 1 one_pos k (chart (m.estimate n w))=
      BinomialPoissonRecovery.mass k (m.estimate n w) :=
    congrArg (fun μ : Measure ℕ ↦ μ.real {k}) hlaw
  simpa [productLikelihood,transformed,fullSample,heq,hceq] using hmax.2 hz

theorem full_mle_limit (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
      BinomialPoissonRecovery.domain m) :
    let info := matrixInformation (information_posDef 1 one_pos η)
    let b := argmax halfspace_closed halfspace_zero info
    Consistent P m.estimate (exp η,0) ∧
    TendstoInDistribution (rootNError (transformed m).estimate (truth η)) atTop
      (b ∘ (J 1 one_pos η : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1 one_pos η)⁻¹) :=
  ⟨full_consistent η s m hm,
    (mle_limit η s (transformed m) (transformed_maximizes η s m hm)).2⟩

def fullNull : Set (ℝ×ℝ) := BinomialPoissonRecovery.domain ∩ {z | z.2=0}

theorem null_consistent (f : EstimatorSequence Ω (ℝ×ℝ))
    (hf : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass fullNull f) :
    Consistent P f.estimate (exp η,0) := by
  let r := (exp η).toNNReal
  have hr : 0<r := Real.toNNReal_pos.mpr (exp_pos _)
  have he : (r:ℝ)=exp η := Real.coe_toNNReal _ (exp_pos _).le
  have h := DiscreteGrowingSizeFace.product_consistent_of_mass_recovery
    (D:=fullNull) (p:=((r:ℝ),0))
    (show ((r:ℝ),0)∈fullNull from ⟨⟨r.property,Or.inl rfl⟩,rfl⟩)
    (BinomialPoissonRecovery.truth_positive r hr)
    (fun k ↦ by rw [BinomialPoissonRecovery.mass,BinomialPoissonRecovery.fitLaw_face])
    (BinomialPoissonRecovery.truth_integrable r hr)
    (fun z _ ↦ ⟨fun _ ↦ measureReal_nonneg,BinomialPoissonRecovery.normalized z⟩)
    (Finset.range 3)
    (fun _ hε ↦ by
      obtain ⟨δ,hδ,hsep⟩ := BinomialPoissonRecovery.mass_separation r hr hε
      exact ⟨δ,hδ,fun z hz hdist ↦ hsep z hz.1 hdist⟩)
    (fullSample η s) f hf
  rw [he] at h
  exact h

theorem transformed_null_maximizes (f : EstimatorSequence Ω (ℝ×ℝ))
    (hf : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass fullNull f) :
    ProductMaximizes s (mass 1 one_pos) nullDomain (transformed f) := by
  have ht : (exp η,0)∈interiorChart := by simp [interiorChart,exp_pos]
  obtain ⟨r,hr,hsub⟩ := Metric.isOpen_iff.mp interiorChart_open (exp η,0) ht
  let H (n : ℕ) : Set Ω := {w | dist (f.estimate n w) (exp η,0)<r}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using
      (tendstoInMeasure_iff_dist.mp (null_consistent η s f hf)) r hr
  unfold ProductMaximizes at hf ⊢
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hf.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | ¬(f.estimate n w∈fullNull ∧ IsMaxOn
      (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w)
        fullNull (f.estimate n w))} ∪ (H n)ᶜ) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra he
  have hg : f.estimate n w∈fullNull ∧ IsMaxOn
      (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w)
        fullNull (f.estimate n w) := not_not.mp (fun h ↦ he (Or.inl h))
  have hi : f.estimate n w∈interiorChart := hsub (by
    change dist (f.estimate n w) (exp η,0)<r
    exact not_not.mp (fun h ↦ he (Or.inr h)))
  obtain ⟨_,hlaw⟩ := chart_covers hg.1.1 hi
  apply hw
  refine ⟨hg.1.2,?_⟩
  intro q hq
  let z : ℝ×ℝ := (exp (q 0),0)
  have hz : z∈fullNull := ⟨⟨(exp_pos _).le,Or.inl rfl⟩,rfl⟩
  have hqt : q=truth (q 0) := by
    ext i
    fin_cases i
    · rfl
    · exact hq
  have hzlaw : fitLaw 1 one_pos q=BinomialPoissonRecovery.fitLaw z := by
    conv_lhs => rw [hqt,face_law_eq]
    simp [z,BinomialPoissonRecovery.fitLaw]
  have heq (k : ℕ) : mass 1 one_pos k q=BinomialPoissonRecovery.mass k z :=
    congrArg (fun μ : Measure ℕ ↦ μ.real {k}) hzlaw
  have hceq (k : ℕ) : mass 1 one_pos k (chart (f.estimate n w))=
      BinomialPoissonRecovery.mass k (f.estimate n w) :=
    congrArg (fun μ : Measure ℕ ↦ μ.real {k}) hlaw
  simpa [productLikelihood,transformed,fullSample,heq,hceq] using hg.2 hz

/-- The optimized LR of the exact binomial/Poisson law in the chart
transferred from full-domain estimators. Both endpoint laws are
retained in the optimization hypotheses. -/
theorem full_profile_lr (m f : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
        BinomialPoissonRecovery.domain m)
    (hf : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass fullNull f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood s (L 1 one_pos) n w (chart (m.estimate n w))-
      sampleLogLikelihood s (L 1 one_pos) n w (chart (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw :=
  profile_lr η s (transformed m) (transformed f)
    (transformed_maximizes η s m hm) (transformed_null_maximizes η s f hf)

/-- Closed Fisher matrix in (log N odds, inverse size) coordinates. -/
theorem information_eq (η : ℝ) :
    information 1 one_pos η =
      !![exp η,-(exp η)^2; -(exp η)^2,(exp η)^3+(exp η)^2/2] := by
  let r := (exp η).toNNReal
  have hr : (r:ℝ)=exp η := Real.coe_toNNReal _ (exp_pos _).le
  have e0 (k : ℕ) : statistic 1 k 0=(k:ℝ) := rfl
  have e1 (k : ℕ) : statistic 1 k 1=-((k:ℝ)*((k:ℝ)-1))/2 := by
     change -1*(k:ℝ)*((k:ℝ)-1)/2=-((k:ℝ)*((k:ℝ)-1))/2; ring
  have h (a b c d e : ℝ) :=
    Face.NBinom.poly_integral r a b c d e
  have hmean0 : (∫ k : ℕ, (k:ℝ) ∂poissonMeasure r)=exp η := by
    rw [(Face.NBinom.poisson_raw_moments r).1,hr]
  have hmean1 : (∫ k : ℕ, -((k:ℝ)*((k:ℝ)-1))/2 ∂poissonMeasure r)=-(exp η)^2/2 := by
    convert h 0 0 (-1/2) (1/2) 0 using 1
    · apply integral_congr_ae; exact ae_of_all _ fun k ↦ by ring
    · rw [hr]; ring
  ext i j
  unfold information
  rw [covariance_eq_sub (statistic_memLp 1 one_pos η i) (statistic_memLp 1 one_pos η j),
    face_law_eq]
  fin_cases i <;> fin_cases j
  · change (∫ k, statistic 1 k 0*statistic 1 k 0 ∂poissonMeasure r)-
      (∫ k,statistic 1 k 0 ∂poissonMeasure r)*(∫ k,statistic 1 k 0 ∂poissonMeasure r)=exp η
    simp_rw [e0,hmean0,← sq,(Face.NBinom.poisson_raw_moments r).2.1,hr]
    ring
  · change (∫ k, statistic 1 k 0*statistic 1 k 1 ∂poissonMeasure r)-
      (∫ k,statistic 1 k 0 ∂poissonMeasure r)*(∫ k,statistic 1 k 1 ∂poissonMeasure r)=-(exp η)^2
    simp_rw [e0,e1,hmean0,hmean1]
    have hm : (∫ k : ℕ, (k:ℝ)*(-((k:ℝ)*((k:ℝ)-1))/2) ∂poissonMeasure r)=
        -(exp η)^3/2-(exp η)^2 := by
      convert h 0 (-1/2) (1/2) 0 0 using 1
      · apply integral_congr_ae; exact ae_of_all _ fun k ↦ by ring
      · rw [hr]; ring
    rw [hm]; ring
  · change (∫ k, statistic 1 k 1*statistic 1 k 0 ∂poissonMeasure r)-
      (∫ k,statistic 1 k 1 ∂poissonMeasure r)*(∫ k,statistic 1 k 0 ∂poissonMeasure r)=-(exp η)^2
    simp_rw [e0,e1,hmean0,hmean1]
    have hm : (∫ k : ℕ, (-((k:ℝ)*((k:ℝ)-1))/2)*(k:ℝ) ∂poissonMeasure r)=
        -(exp η)^3/2-(exp η)^2 := by
      convert h 0 (-1/2) (1/2) 0 0 using 1
      · apply integral_congr_ae; exact ae_of_all _ fun k ↦ by ring
      · rw [hr]; ring
    rw [hm]; ring
  · change (∫ k, statistic 1 k 1*statistic 1 k 1 ∂poissonMeasure r)-
      (∫ k,statistic 1 k 1 ∂poissonMeasure r)*(∫ k,statistic 1 k 1 ∂poissonMeasure r)=
        (exp η)^3+(exp η)^2/2
    simp_rw [e1,hmean1]
    have hm : (∫ k : ℕ, (-((k:ℝ)*((k:ℝ)-1))/2)*(-((k:ℝ)*((k:ℝ)-1))/2) ∂poissonMeasure r)=
        (exp η)^4/4+(exp η)^3+(exp η)^2/2 := by
      convert h (1/4) (-1/2) (1/4) 0 0 using 1
      · apply integral_congr_ae; exact ae_of_all _ fun k ↦ by ring
      · rw [hr]; ring
    rw [hm]; ring

theorem full_mass_measurable (k : ℕ) : Measurable (BinomialPoissonRecovery.mass k) := by
  have hprob : Measurable (fun z : ℝ×ℝ ↦ (BinomialPoissonRecovery.prob z:ℝ)) := by
    change Measurable (fun z : ℝ×ℝ ↦ max 0 (min 1 (z.1*z.2)))
    fun_prop
  have hsize : Measurable BinomialPoissonRecovery.size := measurable_snd.inv.nat_floor
  have hfinite : Measurable (fun z : ℝ×ℝ ↦
      (binomial (BinomialPoissonRecovery.size z) (BinomialPoissonRecovery.prob z)).real {k}) := by
    simp_rw [binomial_real_singleton]
    have hc : Measurable (fun z : ℝ×ℝ ↦ ((BinomialPoissonRecovery.size z).choose k:ℝ)) :=
      (measurable_of_countable (fun N : ℕ ↦ (N.choose k:ℝ))).comp hsize
    have hp : Measurable (fun z : ℝ×ℝ ↦ (1-(BinomialPoissonRecovery.prob z:ℝ))^(BinomialPoissonRecovery.size z-k)) := by
      have hh : Measurable (fun x : ℝ×ℕ ↦ x.1^x.2) := by
        apply measurable_from_prod_countable_left
        intro N
        exact measurable_id.pow_const N
      exact hh.comp (((measurable_const.sub hprob)).prodMk ((measurable_of_countable (fun N : ℕ ↦ N-k)).comp hsize))
    exact (hc.mul (hprob.pow_const k)).mul hp
  have hface : Measurable (fun z : ℝ×ℝ ↦ (poissonMeasure z.1.toNNReal).real {k}) := by
    simp_rw [poissonMeasure_real_singleton]
    have hm : Measurable (fun z : ℝ×ℝ ↦ (z.1.toNNReal:ℝ)) := by
      change Measurable (fun z : ℝ×ℝ ↦ max z.1 0)
      fun_prop
    fun_prop
  have hzero : MeasurableSet {z : ℝ×ℝ | z.2=0} :=
    (isClosed_eq continuous_snd continuous_const).measurableSet
  have he : BinomialPoissonRecovery.mass k = fun z : ℝ×ℝ ↦
      if z∈{z : ℝ×ℝ | z.2=0} then (poissonMeasure z.1.toNNReal).real {k}
      else (binomial (BinomialPoissonRecovery.size z) (BinomialPoissonRecovery.prob z)).real {k} := by
    funext z
    unfold BinomialPoissonRecovery.mass BinomialPoissonRecovery.fitLaw
    split <;> simp_all
  rw [he]
  exact hface.ite hzero hfinite

omit [IsProbabilityMeasure P] in
theorem full_sample_measurable (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood (fullSample η s)
      (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (m.estimate n w)) P := by
  have hm : Measurable (fun x : (ℝ×ℝ)×ℕ ↦ log (BinomialPoissonRecovery.mass x.2 x.1)) := by
    apply measurable_from_prod_countable_left
    intro k
    exact (full_mass_measurable k).log
  unfold sampleLogLikelihood
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    hm.comp_aemeasurable ((m.measurable_estimate n).aemeasurable.prodMk (s.law i).aemeasurable)

omit [IsProbabilityMeasure P] in
theorem full_sample_agrees {D : Set (ℝ×ℝ)} (hD : D⊆BinomialPoissonRecovery.domain)
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass D m)
    (hc : Consistent P m.estimate (exp η,0)) :
    Tendsto (fun n ↦ P {w | sampleLogLikelihood (fullSample η s)
        (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (m.estimate n w) ≠
        sampleLogLikelihood s (L 1 one_pos) n w (chart (m.estimate n w))}) atTop (𝓝 0) := by
  have ht : (exp η,0)∈interiorChart := by simp [interiorChart,exp_pos]
  obtain ⟨r,hr,hsub⟩ := Metric.isOpen_iff.mp interiorChart_open (exp η,0) ht
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) (exp η,0)<r}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hc) r hr
  unfold ProductMaximizes at hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | ¬(m.estimate n w∈D ∧ IsMaxOn
      (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w) D (m.estimate n w))} ∪
      (H n)ᶜ) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra he
  have hg : m.estimate n w∈D ∧ IsMaxOn
      (productLikelihood (fullSample η s) BinomialPoissonRecovery.mass n w) D (m.estimate n w) :=
    not_not.mp (fun h ↦ he (Or.inl h))
  have hi : m.estimate n w∈interiorChart := hsub (by
    change dist (m.estimate n w) (exp η,0)<r
    exact not_not.mp (fun h ↦ he (Or.inr h)))
  obtain ⟨_,hlaw⟩ := chart_covers (hD hg.1) hi
  apply hw
  unfold sampleLogLikelihood
  apply Finset.sum_congr rfl
  intro i hi'
  change log (BinomialPoissonRecovery.mass (s.obs i w) (m.estimate n w))=
    log (mass 1 one_pos (s.obs i w) (chart (m.estimate n w)))
  exact congrArg (fun μ : Measure ℕ ↦ log (μ.real {s.obs i w})) hlaw.symm

/-- LR of the actual full probability models, not only its reparametrized
version on the positive-rate chart. -/
theorem full_model_lr (m f : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
        BinomialPoissonRecovery.domain m)
    (hf : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass fullNull f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood (fullSample η s)
      (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (m.estimate n w)-
      sampleLogLikelihood (fullSample η s)
      (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  apply limit_of_sub_tendstoInMeasure (full_profile_lr η s m f hm hf)
    (fun n ↦ ((full_sample_measurable η s m n).sub (full_sample_measurable η s f n)).const_mul 2)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hM := full_sample_agrees η s Subset.rfl m hm (full_consistent η s m hm)
  have hF := full_sample_agrees η s inter_subset_left f hf (null_consistent η s f hf)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hM.add hF) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {w | sampleLogLikelihood (fullSample η s) (fun k z ↦ log (BinomialPoissonRecovery.mass k z))
      n w (m.estimate n w) ≠ sampleLogLikelihood s (L 1 one_pos) n w (chart (m.estimate n w))} ∪
    {w | sampleLogLikelihood (fullSample η s) (fun k z ↦ log (BinomialPoissonRecovery.mass k z))
      n w (f.estimate n w) ≠ sampleLogLikelihood s (L 1 one_pos) n w (chart (f.estimate n w))}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra he
  have h1 : sampleLogLikelihood (fullSample η s) (fun k z ↦ log (BinomialPoissonRecovery.mass k z))
      n w (m.estimate n w) = sampleLogLikelihood s (L 1 one_pos) n w (chart (m.estimate n w)) :=
    not_not.mp (fun h ↦ he (Or.inl h))
  have h2 : sampleLogLikelihood (fullSample η s) (fun k z ↦ log (BinomialPoissonRecovery.mass k z))
      n w (f.estimate n w) = sampleLogLikelihood s (L 1 one_pos) n w (chart (f.estimate n w)) :=
    not_not.mp (fun h ↦ he (Or.inr h))
  simp only [mem_ofPred_eq,Pi.sub_apply,sub_zero] at hw
  rw [h1,h2,sub_self,norm_zero] at hw
  exact hε.not_ge hw

end
end Asymptotics.BinomialPoissonLimit
end
