module

public import Asymptotics.Families.FKMLContactFastApprox
public import Asymptotics.Families.FKMLContactFastAverage
public import Asymptotics.Families.FKMLContactFastUniform
public import Asymptotics.Families.FKMLContactGapTripleSum
import Mathlib.Tactic

set_option linter.style.header false

/-! # The regular score equation when both FKML endpoints move

Issue #142. The shape and endpoint errors are still coupled here. The
score at fixed endpoints controls shape up to a multiple of the opposite
endpoint displacement. The pinned minimum costs less than root-n noise.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Fast

variable {t b R m H ε : ℝ}

private theorem aggregate {n : ℕ} (hn : 0 < n) {p v : ℕ → ℝ} {A : ℕ → ℝ} {K : ℝ}
    (hK : 0 < K) (hzero : (∑ j ∈ Finset.range n, J b (log (v j))) = 0)
    (htail : ∑ j ∈ Finset.range n, A j ≤ n*ε)
    (hgap : ∑ j ∈ Finset.range n, |G b (log (v j))-G t (log (p j))| ≤ R*n*(|H|+m))
    (hs : |(n:ℝ)⁻¹*(∑ j ∈ Finset.range n, slope t (log (p j))) + info t| ≤ ε)
    (hmin : K*R*√(n:ℝ)*m ≤ ε)
    (h : ∀ j < n, |J b (log (v j))-J t (log (p j))-slope t (log (p j))*(b-t)| ≤
      (ε+A j)*|b-t| + K*|G b (log (v j))-G t (log (p j))|) :
    |info t*(√(n:ℝ)*(b-t)) - (√(n:ℝ))⁻¹*(∑ j ∈ Finset.range n, J t (log (p j)))| ≤
      3*ε*(1+|√(n:ℝ)*(b-t)|) + K*R*√(n:ℝ)*|H| := by
  have h₀ := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum (s:=Finset.range n) fun j hj ↦ h j (Finset.mem_range.mp hj))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,hzero,zero_sub,← Finset.sum_mul,
    Finset.sum_add_distrib,← Finset.sum_mul,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at h₀
  have hn0 : 0 < (n:ℝ) := by positivity
  have hn1 := sqrt_pos.mpr hn0
  have hs' := mul_le_mul_of_nonneg_left hs hn0.le
  rw [← abs_of_pos hn0,← abs_mul,abs_of_pos hn0,mul_add,mul_inv_cancel_left₀ hn0.ne'] at hs'
  have h₁ := mul_le_mul_of_nonneg_right hs' (abs_nonneg (b-t))
  rw [← abs_mul] at h₁
  have h₂ := mul_le_mul_of_nonneg_left hmin hn1.le
  have h₃ := mul_le_mul_of_nonneg_right htail (abs_nonneg (b-t))
  have h₄ := mul_le_mul_of_nonneg_left hgap hK.le
  have hε := (abs_nonneg _).trans hs
  apply le_of_mul_le_mul_left _ hn1
  rw [← abs_of_pos hn1,← abs_mul,abs_of_pos hn1,mul_sub,mul_inv_cancel_left₀ hn1.ne',
    abs_mul (√(n:ℝ)),abs_of_pos hn1]
  have h₅ := sq_sqrt hn0.le
  rw [abs_le] at h₀ h₁ ⊢
  constructor <;> linarith only [h₀,h₁,h₂,h₃,h₄,mul_nonneg hn1.le hε,
    congrArg (fun x ↦ x*info t*(b-t)) h₅,congrArg (fun x ↦ x*ε*|b-t|) h₅,
    congrArg (fun x ↦ x*K*R*|H|) h₅,congrArg (fun x ↦ x*K*R*m) h₅]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (ht : t ∈ Ico (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht in
private theorem min_small {A : ℝ} (ha : 0 < A) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, A*√(i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2 ≤ ε := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s ⟨by linarith [ht.1],ht.2.le⟩))
  intro R hR
  have hl := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [highProbability_atTop P (hl.eventually (eventually_gt_atTop (A*R/ε)))]
    with i hi hb
  change A*R/ε < √(i.1:ℝ) at hi
  apply le_of_mul_le_mul_left _ ((by positivity : 0 < A*R/ε).trans hi)
  rw [norm_eq_abs] at hb
  change |(i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2| ≤ R at hb
  rw [show √(i.1:ℝ)*(A*√(i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2) =
    A*((i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2) by
      rw [← mul_assoc, mul_left_comm _ A, ← sq, sq_sqrt (Nat.cast_nonneg _),mul_assoc]]
  exact (mul_le_mul_of_nonneg_left ((le_abs_self _).trans hb) ha.le).trans
    ((div_lt_iff₀ he).mp hi).le

include ht in
theorem equation (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScaleOpposite Q) :
    Approx s t Q := by
  intro ε he
  let η := ε/3
  have hη : 0 < η := by unfold η; positivity
  have ht' : t ∈ Ioo (1/3:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  let u := fromSide s true
  obtain ⟨C,hC,hlin⟩ := linearize (t:=t) ⟨ht'.1.le,ht'.2.le⟩
  obtain ⟨d,hd,_,htail⟩ := tail_bound u hC hη
  obtain ⟨K,hK,δ,hδ,hb⟩ := hlin d hd η hη
  obtain ⟨R,hR,hgap⟩ := gap_sum s ht hm h
  refine ⟨K*R,by positivity,?_⟩
  refine highProbability_of_ae_imp ((triple_sample s ht hm h).and
    (hgap.and (min_small s ht (mul_pos hK hR) hη))) ?_ ?_
  · intro n
    have h₁ := hm n
    have h₂ := aemeasurable_sampleMin (leftGaps s 1 t) n
    have h₃ := (clt s ht).forall_aemeasurable n
    dsimp only
    unfold tripleShift
    exact nullMeasurableSet_le (by fun_prop) (by fun_prop)
  filter_upwards [fit_tendsto s ⟨by linarith [ht.1],ht.2.le⟩ h,htail,slope_lln u ht,score_eq s t]
    with w hw htail' hs heq
  have hfit : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := hw.snd_nhds.snd_nhds
  filter_upwards [htail',Metric.tendsto_nhds.mp hs η hη,Metric.tendsto_nhds.mp hfit δ hδ,
    hfit.eventually (Ioo_mem_nhds ht'.1 ht'.2)] with n htail'' hs' hd' hb' haux
  obtain ⟨⟨hn,_,_,_,_,_,hp,v,hv,_,_,hz⟩,hg,hm'⟩ := haux
  rw [Real.dist_eq,sub_neg_eq_add,empiricalMean,smul_eq_mul] at hs'
  rw [Real.dist_eq] at hd'
  have hzero : (∑ j ∈ Finset.range n, J (Q n w).2.2 (log (v j))) = 0 := by
    refine Eq.trans (Finset.sum_congr rfl fun j hj ↦ ?_) hz
    exact (component_eq _ (hv j (Finset.mem_range.mp hj)).1).symm
  dsimp only
  rw [heq n,normalizedScore,smul_eq_mul]
  have H := aggregate (t:=t) hn hK hzero htail'' (hg v hv) hs'.le hm'
    (fun j hj ↦ hb _ ⟨hb'.1.le,hb'.2.le⟩ hd' _ (hp j hj) _ (hv j hj).1)
  rw [show 3*η = ε by unfold η;ring] at H
  exact H

end Asymptotics.FKMLContact.Fast
