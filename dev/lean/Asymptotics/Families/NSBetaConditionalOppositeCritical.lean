module

public import Asymptotics.Families.NSBetaConditionalOpposite
public import Asymptotics.Families.NSBetaConditionalTwoStatistics
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalOppositeCritical
open NSBetaConditionalOpposite NSBetaCriticalJoint NSBetaMixedScores
open NSBetaConditionalStatistics
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- In these coordinates the regular/critical endpoint is on the left;
the subunit endpoint is on the right. The latter is plugged in at the
sample maximum. -/
noncomputable def data (p : V) (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) :
    ℝ×ℝ×ℝ :=
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  (rightSum t n w-∑ i : Fin n,log (1-t.obs i w),
    leftSum t n w-∑ i : Fin n,log (t.obs i w),Threshold.sampleMin t n w)

noncomputable def adjust (p q : V) (n : ℕ) (d : ℝ×ℝ×ℝ) (u : ℝ) :=
  (q 0-p 0)*d.1+(q 1-p 1)*d.2.1+
    (NSBetaConditionalJoint.partition q-NSBetaConditionalJoint.partition p)+
    correction n (q 1) (q 0) d.2.2 u

noncomputable def conditional (p : V) (ha : 0<p 0) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  jointContrast p e s n w z+adjust p (nuisance p e n z.2) n (data p ha hb s n w) (z.1/rate n)

theorem data_measurable (p : V) (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) :
    AEMeasurable (data p ha hb s n) P := by
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  exact ((rightSum_measurable t n).sub (Finset.aemeasurable_fun_sum _ fun i _ ↦
    ((t.law i.val).aemeasurable.const_sub 1).log)).prodMk
    (((leftSum_measurable t n).sub (Finset.aemeasurable_fun_sum _ fun i _ ↦
      (t.law i.val).aemeasurable.log)).prodMk (Threshold.aemeasurable_sampleMin t n))

/-- The reflected deleted shape statistics are negligible at the regular
scale, including the shape belonging to the moving opposite edge. -/
theorem data_errors (p : V) (ha : 0<p 0) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*(data p ha hb s n w).1) atTop (fun _ ↦ 0) ∧
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*(data p ha hb s n w).2.1) atTop (fun _ ↦ 0) :=
  ⟨right_error hb ha (by linarith) _,left_error hb ha hb1 _⟩

def swap (p : V) : V := WithLp.toLp 2 ![p 1,p 0]

def swapEmbedding (e : Fin k ↪ Fin 2) : Fin k ↪ Fin 2 :=
  e.trans (Equiv.swap (0:Fin 2) 1).toEmbedding

theorem swap_nuisance (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) (v : F) :
    nuisance (swap p) (swapEmbedding e) n v = swap (nuisance p e n v) := by
  ext i
  fin_cases i <;>
    simp only [nuisance,swap,swapEmbedding,PiLp.add_apply,PiLp.smul_apply,
      WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons,
      Held.includeCoordinates_apply,Function.Embedding.trans_apply,Equiv.toEmbedding_apply]
  all_goals
    congr 2
    apply Finset.sum_congr rfl
    intro j _
    have h : e j = 0 ∨ e j = 1 := by omega
    rcases h with h | h <;> simp [h,Equiv.swap_apply_def]

theorem uniform_adjust {p : V} (ha : 0<p 0) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ∃ z : ℝ×F, |z.1|≤M/sqrt (n:ℝ) ∧ ‖z.2‖≤M ∧
      ε≤|adjust p (nuisance p e n z.2) n (data p ha hb s n w) z.1|}) atTop (𝓝 0) := by
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  obtain ⟨h0,h1⟩ := data_errors p ha hb hb1 s
  have H0 := tendstoInMeasure_iff_norm.mp h0 (ε/(4*M)) (by positivity)
  have H1 := tendstoInMeasure_iff_norm.mp h1 (ε/(4*M)) (by positivity)
  have H2 := uniform_correction (p:=swap p) hb ha hb1 (swapEmbedding e) t M (ε/4) hM (by positivity)
  have H := (H0.add H1).add H2
  simp only [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [NSBetaConditionalJoint.partition_uniform ha hb e M (ε/4) hM (by positivity),
    eventually_gt_atTop (0:ℕ)] with n hpart hn
  let A := {w | ε/(4*M)≤‖(sqrt (n:ℝ))⁻¹*(data p ha hb s n w).1-0‖}
  let B := {w | ε/(4*M)≤‖(sqrt (n:ℝ))⁻¹*(data p ha hb s n w).2.1-0‖}
  let D := {w | ∃ z : ℝ×F, |z.1|≤M/sqrt (n:ℝ) ∧ ‖z.2‖≤M ∧
    ε/4≤|correction n (nuisance (swap p) (swapEmbedding e) n z.2 0)
      (nuisance (swap p) (swapEmbedding e) n z.2 1) (Threshold.sampleMin t n w) z.1|}
  apply le_trans (measure_mono (t:=(A∪B)∪D) ?_) ((measure_union_le (A∪B) D).trans
    (add_le_add_left (measure_union_le A B) _))
  rintro w ⟨z,hu,hv,herr⟩
  by_contra hbad
  let q := nuisance p e n z.2
  let d := data p ha hb s n w
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hd0 : |(sqrt (n:ℝ))⁻¹*d.1|<ε/(4*M) := by
    apply lt_of_not_ge
    intro h
    apply hbad
    left; left
    simpa only [A,B,mem_setOf_eq,sub_zero,Real.norm_eq_abs,d] using h
  have hd1 : |(sqrt (n:ℝ))⁻¹*d.2.1|<ε/(4*M) := by
    apply lt_of_not_ge
    intro h
    apply hbad
    left; right
    simpa only [A,B,mem_setOf_eq,sub_zero,Real.norm_eq_abs,d] using h
  have hc : |correction n (q 1) (q 0) d.2.2 z.1|<ε/4 := by
    apply lt_of_not_ge
    intro h
    apply hbad
    right
    refine ⟨z,hu,hv,?_⟩
    rw [swap_nuisance]
    exact h
  have hq (i : Fin 2) : |q i-p i|≤M/sqrt (n:ℝ) :=
    (nuisance_norm e hn z.2 i).trans (div_le_div_of_nonneg_right hv hs.le)
  have hterm (i : Fin 2) (D : ℝ) (hd : |(sqrt (n:ℝ))⁻¹*D|<ε/(4*M)) :
      |(q i-p i)*D|<ε/4 := by
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs)] at hd
    rw [abs_mul]
    calc
      _ ≤ (M/sqrt (n:ℝ))* |D| := mul_le_mul_of_nonneg_right (hq i) (abs_nonneg _)
      _ = M*((sqrt (n:ℝ))⁻¹* |D|) := by ring
      _ < M*(ε/(4*M)) := mul_lt_mul_of_pos_left hd hM
      _ = _ := by field_simp [hM.ne']
  change ε≤|(q 0-p 0)*d.1+(q 1-p 1)*d.2.1+
    (NSBetaConditionalJoint.partition q-NSBetaConditionalJoint.partition p)+
    correction n (q 1) (q 0) d.2.2 z.1| at herr
  have hh := abs_add_le ((q 0-p 0)*d.1+(q 1-p 1)*d.2.1+
    (NSBetaConditionalJoint.partition q-NSBetaConditionalJoint.partition p))
    (correction n (q 1) (q 0) d.2.2 z.1)
  have hh1 := abs_add_le ((q 0-p 0)*d.1+(q 1-p 1)*d.2.1)
    (NSBetaConditionalJoint.partition q-NSBetaConditionalJoint.partition p)
  have hh2 := abs_add_le ((q 0-p 0)*d.1) ((q 1-p 1)*d.2.1)
  linarith [hterm 0 d.1 hd0,hterm 1 d.2.1 hd1,hpart z.2 hv]


/-- The correction is the exact deleted physical likelihood contrast on
the feasible part of the critical window. -/
theorem physical_contrast {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    {n : ℕ} (w : Ω) (j : Fin n) (z : ℝ×F)
    (hj : s.obs j w=1-(data p ha hb s n w).2.2)
    (hwidth : 0<1-(data p ha hb s n w).2.2)
    (hwidth' : 0<1-(data p ha hb s n w).2.2+z.1/rate n)
    (hleft : ∀ i : Fin n,0<s.obs i w)
    (hleft' : ∀ i : Fin n,0<s.obs i w+z.1/rate n)
    (hright : ∀ i : Fin n,i≠j → s.obs i w<1-(data p ha hb s n w).2.2) :
    let U := 1-(data p ha hb s n w).2.2
    let u := z.1/rate n
    (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (-u) U (s.obs i w) (nuisance p e n z.2))-
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (s.obs i w) p)=
      conditional p ha hb e s n w z := by
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  let m := (data p ha hb s n w).2.2
  let U := 1-m
  let u := z.1/rate n
  let q := nuisance p e n z.2
  have hsum (v : ℝ) (r : V) (hw : 0<U+v) (hl : ∀ i : Fin n,0<s.obs i w+v) :
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (-v) U (s.obs i w) r)=
      (r 0-1)*((∑ i : Fin n,log (s.obs i w+v))-log (U+v))+
      (r 1-1)*(∑ i : Fin n,log (t.obs i w-m))-
      ((n:ℝ)-1)*(r 0+r 1-1)*log (U+v)-
      ((n:ℝ)-1)*NSBetaConditionalJoint.partition r := by
    have he (i : Fin n) (hi : i≠j) :
        NSBeta.logDensity (-v) U (s.obs i w) r=
        (r 0-1)*log (s.obs i w+v)+(r 1-1)*log (t.obs i w-m)-
        (r 0+r 1-1)*log (U+v)-NSBetaConditionalJoint.partition r := by
      unfold NSBeta.logDensity Beta.logDensity Beta.pairLogDensity NSBetaConditionalJoint.partition
      have hR : 0<t.obs i w-m := by
        rw [NSBetaConditionalTwoStatistics.reflect_obs]
        dsimp [U] at hright
        linarith [hright i hi]
      simp only [sub_neg_eq_add]
      have eq : 1-(s.obs i w+v)/(U+v)=(t.obs i w-m)/(U+v) := by
        rw [NSBetaConditionalTwoStatistics.reflect_obs]
        field_simp [hw.ne']
        dsimp [U]
        <;> ring
      rw [eq,Real.log_div (hl i).ne' hw.ne',Real.log_div hR.ne' hw.ne']
      ring
    have hsumL := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (s.obs i w+v)) (Finset.mem_univ j)
    rw [hj] at hsumL
    have hjt : t.obs j w=m := by
      rw [NSBetaConditionalTwoStatistics.reflect_obs,hj]
      dsimp [m]
      ring
    have hsumR := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (t.obs i w-m)) (Finset.mem_univ j)
    rw [hjt,sub_self,log_zero,add_zero] at hsumR
    rw [Finset.sum_congr rfl (fun i hi ↦ he i (Finset.mem_erase.mp hi).1)]
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,
      Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    rw [Nat.cast_sub (show 1≤n from Nat.succ_le_of_lt (Nat.zero_lt_of_lt j.isLt)),Nat.cast_one,hsumR]
    have hL : (∑ i ∈ Finset.univ.erase j,log (s.obs i w+v))=
        (∑ i : Fin n,log (s.obs i w+v))-log (U+v) := by
      dsimp [U,m]
      linarith [hsumL]
    rw [hL]
    ring
  change (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (-u) U (s.obs i w) q)-
    (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (s.obs i w) p)=_
  rw [hsum u q hwidth' hleft',show (0:ℝ)= -0 by ring,hsum 0 p (by simpa only [add_zero] using hwidth) (by simpa only [add_zero] using hleft)]
  simp only [add_zero]
  unfold conditional adjust jointContrast NSBetaMixedContrast.contrast correction data rightSum leftSum
    NSBetaConditionalScore.conditionalSum NSBetaConditionalScore.statistic NSBetaConditionalJoint.partition
  simp only [add_zero,log_one,mul_zero,sub_zero]
  rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (1-t.obs i w))]
  simp_rw [NSBetaConditionalTwoStatistics.reflect_obs ha hb s]
  have he (x : ℝ) : 1-(1-x)=x := by ring
  simp_rw [he]
  dsimp only [U,m,q,u,t,data]
  simp_rw [NSBetaConditionalTwoStatistics.reflect_obs ha hb s]
  try simp_rw [add_comm (z.1 / rate n)]
  ring_nf
  try simp_rw [add_comm (z.1 * (rate n)⁻¹)]
  ring

end Asymptotics.NSBetaConditionalOppositeCritical
