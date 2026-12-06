module
public import Asymptotics.Families.LeftInvBurrStable
public import Asymptotics.Families.PowerLayerContactClearance
import all Asymptotics.Families.BurrSeamConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrRate
open Burr (Chart domain logDensity z softplus_shift)
open BurrSeamConfine LeftInvBurrCollar LeftInvBurrStable
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}
local notation "sp" => GB2LayerCommon.softplus

theorem split {q : Chart} (hq : q∈domain) (y : ℝ) :
    logDensity y q=log (q.1*q.2.1)-(q.1*q.2.1)*(y-q.2.2)-
      (1+q.1)*sp (q.2.1*(q.2.2-y)) := by
  have h := softplus_shift (z y q)
  unfold logDensity z at *
  rw [← log_mul hq.1.ne' hq.2.1.ne']
  change log (q.1*q.2.1)+q.2.1*(y-q.2.2)-(q.1+1)*sp (q.2.1*(y-q.2.2))=_
  change sp (-(q.2.1*(y-q.2.2)))=sp (q.2.1*(y-q.2.2))-q.2.1*(y-q.2.2) at h
  rw [show q.2.1*(q.2.2-y)= -(q.2.1*(y-q.2.2)) by ring,h]
  ring

theorem log_upper_tail {q : Chart} (hq : q∈domain) (y : ℝ) :
    logDensity y q≤log (q.1*q.2.1)-(q.1*q.2.1)*(y-q.2.2) := by
  rw [split hq]
  exact sub_le_self _ (mul_nonneg (add_nonneg zero_le_one (show 0≤q.1 from hq.1.le)) ((le_max_right _ _).trans
    (PowerLayerContactClearance.softplus_contact _).le))

theorem log_upper_left {q : Chart} (hq : q∈domain) (y : ℝ) :
    logDensity y q≤log (q.1*q.2.1)+q.2.1*(y-q.2.2) := by
  unfold logDensity z
  rw [← log_mul hq.1.ne' hq.2.1.ne']
  apply sub_le_self
  exact mul_nonneg (add_nonneg (show 0≤q.1 from hq.1.le) zero_le_one) ((le_max_right _ _).trans
    (PowerLayerContactClearance.softplus_contact _).le)

theorem log_upper {q : Chart} (hq : q∈domain) (y : ℝ) :
    logDensity y q≤log (q.1*q.2.1) := by
  by_cases h : y≤q.2.2
  · exact (log_upper_left hq y).trans (by linarith [mul_nonpos_of_nonneg_of_nonpos hq.2.1.le (sub_nonpos.mpr h)])
  · exact (log_upper_tail hq y).trans (by
      exact sub_le_self _ (mul_nonneg (mul_pos hq.1 hq.2.1).le (sub_nonneg.mpr (le_of_not_ge h))))

/-- Every finite global competitor enters the small-shape large-power
collar at the exponential truth, in reflected (Pareto) log coordinates. -/
theorem free_competitors_near (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε R₀ : ℝ) (hε : 0<ε) (hR₀ : 0<R₀) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈domain,
      (∑ i : Fin n,(log a-a*s.obs i w))≤∑ i : Fin n,logDensity (s.obs i w) q →
      R₀<q.2.1 ∧ |q.2.2|<ε ∧ |q.1*q.2.1-a|<ε := by
  let _ := isProbabilityMeasure_expMeasure ha
  obtain ⟨lo,hi,B,l,u,D,hlo,hhi,hB,hl,hu,hD,G,hG,hcol⟩ := preliminary_collars ha s
  obtain ⟨c,hc,hgap⟩ := TrGammaHeldLayerRate.bulk_gap ha hlo hε (a₁:=hi)
  let t := min ε (c/(4*hi))
  have ht : 0<t := lt_min hε (by positivity)
  let e := min (1/a) (min (c/(4*(a+hi))) (lo*ε/(4*(a+hi))))
  have he : 0<e := lt_min (by positivity) (lt_min (by positivity) (by positivity))
  obtain ⟨η,hη,hηG⟩ := window_event_pos ha s (show (0:ℝ)≤0 by norm_num) (half_pos ht)
  let R := max R₀ (max 1 ((|log hi|+|log a-2|+1)/(η*(t/2))))
  have hR : 0<R := hR₀.trans_le (le_max_left _ _)
  obtain ⟨_,_,_,_,_,_,H,hH,hb⟩ := unbounded_power_collar ha s R hR
  obtain ⟨J,hJ,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s he
  refine ⟨fun n ↦ ((G n∩H n)∩event s 0 (t/2) η n)∩J n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
      (GenGammaFreePowerConfine.failure_inter hG hH) hηG) hJ,?_⟩
  intro n w hn hw q hq hwin
  obtain ⟨hk,hR',_,_⟩ := hb n w hn hw.1.1.2 q hq hwin
  obtain ⟨hA,hv⟩ := (hcol n w hn hw.1.1.1 q hq hwin).1 hk.le
  let A := q.1*q.2.1
  have hA0 : 0<A := mul_pos hq.1 hq.2.1
  have hm := (hmean n w hw.2).2
  let m := empiricalMean s id n w
  have hwin' : log a-a*m≤empiricalMean s (fun y ↦ logDensity y q) n w := by
    have H := mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr (Nat.cast_nonneg n))
    have H' : empiricalMean s (fun d ↦ log a-a*d) n w≤empiricalMean s (fun y ↦ logDensity y q) n w := by
      unfold empiricalMean
      simpa only [smul_eq_mul,← Fin.sum_univ_eq_sum_range] using H
    rw [mean_affine s hn] at H'
    exact H'
  have hM : log a-2≤log a-a*m := by
    have H : m≤a⁻¹+1/a := by have hd := (abs_lt.mp hm).2; dsimp [m,e] at *; have := min_le_left (1/a) (min (c/(4*(a+hi))) (lo*ε/(4*(a+hi)))); linarith
    have h := mul_le_mul_of_nonneg_left H ha.le
    have heq : a*(a⁻¹+1/a)=2 := by field_simp; norm_num
    rw [heq] at h
    linarith
  have hvt : q.2.2<t := by
    by_contra! hv'
    have hleft (y : ℝ) : logDensity y q≤log A-q.2.1*(t/2)*window 0 (t/2) y := by
      by_cases hy : y∈Ioo 0 (t/2)
      · rw [window,indicator_of_mem hy,mul_one]
        have H := log_upper_left hq y
        have h := mul_le_mul_of_nonneg_left (show y-q.2.2≤ -(t/2) by linarith [hy.2]) hq.2.1.le
        unfold A
        nlinarith
      · rw [window,indicator_of_notMem hy,mul_zero,sub_zero]
        exact log_upper hq y
    have H := mean_le s hleft (n:=n) (w:=w)
    rw [mean_affine s hn] at H
    have hP := mul_le_mul_of_nonneg_left hw.1.2.2 (show 0≤q.2.1*(t/2) from mul_nonneg hq.2.1.le (half_pos ht).le)
    have hL := log_le_log hA0 hA.2
    have hR'' : (|log hi|+|log a-2|+1)/(η*(t/2))<q.2.1 :=
      ((le_max_right 1 _).trans (le_max_right _ _)).trans_lt hR'
    have hE := (div_lt_iff₀ (mul_pos hη (half_pos ht))).mp hR''
    nlinarith only [H,hP,hL,hM,hwin',hE,le_abs_self (log hi),neg_abs_le (log a-2)]
  have H := mean_le s (fun y ↦ log_upper_tail hq y) (n:=n) (w:=w)
  rw [mean_affine s hn] at H
  have hfit : log a-a*m≤log A-A*(m-q.2.2) := by
    have heq : empiricalMean s (fun y ↦ y-q.2.2) n w=m-q.2.2 := by
      have h := mean_affine s (w:=w) hn (-q.2.2) (-1) (fun y ↦ y)
      simp only [neg_mul,sub_neg_eq_add,one_mul] at h
      change empiricalMean s (fun y ↦ y-q.2.2) n w=empiricalMean s (fun y ↦ y) n w-q.2.2
      simpa [sub_eq_add_neg,add_comm] using h
    rw [heq] at H
    exact hwin'.trans H
  have hG0 : 0≤A/a-1-log (A/a) := by linarith [log_le_sub_one_of_pos (div_pos hA0 ha)]
  have hG' : A/a-1-log (A/a)≤(a-A)*(m-a⁻¹)+A*q.2.2 := by
    rw [log_div hA0.ne' ha.ne',div_eq_mul_inv]
    nlinarith only [hfit,mul_inv_cancel₀ ha.ne']
  have hEm : (a-A)*(m-a⁻¹)≤(a+hi)*e := by
    have h1 : |a-A|≤a+hi := (abs_sub a A).trans (by rw [abs_of_pos ha,abs_of_pos hA0]; linarith [hA.2])
    have H := mul_le_mul h1 hm.le (abs_nonneg _) (by positivity : 0≤a+hi)
    rw [← abs_mul] at H
    exact (le_abs_self _).trans H
  have hEt : (a+hi)*e≤c/4 := by
    have h := (min_le_right (1/a) _).trans (min_le_left (c/(4*(a+hi))) (lo*ε/(4*(a+hi))))
    have H := (le_div_iff₀ (show 0<4*(a+hi) by positivity)).mp h
    nlinarith
  have hEv : A*q.2.2≤c/4 := by
    have H := mul_le_mul_of_nonneg_left hvt.le hA0.le
    have H' := mul_le_mul_of_nonneg_right hA.2 ht.le
    have H'' := (le_div_iff₀ (show 0<4*hi by positivity)).mp (min_le_right ε (c/(4*hi)))
    nlinarith
  have hAnear : |A-a|<ε := by
    by_contra! h
    linarith [hgap A hA h,hG',hEm,hEt,hEv]
  have hvlo : -ε<q.2.2 := by
    by_contra! h
    have h1 := (min_le_right (1/a) _).trans (min_le_right (c/(4*(a+hi))) (lo*ε/(4*(a+hi))))
    have h2 := (le_div_iff₀ (show 0<4*(a+hi) by positivity)).mp h1
    have h3 := mul_le_mul_of_nonneg_left h hA0.le
    have h4 := mul_le_mul_of_nonneg_right hA.1 hε.le
    nlinarith only [hG0,hG',hEm,h2,h3,h4,mul_pos hlo hε]
  exact ⟨(le_max_left _ _).trans_lt hR',abs_lt.mpr ⟨hvlo,hvt.trans_le (min_le_left _ _)⟩,hAnear⟩

#print axioms free_competitors_near
end Asymptotics.LeftInvBurrRate
