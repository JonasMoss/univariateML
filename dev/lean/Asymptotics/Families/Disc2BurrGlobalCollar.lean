module

public import Asymptotics.Families.Disc2BurrHighExclusion
public import Asymptotics.Families.TrGammaHeldLayerRate
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrGlobalCollar
open Burr Disc2BurrGlobalBounds Disc2BurrGlobalSeparation Disc2BurrHighExclusion

local notation "sp" => UnivariateML.BurrHeld.softplus

theorem exp_interval_pos {a l r : ℝ} (ha : 0<a) (hl : 0≤l) (hr : l<r) :
    0<expMeasure a (Ioo l r) := by
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm := (measurable_exponentialPDFReal a).ennreal_ofReal
  change (volume.withDensity (exponentialPDF a)) (Ioo l r)=0 at hz
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | exponentialPDF a x≠0}∩Ioo l r=Ioo l r := by
    ext x
    constructor
    · exact fun hx ↦ hx.2
    · intro hx
      refine ⟨?_,hx⟩
      change exponentialPDF a x≠0
      rw [exponentialPDF_of_nonneg (hl.trans hx.1.le)]
      exact (ENNReal.ofReal_pos.mpr (by positivity)).ne'
  change (volume:Measure ℝ) ({x | exponentialPDF a x≠0}∩Ioo l r)=0 at h
  rw [he] at h
  exact (isOpen_Ioo.measure_pos (μ:=(volume:Measure ℝ)) (nonempty_Ioo.mpr hr)).ne' h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem sum_gap_nonpos {a : ℝ} (s : IIDSample P (expMeasure a)) {n : ℕ} {ω : Ω}
    (q : Chart) (h : (∑ i : Fin n, (log a-a*s.obs i ω))≤
      ∑ i : Fin n,logDensity (s.obs i ω) q) :
    gap s (fun d ↦ log a-a*d) n ω q≤0 := by
  unfold gap empiricalMean
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  simp only [smul_eq_mul]
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left h (by positivity))

/-- Deterministic rejection outside the endpoint and rate collar, once
the inverse-width escape is isolated. -/
theorem narrow_near {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {a A b w c lo hi B ε g t γ e : ℝ}
    (ha : 0<a) (hA : 0<A) (hw : 0<w) (hc : 0<c) (hw_eq : w=c⁻¹)
    (hlo : 0<lo) (hhi : 0<hi) (hε : 0<ε) (hg : 0<g) (ht : 0<t) (hγ : 0<γ)
    (htε : t<ε) (htg : hi*t≤g/4)
    (hAbox : A∈Icc lo hi) (hBbox : |b-2|≤B)
    (hgap : ∀ A∈Icc lo hi, ε≤|A-a| → g≤A/a-1-log (A/a))
    (hbigC : |log hi|+hi*(B+2)+|log a|+2+1<c*(γ*(t/2)))
    (he_a : e≤a⁻¹/2) (he_g : (a+hi)*e≤g/4) (he_lo : (a+hi)*e≤lo*ε/2)
    (hobs : ∀ i,0≤y i)
    (hdev : |(∑ i,y i)/(n:ℝ)-a⁻¹|<e)
    (hcount : (n:ℝ)*γ≤∑ i,GenGammaFreePowerConfine.countMark (Iic (t/2)) (y i))
    (hfit : (∑ i, (log a-a*y i))≤∑ i, (log A-A*(y i-b)-(1+A*w)*sp ((b-y i)/w))) :
    |A-a|<ε ∧ |b|<ε := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  let m := (∑ i,y i)/(n:ℝ)
  change |m-a⁻¹|<e at hdev
  have hm0 : 0≤m := div_nonneg (Finset.sum_nonneg fun i _ ↦ hobs i) hnR.le
  have hmeanB : a*m≤2 := by
    have H := (abs_lt.mp (hdev.trans_le he_a)).2
    have H' := mul_lt_mul_of_pos_left H ha
    rw [mul_sub,mul_inv_cancel₀ ha.ne'] at H'
    have haI : a*(a⁻¹/2)=1/2 := by field_simp
    rw [haI] at H'
    linarith
  let S := ∑ i : Fin n,sp ((b-y i)/w)
  have hS : 0≤S := Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _
  have hfit' : log a-a*m≤log A-A*(m-b)-(1+A*w)*S/(n:ℝ) := by
    
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
      ← Finset.mul_sum] at hfit
    have hm' : ∑ i : Fin n,y i=m*(n:ℝ) := by unfold m; field_simp
    rw [hm'] at hfit
    have H := (le_div_iff₀ hnR).2 (show (log a-a*m)*(n:ℝ)≤
      (n:ℝ)*log A-A*(m*(n:ℝ)- (n:ℝ)*b)-(1+A*w)*S by nlinarith only [hfit])
    convert H using 1
    field_simp
    <;> ring
  rw [mul_div_assoc] at hfit'
  have hAb : A≤hi := hAbox.2
  have hbB : b≤B+2 := by linarith [(abs_le.mp hBbox).2]
  have hmark : b<t := by
    by_contra! H
    let f := fun i : Fin n ↦ GenGammaFreePowerConfine.countMark (Iic (t/2)) (y i)
    have hcnt : (n:ℝ)*γ≤∑ i,f i := hcount
    have hsum : c*(t/2)*∑ i,f i≤S := by
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i _
      unfold f GenGammaFreePowerConfine.countMark
      by_cases hi : y i∈Iic (t/2)
      · rw [indicator_of_mem hi,mul_one]
        apply le_trans _ (BurrParetoEdge.softplus_ge _)
        rw [hw_eq,div_inv_eq_mul]
        have H1 : t/2≤b-y i := by linarith [show y i≤t/2 from hi]
        nlinarith [mul_le_mul_of_nonneg_right H1 hc.le]
      · rw [indicator_of_notMem hi,mul_zero]
        exact BurrParetoEdge.softplus_nonneg _
    have hSD : c*(γ*(t/2))≤S/(n:ℝ) := by
      apply (le_div_iff₀ hnR).mpr
      nlinarith only [hsum,mul_le_mul_of_nonneg_left hcnt (show 0≤c*(t/2) by positivity)]
    have hbig : |log hi|+hi*(B+2)+|log a|+2+1<c*(γ*(t/2)) := by
      exact hbigC
    have HAb := mul_le_mul hAb hbB (by linarith : 0≤b) (by positivity : 0≤hi)
    have hlogA := log_le_log hA hAb
    have hnon := mul_nonneg (mul_pos hA hw).le (div_nonneg hS hnR.le)
    nlinarith only [hfit',hSD,hbig,HAb,hlogA,hmeanB,hnon,
      le_abs_self (log hi),neg_le_abs (log a),mul_nonneg hA.le hm0]
  have hbulk : log a-a*m≤log A-A*m+A*b := by
    have H := div_nonneg (mul_nonneg (by positivity : 0≤1+A*w) hS) hnR.le
    rw [mul_div_assoc] at H
    nlinarith only [hfit',H]
  have hdev' : |(A-a)*(m-a⁻¹)|<(a+hi)*e := by
    rw [abs_mul]
    have H : |A-a|≤a+hi := by
      apply abs_le.mpr
      constructor <;> linarith
    exact (mul_le_mul_of_nonneg_right H (abs_nonneg _)).trans_lt
      (mul_lt_mul_of_pos_left hdev (by positivity))
  have hbulk' : A/a-1-log (A/a)≤ A*b+(a+hi)*e := by
    rw [log_div hA.ne' ha.ne']
    have H := (abs_lt.mp hdev').1
    have h1 : a*a⁻¹=1 := mul_inv_cancel₀ ha.ne'
    rw [div_eq_mul_inv]
    nlinarith only [hbulk,H,h1]
  have hdist : |A-a|<ε := by
    by_contra! H
    have Hgap := hgap A hAbox H
    have Ht : A*b≤hi*t := by
      calc
        A*b≤A*t := mul_le_mul_of_nonneg_left hmark.le hA.le
        _≤hi*t := mul_le_mul_of_nonneg_right hAb ht.le
    have He : (a+hi)*e≤g/4 := by
      exact he_g
    linarith
  have hbneg : -ε<b := by
    by_contra! H
    have hgap0 : 0≤A/a-1-log (A/a) := by linarith [log_le_sub_one_of_pos (div_pos hA ha)]
    have HAb : A*b≤ -(lo*ε) := by
      have H1 := mul_le_mul_of_nonneg_left H hA.le
      have H2 := mul_le_mul_of_nonneg_right hAbox.1 hε.le
      nlinarith only [H1,H2]
    have He : (a+hi)*e≤lo*ε/2 := by
      exact he_lo
    nlinarith only [hgap0,hbulk',HAb,He,mul_pos hlo hε]
  exact ⟨hdist,abs_lt.mpr ⟨hbneg,hmark.trans htε⟩⟩

set_option maxHeartbeats 400000 in
/-- Ordinary global collar entry for every finite Burr competitor.
No consistency premise on the candidate parameters is required. -/
theorem finite_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {ε : ℝ} (hε : 0<ε) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ q∈domain,
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logDensity (s.obs i ω) q →
        |q.1*q.2.1-a|<ε ∧ |q.2.2|<ε ∧ q.2.1⁻¹<ε := by
  let := isProbabilityMeasure_expMeasure ha
  let L := fun d : ℝ ↦ log a-a*d
  have hLm : Measurable L := by unfold L; fun_prop
  have hYi : Integrable (id : ℝ→ℝ) (expMeasure a) := (Threshold.exponential_moments ha).1.integrable (by norm_num)
  have hLi : Integrable L (expMeasure a) := (integrable_const (log a)).sub (hYi.const_mul a)
  have hpos₁ := exp_interval_pos ha (l:=0) (r:=1) le_rfl zero_lt_one
  have hpos₂ := exp_interval_pos ha (l:=3) (r:=4) (by norm_num) (by norm_num)
  obtain ⟨lo,hi,C,B,hlo,hhi,hC,hB,δ,hδ,G₁,hG₁,hb₁⟩ :=
    Disc2BurrGlobalBounds.confines_low_shape (ν:=expMeasure a) (L:=L) s hpos₁ hpos₂ hLm hLi
  obtain ⟨l,h,b,hl,hh,hb,δ₂,hδ₂,G₂,hG₂,hb₂⟩ :=
    Disc2BurrGlobalBounds.confines_shifted (ν:=expMeasure a) (L:=L) s hpos₁ hpos₂ hLm hLi
  obtain ⟨G₃,hG₃,hb₃⟩ := high_compact_exclusion (lo:=l) (hi:=h) (B:=b) ha hl s
  obtain ⟨g,hg,hgap⟩ := TrGammaHeldLayerRate.bulk_gap (a₀:=lo) (a₁:=hi) ha hlo hε
  let t := min (ε/2) (g/(4*hi))
  have ht : 0<t := lt_min (by positivity) (by positivity)
  have htε : t<ε := (min_le_left _ _).trans_lt (by linarith)
  have htg : hi*t≤g/4 := by
    have H := mul_le_mul_of_nonneg_left (min_le_right (ε/2) (g/(4*hi))) hhi.le
    have he : hi*(g/(4*hi))=g/4 := by field_simp
    rw [he] at H
    exact H
  obtain ⟨γ,hγ,G₄,hG₄,hcount⟩ := GenGammaFreePowerConfine.window_counts ha s (Iic (t/2))
    measurableSet_Iic (GenGammaFreePowerConfine.left_mass ha (half_pos ht))
  let e := min (a⁻¹/2) (min (g/(4*(a+hi))) (lo*ε/(2*(a+hi))))
  have he : 0<e := lt_min (by positivity) (lt_min (by positivity) (by positivity))
  obtain ⟨G₅,hG₅,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s he
  let D := max (1/ε+1) ((|log hi|+hi*(B+2)+|log a|+2+1)/(γ*(t/2)))
  have hD : 0<D := (by positivity : 0<1/ε+1).trans_le (le_max_left _ _)
  let K : Set Chart := Icc (lo/D) 2 ×ˢ (Icc C D ×ˢ Icc (2-B) (2+B))
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hKD : K⊆domain := fun q hq ↦ ⟨(div_pos hlo hD).trans_le hq.1.1,
    hC.trans_le hq.2.1.1,mem_univ _⟩
  have h0 : (0:Chart)∉K := fun h ↦ (not_le_of_gt hC) h.2.1.1
  obtain ⟨G₆,hG₆,hb₆⟩ := compact_log_exclusion ha s hK h0 logDensity
    (fun q _ ↦ measurable_logDensity q) (fun y ↦ (continuousOn_logDensity y).mono hKD)
    (fun q hq ↦ burr_integral_one (hKD hq)) (log D-1)
    (fun q hq y ↦ (logDensity_upper y (hKD hq)).trans
      (sub_le_sub_right (log_le_log (hKD hq).2.1 hq.2.1.2) 1))
  refine ⟨fun n ↦ G₁ n∩G₂ n∩G₃ n∩G₄ n∩G₅ n∩G₆ n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG₁ hG₂) hG₃) hG₄) hG₅) hG₆,?_⟩
  intro n ω hn hω q hq hfit
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hkg := sum_gap_nonpos s q hfit
  have hk : q.1<2 := by
    by_contra! hk
    have hbox : q.2.1∈Icc l h ∧ |shiftedLocation q-2|≤b := by
      by_contra H
      exact (not_lt_of_ge (hkg.trans hδ₂.le)) (hb₂ n ω hω.1.1.1.1.2 q ⟨hq,hk,H⟩)
    exact (not_lt_of_ge hfit) (hb₃ n ω hn hω.1.1.1.2 q hq hk hbox.1 hbox.2)
  have hbox : q.1*q.2.1∈Icc lo hi ∧ C≤q.2.1 ∧ |q.2.2-2|≤B := by
    by_contra H
    exact (not_lt_of_ge (hkg.trans hδ.le)) (hb₁ n ω hω.1.1.1.1.1 q ⟨hq,hk.le,H⟩)
  let A := q.1*q.2.1
  let w := q.2.1⁻¹
  let b := q.2.2
  have hA : 0<A := mul_pos hq.1 hq.2.1
  have hw : 0<w := inv_pos.mpr hq.2.1
  have hDq : D<q.2.1 := by
    by_contra! H
    have hqK : q∈K := by
      refine ⟨⟨?_,hk.le⟩,⟨hbox.2.1,H⟩,?_⟩
      · apply (div_le_iff₀ hD).mpr
        exact hbox.1.1.trans (mul_le_mul_of_nonneg_left H hq.1.le)
      · exact ⟨by linarith [(abs_le.mp hbox.2.2).1],by linarith [(abs_le.mp hbox.2.2).2]⟩
    exact (not_lt_of_ge hfit) (hb₆ n ω hn hω.2 q hqK)
  have hwε : w<ε := by
    unfold w
    rw [← one_div,div_lt_iff₀ hq.2.1]
    have H := (le_max_left (1/ε+1) _).trans_lt hDq
    have H' := mul_lt_mul_of_pos_left H hε
    rw [mul_add,show ε*(1/ε)=1 by field_simp] at H'
    linarith
  have hchart : BurrParetoEdge.chart A b w=q := by
    rcases q with ⟨k,c,m⟩
    simp [A,b,w,BurrParetoEdge.chart,hq.2.1.ne']
  obtain ⟨hobs,hdev⟩ := hmean n ω hω.1.2
  have hm : empiricalMean s id n ω=(∑ i : Fin n,s.obs i ω)/(n:ℝ) := by
    unfold empiricalMean
    rw [← Fin.sum_univ_eq_sum_range]
    simp [div_eq_mul_inv,smul_eq_mul,mul_comm]
  rw [hm] at hdev
  have hbigC : |log hi|+hi*(B+2)+|log a|+2+1<q.2.1*(γ*(t/2)) := by
    have HH := (le_max_right (1/ε+1) _).trans_lt hDq
    exact (div_lt_iff₀ (by positivity)).mp HH
  have he_g : (a+hi)*e≤g/4 := by
    dsimp [e]
    have H := mul_le_mul_of_nonneg_left ((min_le_right (a⁻¹/2) _).trans
      (min_le_left (g/(4*(a+hi))) (lo*ε/(2*(a+hi))))) (show 0≤a+hi by positivity)
    convert H using 1
    field_simp
  have he_lo : (a+hi)*e≤lo*ε/2 := by
    dsimp [e]
    have H := mul_le_mul_of_nonneg_left ((min_le_right (a⁻¹/2) _).trans
      (min_le_right (g/(4*(a+hi))) (lo*ε/(2*(a+hi))))) (show 0≤a+hi by positivity)
    convert H using 1
    field_simp
  have hlog (d : ℝ) : logDensity d q=log A-A*(d-b)-(1+A*w)*sp ((b-d)/w) := by
    rw [← hchart,BurrParetoEdge.logDensity_eq hA hw]
  simp_rw [hlog] at hfit
  obtain ⟨hAnear,hbnear⟩ := narrow_near hn (fun i : Fin n ↦ s.obs i ω)
    ha hA hw hq.2.1 rfl hlo hhi hε hg ht hγ htε htg hbox.1 hbox.2.2
    hgap hbigC (min_le_left _ _) he_g he_lo (fun i ↦ (hobs i).le) hdev
    (hcount n ω hn hω.1.1.2) hfit
  exact ⟨hAnear,hbnear,hwε⟩

#print axioms finite_competitors_near
end Asymptotics.Disc2BurrGlobalCollar
end
