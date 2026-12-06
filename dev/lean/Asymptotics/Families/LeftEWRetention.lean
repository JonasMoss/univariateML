module

public import Asymptotics.Families.LeftEWConfine
import all UnivariateML.Family.EVExpWeibull

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWRetention
open UnivariateML.EVExpWeibull

/-- Small-shape competitive block profiles retain the effective inverse
rate in a compact positive interval, not merely a bounded half-line. -/
theorem effective_rate {n : ℕ} {d : Fin n → ℝ} {j : Fin n} (hj : d j=0)
    (hd : ∀ i, 0≤d i) (hne : ∃ i, 0<d i) (v U : ℝ) (hU : 1≤U) :
    ∃ L > 0, ∃ K > 0, ∀ᶠ b : ℝ in 𝓝[>] 0, ∀ u > 0,
      v≤jointProfile d b u → U≤u ∧ L≤b*u ∧ b*u≤K := by
  obtain ⟨K,hK,hret⟩ := small_shape_retention hj hd hne v U hU
  have hn : 0<(n:ℝ) := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  let S := ∑ i,d i
  have hS : 0≤S := Finset.sum_nonneg fun i _ ↦ hd i
  let L := exp ((v-S)/n-log n+1-loss 1)
  refine ⟨L,exp_pos _,K,hK,?_⟩
  filter_upwards [self_mem_nhdsWithin,hret,
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))]
    with b (hb : 0<b) hret (hb1 : b<1) u hu hv
  obtain ⟨hUu,hku⟩ := hret u hu hv
  have hB := profile_large_time hb (hU.trans hUu) hd hj
  have hsum : 0≤∑ i, (exp (b*d i)-1) :=
    Finset.sum_nonneg fun i _ ↦ sub_nonneg.mpr (one_le_exp_iff.mpr (mul_nonneg hb.le (hd i)))
  have hlog : v≤(n:ℝ)*(log (b*u)+log n-1+loss 1)+S := by
    unfold S at *
    nlinarith only [hv,hB,mul_nonneg hu.le hsum,mul_le_mul_of_nonneg_right hb1.le hS]
  refine ⟨hUu,?_,hku⟩
  unfold L
  rw [← exp_log (mul_pos hb hu),exp_le_exp]
  have hh : (v-S)/n≤log (b*u)+log n-1+loss 1 :=
    (div_le_iff₀ hn).mpr (by linarith)
  linarith

#print axioms effective_rate
/-- The exact unprofiled exponent loss, in terms of the relative
exponent, is coercive on both ends. -/
theorem exponent_loss_compact (M : ℝ) :
    ∃ l>0, ∃ r>0, ∀ x>0, x-1-log x≤M → l≤x ∧ x≤r := by
  refine ⟨exp (-1-M), exp_pos _, max 1 (2*(M+log 2)), by positivity, ?_⟩
  intro x hx h
  constructor
  · rw [← exp_log hx,exp_le_exp]
    linarith
  · have hlog := log_le_sub_one_of_pos (show 0<x/2 by positivity)
    rw [log_div hx.ne' (by norm_num : (2:ℝ)≠0)] at hlog
    exact (le_max_right _ _).trans' (by linarith)

/-- At competitive small shapes the inverse rate and the exponent
offset at the sample minimum have finite compact bounds. -/
theorem exponent_offset {n : ℕ} {d : Fin n→ℝ} {j : Fin n} (hj : d j=0)
    (hd : ∀ i, 0≤d i) {b u c l r : ℝ} (hb : 0<b) (hu : 1≤u)
    (hc : 0<c) (hl : 0<l) (hr : 0<r)
    (hlo : l≤c*H d b u) (hhi : c*H d b u≤r) :
    log l-log n-loss 1 ≤ log c-u ∧ log c-u≤log r := by
  have hn : 0<(n:ℝ) := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  have hu' : 0<u := by linarith
  have hH := H_pos (d:=d) (b:=b) hu' j
  have hL := log_H_ge (d:=d) (b:=b) hu' hj
  have hU : H d b u≤n* (exp (-u)/(1-exp (-u))) := by
    unfold H
    calc
      _ ≤ ∑ _i : Fin n, (exp (-u)/(1-exp (-u))) := by
        apply Finset.sum_le_sum
        intro i _
        have ht : u≤times d b u i := by
          unfold times
          exact le_mul_of_one_le_right hu'.le (one_le_exp_iff.mpr (mul_nonneg hb.le (hd i)))
        exact (loss_anti hu' ht).trans (loss_bounds hu').2.2.2
      _ = _ := by simp
  have hlogU := log_le_log hH hU
  have hden : 0<1-exp (-u) := cdf_pos hu'
  rw [log_mul hn.ne' (div_pos (exp_pos _) hden).ne',
    log_div (exp_pos _).ne' hden.ne',log_exp] at hlogU
  have hA := log_le_log hl hlo
  have hB := log_le_log (mul_pos hc hH) hhi
  rw [log_mul hc.ne' hH.ne'] at hA hB
  have hfu := loss_anti one_pos hu
  unfold loss at hfu ⊢
  constructor <;> linarith

#print axioms exponent_offset

open ExpWeibull WeibullClan

/-- Exact loss from not profiling the exponent at a fixed shape and scale. -/
theorem block_loss {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (m : ℝ)
    {q : ExpWeibull.Param} (hq : q∈chartDomain) :
    let d : Fin n→ℝ := fun i ↦ y i-m
    let u := exp (q.1*(m-q.2.1))
    let x := q.2.2*H d q.1 u/(n:ℝ)
    (∑ i,logChartDensity (y i) q)=jointProfile d q.1 u-(n:ℝ)*(x-1-log x) := by
  intro d u x
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hH : 0<H d q.1 u := H_pos (exp_pos _) ⟨0,hn⟩
  have hc := hq.2
  have htime (i : Fin n) : exp (q.1*(y i-q.2.1))=times d q.1 u i := by
    unfold times d u
    rw [← exp_add]
    congr 1
    ring
  have hres (i : Fin n) : residueZ (q.1*(y i-q.2.1))=
      residue (times d q.1 u i) := by
    unfold residueZ residue logcdfZ loss
    rw [← htime,log_exp]
    ring
  have hlog (i : Fin n) : logcdfZ (q.1*(y i-q.2.1))= -loss (times d q.1 u i) := by
    unfold logcdfZ loss
    rw [htime,neg_neg]
  unfold logChartDensity
  simp_rw [hres,hlog,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  change (n:ℝ)*log q.1+(n:ℝ)*log q.2.2+(∑ i,residue (times d q.1 u i))+
    q.2.2*(∑ i,-loss (times d q.1 u i))=_
  -- Use a parenthesized expression for the two sums.
  rw [Finset.sum_neg_distrib]
  unfold jointProfile x
  change (n:ℝ)*log q.1+(n:ℝ)*log q.2.2+(∑ i,residue (times d q.1 u i))+q.2.2*(-H d q.1 u)=_
  rw [log_div hnR.ne' hH.ne',log_div (mul_pos hc hH).ne' hnR.ne',log_mul hc.ne' hH.ne']
  field_simp [hnR.ne']
  ring

theorem block_competitive {n : ℕ} {y : Fin n→ℝ} {j : Fin n}
    (hmin : ∀ i,y j≤y i) (hne : ∃ i,y j<y i) (v : ℝ) :
    ∃ L>0, ∃ K>0, ∃ M>0, ∀ᶠ b : ℝ in 𝓝[>] 0, ∀ m c : ℝ, 0<c →
      v≤∑ i,logChartDensity (y i) (b,m,c) →
      1<c ∧ L≤b*log c ∧ b*log c≤K ∧ |m+log (log c)/b|≤M := by
  let d : Fin n→ℝ := fun i ↦ y i-y j
  have hn : 0<n := Nat.zero_lt_of_lt j.isLt
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hd : ∀ i,0≤d i := fun i ↦ sub_nonneg.mpr (hmin i)
  have hj : d j=0 := sub_self _
  have hdne : ∃ i,0<d i := hne.imp fun i hi ↦ sub_pos.mpr hi
  obtain ⟨l,hl,k,hk,hret⟩ := effective_rate hj hd hdne v 1 le_rfl
  let S := ∑ i,d i
  let cap := (n:ℝ)*(log k+log n-1+loss 1)+S
  obtain ⟨l',hl',r',hr',hcl⟩ := exponent_loss_compact ((cap-v)/(n:ℝ))
  let C := |log ((n:ℝ)*l')-log n-loss 1|+|log ((n:ℝ)*r')|+1
  have hC : 0<C := by unfold C; positivity
  obtain ⟨_,_,hu⟩ := small_shape_retention hj hd hdne v (max 1 (2*C+1)) (le_max_left _ _)
  refine ⟨l/2,by positivity,2*k,by positivity,|y j|+2*C/l+1,by positivity,?_⟩
  filter_upwards [self_mem_nhdsWithin,hret,hu,
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))]
    with b (hb : 0<b) hret hu (hb1 : b<1) m c hc hv
  let u := exp (b*(y j-m))
  let x := c*H d b u/(n:ℝ)
  have hup := exp_pos (b*(y j-m))
  have hH : 0<H d b u := H_pos hup j
  have hx : 0<x := div_pos (mul_pos hc hH) hnR
  have hδ := log_le_sub_one_of_pos hx
  have he := block_loss hn y (y j) (q:=(b,m,c)) ⟨hb,hc⟩
  change (∑ i,logChartDensity (y i) (b,m,c))=jointProfile d b u-(n:ℝ)*(x-1-log x) at he
  have hP : v≤jointProfile d b u := by nlinarith only [hv,he,mul_nonneg hnR.le (show 0≤x-1-log x by linarith)]
  obtain ⟨hu1,hlo,hhi⟩ := hret u hup hP
  have hmax := (hu u hup hP).1
  have hU : 2*C+1≤u := (le_max_right _ _).trans hmax
  have hcap : jointProfile d b u≤cap := by
    have H := profile_large_time hb hu1 hd hj
    have hS : 0≤∑ i,d i := Finset.sum_nonneg fun i _ ↦ hd i
    have hsum : 0≤∑ i,(exp (b*d i)-1) :=
      Finset.sum_nonneg fun i _ ↦ sub_nonneg.mpr (one_le_exp_iff.mpr (mul_nonneg hb.le (hd i)))
    unfold cap S
    nlinarith only [H,mul_le_mul_of_nonneg_left (log_le_log (mul_pos hb hup) hhi) hnR.le,
      mul_le_mul_of_nonneg_right hb1.le hS,mul_nonneg hup.le hsum]
  have hlevel : x-1-log x≤(cap-v)/(n:ℝ) := (le_div_iff₀ hnR).mpr (by nlinarith only [hv,he,hcap])
  obtain ⟨hxl,hxr⟩ := hcl x hx hlevel
  have hxl' : (n:ℝ)*l'≤c*H d b u := by rw [mul_comm]; exact (le_div_iff₀ hnR).mp hxl
  have hxr' : c*H d b u≤(n:ℝ)*r' := by simpa [mul_comm] using (div_le_iff₀ hnR).mp hxr
  obtain ⟨hA,hB⟩ := exponent_offset hj hd hb hu1 hc (mul_pos hnR hl') (mul_pos hnR hr') hxl' hxr'
  have hoff : |log c-u|≤C := by
    unfold C
    rw [abs_le]
    constructor <;> linarith [neg_abs_le (log ((n:ℝ)*l')-log n-loss 1),le_abs_self (log ((n:ℝ)*r')),abs_nonneg (log ((n:ℝ)*l')-log n-loss 1),abs_nonneg (log ((n:ℝ)*r'))]
  have hlc : u/2≤log c := by linarith [(abs_le.mp hoff).1]
  have huc : log c≤2*u := by linarith [(abs_le.mp hoff).2]
  have hc1 : 1<c := log_pos_iff hc.le |>.mp (by linarith)
  have hL : 0<log c := log_pos hc1
  have hloc : |log (log c)-log u|≤2*C/u := by
    have H₁ := log_le_sub_one_of_pos (div_pos hL hup)
    have H₂ := log_le_sub_one_of_pos (div_pos hup hL)
    rw [log_div hL.ne' hup.ne'] at H₁
    rw [log_div hup.ne' hL.ne'] at H₂
    rw [abs_le]
    constructor
    · have hh : u/log c-1≤2*C/u := by
        apply (sub_le_iff_le_add).mpr
        apply (div_le_iff₀ hL).mpr
        have H' := mul_le_mul_of_nonneg_left hlc (show 0≤2*C/u by positivity)
        have he : 2*C/u*(u/2)=C := by field_simp
        rw [he] at H'
        nlinarith only [(abs_le.mp hoff).1,H']
      linarith
    · have hh : log c/u-1≤2*C/u := by
        rw [sub_le_iff_le_add,show (2*C/u+1)= (2*C+u)/u by field_simp [hup.ne']]
        apply div_le_div_of_nonneg_right _ hup.le
        linarith [(abs_le.mp hoff).2]
      linarith
  have hum : log u=b*(y j-m) := log_exp _
  have he' : m+log (log c)/b=y j+(log (log c)-log u)/b := by
    rw [hum]
    field_simp [hb.ne']
    ring
  refine ⟨hc1,?_,?_,?_⟩
  · nlinarith only [mul_le_mul_of_nonneg_left hlc hb.le,hlo]
  · nlinarith only [mul_le_mul_of_nonneg_left huc hb.le,hhi]
  rw [he']
  apply (abs_add_le _ _).trans
  rw [abs_div,abs_of_pos hb]
  have hloc' : |log (log c)-log u|/b≤2*C/l := by
    calc
      _ ≤ (2*C/u)/b := div_le_div_of_nonneg_right hloc hb.le
      _ = 2*C/(b*u) := by ring
      _ ≤ _ := div_le_div_of_nonneg_left (by positivity) hl hlo
  linarith

#print axioms block_competitive

noncomputable def score (q : ExpWeibull.Param) :=
  if 1<q.2.2 then 1+q.1*log q.2.2+(q.1*log q.2.2)⁻¹+|q.2.1+log (log q.2.2)/q.1|
    else 1+q.1⁻¹

theorem score_pos {q : ExpWeibull.Param} (hq : q∈chartDomain) : 0<score q := by
  unfold score
  have hb := hq.1
  split
  · have hc := log_pos ‹1<q.2.2›
    positivity
  · positivity

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The two-point block envelope localizes the actual, unprofiled EW
competitors in the inverse coordinates. This simultaneously excludes
small exponents and escaping inverse nuisances at small shape. -/
theorem small_shape_compact {p : ℝ×ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (LeftEWConfine.reference p)) :
    ∃ B>0, ∃ R>0, ∃ δ>0,
      Excludes P (meanGap s (LeftEWConfine.comparison p) (0,0,0))
        {q∈chartDomain | q.1<B ∧ R<score q} δ := by
  let ν := LeftEWConfine.reference p
  letI := LeftEWConfine.reference_probability hp
  let μ := Measure.pi (fun _ : Fin 2 ↦ ν)
  let T := ∫ y,inverseLog y p ∂ν
  let M := 2*(T-1)
  let L (y : Fin 2 → ℝ) (q : ExpWeibull.Param) := ∑ i,logChartDensity (y i) q
  let f (x : ℝ × ℝ) := GenGamma.spike (x.2-x.1)
  let upper (y : Fin 2 → ℝ) := 2*pairAverage f y
  have hν (x : ℝ) : ν {x}=0 := withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable f (ν.prod ν) := NIGDistinctEscape.pair_spike_integrable (inverseLog_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (fun y ↦ exp_le_exp.mpr (LeftEWConfine.reference_upper hp y)) rfl
  have hf : Measurable f := GenGamma.spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hui : Integrable upper μ := (pairAverage_integrable hf hsp).const_mul 2
  have hbound : ∀ᵐ y ∂μ,∀ q∈chartDomain, L y q≤upper y := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro q hq
    have H := concave_log_block_bound (logChartDensity_concave hq.2.le)
      (logChartDensity_continuous q) (logChartDensity_integrable hq.1 hq.2)
      (logChartDensity_integral hq.1 hq.2) (by decide : 2≤2) y hy
    unfold L upper pairAverage f at *
    norm_num at *
    linarith
  let embed (q : ExpWeibull.Param) := (q.1,(score q)⁻¹)
  have hlim : ∀ᵐ y ∂μ,∀ ε>0,∃ W∈𝓝 ((0:ℝ), (0:ℝ)),
      ∀ q∈chartDomain∩embed ⁻¹' W,L y q≤M+ε := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro ε hε
    obtain ⟨j,hj⟩ := minObs_attained (by decide : 0<2) y
    have hmin i : y j≤y i := by rw [hj]; exact minObs_le y i
    have hne : ∃ i,y j<y i := by
      let i : Fin 2 := if j=0 then 1 else 0
      have hij : j≠i := by unfold i; split <;> simp_all
      exact ⟨i,lt_of_le_of_ne (hmin i) (fun h ↦ hij (hy h))⟩
    obtain ⟨l,hl,k,hk,m,hm,H⟩ := block_competitive hmin hne M
    obtain ⟨b,hb,hB⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp H
    let R := 1+k+l⁻¹+m
    have hR : 0<R := by unfold R; positivity
    refine ⟨Iio b ×ˢ Iio R⁻¹, (isOpen_Iio.prod isOpen_Iio).mem_nhds ⟨hb,inv_pos.mpr hR⟩,?_⟩
    intro q hq
    by_contra! hh
    have hq' := hq.1
    have hBq : q.1∈Ioc 0 b := ⟨hq'.1,hq.2.1.le⟩
    have H' := hB hBq q.2.1 q.2.2 hq'.2 (by change M≤L y q; linarith)
    have hsc : score q≤R := by
      unfold score R
      rw [if_pos H'.1]
      have hpos := mul_pos hq'.1 (log_pos H'.1)
      linarith [H'.2.2.1,H'.2.2.2,(inv_le_inv₀ hpos hl).mpr H'.2.1]
    have hs : (score q)⁻¹<R⁻¹ := hq.2.2
    exact hsc.not_gt ((inv_lt_inv₀ (score_pos hq') hR).mp hs)
  have hme (q : ExpWeibull.Param) (_ : q∈chartDomain) : Measurable (fun y : Fin 2→ℝ ↦ L y q) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (logChartDensity_continuous q).measurable.comp (measurable_pi_apply i)
  have hce (y : Fin 2 → ℝ) : ContinuousOn (L y) chartDomain :=
    continuousOn_finsetSum _ fun i _ ↦ expweibull_chart_continuousOn (y i)
  have hgap : (∫ _ : Fin 2 → ℝ,M ∂μ)<2*T := by
    rw [integral_const]
    simp [Measure.real,M]
  obtain ⟨W,g,hW,hW0,hgm,hgi,hgb,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=μ) (domain:=chartDomain) (embed:=embed)
      hme hce measurable_const (integrable_const M) hui hbound hlim hgap
  obtain ⟨r,hr,hrW⟩ := Metric.isOpen_iff.mp hW (0,0) hW0
  let R := max 1 r⁻¹
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  refine ⟨r,hr,R,hR,?_⟩
  apply excludes_of_block_envelope s (by decide : 0<2)
    (show Measurable (fun y ↦ LeftEWConfine.comparison p y (0,0,0)) by simpa [LeftEWConfine.comparison] using (inverseLog_continuous p).measurable)
    (show Integrable (fun y ↦ LeftEWConfine.comparison p y (0,0,0)) ν by simpa [LeftEWConfine.comparison] using LeftEWConfine.reference_entropy hp)
    hgm hgi ?_ ?_
  · filter_upwards [hgb] with y hy
    intro q hq
    unfold finLogLikelihood
    simp_rw [LeftEWConfine.comparison_candidate p _ hq.1]
    apply hy q
    refine ⟨hq.1,hrW ?_⟩
    rw [Metric.mem_ball,Prod.dist_eq,Real.dist_eq,Real.dist_eq,sub_zero,sub_zero,abs_of_pos hq.1.1,abs_of_pos (inv_pos.mpr (score_pos hq.1))]
    exact max_lt hq.2.1 (by
      have H := (le_max_right 1 r⁻¹).trans_lt hq.2.2
      simpa using (inv_lt_inv₀ (score_pos hq.1) (inv_pos.mpr hr)).mpr H)
  · simpa [LeftEWConfine.comparison,T] using hg

#print axioms small_shape_compact

open ExpWeibullInverseFace hiding domain law
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "D" => ExpWeibullInverseFace.domain

noncomputable def fromChart (q : ExpWeibull.Param) : V :=
    WithLp.toLp 2 ![q.1*log q.2.2,q.2.1+log (log q.2.2)/q.1,(log q.2.2)⁻¹]

theorem fromChart_mem {q : ExpWeibull.Param} (hq : q∈chartDomain) (hc : 1<q.2.2) :
    fromChart q∈D := ⟨mul_pos hq.1 (log_pos hc),(inv_pos.mpr (log_pos hc)).le⟩
theorem fromChart_back {q : ExpWeibull.Param} (hq : q∈chartDomain) (hc : 1<q.2.2) :
    toChart (fromChart q)=q := by
  have hL := log_pos hc
  unfold toChart fromChart
  change (q.1*log q.2.2*(log q.2.2)⁻¹,
    q.2.1+log (log q.2.2)/q.1-log ((log q.2.2)⁻¹)⁻¹/(q.1*log q.2.2*(log q.2.2)⁻¹),
    exp ((log q.2.2)⁻¹)⁻¹)=q
  rw [mul_inv_cancel_right₀ hL.ne',inv_inv]
  simp [exp_log hq.2]

theorem fromChart_meas : Measurable fromChart := by
  unfold fromChart
  apply (WithLp.measurable_toLp 2 (Fin 3→ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> fun_prop

theorem face_eq {k m : ℝ} (hk : 0<k) (y : ℝ) :
    extLog y (truth k m)=inverseLog y (k,m) := by rw [extLog_face rfl]; rfl

theorem inv_deriv (k m y : ℝ) :
    HasDerivAt (fun y ↦ inverseLog y (k,m)) (k*(exp (k*(m-y))-1)) y := by
  unfold inverseLog
  have h := ((hasDerivAt_id y).const_sub m).const_mul k
  convert (h.const_add (log k)).sub h.exp using 1
  · rfl
  · simp; ring

theorem inv_ident {k m a b : ℝ} (hk : 0<k) (ha : 0<a)
    (h : ∀ y,inverseLog y (k,m)=inverseLog y (a,b)) : k=a ∧ m=b := by
  have hd (y : ℝ) : k*(exp (k*(m-y))-1)=a*(exp (a*(b-y))-1) := by
    have he : (fun y ↦ inverseLog y (k,m))=(fun y ↦ inverseLog y (a,b)) := funext h
    rw [← (inv_deriv k m y).deriv,← (inv_deriv a b y).deriv,he]
  have hlim (k m : ℝ) (hk : 0<k) :
      Tendsto (fun y ↦ k*(exp (k*(m-y))-1)) atTop (𝓝 (-k)) := by
    have H : Tendsto (fun y : ℝ ↦ k*(m-y)) atTop atBot := by
      exact (show Tendsto (fun y : ℝ ↦ m-y) atTop atBot by simpa [sub_eq_add_neg] using tendsto_atBot_add_const_left atTop m tendsto_neg_atTop_atBot).const_mul_atBot hk
    have H' := (tendsto_exp_atBot.comp H).sub_const 1 |>.const_mul k
    simpa using H'
  have heq : k=a := by
    have H := tendsto_nhds_unique (hlim k m hk) ((hlim a b ha).congr fun y ↦ (hd y).symm)
    linarith
  subst a
  have H := hd 0
  have He : exp (k*(m-0))=exp (k*(b-0)) := by have hh := (mul_left_cancel₀ hk.ne') H; linarith
  have H' := exp_injective He
  exact ⟨rfl,by have hh := mul_left_cancel₀ hk.ne' H'; linarith⟩

theorem extLog_ident {k m : ℝ} (hk : 0<k) {q : V} (hq : q∈D)
    (hneq : q≠truth k m) : ∃ y,extLog y (truth k m)≠extLog y q := by
  rcases lt_or_eq_of_le hq.2 with hp|hp
  · obtain ⟨y,hy⟩ := inverseLog_ne_truth (toChart_mem hq hp) (q:=(k,m)) hk
    exact ⟨y,by rw [face_eq hk,extLog_interior hq hp]; exact Ne.symm hy⟩
  · by_contra! h
    have H (y : ℝ) : inverseLog y (k,m)=inverseLog y (q 0,q 1) := by
      rw [← face_eq hk,← extLog_face hp.symm]
      exact h y
    obtain ⟨h0,h1⟩ := inv_ident hk hq.1 H
    apply hneq
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · exact h0.symm
    · exact h1.symm
    · exact hp.symm

theorem extLog_concave {q : V} (hq : q∈D) :
    ConcaveOn ℝ univ (fun y ↦ extLog y q) := by
  rcases lt_or_eq_of_le hq.2 with hp|hp
  · simp_rw [extLog_interior hq hp]
    exact logChartDensity_concave (toChart_mem hq hp).2.le
  · simp_rw [extLog_face hp.symm]
    exact inverseLog_concave _

theorem extLog_continuousOn (y : ℝ) :
    ContinuousOn (extLog y) D := fun q hq ↦ (extLog_smooth hq.1 y).continuousAt.continuousWithinAt

/-- A fixed compact inverse chart has a constant log-density upper
envelope by normalization and concavity; no tail expansion is needed. -/
theorem compact_upper {K : Set V} (hK : IsCompact K) (hKD : K⊆D) :
    ∃ B : ℝ,∀ y q, q∈K → extLog y q≤B := by
  obtain ⟨a,ha⟩ := hK.bddBelow_image ((extLog_continuousOn 0).mono hKD)
  obtain ⟨b,hb⟩ := hK.bddBelow_image ((extLog_continuousOn 3).mono hKD)
  refine ⟨max (-a) (-b),?_⟩
  intro y q hq
  have h0 := ha (mem_image_of_mem (extLog 0) hq)
  have h3 := hb (mem_image_of_mem (extLog 3) hq)
  have hd := hKD hq
  by_cases hy : 1≤y
  · have H := concave_log_pair_bound (extLog_concave hd) (extLog_continuous_y q)
      (extLog_integrable hd) (extLog_integral hd) (show 0<y by linarith)
    rw [sub_zero] at H
    have hlog := log_nonneg hy
    exact (show extLog y q≤ -a by linarith).trans (le_max_left _ _)
  · have H := concave_log_pair_bound (extLog_concave hd) (extLog_continuous_y q)
      (extLog_integrable hd) (extLog_integral hd) (show y<3 by linarith)
    have hlog := log_nonneg (show 1≤3-y by linarith)
    exact (show extLog y q≤ -b by linarith).trans (le_max_right _ _)

#print axioms extLog_ident
#print axioms compact_upper

def box (R : ℝ) : Set V := {q | q 0∈Icc R⁻¹ R ∧ q 1∈Icc (-R) R ∧ q 2∈Icc 0 1}

theorem box_compact (R : ℝ) : IsCompact (box R) := by
  let S : Set (Fin 3 → ℝ) := univ.pi
    (fun i ↦ if i=0 then Icc R⁻¹ R else if i=1 then Icc (-R) R else Icc 0 1)
  have hS : IsCompact S := isCompact_univ_pi fun i ↦ by split_ifs <;> exact isCompact_Icc
  have he : box R=WithLp.toLp 2 '' S := by
    ext p
    constructor
    · intro hp
      refine ⟨WithLp.ofLp p,?_,rfl⟩
      intro i _
      fin_cases i
      · simpa [S] using hp.1
      · simpa [S] using hp.2.1
      · simpa [S] using hp.2.2
    · rintro ⟨q,hq,rfl⟩
      have h0 : q 0∈Icc R⁻¹ R := by simpa using hq 0 (mem_univ _)
      have h1 : q 1∈Icc (-R) R := by simpa using hq 1 (mem_univ _)
      have h2 : q 2∈Icc 0 1 := by simpa using hq 2 (mem_univ _)
      exact ⟨h0,h1,h2⟩
  rw [he]
  exact hS.image (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ))

theorem box_domain {R : ℝ} (hR : 0<R) : box R⊆D :=
  fun q hq ↦ ⟨(inv_pos.mpr hR).trans_le hq.1.1,hq.2.2.1⟩

/-- Uniform separation applies to *all* finite competitors outside the
effective chart collar, including small exponent c≤1. -/
theorem finite_collar {p : ℝ×ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (LeftEWConfine.reference p)) :
    ∃ R>0, ∃ δ>0,
       Excludes P (meanGap s (LeftEWConfine.comparison p) (0,0,0))
         {q∈chartDomain | q.2.2≤1 ∨ fromChart q∉box R} δ := by
  obtain ⟨B,hB,R,hR,d,hd,hE⟩ := small_shape_compact hp s
  let B' := min B (R+1)⁻¹
  have hB' : 0<B' := lt_min hB (inv_pos.mpr (by positivity))
  obtain ⟨e,he,hF⟩ := LeftEWConfine.nonseam_excludes hp s hB'
  refine ⟨R,hR,min d e,lt_min hd he,(hE.union hF).mono ?_ le_rfl⟩
  intro q hq
  by_cases hb : B'≤q.1
  · exact Or.inr ⟨hq.1,hb⟩
  have hb' : q.1<B' := lt_of_not_ge hb
  have hmin := hb'.trans_le (min_le_left B _)
  apply Or.inl
  refine ⟨hq.1,hmin,?_⟩
  by_contra! H
  have hbr := hb'.trans_le (min_le_right B _)
  have hc : 1<q.2.2 := by
    by_contra! hc
    have H' := (inv_lt_inv₀ (inv_pos.mpr (by positivity : 0<R+1)) hq.1.1).mpr hbr
    unfold score at H
    rw [if_neg (not_lt.mpr hc)] at H
    rw [inv_inv] at H'
    linarith
  have hk : 0<q.1*log q.2.2 := mul_pos hq.1.1 (log_pos hc)
  unfold score at H
  rw [if_pos hc] at H
  have hkr : q.1*log q.2.2≤R := by nlinarith only [H,inv_nonneg.mpr hk.le,abs_nonneg (q.2.1+log (log q.2.2)/q.1)]
  have hki : (q.1*log q.2.2)⁻¹≤R := by nlinarith only [H,hk,abs_nonneg (q.2.1+log (log q.2.2)/q.1)]
  have hkl : R⁻¹≤q.1*log q.2.2 := by
    have H' := (inv_le_inv₀ hR (inv_pos.mpr hk)).mpr hki
    simpa using H'
  have hm : |q.2.1+log (log q.2.2)/q.1|≤R := by nlinarith only [H,hk,inv_nonneg.mpr hk.le]
  have hbR : q.1< R⁻¹ := hbr.trans ((inv_lt_inv₀ (show 0<R+1 by positivity) hR).mpr (by linarith))
  have ht : (log q.2.2)⁻¹≤1 := by
    have H' := hbR.trans_le hkl
    apply (inv_le_one₀ (log_pos hc)).mpr
    exact (le_of_lt ((lt_mul_iff_one_lt_right hq.1.1).mp H'))
  have hbox : fromChart q∈box R := ⟨⟨hkl,hkr⟩,abs_le.mp hm,⟨(inv_pos.mpr (log_pos hc)).le,ht⟩⟩
  exact hq.2.elim (fun h ↦ hc.not_ge h) (fun h ↦ h hbox)

#print axioms finite_collar

theorem toChart_largeExp {q : V} (hq : q∈D) (ht : 0<q 2) :
    1<(toChart q).2.2 := one_lt_exp_iff.mpr (inv_pos.mpr ht)

theorem toChart_from {q : V} (hq : q∈D) (ht : 0<q 2) :
    fromChart (toChart q)=q := by
  have hk : 0<q 0 := hq.1
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · change q 0*q 2*log (exp (q 2)⁻¹)=q 0
    rw [log_exp,mul_inv_cancel_right₀ ht.ne']
  · change q 1-log ((q 2)⁻¹)/(q 0*q 2)+log (log (exp (q 2)⁻¹))/(q 0*q 2)=q 1
    rw [log_exp,sub_add_cancel]
  · change (log (exp (q 2)⁻¹))⁻¹=q 2
    rw [log_exp,inv_inv]

theorem law_eq (p : ℝ×ℝ) (hp : p∈inverseDomain) :
    ExpWeibullInverseFace.law (truth p.1 p.2)=LeftEWConfine.reference p := by
  unfold ExpWeibullInverseFace.law LeftEWConfine.reference
  congr 1
  funext y
  rw [face_eq hp]

theorem gap_transfer {k m : ℝ} (hk : 0<k)
    (s : IIDSample P (ExpWeibullInverseFace.law (truth k m)))
    (s' : IIDSample P (LeftEWConfine.reference (k,m))) (hobs : s'.obs=s.obs)
    (n : ℕ) (w : Ω) {q : V} (hq : q∈D) (ht : 0<q 2) :
    meanGap s' (LeftEWConfine.comparison (k,m)) (0,0,0) n w (toChart q)=
      meanGap s extLog (truth k m) n w q := by
  have h1 : (fun y ↦ LeftEWConfine.comparison (k,m) y (0,0,0))=fun y ↦ extLog y (truth k m) := by
    funext y
    rw [face_eq hk]
    simp [LeftEWConfine.comparison]
  have h2 : (fun y ↦ LeftEWConfine.comparison (k,m) y (toChart q))=fun y ↦ extLog y q := by
    funext y
    rw [LeftEWConfine.comparison_candidate _ _ (toChart_mem hq ht),extLog_interior hq ht]
  unfold meanGap empiricalMean
  rw [h1,h2,hobs]

theorem closed_collar {k m : ℝ} (hk : 0<k)
    (s : IIDSample P (ExpWeibullInverseFace.law (truth k m))) :
    ∃ R>0, ∃ δ>0, Excludes P (meanGap s extLog (truth k m)) (D \ box R) δ := by
  have hp : (k,m)∈inverseDomain := hk
  let s' : IIDSample P (LeftEWConfine.reference (k,m)) :=
    ⟨s.obs,s.independent,fun i ↦ law_eq (k,m) hp ▸ s.law i⟩
  obtain ⟨R,hR,d,hd,G,hG,hb⟩ := finite_collar hp s'
  refine ⟨R,hR,d/2,half_pos hd,G,hG,?_⟩
  intro n w hw q hq
  have hpos (q : V) (hq : q∈D \ box R) (ht : 0<q 2) :
      d<meanGap s extLog (truth k m) n w q := by
    have H := hb n w hw (toChart q) ⟨toChart_mem hq.1 ht,Or.inr (by rw [toChart_from hq.1 ht]; exact hq.2)⟩
    rwa [gap_transfer hk s s' rfl n w hq.1 ht] at H
  rcases lt_or_eq_of_le hq.1.2 with ht|ht
  · exact (half_lt_self hd).trans (hpos q hq ht)
  · let f (t : ℝ) : V := WithLp.toLp 2 ![q 0,q 1,t]
    have hf : Continuous f := by unfold f; fun_prop
    have he : f 0=q := by
      apply WithLp.ofLp_injective
      funext i
      fin_cases i
      · rfl
      · rfl
      · exact ht
    have hlim : Tendsto f (𝓝[>] 0) (𝓝 q) := by
      rw [← he]
      exact hf.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
    have hout : ∀ᶠ t : ℝ in 𝓝[>] 0,f t∉box R :=
      hlim.eventually ((box_compact R).isClosed.isOpen_compl.mem_nhds hq.2)
    have hL : ContinuousAt (meanGap s extLog (truth k m) n w) q := by
      unfold meanGap empiricalMean
      apply continuousAt_const.sub
      simp only [smul_eq_mul]
      have C : ContinuousAt (fun x : V ↦ ∑ i∈Finset.range n,extLog (s.obs i w) x) q := by
        change Tendsto _ _ _
        exact tendsto_finsetSum _ fun i _ ↦ (extLog_smooth hq.1.1 _).continuousAt.tendsto
      exact C.const_mul _
    have H := hL.tendsto.comp hlim
    have hfinal : d≤meanGap s extLog (truth k m) n w q := by
      apply ge_of_tendsto H
      filter_upwards [hout,self_mem_nhdsWithin] with t ht' (ht'' : 0<t)
      exact (hpos (f t) ⟨⟨hq.1.1,ht''.le⟩,ht'⟩ ht'').le
    linarith

theorem closed_full_excludes {k m : ℝ} (hk : 0<k)
    (s : IIDSample P (ExpWeibullInverseFace.law (truth k m))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s extLog (truth k m))
      {q∈D | ε≤dist q (truth k m)} δ := by
  letI := ExpWeibullInverseFace.law_probability (truth_mem hk m)
  obtain ⟨R,hR,d,hd,hconf⟩ := closed_collar hk s
  let K := box R
  let A := K∩{q | ε≤dist q (truth k m)}
  have hK : IsCompact K := box_compact R
  have hKD : K⊆D := box_domain hR
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hne : truth k m∉A := by intro h; have H : ε≤dist (truth k m) (truth k m) := h.2; rw [dist_self] at H; exact hε.not_ge H
  obtain ⟨B,hB⟩ := compact_upper hK hKD
  have hLog : Integrable (fun y ↦ extLog y (truth k m)) (ExpWeibullInverseFace.law (truth k m)) := by
    rw [law_eq (k,m) hk]
    simp_rw [face_eq hk]
    exact LeftEWConfine.reference_entropy (q:=(k,m)) hk
  letI : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (extLog x (truth k m))))) := by
    change IsProbabilityMeasure (ExpWeibullInverseFace.law (truth k m)); infer_instance
  have hsep := compact_log_excludes (truth_mem hk m) s hKD hA inter_subset_left hne
    (fun q _ ↦ extLog_continuous_y q) extLog_continuousOn (fun q hq ↦ extLog_integrable hq)
    (fun q hq ↦ extLog_integral hq) (fun q hq hn ↦ extLog_ident hk hq hn) hLog
    (integrable_const B) hB
  obtain ⟨e,he,hE⟩ := hsep
  refine ⟨min d e,lt_min hd he,(hconf.union hE).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q∈K
  · exact Or.inr ⟨h,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem mle_consistent {k m : ℝ} (hk : 0<k)
    (s : IIDSample P (ExpWeibullInverseFace.law (truth k m)))
    (est : EstimatorSequence Ω V) (hm : MaximizesInProbability s extLog D est) :
    Consistent P est.estimate (truth k m) := by
  apply consistent_of_positive_excludes est (K:=D)
    (C:=meanGap s extLog (truth k m)) (domain:=D) (slack:=fun _ _ ↦ 0) ?_ ?_ ?_ ?_
  · exact ⟨1,one_pos,fun _ ↦ univ,by simp,fun _ _ _ _ hq ↦ False.elim (hq.2 hq.1)⟩
  · exact fun ε hε ↦ closed_full_excludes hk s hε
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      refine ⟨hgood.1,?_⟩
      apply sub_nonpos.mpr
      exact mul_le_mul_of_nonneg_left (hgood.2 (truth_mem hk m)) (by positivity))

#print axioms mle_consistent
end Asymptotics.LeftEWRetention
