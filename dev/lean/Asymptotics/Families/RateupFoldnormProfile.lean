module

public import Asymptotics.Families.FoldnormSymmetryExpansion
public import Asymptotics.Families.RateupMixedCLT
import all Asymptotics.Families.FoldnormSymmetryExpansion
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.RateupFoldnormProfile
open Foldnorm FoldnormSymmetryExpansion

/-- Score along the second-moment-preserving path, not a score at a
maximizer. Its sign can be tested at a small positive location to
exclude the half-normal boundary when the fourth moment is too small. -/
theorem path_derivative {n : ℕ} (x : Fin n → ℝ) (v m : ℝ)
    (hv : 0<v-m^2) (hvar : ∑ i,x i^2=(n:ℝ)*v) :
    HasDerivAt (fun t ↦ ∑ i,logDensity (x i) (pointAt (sqrt (v-t^2)) t))
      ((v+m^2)/(v-m^2)^2 * ((∑ i,x i*T (m*x i/(v-m^2)))-(n:ℝ)*m)) m := by
  let u := v-m^2
  let q := fun t : ℝ ↦ v-t^2
  have hu : 0<u := hv
  have hq : HasDerivAt q (-2*m) m := by
    convert (hasDerivAt_const m v).sub ((hasDerivAt_id m).pow 2) using 1
    · rfl
    · simp
  have hs : HasDerivAt (fun t ↦ sqrt (q t)) (-m/sqrt u) m := by
    convert hq.sqrt (by exact hu.ne') using 1
    change -m/sqrt u = -2*m/(2*sqrt u)
    ring
  have hz (z : ℝ) : HasDerivAt (fun t ↦ t*z/q t) (z*(v+m^2)/u^2) m := by
    convert ((hasDerivAt_id m).mul_const z).div hq hu.ne' using 1
    · funext t; simp [q,mul_comm]
    · dsimp [q,u]; ring
  have hobs (z : ℝ) : HasDerivAt (fun t ↦ logDensity z (pointAt (sqrt (q t)) t))
      (m/u - ((-(2*(z-m))*u+(z-m)^2*(2*m))/(2*u^2))+
        (T (m*z/u)-1)*(z*(v+m^2)/u^2)) m := by
    have hL := (hs.log (sqrt_pos_of_pos hu).ne').neg.sub_const (log (2*π)/2)
    have hquad := (((hasDerivAt_const m z).sub (hasDerivAt_id m)).pow 2).div (hq.const_mul 2)
      (show 2*u≠0 by positivity)
    have hcorr := (hasDerivAt_correction (m*z/u)).comp m (hz z)
    have h := (hL.sub hquad).add hcorr
    have he : (fun t ↦ logDensity z (pointAt (sqrt (q t)) t)) =ᶠ[𝓝 m]
        ((fun t ↦ -log (sqrt (q t))-log (2*π)/2)-(fun t ↦ (z-t)^2/(2*q t)) +
          (fun t ↦ log (1+exp (-2*(t*z/q t))))) := by
      have hpos : ∀ᶠ t in 𝓝 m, 0<q t := hq.continuousAt.eventually (Ioi_mem_nhds hu)
      filter_upwards [hpos] with t ht
      simp [logDensity,pointAt,sq_sqrt ht.le,q]
      ring_nf
    apply (h.congr_of_eventuallyEq he).congr_deriv
    change -(-m/sqrt u/sqrt u)-_+_ = _
    simp only [q,Pi.sub_apply,Pi.pow_apply,id_eq]
    have hsq := sq_sqrt hu.le
    rw [div_div,← pow_two,hsq]
    field_simp [hu.ne']
    ring
  have H : HasDerivAt (fun t ↦ ∑ i : Fin n,logDensity (x i) (pointAt (sqrt (q t)) t))
      (∑ i : Fin n, (m/u - ((-(2*(x i-m))*u+(x i-m)^2*(2*m))/(2*u^2))+
        (T (m*x i/u)-1)*(x i*(v+m^2)/u^2))) m :=
    HasDerivAt.fun_sum fun i _ ↦ hobs (x i)
  apply H.congr_deriv
  have he (z : ℝ) : m/u - ((-(2*(z-m))*u+(z-m)^2*(2*m))/(2*u^2))+
        (T (m*z/u)-1)*(z*(v+m^2)/u^2) =
        (v+m^2)/u^2*(z*T (m*z/u)-m) - m/u^2*(z^2-v) := by
    dsimp [u]
    field_simp [hv.ne']
    ring
  simp_rw [he]
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.mul_sum]
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,nsmul_eq_mul,hvar]
  simp [Fintype.card_fin,u]
  <;> ring

theorem path_score_bound {n : ℕ} (x : Fin n → ℝ) (v m : ℝ)
    (hm : 0<m) (hu : 0<v-m^2) (hvar : ∑ i,x i^2=(n:ℝ)*v) :
    |(v-m^2)^3/m^3*((∑ i,x i*T (m*x i/(v-m^2)))-(n:ℝ)*m)-
      ((n:ℝ)*(v-m^2)^2-(∑ i,x i^4)/3)| ≤
        256*m^2/(v-m^2)^2*(∑ i,|x i|^6) := by
  let u := v-m^2
  have hU : 0<u := hu
  let A (i : Fin n) := x i*u^3/m^3*(T (m*x i/u)-m*x i/u+(m*x i/u)^3/3)
  have hb (i : Fin n) : |A i|≤256*m^2/u^2*|x i|^6 := by
    have H := mul_le_mul_of_nonneg_left (T_remainder (m*x i/u)) (abs_nonneg (x i*u^3/m^3))
    unfold A
    rw [abs_mul]
    apply H.trans_eq
    rw [abs_div,abs_mul,abs_of_pos (pow_pos hU _),abs_of_pos (pow_pos hm _),
      abs_div,abs_mul,abs_of_pos hm,abs_of_pos hU,div_pow,mul_pow]
    field_simp [hm.ne',hU.ne']
  have H := (Finset.abs_sum_le_sum_abs A Finset.univ).trans (Finset.sum_le_sum fun i _ ↦ hb i)
  rw [← Finset.mul_sum] at H
  have hA : (∑ i,A i) = u^3/m^3*((∑ i,x i*T (m*x i/u))-(n:ℝ)*m)-
      ((n:ℝ)*u^2-(∑ i,x i^4)/3) := by
    have he (i : Fin n) : A i = u^3/m^3*(x i*T (m*x i/u))-
        u^2/m^2*(x i)^2+(x i)^4/3 := by
      unfold A
      field_simp [hm.ne',hU.ne']
    simp_rw [he]
    rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.mul_sum,
      ← Finset.sum_div,hvar]
    dsimp [u]
    field_simp [hm.ne',hu.ne']
    ring
  rwa [hA] at H

/-- If an all-free folded normal MLE lands on the zero-location
boundary, the empirical kurtosis cannot be below the normal value. -/
theorem boundary_fourth_moment {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) (s : ℝ)
    (hs : 0<s) (hmax : IsMaxOn (fun p ↦ ∑ i,logDensity (x i) p) domain (pointAt s 0)) :
    (3:ℝ)*(n:ℝ)*s^4≤∑ i,x i^4 := by
  have hvar : ∑ i,x i^2=(n:ℝ)*s^2 := by
    simpa using (allFree_variance_profile hn x 0 s (by norm_num) hs hmax).symm
  by_contra! h
  let v := s^2
  let g (t : ℝ) := (n:ℝ)*(v-t^2)^2-(∑ i,x i^4)/3-
    256*t^2/(v-t^2)^2*(∑ i,|x i|^6)
  have hv : 0<v := sq_pos_of_pos hs
  have hg : ContinuousAt g 0 := by
    unfold g
    fun_prop (disch := simp [v,hs.ne'])
  have hg0 : 0<g 0 := by
    simp [g,v]
    nlinarith only [h]
  obtain ⟨r,hr,hgr⟩ := Metric.mem_nhds_iff.mp
    (hg.eventually (Ioi_mem_nhds hg0))
  let R := min (r/2) (s/2)
  have hR : 0<R := lt_min (half_pos hr) (half_pos hs)
  let L := fun t : ℝ ↦ ∑ i,logDensity (x i) (pointAt (sqrt (v-t^2)) t)
  have hu (t : ℝ) (ht : t ∈ Icc 0 R) : 0<v-t^2 := by
    have hts := ht.2.trans (min_le_right _ _)
    dsimp [v]
    nlinarith [sq_nonneg (s-t),mul_nonneg ht.1 (sub_nonneg.mpr hts),sq_pos_of_pos hs]
  have hd (t : ℝ) (ht : t∈Icc 0 R) := path_derivative x v t (hu t ht) hvar
  have hmono : StrictMonoOn L (Icc 0 R) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _) (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
    intro t ht
    rw [interior_Icc] at ht
    have htu := hu t ⟨ht.1.le,ht.2.le⟩
    have hgt : 0<g t := hgr (by
      rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos ht.1]
      linarith [ht.2.trans_le (min_le_left (r/2) (s/2))])
    have hb := path_score_bound x v t ht.1 htu hvar
    have hpos : 0<(v-t^2)^3/t^3*((∑ i,x i*T (t*x i/(v-t^2)))-(n:ℝ)*t) := by
      have H := (abs_le.mp hb).1
      dsimp [g] at hgt
      linarith
    rw [(hd t ⟨ht.1.le,ht.2.le⟩).deriv]
    exact mul_pos (div_pos (add_pos_of_pos_of_nonneg hv (sq_nonneg t)) (sq_pos_of_pos htu))
      ((mul_pos_iff_of_pos_left (div_pos (pow_pos htu 3) (pow_pos ht.1 3))).mp hpos)
  have hlt := hmono (show (0:ℝ)∈Icc 0 R from ⟨le_rfl,hR.le⟩)
    (show R∈Icc 0 R from ⟨hR.le,le_rfl⟩) hR
  have hfit := hmax (show pointAt (sqrt (v-R^2)) R ∈ domain from
    ⟨hR.le,sqrt_pos_of_pos (hu R ⟨hR.le,le_rfl⟩)⟩)
  change L R≤∑ i,logDensity (x i) (pointAt s 0) at hfit
  have h0 : L 0=∑ i,logDensity (x i) (pointAt s 0) := by
    simp [L,v,sqrt_sq hs.le]
  exact hlt.not_ge (h0.symm ▸ hfit)

/-- First-order power expansion around two nearby points. -/
theorem power_difference_linear (k : ℕ) (v w : ℝ) (hv : v∈Icc 0 2) (hw : w∈Icc 0 2)
    {r : ℝ} (hr : 0≤r) (hv1 : |v-1|≤r) (hw1 : |w-1|≤r) :
    |v^k-w^k-(k:ℝ)*(v-w)|≤(k:ℝ)*(k-1:ℕ)*2^(k-1)*r*|v-w| := by
  by_cases h : v=w
  · simp [h]
  wlog hlt : w<v generalizing v w
  · have H := this w v hw hv hw1 hv1 (Ne.symm h) (lt_of_le_of_ne (le_of_not_gt hlt) h)
    rwa [show w^k-v^k-(k:ℝ)*(w-v)=-(v^k-w^k-(k:ℝ)*(v-w)) by ring,abs_neg,abs_sub_comm w v] at H
  obtain ⟨z,hz,he⟩ := exists_deriv_eq_slope (fun t : ℝ ↦ t^k) hlt
    (continuous_id.pow k).continuousOn (fun t _ ↦ (hasDerivAt_pow k t).differentiableAt.differentiableWithinAt)
  rw [(hasDerivAt_pow k z).deriv] at he
  have hdiff : v^k-w^k=(k:ℝ)*z^(k-1)*(v-w) := (eq_div_iff (sub_ne_zero.mpr h)).mp he |>.symm
  have hz2 : z∈Icc 0 2 := ⟨hw.1.trans hz.1.le,hz.2.le.trans hv.2⟩
  have hz1 : |z-1|≤r := abs_le.mpr ⟨by linarith [(abs_le.mp hw1).1,hz.1],
    by linarith [(abs_le.mp hv1).2,hz.2]⟩
  have H := (power_lipschitz_two (k-1) z 1 hz2 (by norm_num)).trans
    (mul_le_mul_of_nonneg_left hz1 (by positivity))
  rw [one_pow] at H
  rw [hdiff,show (k:ℝ)*z^(k-1)*(v-w)-(k:ℝ)*(v-w)=(k:ℝ)*(z^(k-1)-1)*(v-w) by ring,
    abs_mul,abs_mul,abs_of_nonneg (Nat.cast_nonneg _)]
  simpa only [mul_assoc] using mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left H (Nat.cast_nonneg k)) (abs_nonneg (v-w))

/-- The polynomial from the profiled score has its leading term
in the kurtosis contrast: 2(a−1)−(b−3)/3−2t²/3. -/
theorem local_polynomial_bound (v t a b c d e : ℝ)
    (ht : t ∈ Icc 0 1) (hv : v∈Icc 0 2) (he : 0≤e)
    (hva : v=a-t) (ha : |a-1|≤e) (hb : |b-3|≤e)
    (hc : |c-15|≤e) (hd : |d-105|≤e) :
    |v^6-v^4/3*b+2*t*v^2/15*c-17*t^2/315*d-
      (2*(a-1)-(b-3)/3-2/3*t^2)|≤1200*(e^2+e*t+t^3) := by
  have ht0 := ht.1
  have ht1 := ht.2
  let w := 1-t
  have hw : w∈Icc 0 2 := ⟨by dsimp [w]; linarith [ht.2],by dsimp [w]; linarith [ht.1]⟩
  have hvw : v-w=a-1 := by dsimp [w]; linarith
  have hr : 0≤e+t := add_nonneg he ht.1
  have hv1 : |v-1|≤e+t := by
    rw [hva,show a-t-1=(a-1)-t by ring]
    exact (abs_sub _ _).trans (by rw [abs_of_nonneg ht.1]; linarith)
  have hw1 : |w-1|≤e+t := by dsimp [w]; rw [show 1-t-1= -t by ring,abs_neg,abs_of_nonneg ht.1]; linarith
  have h6 := power_difference_linear 6 v w hv hw hr hv1 hw1
  have h4 := power_difference_linear 4 v w hv hw hr hv1 hw1
  rw [hvw] at h6 h4
  norm_num at h6 h4
  have h6' : |v^6-w^6-6*(a-1)|≤960*(e^2+e*t) := by
    apply h6.trans
    have H := mul_le_mul_of_nonneg_left ha (by positivity : 0≤960*(e+t))
    nlinarith only [H]
  have h4' : |v^4-w^4-4*(a-1)|≤96*(e^2+e*t) := by
    apply h4.trans
    have H := mul_le_mul_of_nonneg_left ha (by positivity : 0≤96*(e+t))
    nlinarith only [H]
  have hA : |(v^6-w^6)-(v^4-w^4)-2*(a-1)|≤1056*(e^2+e*t) := by
    have H := abs_sub (v^6-w^6-6*(a-1)) (v^4-w^4-4*(a-1))
    rw [show v^6-w^6-6*(a-1)-(v^4-w^4-4*(a-1))=(v^6-w^6)-(v^4-w^4)-2*(a-1) by ring] at H
    linarith only [H,h6',h4']
  have hB : |(v^4-1)*(b-3)/3|≤(64/3)*(e^2+e*t) := by
    have H := (power_lipschitz_two 4 v 1 hv (by norm_num)).trans
      (mul_le_mul_of_nonneg_left hv1 (by positivity))
    norm_num at H
    rw [abs_div,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<3)]
    have hh := mul_le_mul H hb (abs_nonneg _) (by positivity : 0≤64*(e+t))
    nlinarith only [hh]
  have hV2 : v^2≤4 := by
    have H := pow_le_pow_left₀ hv.1 hv.2 2
    norm_num at H
    exact H
  have hC : |2*t*v^2/15*(c-15)|≤(8/15)*e*t := by
    rw [abs_mul,abs_of_nonneg (by positivity : 0≤2*t*v^2/15)]
    have hh := mul_le_mul (show 2*t*v^2/15≤8*t/15 from by
      nlinarith only [mul_le_mul_of_nonneg_left hV2 ht.1]) hc (abs_nonneg _) (by positivity : 0≤8*t/15)
    nlinarith only [hh]
  have hD : |17*t^2/315*(d-105)|≤(17/315)*e*t := by
    rw [abs_mul,abs_of_nonneg (by positivity : 0≤17*t^2/315)]
    have ht2 : t^2≤t := by nlinarith only [mul_nonneg ht.1 (sub_nonneg.mpr ht.2)]
    have H := mul_le_mul (show 17*t^2/315≤17*t/315 from by linarith) hd (abs_nonneg _) (by positivity : 0≤17*t/315)
    nlinarith only [H]
  have hE : |2*t*(v^2-w^2)|≤16*e*t := by
    have H := power_lipschitz_two 2 v w hv hw
    rw [hvw] at H
    norm_num at H
    rw [abs_mul,abs_of_nonneg (by positivity : 0≤2*t)]
    have hh := mul_le_mul_of_nonneg_left (H.trans (mul_le_mul_of_nonneg_left ha (by norm_num : (0:ℝ)≤8))) (by positivity : 0≤2*t)
    nlinarith only [hh]
  have hF : |w^6-w^4+2*t*w^2-17/3*t^2+2/3*t^2|≤35*t^3 := by
    have hh : w^6-w^4+2*t*w^2-17/3*t^2+2/3*t^2=t^6-6*t^5+14*t^4-14*t^3 := by dsimp [w]; ring
    rw [hh]
    have ht4 : t^4≤t^3 := by nlinarith only [mul_le_mul_of_nonneg_left ht.2 (pow_nonneg ht.1 3)]
    have ht5 : t^5≤t^3 := by
      calc t^5=t^4*t := by ring
           _≤t^4 := mul_le_of_le_one_right (pow_nonneg ht.1 4) ht.2
           _≤t^3 := ht4
    have ht6 : t^6≤t^3 := by
      calc t^6=t^5*t := by ring
           _≤t^5 := mul_le_of_le_one_right (pow_nonneg ht.1 5) ht.2
           _≤t^3 := ht5
    exact abs_le.mpr ⟨by linarith only [ht4,ht5,ht6,pow_nonneg ht.1 6,pow_nonneg ht.1 4],
      by linarith only [ht4,ht5,ht6,pow_nonneg ht.1 5,pow_nonneg ht.1 3]⟩
  rw [abs_le] at hA hB hC hD hE hF ⊢
  have hident : v^6-v^4/3*b+2*t*v^2/15*c-17*t^2/315*d-
      (2*(a-1)-(b-3)/3-2/3*t^2) =
        ((v^6-w^6)-(v^4-w^4)-2*(a-1))-(v^4-1)*(b-3)/3+
        2*t*v^2/15*(c-15)-17*t^2/315*(d-105)+2*t*(v^2-w^2)+
        (w^6-w^4+2*t*w^2-17/3*t^2+2/3*t^2) := by ring
  rw [hident]
  constructor <;> nlinarith only [hA.1,hA.2,hB.1,hB.2,hC.1,hC.2,hD.1,hD.2,hE.1,hE.2,hF.1,hF.2,
    sq_nonneg e,mul_nonneg he ht.1,pow_nonneg ht.1 3]

/-- Deterministic positive-part oracle at an arbitrary genuine all-free
maximizer, including the boundary. -/
theorem allFree_positive_part_bound {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (m s e : ℝ) (hm : 0≤m) (hs : 0<s)
    (hmax : IsMaxOn (fun p ↦ ∑ i,logDensity (x i) p) domain (pointAt s m))
    (ht : m^2≤1) (hv : s^2∈Icc (1/4:ℝ) 2) (he : 0≤e)
    (ha : |(n:ℝ)⁻¹*(∑ i,x i^2)-1|≤e)
    (hb : |(n:ℝ)⁻¹*(∑ i,x i^4)-3|≤e)
    (hc : |(n:ℝ)⁻¹*(∑ i,x i^6)-15|≤e)
    (hd : |(n:ℝ)⁻¹*(∑ i,x i^8)-105|≤e)
    (h10 : (n:ℝ)⁻¹*(∑ i,|x i|^10)≤2000) :
    |(2/3:ℝ)*m^4-max 0 (2*((n:ℝ)⁻¹*(∑ i,x i^2)-1)-
      ((n:ℝ)⁻¹*(∑ i,x i^4)-3)/3)|≤
      1200*(e^2+e*m^2+m^6)+130023424000*m^6 := by
  let a := (n:ℝ)⁻¹*(∑ i,x i^2)
  let b := (n:ℝ)⁻¹*(∑ i,x i^4)
  let c := (n:ℝ)⁻¹*(∑ i,x i^6)
  let d := (n:ℝ)⁻¹*(∑ i,x i^8)
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hvar := allFree_variance_profile hn x m s hm hs hmax
  have hva : s^2=a-m^2 := by
    unfold a
    rw [← hvar]
    field_simp [hnR.ne']
    ring
  rcases hm.eq_or_lt with hm|hm
  · subst m
    have H := boundary_fourth_moment hn x s hs hmax
    have hb3 : 3*a^2≤b := by
      have H' := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr hnR.le)
      change (n:ℝ)⁻¹*(3*(n:ℝ)*s^4)≤b at H'
      have he' : (n:ℝ)⁻¹*(3*(n:ℝ)*s^4)=3*a^2 := by
        simp only [pow_zero,zero_pow (by decide : (2:ℕ)≠0),sub_zero] at hva
        rw [← hva]
        field_simp [hnR.ne']
      rwa [he'] at H'
    have hnon : 2*(a-1)-(b-3)/3≤0 := by nlinarith [sq_nonneg (a-1)]
    change |(2/3:ℝ)*0^4-max 0 (2*(a-1)-(b-3)/3)|≤_
    rw [max_eq_left hnon]
    simp
    positivity
  have hpoly := local_polynomial_bound (s^2) (m^2) a b c d e
    ⟨sq_nonneg _,ht⟩ ⟨sq_nonneg _,hv.2⟩ he hva ha hb hc hd
  have hstat := allFree_shape_equation hn x m s hm hs hmax
  have hS : |(s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-
      17*(m^2)^2/315*d|≤130023424000*m^6 := by
    have H := mul_le_mul_of_nonneg_left hstat (inv_nonneg.mpr hnR.le)
    have hEq : (n:ℝ)⁻¹*((n:ℝ)*s^12-s^8/3*(∑ i,x i^4)+2*m^2*s^4/15*(∑ i,x i^6)-
      17*m^4/315*(∑ i,x i^8)) = (s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-
      17*(m^2)^2/315*d := by
      unfold b c d
      field_simp [hnR.ne']
    rw [← abs_of_nonneg (inv_nonneg.mpr hnR.le),← abs_mul,hEq] at H
    rw [abs_of_nonneg (inv_nonneg.mpr hnR.le)] at H
    refine H.trans ?_
    have h4 : 1/16≤s^4 := by
      have H := pow_le_pow_left₀ (by norm_num : (0:ℝ)≤1/4) hv.1 2
      norm_num at H
      simpa [← pow_mul] using H
    have hc : 4063232*m^6/s^4≤65011712*m^6 := by
      apply (div_le_iff₀ (pow_pos hs _)).mpr
      nlinarith only [mul_le_mul_of_nonneg_right h4 (pow_nonneg hm.le 6)]
    have hz : 0≤(n:ℝ)⁻¹*(∑ i,|x i|^10) := by positivity
    have H' := mul_le_mul hc h10 hz (by positivity : 0≤65011712*m^6)
    calc
      _ = (4063232*m^6/s^4)*((n:ℝ)⁻¹*(∑ i,|x i|^10)) := by ring
      _ ≤ _ := by linarith only [H']
  let J := 2*(a-1)-(b-3)/3
  let U := (2/3:ℝ)*m^4
  have hU : 0≤U := by positivity
  have hE : |U-J|≤1200*(e^2+e*m^2+m^6)+130023424000*m^6 := by
    rw [show (m^2)^2=m^4 by ring,show (m^2)^3=m^6 by ring] at hpoly
    change |(s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-17*m^4/315*d-(J-U)|≤_ at hpoly
    rw [show (m^2)^2=m^4 by ring] at hS
    have H := abs_sub ((s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-17*m^4/315*d-(J-U))
      ((s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-17*m^4/315*d)
    rw [show (s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-17*m^4/315*d-(J-U)-
      ((s^2)^6-(s^2)^4/3*b+2*m^2*(s^2)^2/15*c-17*m^4/315*d)=U-J by ring] at H
    linarith
  change |U-max 0 J|≤_
  by_cases hJ : 0≤J
  · rwa [max_eq_right hJ]
  · rw [max_eq_left (le_of_not_ge hJ),sub_zero,abs_of_nonneg hU]
    linarith [(abs_le.mp hE).2]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Negative fourth Hermite polynomial divided by two: the efficient
fourth-power direction, after eliminating the second moment. -/
noncomputable def kurtosisScore (x : ℝ) := 3*x^2-x^4/2-3/2

theorem kurtosisScore_moments :
    MemLp kurtosisScore 2 (law (point 0)) ∧
    (∫ x,kurtosisScore x ∂law (point 0))=0 ∧
    (∫ x,kurtosisScore x^2 ∂law (point 0))=6 := by
  have h2 := even_integrable 1
  have h4 := even_integrable 2
  have h6 := even_integrable 3
  have h8 := even_integrable 4
  norm_num at h2 h4 h6 h8
  have hI : Integrable kurtosisScore (law (point 0)) :=
    ((h2.const_mul 3).sub (h4.div_const 2)).sub (integrable_const _)
  have hSq : (fun x ↦ kurtosisScore x^2)=fun x ↦
      x^8/4-3*x^6+(21/2)*x^4-9*x^2+9/4 := by
    funext x
    unfold kurtosisScore
    ring
  have hLp : MemLp kurtosisScore 2 (law (point 0)) := by
    apply (memLp_two_iff_integrable_sq (by unfold kurtosisScore; fun_prop)).mpr
    rw [hSq]
    exact ((((h8.div_const 4).sub (h6.const_mul 3)).add (h4.const_mul (21/2))).sub (h2.const_mul 9)).add
      (integrable_const _)
  refine ⟨hLp,?_,?_⟩
  · unfold kurtosisScore
    change (∫ x : ℝ, (((fun y : ℝ ↦ 3*y^2)-(fun y : ℝ ↦ y^4/2)-(fun _ : ℝ ↦ (3/2:ℝ))) : ℝ → ℝ) x ∂law (point 0)) = 0
    rw [integral_sub' ((h2.const_mul 3).sub (h4.div_const 2)) (integrable_const _),
      integral_sub' (h2.const_mul 3) (h4.div_const 2),integral_const_mul,integral_div,moment2,moment4,
      integral_const]
    norm_num
  · rw [show (fun x ↦ kurtosisScore x^2)=_ from hSq]
    change (∫ x : ℝ, (((fun y : ℝ ↦ y^8/4)-(fun y : ℝ ↦ 3*y^6)+(fun y : ℝ ↦ (21/2)*y^4)-(fun y : ℝ ↦ 9*y^2)+(fun _ : ℝ ↦ (9/4:ℝ))) : ℝ → ℝ) x ∂law (point 0)) = 6
    rw [integral_add' ((((h8.div_const 4).sub (h6.const_mul 3)).add (h4.const_mul (21/2))).sub (h2.const_mul 9))
      (integrable_const _),
      integral_sub' (((h8.div_const 4).sub (h6.const_mul 3)).add (h4.const_mul (21/2))) (h2.const_mul 9),
      integral_add' ((h8.div_const 4).sub (h6.const_mul 3)) (h4.const_mul (21/2)),
      integral_sub' (h8.div_const 4) (h6.const_mul 3),integral_div,integral_const_mul,
      integral_const_mul,integral_const_mul,moment8,moment6_plain,moment4,moment2,integral_const]
    norm_num

theorem kurtosisScore_clt (sample : IIDSample P (law (point 0))) :
    TendstoInDistribution (normalizedScore sample kurtosisScore)
      atTop id (fun _ ↦ P) (gaussianReal 0 6) := by
  obtain ⟨hLp,hm,hv⟩ := kurtosisScore_moments
  let X := fun i w ↦ kurtosisScore (sample.obs i w)
  have hf : Measurable kurtosisScore := by unfold kurtosisScore; fun_prop
  have hLp' : MemLp (X 0) 2 P := (sample.law 0).memLp_comp hLp
  have hmean : (∫ w,X 0 w ∂P)=0 :=
    ((sample.law 0).integral_comp hLp.aestronglyMeasurable).trans hm
  have hV : Var[X 0;P]=6 := by
    rw [variance_of_integral_eq_zero hLp'.aemeasurable hmean]
    change (∫ w,kurtosisScore (sample.obs 0 w)^2 ∂P)=6
    have H := (sample.law 0).integral_comp hLp.integrable_sq.aestronglyMeasurable
    exact H.trans hv
  have hg : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 6) := by
    refine ⟨measurable_id.aemeasurable,?_⟩
    rw [Measure.map_id,hV]
    norm_num
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp'
    (sample.independent.comp (fun _ ↦ kurtosisScore) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  rw [hmean] at h
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [X,normalizedScore,smul_eq_mul]

/-- Root-n fourth power of the nonnegative reported location at
unit half-normal truth. -/
theorem allFree_fourth_power_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w 0)^4)
      atTop (fun z : ℝ ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 6) := by
  let U (n : ℕ) (w : Ω) := sqrt (n:ℝ)*(m.estimate n w 0)^4
  let V (n : ℕ) (w : Ω) := max 0 (normalizedScore sample kurtosisScore n w)
  have hv := (kurtosisScore_clt sample).continuous_comp (g:=fun z : ℝ ↦ max 0 z)
    (continuous_const.max continuous_id)
  apply limit_of_sub_tendstoInMeasure hv
  · intro n
    exact ((((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).measurable.comp (m.measurable_estimate n)).pow_const 4).const_mul _).aemeasurable
  change TendstoInMeasure P (fun n w ↦ U n w-V n w) atTop (fun _ ↦ 0)
  have hp : point 0 ∈ domain := by simp [point,domain]
  have hc := consistent hp sample m hm
  have hC := (tendstoInMeasure_iff_norm.mp hc) (1/1000000) (by norm_num)
  have h10a := sample.empiricalMean_tendsto_ae (f:=fun x ↦ |x|^10) (by fun_prop)
    (integrable_abs_pow (point 0) 10)
  rw [moment10] at h10a
  let G (n : ℕ) : Set Ω := {ω | (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, |sample.obs i ω|^10) ≤ 2000}
  have hG : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [h10a] with ω hw
    filter_upwards [hw.eventually (Iio_mem_nhds (by norm_num : (945:ℝ)<2000))] with n hn
    exact hn.le
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    have hg := (Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (continuous_abs.measurable.comp_aemeasurable (sample.law i).aemeasurable).pow_const (10:ℕ))).const_mul ((n:ℝ)⁻¹)
    exact hg.nullMeasurableSet_preimage measurableSet_Iic
  have hgfail := nullEvent_failure hGm hG
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hη8 : 0 < η/8 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have h2 := moment_tight sample 1
  have h4 := moment_tight sample 2
  have h6 := moment_tight sample 3
  have h8 := moment_tight sample 4
  norm_num at h2 h4 h6 h8
  rw [moment2] at h2
  rw [moment4] at h4
  rw [moment6_plain] at h6
  rw [moment8] at h8
  obtain ⟨R2,hR2,hR2t⟩ := h2 (η/8) hη8
  obtain ⟨R4,hR4,hR4t⟩ := h4 (η/8) hη8
  obtain ⟨R6,hR6,hR6t⟩ := h6 (η/8) hη8
  obtain ⟨R8,hR8,hR8t⟩ := h8 (η/8) hη8
  let R := R2+R4+R6+R8
  have hR : 0 ≤ R := by unfold R; positivity
  obtain ⟨K,hK,hKt⟩ := allFree_eighth_rate sample m hm (η/8) hη8
  let r (n : ℕ) := sqrt (n:ℝ)
  let k (n : ℕ) := sqrt (r n)
  let W (n : ℕ) := (3/2:ℝ)*(1200*(R^2/(r n)+R*K^2/(k n)+K^6/(k n))+
    130023424000*K^6/(k n))
  have hrTop : Tendsto r atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hkTop : Tendsto k atTop atTop := tendsto_sqrt_atTop.comp hrTop
  have hW : Tendsto W atTop (𝓝 0) := by
    have H := (((hrTop.inv_tendsto_atTop.const_mul (R^2)).add
      (hkTop.inv_tendsto_atTop.const_mul (R*K^2))).add
      (hkTop.inv_tendsto_atTop.const_mul (K^6))).const_mul (1200:ℝ)
    have H' := (H.add (hkTop.inv_tendsto_atTop.const_mul (130023424000*K^6))).const_mul (3/2:ℝ)
    simpa [W,div_eq_mul_inv,mul_assoc] using H'
  filter_upwards [hR2t,hR4t,hR6t,hR8t,hgfail.eventually (Iio_mem_nhds hη8),
    hC.eventually (Iio_mem_nhds hη8),hm.eventually (Iio_mem_nhds hη8),hKt,
    hW.eventually (Iio_mem_nhds hε), eventually_gt_atTop (0:ℕ)]
    with n ht2 ht4 ht6 ht8 hg hc hm hKtn hWn hn
  let A2 : Set Ω := {ω | R2 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^2)-(n:ℝ)*1)‖}
  let A4 : Set Ω := {ω | R4 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^4)-(n:ℝ)*3)‖}
  let A6 : Set Ω := {ω | R6 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^6)-(n:ℝ)*15)‖}
  let A8 : Set Ω := {ω | R8 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^8)-(n:ℝ)*105)‖}
  let B := (G n)ᶜ
  let C : Set Ω := {ω | 1/1000000 ≤ ‖m.estimate n ω - point 0‖}
  let D : Set Ω := {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  let E : Set Ω := {w | K < ‖sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0‖}
  have hsub : {w | ε≤‖U n w-V n w-0‖} ⊆ A2∪A4∪A6∪A8∪B∪C∪D∪E := by
    intro ω hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    have hfit := not_not.mp hh.1.2
    let q := m.estimate n ω 0
    let s := m.estimate n ω 1
    let x : Fin n → ℝ := fun i ↦ sample.obs i ω
    have he : pointAt s q = m.estimate n ω := by
      ext i; fin_cases i <;> rfl
    have hq : 0 ≤ q := hfit.1.1
    have hs : 0 < s := hfit.1.2
    have hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s q) := by
      rw [he]
      intro p hp
      have h := hfit.2 hp
      change sampleLogLikelihood sample logDensity n ω p ≤
        sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have hcon : ‖m.estimate n ω-point 0‖ < 1/1000000 := by
      apply not_le.mp; exact hh.1.1.2
    have hq' : |q| < 1/1000000 :=
      (show |q| ≤ ‖m.estimate n ω-point 0‖ from by
        simpa [point,Real.norm_eq_abs,q] using PiLp.norm_apply_le (m.estimate n ω-point 0) 0).trans_lt hcon
    have hs' : |s-1| < 1/1000000 :=
      (show |s-1| ≤ ‖m.estimate n ω-point 0‖ from by
        simpa [point,Real.norm_eq_abs,s] using PiLp.norm_apply_le (m.estimate n ω-point 0) 1).trans_lt hcon
    have hsmall : q^2 ≤ 1/1000000000000 := by rw [abs_of_nonneg hq] at hq'; nlinarith
    have hs2 : s^2 ∈ Icc (1/4:ℝ) 2 := by
      have h1 := (abs_lt.mp hs').1
      have h2 := (abs_lt.mp hs').2
      exact ⟨by nlinarith,by nlinarith⟩
    have hG' : ω ∈ G n := by simpa [B] using hh.1.1.1.2
    have h10 : (n:ℝ)⁻¹*(∑ i, |x i|^10)≤2000 := by
      rw [show (∑ i:Fin n, |x i|^10) = ∑ i ∈ Finset.range n, |sample.obs i ω|^10 from
        (Finset.sum_range (fun i:ℕ ↦ |sample.obs i ω|^10)).symm]
      exact hG'
    have hroot : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    let d := R/sqrt (n:ℝ)
    have hdiff (k : ℕ) (c r : ℝ) (hr : r≤R)
        (ht : ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^k)-(n:ℝ)*c)‖≤r) :
        |(n:ℝ)⁻¹*(∑ i, (x i)^k)-c| ≤ d := by
      rw [show (∑ i:Fin n, (x i)^k) = ∑ i ∈ Finset.range n, (sample.obs i ω)^k from
        (Finset.sum_range (fun i:ℕ ↦ (sample.obs i ω)^k)).symm]
      rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr hroot.le)] at ht
      have he : (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, (sample.obs i ω)^k)-c =
        (n:ℝ)⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^k)-(n:ℝ)*c) := by field_simp
      rw [he,abs_mul,abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n))]
      have hh := mul_le_mul_of_nonneg_left (ht.trans hr) (inv_nonneg.mpr hroot.le)
      have hsq : (sqrt (n:ℝ))⁻¹*(sqrt (n:ℝ))⁻¹=(n:ℝ)⁻¹ := by
        calc
          _ = ((sqrt (n:ℝ))^2)⁻¹ := by rw [← inv_pow]; ring
          _ = _ := by rw [sq_sqrt (Nat.cast_nonneg n)]
      rw [← mul_assoc,hsq] at hh
      simpa [d,div_eq_mul_inv,mul_comm] using hh
    have hd2 := hdiff 2 1 R2 (by unfold R; linarith) (not_lt.mp (show ¬ R2 < _ from hh.1.1.1.1.1.1.1))
    have hd4 := hdiff 4 3 R4 (by unfold R; linarith) (not_lt.mp (show ¬ R4 < _ from hh.1.1.1.1.1.1.2))
    have hd6 := hdiff 6 15 R6 (by unfold R; linarith) (not_lt.mp (show ¬ R6 < _ from hh.1.1.1.1.1.2))
    have hd8 := hdiff 8 105 R8 (by unfold R; linarith) (not_lt.mp (show ¬ R8 < _ from hh.1.1.1.1.2))
    have hdet := allFree_positive_part_bound hn x q s d hq hs hmax
      (hsmall.trans (by norm_num)) hs2 (by unfold d; positivity) hd2 hd4 hd6 hd8 h10
    have hkn : 0<k n := sqrt_pos_of_pos hroot
    have hk2 : (k n)^2=r n := sq_sqrt (sqrt_nonneg _)
    have hqr : q^2≤K^2/k n := by
      have hh' : ‖sqrt (k n)*q‖≤K := not_lt.mp hh.2
      rw [Real.norm_eq_abs] at hh'
      have H := pow_le_pow_left₀ (abs_nonneg _) hh' 2
      rw [sq_abs,mul_pow,sq_sqrt hkn.le] at H
      exact (le_div_iff₀ hkn).mpr (by simpa [mul_comm] using H)
    have hq6 : r n*q^6≤K^6/k n := by
      have H := pow_le_pow_left₀ (sq_nonneg q) hqr 3
      rw [div_pow,← pow_mul] at H
      apply (le_div_iff₀ hkn).mpr
      have H' := (le_div_iff₀ (pow_pos hkn 3)).mp H
      rw [← hk2]
      convert H' using 1 <;> ring
    have hd2' : r n*d^2=R^2/r n := by
      dsimp [d,r]
      field_simp [hroot.ne']
    have heq : r n*d=R := by dsimp [d,r]; field_simp [hroot.ne']
    have herror := mul_le_mul_of_nonneg_left hdet (show 0≤(3/2:ℝ)*r n from by dsimp [r]; positivity)
    rw [← abs_of_nonneg (show 0≤(3/2:ℝ)*r n from by dsimp [r]; positivity),← abs_mul] at herror
    have hscore : normalizedScore sample kurtosisScore n ω =
        (3/2:ℝ)*r n*(2*((n:ℝ)⁻¹*(∑ i,x i^2)-1)-((n:ℝ)⁻¹*(∑ i,x i^4)-3)/3) := by
      unfold normalizedScore kurtosisScore r
      simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
        ← Finset.mul_sum,← Finset.sum_div]
      rw [show (∑ i:Fin n,(x i)^2)=∑ i∈Finset.range n,(sample.obs i ω)^2 from Fin.sum_univ_eq_sum_range (fun i ↦ (sample.obs i ω)^2) n,
        show (∑ i:Fin n,(x i)^4)=∑ i∈Finset.range n,(sample.obs i ω)^4 from Fin.sum_univ_eq_sum_range (fun i ↦ (sample.obs i ω)^4) n]
      field_simp [hroot.ne',show (n:ℝ)≠0 by exact_mod_cast hn.ne']
      rw [sq_sqrt (Nat.cast_nonneg n)]
      ring
    have hE : |U n ω-V n ω|≤W n := by
      have hE' := herror
      rw [abs_of_nonneg (show 0≤(3/2:ℝ)*r n from by dsimp [r]; positivity)] at hE'
      have hleft : (3/2:ℝ)*r n*((2/3:ℝ)*q^4-max 0
          (2*((n:ℝ)⁻¹*(∑ i,x i^2)-1)-((n:ℝ)⁻¹*(∑ i,x i^4)-3)/3))=U n ω-V n ω := by
        rw [mul_sub,mul_max_of_nonneg _ _ (by dsimp [r]; positivity),mul_zero,← hscore]
        dsimp [U,V,r,q]
        ring
      rw [hleft] at hE'
      refine hE'.trans ?_
      dsimp [W]
      have hq2' := mul_le_mul_of_nonneg_left hqr hR
      have hq2'' : r n*d*q^2≤R*K^2/k n := by
        rw [heq]
        simpa [mul_div_assoc] using mul_le_mul_of_nonneg_left hqr hR
      calc
        _ = (3/2:ℝ)*(1200*(r n*d^2+r n*d*q^2+r n*q^6)+130023424000*(r n*q^6)) := by ring
        _ ≤ _ := by
          rw [hd2']
          gcongr
          rw [mul_div_assoc]
          exact mul_le_mul_of_nonneg_left hq6 (by norm_num)
    change ε≤‖U n ω-V n ω-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs] at hw
    exact (not_lt_of_ge (hw.trans hE)) hWn
  calc
    _ ≤ P (A2∪A4∪A6∪A8∪B∪C∪D∪E) := measure_mono hsub
    _ ≤ P A2+P A4+P A6+P A8+P B+P C+P D+P E := by
      exact (measure_union_le _ _).trans (add_le_add
        ((measure_union_le _ _).trans (add_le_add
          ((measure_union_le _ _).trans (add_le_add
            ((measure_union_le _ _).trans (add_le_add
              ((measure_union_le _ _).trans (add_le_add
                ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)) le_rfl)) le_rfl)) le_rfl)) le_rfl)
    _ < η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add
        (ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add
        (ENNReal.add_lt_add ht2 ht4) ht6) ht8) hg) hc) hm) hKtn
      have he : η/8+η/8+η/8+η/8+η/8+η/8+η/8+η/8=η := by
        calc
          _ = (η/8)*8 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact hh.trans_le he.le

theorem allFree_location_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0)
      atTop (fun z : ℝ ↦ sqrt (sqrt (max 0 z))) (fun _ ↦ P) (gaussianReal 0 6) := by
  let A (n : ℕ) (w : Ω) := sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0
  have h := (allFree_fourth_power_limit sample m hm).continuous_comp
    (continuous_sqrt.comp continuous_sqrt)
  have ha : TendstoInDistribution (fun n w ↦ |A n w|)
      atTop (fun z : ℝ ↦ sqrt (sqrt (max 0 z))) (fun _ ↦ P) (gaussianReal 0 6) := by
    apply h.congr
    · intro n
      exact ae_of_all _ fun w ↦ by
        change sqrt (sqrt (sqrt (n:ℝ)*(m.estimate n w 0)^4)) = |A n w|
        rw [← sqrt_sq_eq_abs (A n w)]
        congr 1
        rw [← sqrt_sq (sq_nonneg (A n w)),← pow_mul]
        congr 1
        unfold A
        rw [mul_pow,show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,
          sq_sqrt (sqrt_nonneg _),sq_sqrt (sqrt_nonneg _)]
    · exact ae_of_all _ fun _ ↦ rfl
  apply limit_of_sub_tendstoInMeasure ha
    (fun n ↦ (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).measurable.comp
      (m.measurable_estimate n)).const_mul _).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hw hfit
  have hnonneg : 0≤m.estimate n w 0 := hfit.1.1
  change ε≤‖A n w-|A n w|-0‖ at hw
  rw [abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hnonneg),sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

theorem allFree_location_limit_scaled {σ : ℝ} (hs : 0<σ)
    (sample : IIDSample P (law (pointAt σ 0))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0)
      atTop (fun z : ℝ ↦ σ*sqrt (sqrt (max 0 z))) (fun _ ↦ P) (gaussianReal 0 6) := by
  let s := sample.mapObservations (show Measurable (fun x : ℝ ↦ σ⁻¹*x) by fun_prop)
  let t : IIDSample P (law (point 0)) :=
    ⟨s.obs,s.independent,fun i ↦ normalized_law hs ▸ s.law i⟩
  let e : EstimatorSequence Ω Parameter := ⟨fun n ω ↦ σ⁻¹ • m.estimate n ω,
    fun n ↦ (show Continuous (fun p : Parameter ↦ σ⁻¹ • p) by fun_prop).measurable.comp (m.measurable_estimate n)⟩
  have he : MaximizesInProbability t logDensity domain e := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hw hfit
    apply hw
    refine ⟨scaled_mem (inv_pos.mpr hs) hfit.1,?_⟩
    intro a ha
    have hc := hfit.2 (scaled_mem hs ha)
    have hL (z : Parameter) (hz : z ∈ domain) :
        sampleLogLikelihood t logDensity n ω (σ⁻¹ • z) =
          sampleLogLikelihood sample logDensity n ω z+
          ∑ i ∈ Finset.range n, log σ := by
      unfold sampleLogLikelihood
      simp only [t,s,IIDSample.mapObservations,Function.comp_apply,allFree_normalized_log hs _ _ hz,
        Finset.sum_add_distrib]
    have hEq : σ⁻¹ • (σ • a)=a := by rw [smul_smul,inv_mul_cancel₀ hs.ne',one_smul]
    change sampleLogLikelihood t logDensity n ω a ≤
      sampleLogLikelihood t logDensity n ω (σ⁻¹ • m.estimate n ω)
    rw [← hEq,hL _ (scaled_mem hs ha),hL _ hfit.1]
    exact add_le_add hc le_rfl
  have h := (allFree_location_limit t e he).continuous_comp (g:=fun z : ℝ ↦ σ*z) (by fun_prop)
  apply h.congr
  · intro n
    exact ae_of_all _ fun w ↦ by
      change σ*(sqrt (sqrt (sqrt (n:ℝ)))*(σ⁻¹*m.estimate n w 0)) =
        sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0
      field_simp [hs.ne']
  · exact ae_of_all _ fun _ ↦ rfl

/-- The scale error is forced by the squared location at its
quarter-root rate: the second-moment coordinate has the faster
ordinary root-n rate. -/
theorem allFree_scale_linearization (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (sqrt (n:ℝ))*(m.estimate n w 1-1)+
      (sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0)^2/2)
      atTop (fun _ ↦ 0) := by
  have hC := consistent (show point 0∈domain by simp [point,domain]) sample m hm
  have hA := allFree_eighth_rate sample m hm
  have hV := boundedInProbability_of_limit (allFree_second_moment_limit sample m hm)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hA (η/3) hη3
  obtain ⟨M,hM,hMt⟩ := hV (η/3) hη3
  let δ := min (1/2:ℝ) (ε/(2*(R^2+1)))
  have hδ : 0<δ := lt_min (by norm_num) (by positivity)
  have hnear := (tendstoInMeasure_iff_norm.mp hC δ hδ).eventually (Iio_mem_nhds hη3)
  have hlarge := (tendsto_sqrt_atTop.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).eventually
    (eventually_gt_atTop (2*M/ε))
  filter_upwards [hRt,hMt,hnear,hlarge,eventually_gt_atTop (0:ℕ)] with n hnR hnM hnC hnlarge hn
  let k := sqrt (sqrt (n:ℝ))
  let A : Set Ω := {w | R < ‖sqrt k*m.estimate n w 0‖}
  let B : Set Ω := {w | M < ‖sqrt (n:ℝ)*((m.estimate n w 0)^2+(m.estimate n w 1)^2-1)‖}
  let C : Set Ω := {w | δ≤‖m.estimate n w-point 0‖}
  have hsub : {w | ε≤‖k*(m.estimate n w 1-1)+(sqrt k*m.estimate n w 0)^2/2-0‖}⊆A∪B∪C := by
    intro w hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    let s := m.estimate n w 1
    let q := m.estimate n w 0
    have hs : |s-1|<δ := (show |s-1|≤‖m.estimate n w-point 0‖ from by
      simpa [point,Real.norm_eq_abs,s] using PiLp.norm_apply_le (m.estimate n w-point 0) 1).trans_lt
      (not_le.mp hh.2)
    have hs1 : 1<s+1 := by have H := (abs_lt.mp hs).1; linarith [min_le_left (1/2:ℝ) (ε/(2*(R^2+1)))]
    have hk : 0<k := sqrt_pos_of_pos (sqrt_pos_of_pos (Nat.cast_pos.mpr hn))
    have hk2 : k^2=sqrt (n:ℝ) := sq_sqrt (sqrt_nonneg _)
    have hqr : |sqrt k*q|≤R := not_lt.mp hh.1.1
    have hq2 : k*q^2≤R^2 := by
      have H := pow_le_pow_left₀ (abs_nonneg _) hqr 2
      rwa [sq_abs,mul_pow,sq_sqrt hk.le] at H
    have hM' : |sqrt (n:ℝ)*(q^2+s^2-1)|≤M := not_lt.mp hh.1.2
    rw [← hk2,abs_mul,abs_of_nonneg (sq_nonneg k)] at hM'
    have hV' : k*|q^2+s^2-1|≤M/k := by
      apply (le_div_iff₀ hk).mpr
      nlinarith only [hM']
    have hV'' : k*|q^2+s^2-1|<ε/2 := by
      apply hV'.trans_lt
      apply (div_lt_iff₀ hk).mpr
      have H := (div_lt_iff₀ hε).mp hnlarge
      change 2*M < k*ε at H
      linarith
    have hcross : k*q^2*|s-1|/2<ε/2 := by
      have H := mul_le_mul hq2 hs.le (abs_nonneg _) (sq_nonneg R)
      have hδb : δ≤ε/(2*(R^2+1)) := min_le_right _ _
      have H' := mul_le_mul_of_nonneg_left hδb (sq_nonneg R)
      have he : R^2*(ε/(2*(R^2+1)))<ε := by
        rw [← mul_div_assoc]
        apply (div_lt_iff₀ (by positivity : 0<2*(R^2+1))).mpr
        nlinarith [mul_pos hε (show 0<R^2+1 by positivity)]
      linarith
    have H : |k*(s-1)+(sqrt k*q)^2/2|<ε := by
      rw [mul_pow,sq_sqrt hk.le]
      have he : k*(s-1)+k*q^2/2 =
          (k*(q^2+s^2-1)+(k*q^2)*(s-1)/2)/(s+1) := by
        field_simp [show s+1≠0 by linarith]
        ring
      rw [he,abs_div,abs_of_pos (by linarith : 0<s+1)]
      apply (div_lt_iff₀ (by linarith : 0<s+1)).mpr
      refine (abs_add_le _ _).trans_lt ?_
      rw [abs_mul,abs_of_pos hk,abs_div,abs_mul,abs_of_nonneg (by positivity : 0≤k*q^2),
        abs_of_pos (by norm_num : (0:ℝ)<2)]
      have Hpos := mul_lt_mul_of_pos_left hs1 hε
      linarith
    change ε≤‖k*(s-1)+(sqrt k*q)^2/2-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs] at hw
    exact H.not_ge hw
  calc
    _≤P (A∪B∪C) := measure_mono hsub
    _≤P A+P B+P C := (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
    _<η := by
      have H := ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnM) hnC
      have he : η/3+η/3+η/3=η := by
        calc _=(η/3)*3 := by ring
             _=η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact H.trans_le he.le

/-- Joint physical-coordinate limit at the half-normal member.
The folded-normal fitted domain reports nonnegative location. -/
theorem allFree_joint_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ WithLp.toLp 2 ![
      sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0,
      sqrt (sqrt (n:ℝ))*(m.estimate n w 1-1)])
      atTop (fun z : ℝ ↦ WithLp.toLp 2 ![sqrt (sqrt (max 0 z)),-sqrt (max 0 z)/2])
      (fun _ ↦ P) (gaussianReal 0 6) := by
  let g (x : ℝ) : Parameter := WithLp.toLp 2 ![x,-x^2/2]
  have hg : Continuous g := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> dsimp <;> fun_prop
  have H := (allFree_location_limit sample m hm).continuous_comp hg
  have H' : TendstoInDistribution (fun (n:ℕ) w ↦ g (sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0))
      atTop (fun z : ℝ ↦ WithLp.toLp 2 ![sqrt (sqrt (max 0 z)),-sqrt (max 0 z)/2])
      (fun _ ↦ P) (gaussianReal 0 6) := by
    apply H.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    exact ae_of_all _ fun z ↦ by
      ext i
      fin_cases i
      · rfl
      · simp [g,sq_sqrt (sqrt_nonneg _)]
  apply limit_of_sub_tendstoInMeasure H'
  · intro n
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp_aemeasurable
    apply Measurable.aemeasurable
    apply measurable_pi_lambda
    intro i
    fin_cases i
    · exact ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).measurable.comp (m.measurable_estimate n)).const_mul _
    · exact (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).measurable.comp (m.measurable_estimate n)).sub_const _).const_mul _
  · have h := RateupMixedCLT.pair_error_small (fun _ _ ↦ 0) _
      (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ tendsto_const_nhds)) (allFree_scale_linearization sample m hm)
    convert h using 1
    funext n w
    ext i
    fin_cases i <;> simp [g] <;> ring

theorem allFree_joint_limit_scaled {σ : ℝ} (hs : 0<σ)
    (sample : IIDSample P (law (pointAt σ 0))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ WithLp.toLp 2 ![
      sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n w 0,
      sqrt (sqrt (n:ℝ))*(m.estimate n w 1-σ)])
      atTop (fun z : ℝ ↦ WithLp.toLp 2 ![σ*sqrt (sqrt (max 0 z)),-σ*sqrt (max 0 z)/2])
      (fun _ ↦ P) (gaussianReal 0 6) := by
  let s := sample.mapObservations (show Measurable (fun x : ℝ ↦ σ⁻¹*x) by fun_prop)
  let t : IIDSample P (law (point 0)) :=
    ⟨s.obs,s.independent,fun i ↦ normalized_law hs ▸ s.law i⟩
  let e : EstimatorSequence Ω Parameter := ⟨fun n ω ↦ σ⁻¹ • m.estimate n ω,
    fun n ↦ (show Continuous (fun p : Parameter ↦ σ⁻¹ • p) by fun_prop).measurable.comp (m.measurable_estimate n)⟩
  have he : MaximizesInProbability t logDensity domain e := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hw hfit
    apply hw
    refine ⟨scaled_mem (inv_pos.mpr hs) hfit.1,?_⟩
    intro a ha
    have hc := hfit.2 (scaled_mem hs ha)
    have hL (z : Parameter) (hz : z ∈ domain) :
        sampleLogLikelihood t logDensity n ω (σ⁻¹ • z) =
          sampleLogLikelihood sample logDensity n ω z+
          ∑ i ∈ Finset.range n, log σ := by
      unfold sampleLogLikelihood
      simp only [t,s,IIDSample.mapObservations,Function.comp_apply,allFree_normalized_log hs _ _ hz,
        Finset.sum_add_distrib]
    have hEq : σ⁻¹ • (σ • a)=a := by rw [smul_smul,inv_mul_cancel₀ hs.ne',one_smul]
    change sampleLogLikelihood t logDensity n ω a ≤
      sampleLogLikelihood t logDensity n ω (σ⁻¹ • m.estimate n ω)
    rw [← hEq,hL _ (scaled_mem hs ha),hL _ hfit.1]
    exact add_le_add hc le_rfl
  have H := (allFree_joint_limit t e he).continuous_comp (g:=fun z : Parameter ↦ σ • z) (by fun_prop)
  apply H.congr
  · intro n
    exact ae_of_all _ fun w ↦ by
      ext i
      fin_cases i <;> simp [e,PiLp.smul_apply,smul_eq_mul]
      all_goals field_simp [hs.ne'] <;> ring
  · exact ae_of_all _ fun z ↦ by
      ext i
      fin_cases i <;> simp [PiLp.smul_apply,smul_eq_mul]
      ring

end Asymptotics.RateupFoldnormProfile
end
