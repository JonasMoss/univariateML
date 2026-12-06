module

public import Asymptotics.Families.Disc2BBinomNormalizer
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Families.Disc2BBinomNormalizer
import all Asymptotics.Families.Disc2BBinomPartition
import all Asymptotics.Families.Disc2BBinomPoissonExpansion
import all UnivariateML.Family.MC2HyperExpansion
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2BBinomCellLAN
open Disc2BBinomWeightTaylor
open Disc2BBinomNormalizer
open Disc2BBinomPoissonExpansion (X Y)
open BetaBinomialPoissonEffective

theorem log_upper {x : ℝ} (hx : -1<x) :
    log (1+x)-x+x^2/2≤|x|^3 := by
  rcases le_total 0 x with h|h
  · have H := (Face.NBinom.log_quadratic_remainder h).2
    rw [abs_of_nonneg h]
    linarith [pow_nonneg h 3]
  · have H := UnivariateML.MC2HyperExpansion.log_one_sub_le_cubic (show -x∈Ico 0 1 from ⟨neg_nonneg.mpr h,by linarith⟩)
    rw [show 1 - -x=1+x by ring] at H
    have H' : 0≤|x|^3 := by positivity
    nlinarith [pow_nonneg (neg_nonneg.mpr h) 3]

theorem factor_pos {m u t : ℝ} (hm : 0<m) (hu : 0≤u) (ht : 0≤t)
    (hsmall : m*t*(1+u)≤1/2) {k j : ℕ} (hk : t*(k:ℝ)≤1) (hj : j<k) :
    let q := effectiveChart m u t
    0<1+X m q.2.1 q.2.2 j ∧ 1/2≤1+Y m q.2.1 q.2.2 j := by
  intro q
  have hj' : (j:ℝ)<k := by exact_mod_cast hj
  have htk : t*(j:ℝ)<1 := by
    rcases ht.eq_or_lt with h|h
    · rw [← h,zero_mul]; norm_num
    · exact (mul_lt_mul_of_pos_left hj' h).trans_le hk
  have heX : 1+X m q.2.1 q.2.2 j=(1-t*(j:ℝ))*(1+u*j) := by unfold X q effectiveChart; ring
  have heY : 1+Y m q.2.1 q.2.2 j=denominator m u t j := by unfold Y q denominator effectiveChart; ring
  refine ⟨by rw [heX]; exact mul_pos (sub_pos.mpr htk) (by positivity),?_⟩
  rw [heY]
  unfold denominator
  have H := mul_le_mul_of_nonneg_left htk.le (show 0≤m*u by positivity)
  nlinarith only [hsmall,H]

theorem log_cut {m u t : ℝ} (hm : 0<m) (hu : 0≤u) (ht : 0≤t)
    (hsmall : m*t*(1+u)≤1/2) (k : ℕ) (hk : t*(k:ℝ)≤1) :
    let q := effectiveChart m u t
    0<cut m q.2.1 q.2.2 k ∧
    log (cut m q.2.1 q.2.2 k)=(k:ℝ)*log m-log (k.factorial:ℝ)+
      ∑ j∈Finset.range k,(log (1+X m q.2.1 q.2.2 j)-log (1+Y m q.2.1 q.2.2 j)) := by
  intro q
  let f (j : ℕ) := m/((j:ℝ)+1)*clamp (X m q.2.1 q.2.2 j) (Y m q.2.1 q.2.2 j)
  have he (j : ℕ) (hj : j∈Finset.range k) : f j =
      m/((j:ℝ)+1)*((1+X m q.2.1 q.2.2 j)/(1+Y m q.2.1 q.2.2 j)) := by
    have H := factor_pos hm hu ht hsmall hk (Finset.mem_range.mp hj)
    unfold f clamp
    rw [max_eq_right H.1.le,max_eq_right H.2]
  have hp (j : ℕ) (hj : j∈Finset.range k) : 0<f j := by
    rw [he j hj]
    have H := factor_pos hm hu ht hsmall hk (Finset.mem_range.mp hj)
    exact mul_pos (by positivity) (div_pos H.1 (by linarith [H.2]))
  change 0<p0 f k ∧ log (p0 f k)=_
  unfold p0
  refine ⟨Finset.prod_pos hp,?_⟩
  rw [log_prod (fun j hj ↦ (hp j hj).ne')]
  have hlog (j : ℕ) (hj : j∈Finset.range k) : log (f j)=log m-log ((j:ℝ)+1)+
      (log (1+X m q.2.1 q.2.2 j)-log (1+Y m q.2.1 q.2.2 j)) := by
    rw [he j hj]
    have H := factor_pos hm hu ht hsmall hk (Finset.mem_range.mp hj)
    have hy : 0<1+Y m q.2.1 q.2.2 j := by linarith [H.2]
    rw [log_mul (by positivity) (div_pos H.1 hy).ne',log_div hm.ne' (by positivity),log_div H.1.ne' hy.ne']
  rw [Finset.sum_congr rfl hlog,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    Disc2HyperPoissonPoly.factorial_log]

noncomputable def env (B : ℝ) (k : ℕ) := 4*(H B k)^3*(k:ℝ)

theorem weight_bounds {B m u t r : ℝ} (hm : 0<m) (hmB : m≤B) (hu : 0≤u) (ht : 0≤t)
    (hsmall : m*t*(1+u)≤1/2) (huB : 8*B*u≤1) (hr : 0≤r)
    (k : ℕ) (hk : t*(k:ℝ)≤1)
    (hd : |(effectiveChart m u t).2.1|≤r) (hs : |(effectiveChart m u t).2.2|≤r) :
    let q := effectiveChart m u t
    let e := log (cut m q.2.1 q.2.2 k)-((k:ℝ)*log m-log (k.factorial:ℝ))-
      U m q.2.1 q.2.2 k-V m q.2.1 q.2.2 k
    e≤env B k*r^3 ∧ (H B k*r≤1/2 → |e|≤env B k*r^3) := by
  intro q e
  let f (j : ℕ) := log (1+X m q.2.1 q.2.2 j)-X m q.2.1 q.2.2 j+(X m q.2.1 q.2.2 j)^2/2
  let g (j : ℕ) := log (1+Y m q.2.1 q.2.2 j)-Y m q.2.1 q.2.2 j+(Y m q.2.1 q.2.2 j)^2/2
  have he : e=∑ j∈Finset.range k,(f j-g j) := by
    unfold e U V
    rw [(log_cut hm hu ht hsmall k hk).2]
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib]
    unfold f g
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_div]
    simp_rw [neg_div,Finset.sum_neg_distrib]
    ring
  have hXY (j : ℕ) (hj : j∈Finset.range k) :
      |X m q.2.1 q.2.2 j|+|Y m q.2.1 q.2.2 j|≤H B k*r := by
    have H' := XY_bound hm hmB hr hd hs j
    have hj' : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
    apply H'.trans
    unfold H
    gcongr
  have hy (j : ℕ) (hj : j∈Finset.range k) : |Y m q.2.1 q.2.2 j|≤1/2 := by
    have H' := (factor_pos hm hu ht hsmall hk (Finset.mem_range.mp hj)).2
    have H'' : Y m q.2.1 q.2.2 j≤m*u := by
      unfold Y q effectiveChart
      nlinarith [mul_nonneg (mul_nonneg (mul_nonneg hm.le hu) ht) (show 0≤(j:ℝ)+1 by positivity),
        mul_nonneg hm.le ht]
    have H''' := mul_le_mul_of_nonneg_right hmB hu
    exact abs_le.mpr ⟨by linarith,by linarith⟩
  have hbound (j : ℕ) (hj : j∈Finset.range k) : f j-g j≤4*(H B k*r)^3 := by
    have H' := (factor_pos hm hu ht hsmall hk (Finset.mem_range.mp hj)).1
    have hF := log_upper (show -1<X m q.2.1 q.2.2 j by linarith)
    have hG := Disc2BBinomPoissonExpansion.log_remainder (hy j hj)
    have HX := hXY j hj
    have hG' := pow_le_pow_left₀ (abs_nonneg (Y m q.2.1 q.2.2 j))
      (show |Y m q.2.1 q.2.2 j|≤H B k*r by linarith [abs_nonneg (X m q.2.1 q.2.2 j)]) 3
    have hF' := pow_le_pow_left₀ (abs_nonneg (X m q.2.1 q.2.2 j))
      (show |X m q.2.1 q.2.2 j|≤H B k*r by linarith [abs_nonneg (Y m q.2.1 q.2.2 j)]) 3
    change f j≤_ at hF
    change |g j|≤_ at hG
    linarith only [hF,hF',hG,hG',(abs_le.mp hG).1,pow_nonneg (show 0≤H B k*r by unfold H; positivity) 3]
  have habs (hsmall' : H B k*r≤1/2) (j : ℕ) (hj : j∈Finset.range k) :
      |f j-g j|≤4*(H B k*r)^3 := by
    have HX := hXY j hj
    have hF : |X m q.2.1 q.2.2 j|≤H B k*r := by linarith [abs_nonneg (Y m q.2.1 q.2.2 j)]
    have hG : |Y m q.2.1 q.2.2 j|≤H B k*r := by linarith [abs_nonneg (X m q.2.1 q.2.2 j)]
    have HF := (Disc2BBinomPoissonExpansion.log_remainder (hF.trans hsmall')).trans
      (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hF 3) (by norm_num))
    have HG := (Disc2BBinomPoissonExpansion.log_remainder (hG.trans hsmall')).trans
      (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hG 3) (by norm_num))
    change |f j|≤_ at HF
    change |g j|≤_ at HG
    exact (abs_sub _ _).trans ((add_le_add HF HG).trans_eq (by ring))
  rw [he]
  constructor
  · refine (Finset.sum_le_sum (fun j hj ↦ hbound j hj)).trans_eq ?_
    simp [env]
    ring
  · intro h
    refine (Finset.abs_sum_le_sum_abs _ _).trans ((Finset.sum_le_sum (fun j hj ↦ habs h j hj)).trans_eq ?_)
    simp [env]
    ring

theorem finite_normalized {N : ℕ} {a b : ℝ} (hN : 0<N) (ha : 0<a) (hb : 0<b)
    (hsmall : ((N:ℝ)*a/(a+b))*(N:ℝ)⁻¹*(1+a⁻¹)≤1/2) (k : ℕ) (hk : k≤N) :
    let m := (N:ℝ)*a/(a+b)
    let q := effectiveChart m a⁻¹ (N:ℝ)⁻¹
    UnivariateML.Discrete4BBinom.mass N k a b=cut m q.2.1 q.2.2 k/Z m q.2.1 q.2.2 := by
  intro m q
  have hZ : Z m q.2.1 q.2.2=∑ j∈Finset.range (N+1),Disc2BBinomPartition.weight m q.2.1 q.2.2 j := by
    unfold Z
    rw [tsum_eq_sum (s:=Finset.range (N+1)) (fun j hj ↦ by
      rw [physical_cut hN ha hb hsmall j,if_neg (by simpa using hj)])]
    apply Finset.sum_congr rfl
    intro j hj
    rw [physical_cut hN ha hb hsmall j,if_pos (by simpa using hj)]
  have H := Disc2BBinomPartition.normalized (N:=N) ha hb
  change (∀ j≤N,UnivariateML.Discrete4BBinom.mass N j a b=UnivariateML.Discrete4BBinom.mass N 0 a b*Disc2BBinomPartition.weight m q.2.1 q.2.2 j) ∧
    UnivariateML.Discrete4BBinom.mass N 0 a b=(∑ j∈Finset.range (N+1),Disc2BBinomPartition.weight m q.2.1 q.2.2 j)⁻¹ at H
  rw [H.1 k hk,H.2,hZ.symm,physical_cut hN ha hb hsmall k,if_pos hk]
  ring


/-- Normalized cell-level likelihood remainder in the effective chart.
The upper bound is support-wide; the absolute bound is valid on the
growing Taylor count collar. It applies directly to actual finite sizes. -/
theorem normalized_bounds {B : ℝ} (hB : 0<B) :
    ∃ C≥0,∃ ρ>0,∀ m u t r : ℝ,0<m → m≤B → 0≤u → u≤1 → 0≤t →
      m*t*(1+u)≤1/2 → 8*B*u≤1 → 0≤r → r≤ρ →
      let q := effectiveChart m u t
      |q.2.1|≤r → |q.2.2|≤r → ∀ k : ℕ,t*(k:ℝ)≤1 →
      let e := log (cut m q.2.1 q.2.2 k/Z m q.2.1 q.2.2)-
        ((k:ℝ)*log m-log (k.factorial:ℝ)-m)-
        (U m q.2.1 q.2.2 k-Amean m q.2.1 q.2.2)-
        (V m q.2.1 q.2.2 k-Bmean m q.2.1 q.2.2+(Amean m q.2.1 q.2.2)^2/2)
      e≤(C+env B k)*r^3 ∧ (H B k*r≤1/2 → |e|≤(C+env B k)*r^3) := by
  let J := Nat.ceil (8*B)
  have hJ : 8*B≤(J:ℝ)+1 := by have H := Nat.le_ceil (8*B); linarith
  obtain ⟨C,hC,ρ,hρ,HZ⟩ := log_partition_expansion hB J
  refine ⟨C,hC,ρ,hρ,?_⟩
  intro m u t r hm hmB hu hu1 ht hsmall huB hr hrρ q hd hs k hk e
  obtain ⟨hA,hb⟩ := physical_majorant hm hmB hu hu1 ht hsmall huB J hJ
  obtain ⟨hZ,hL⟩ := HZ m q.2.1 q.2.2 r hm hmB hr hrρ hd hs hA hb
  have hcut := (log_cut hm hu ht hsmall k hk).1
  obtain ⟨Hup,Habs⟩ := weight_bounds hm hmB hu ht hsmall huB hr k hk hd hs
  let A := log (cut m q.2.1 q.2.2 k)-((k:ℝ)*log m-log (k.factorial:ℝ))-
      U m q.2.1 q.2.2 k-V m q.2.1 q.2.2 k
  let D := log (Z m q.2.1 q.2.2)-m-Amean m q.2.1 q.2.2-Bmean m q.2.1 q.2.2+(Amean m q.2.1 q.2.2)^2/2
  have he : e=A-D := by
    unfold e A D
    rw [log_div hcut.ne' hZ.ne']
    ring
  rw [he]
  constructor
  · change A≤env B k*r^3 at Hup
    change |D|≤C*r^3 at hL
    linarith only [Hup,(abs_le.mp hL).1]
  · intro h
    have Hp : |A|≤env B k*r^3 := Habs h
    have HD : |D|≤C*r^3 := hL
    exact (abs_sub _ _).trans ((add_le_add Hp HD).trans_eq (by ring))

#print axioms normalized_bounds
#print axioms weight_bounds
#print axioms finite_normalized
end Asymptotics.Disc2BBinomCellLAN
end
