module

public import Asymptotics.Families.CMBGrowingFace
public import Asymptotics.Families.CMPGeometricExpansion
import all Asymptotics.Families.CMBGrowingFace
import all UnivariateML.Family.CMP
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.CMBGrowingFace
noncomputable section
local notation "V" => EuclideanSpace ℝ (Fin 2)

def jSum (k : ℕ) := ∑ j∈Finset.range k,(j:ℝ)
def jSq (k : ℕ) := ∑ j∈Finset.range k,(j:ℝ)^2

theorem jSum_eq (k : ℕ) : jSum k=(k:ℝ)*((k:ℝ)-1)/2 := by
  induction k with
  | zero => simp [jSum]
  | succ k ih =>
    unfold jSum at *
    rw [Finset.sum_range_succ,ih,Nat.cast_succ]
    ring

theorem jSq_nonneg (k : ℕ) : 0≤jSq k := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _

theorem jSq_le (k : ℕ) : jSq k≤(k:ℝ)^3 := by
  unfold jSq
  calc
    _ ≤ ∑ j∈Finset.range k,(k:ℝ)^2 := Finset.sum_le_sum fun j hj ↦
      pow_le_pow_left₀ (Nat.cast_nonneg _) (by exact_mod_cast (Finset.mem_range.mp hj).le) 2
    _ = _ := by simp; ring

theorem log_upper_second {u : ℝ} (hu : 0≤u) (hu' : u<1) :
    log (1-u) ≤ -u-u^2/2 := by
  let f := fun x : ℝ ↦ -x-x^2/2-log (1-x)
  have hd (x : ℝ) (hx : x∈Ioo (0:ℝ) 1) : HasDerivAt f (x^2/(1-x)) x := by
    have h : HasDerivAt (fun y : ℝ ↦ log (1-y)) (-(1-x)⁻¹) x := by
      convert (Real.hasDerivAt_log (show 1-x≠0 by linarith [hx.2])).comp x
        ((hasDerivAt_const x (1:ℝ)).sub (hasDerivAt_id x)) using 1 <;> first | rfl | simp
    have h' := ((hasDerivAt_id x).neg.sub (((hasDerivAt_id x).pow 2).div_const 2)).sub h
    convert h' using 1
    · funext y; simp [f,div_eq_mul_inv]
    · simp only [id_eq,Nat.reduceSub,pow_one,Nat.cast_ofNat]
      field_simp [show 1-x≠0 by linarith [hx.2]]
      <;> ring
  have hc : ContinuousOn f (Ico (0:ℝ) 1) := by
    apply ContinuousOn.sub (by fun_prop)
    exact (continuousOn_const.sub continuousOn_id).log fun x hx ↦ by change 1-x≠0; linarith [hx.2]
  have hm : MonotoneOn f (Ico 0 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ico _ _) hc
    intro x hx
    have hxi : x∈Ioo (0:ℝ) 1 := by simpa [interior_Ico] using hx
    exact (hd x hxi).differentiableAt.differentiableWithinAt
    intro x hx
    have hxi : x∈Ioo (0:ℝ) 1 := by simpa [interior_Ico] using hx
    rw [(hd x hxi).deriv]
    exact div_nonneg (sq_nonneg _) (by linarith [hxi.2])
  have h := hm (show (0:ℝ)∈Ico 0 1 by norm_num) ⟨hu,hu'⟩ hu
  simp [f] at h
  linarith

def approxFall (ν t : ℝ) (k : ℕ) := -ν*t*jSum k-ν*t^2*jSq k/2

theorem approxFall_nonpos {ν t : ℝ} (hν : 0≤ν) (ht : 0≤t) (k : ℕ) :
    approxFall ν t k≤0 := by
  have hs : 0≤jSum k := Finset.sum_nonneg fun _ _ ↦ Nat.cast_nonneg _
  unfold approxFall
  nlinarith [mul_nonneg (mul_nonneg hν ht) hs,mul_nonneg (mul_nonneg hν (sq_nonneg t)) (jSq_nonneg k)]

theorem fallLog_upper {ν t : ℝ} (hν : 0≤ν) (ht : 0≤t) {k : ℕ}
    (hk : admissibleCount t k) : fallLog ν t k≤approxFall ν t k := by
  have he : ∑ j∈Finset.range k,(-t*(j:ℝ)-(t*(j:ℝ))^2/2) =
      -t*jSum k-t^2*jSq k/2 := by
    unfold jSum jSq
    simp only [Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.sum_div]
    congr 2
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro j hj
    ring
  unfold fallLog approxFall
  calc
    _ ≤ ν*∑ j∈Finset.range k,(-t*(j:ℝ)-(t*(j:ℝ))^2/2) := by
      apply mul_le_mul_of_nonneg_left _ hν
      apply Finset.sum_le_sum
      intro j hj
      convert log_upper_second (mul_nonneg ht (Nat.cast_nonneg j)) (by linarith [hk j hj]) using 1 <;> ring
    _ = _ := by rw [he]; ring

theorem fallLog_remainder {ν t : ℝ} (hν : 0≤ν) (ht : 0≤t) (k : ℕ)
    (hk : t*(k:ℝ)≤1/2) :
    |fallLog ν t k-approxFall ν t k|≤2*ν*(k:ℝ)^4*t^3 := by
  have he : fallLog ν t k-approxFall ν t k =
      ν*∑ j∈Finset.range k,(log (1-t*(j:ℝ))+t*(j:ℝ)+(t*(j:ℝ))^2/2) := by
    unfold fallLog approxFall jSum jSq
    simp only [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.sum_div]
    have h : (∑ j∈Finset.range k,(t*(j:ℝ))^2) = ∑ j∈Finset.range k,t^2*(j:ℝ)^2 := by
      apply Finset.sum_congr rfl
      intro j hj
      ring
    -- normalize the finite sums before the scalar algebra
    simp only [← Finset.mul_sum] at *
    rw [show (∑ j∈Finset.range k,(t*(j:ℝ))^2)=t^2*∑ j∈Finset.range k,(j:ℝ)^2 by
      exact h]
    ring
  rw [he,abs_mul,abs_of_nonneg hν]
  calc
    _ ≤ ν*∑ j∈Finset.range k,|log (1-t*(j:ℝ))+t*(j:ℝ)+(t*(j:ℝ))^2/2| :=
      mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) hν
    _ ≤ ν*∑ j∈Finset.range k,2*(t*(k:ℝ))^3 := by
      apply mul_le_mul_of_nonneg_left _ hν
      apply Finset.sum_le_sum
      intro j hj
      have hjk : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
      have hj0 := mul_nonneg ht (Nat.cast_nonneg (α:=ℝ) j)
      have hj1 := mul_le_mul_of_nonneg_left hjk ht
      have h := CMPGeometric.log_remainder (x:=-(t*(j:ℝ))) (by rw [abs_neg,abs_of_nonneg hj0]; linarith)
      rw [abs_neg,abs_of_nonneg hj0] at h
      have h' : |log (1-t*(j:ℝ))+t*(j:ℝ)+(t*(j:ℝ))^2/2|≤2*(t*(j:ℝ))^3 := by
        simpa [sub_eq_add_neg,neg_sq] using h
      exact h'.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hj0 hj1 3) (by norm_num))
    _ = _ := by simp; ring

theorem admissible_small {t : ℝ} (ht : 0≤t) (k : ℕ) (hk : t*(k:ℝ)≤1/2) :
    admissibleCount t k := by
  intro j hj
  have h : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
  linarith [mul_le_mul_of_nonneg_left h ht]

def approxWeight (ν : ℝ) (p : V) (k : ℕ) :=
  UnivariateML.CMP.weight (p 0) ν k * exp (approxFall ν (p 1) k)

theorem cutWeight_le_approx {ν : ℝ} (hν : 0≤ν) {p : V} (ht : 0≤p 1) (k : ℕ) :
    cutWeight ν p k≤approxWeight ν p k := by
  classical
  unfold cutWeight approxWeight
  split
  · exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (fallLog_upper hν ht ‹_›)) (exp_pos _).le
  · exact mul_nonneg (exp_pos _).le (exp_pos _).le

theorem approxWeight_le {ν : ℝ} (hν : 0≤ν) {p : V} (ht : 0≤p 1) (k : ℕ) :
    approxWeight ν p k≤UnivariateML.CMP.weight (p 0) ν k :=
  mul_le_of_le_one_right (exp_pos _).le (exp_le_one_iff.mpr (approxFall_nonpos hν ht k))

theorem weight_error {ν : ℝ} (hν : 0≤ν) {p : V} (ht : 0≤p 1) (k : ℕ) :
    |cutWeight ν p k-approxWeight ν p k|≤
      UnivariateML.CMP.weight (p 0) ν k*(2*ν+8)*((k:ℝ)+1)^4*(p 1)^3 := by
  have hle := cutWeight_le_approx hν ht k
  have hW : 0≤UnivariateML.CMP.weight (p 0) ν k := (exp_pos _).le
  rw [abs_of_nonpos (sub_nonpos.mpr hle),neg_sub]
  by_cases hk : p 1*(k:ℝ)≤1/2
  · have ha := admissible_small ht k hk
    have hF := fallLog_upper hν ht ha
    have hR := fallLog_remainder hν ht k hk
    rw [abs_of_nonpos (sub_nonpos.mpr hF),neg_sub] at hR
    have hE : exp (approxFall ν (p 1) k)-exp (fallLog ν (p 1) k)
        ≤approxFall ν (p 1) k-fallLog ν (p 1) k := by
      let a := approxFall ν (p 1) k
      let b := fallLog ν (p 1) k
      have he := add_one_le_exp (b-a)
      have hm := mul_le_mul_of_nonneg_left (show 1-exp (b-a)≤a-b by linarith) (exp_pos a).le
      have heq : exp a*exp (b-a)=exp b := by rw [← exp_add]; congr 1; ring
      rw [mul_sub,mul_one,heq] at hm
      exact hm.trans (mul_le_of_le_one_left (sub_nonneg.mpr hF)
        (exp_le_one_iff.mpr (approxFall_nonpos hν ht k)))
    unfold approxWeight cutWeight
    rw [if_pos ha,← mul_sub]
    calc
      _ ≤ UnivariateML.CMP.weight (p 0) ν k*(2*ν*(k:ℝ)^4*(p 1)^3) :=
        mul_le_mul_of_nonneg_left (hE.trans hR) hW
      _ ≤ _ := by
        simp only [mul_assoc]
        apply mul_le_mul_of_nonneg_left _ hW
        have hpow := pow_le_pow_left₀ (Nat.cast_nonneg (α:=ℝ) k) (show (k:ℝ)≤(k:ℝ)+1 by linarith) 4
        calc
          2 * (ν * ((k:ℝ)^4 * (p 1)^3)) = (2*ν)*((k:ℝ)^4*(p 1)^3) := by ring
          _ ≤ (2*ν+8)*(((k:ℝ)+1)^4*(p 1)^3) :=
            mul_le_mul (by linarith) (mul_le_mul_of_nonneg_right hpow (by positivity)) (by positivity) (by positivity)
  · have hkt : 1/2 < p 1*(k:ℝ) := lt_of_not_ge hk
    have hh : 1≤8*(p 1*(k:ℝ))^3 := by
      have h := pow_le_pow_left₀ (show 0≤(1:ℝ)/2 by norm_num) hkt.le 3
      nlinarith
    have hb : 1≤(2*ν+8)*((k:ℝ)+1)^4*(p 1)^3 := by
      have hpow : (k:ℝ)^3≤((k:ℝ)+1)^4 := by
        calc
          _ ≤ ((k:ℝ)+1)^3 := pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) 3
          _ ≤ _ := by rw [pow_succ]; exact le_mul_of_one_le_right (by positivity)  (by linarith [Nat.cast_nonneg (α:=ℝ) k])
      calc
        _ ≤ 8*(p 1*(k:ℝ))^3 := hh
        _ = 8*(k:ℝ)^3*(p 1)^3 := by ring
        _ ≤ _ := by gcongr <;> linarith
    calc
      _ ≤ approxWeight ν p k := sub_le_self _ (cutWeight_nonneg ν p k)
      _ ≤ UnivariateML.CMP.weight (p 0) ν k := approxWeight_le hν ht k
      _ ≤ _ := by
        rw [mul_assoc,mul_assoc]
        exact le_mul_of_one_le_right hW (by simpa [mul_assoc] using hb)

theorem stat_eq (ν : ℝ) (k : ℕ) (v : V) :
    ⟪statistic ν k,v⟫_ℝ=v 0*(k:ℝ)-ν*v 1*jSum k := by
  simp [statistic,PiLp.inner_apply,Fin.sum_univ_two,jSum_eq]
  ring

theorem jSum_nonneg (k : ℕ) : 0≤jSum k := Finset.sum_nonneg fun _ _ ↦ Nat.cast_nonneg _

theorem jSum_le (k : ℕ) : jSum k≤(k:ℝ)^2 := by
  unfold jSum
  calc
    _ ≤ ∑ j∈Finset.range k,(k:ℝ) := Finset.sum_le_sum fun j hj ↦ by exact_mod_cast (Finset.mem_range.mp hj).le
    _ = _ := by simp; ring

def secondTerm (ν : ℝ) (k : ℕ) (v : V) := ν*(v 1)^2*jSq k/2

theorem stat_abs_bound {ν : ℝ} (hν : 0≤ν) (k : ℕ) (v : V) :
    |⟪statistic ν k,v⟫_ℝ|≤(1+ν)*((k:ℝ)+1)^3*‖v‖ := by
  rw [stat_eq]
  have h0 : |v 0|≤‖v‖ := PiLp.norm_apply_le v 0
  have h1 : |v 1|≤‖v‖ := PiLp.norm_apply_le v 1
  have hk : (k:ℝ)≤((k:ℝ)+1)^3 := by
    nlinarith [sq_nonneg (k:ℝ),mul_nonneg (sq_nonneg (k:ℝ)) (Nat.cast_nonneg (α:=ℝ) k)]
  have hs : jSum k≤((k:ℝ)+1)^3 := (jSum_le k).trans (by
    nlinarith [sq_nonneg (k:ℝ),mul_nonneg (sq_nonneg (k:ℝ)) (Nat.cast_nonneg (α:=ℝ) k)])
  calc
    _≤|v 0*(k:ℝ)|+|ν*v 1*jSum k| := abs_sub _ _
    _ = |v 0| *(k:ℝ)+ν * |v 1| *jSum k := by
      simp only [abs_mul,abs_of_nonneg hν,abs_of_nonneg (Nat.cast_nonneg (α:=ℝ) k),abs_of_nonneg (jSum_nonneg k)]
    _ ≤ ‖v‖*((k:ℝ)+1)^3+ν*‖v‖*((k:ℝ)+1)^3 :=
      add_le_add (mul_le_mul h0 hk (Nat.cast_nonneg _) (norm_nonneg _))
        (mul_le_mul (mul_le_mul_of_nonneg_left h1 hν) hs (jSum_nonneg _) (by positivity))
    _ = _ := by ring

theorem second_bound {ν : ℝ} (hν : 0≤ν) (k : ℕ) (v : V) :
    0≤secondTerm ν k v ∧ secondTerm ν k v≤(1+ν)*((k:ℝ)+1)^3*‖v‖^2 := by
  have h1 : |v 1|≤‖v‖ := PiLp.norm_apply_le v 1
  have hs : (v 1)^2≤‖v‖^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h1 2
  have hk : jSq k≤((k:ℝ)+1)^3 := (jSq_le k).trans
    (pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) 3)
  refine ⟨by unfold secondTerm; positivity [jSq_nonneg k],?_⟩
  unfold secondTerm
  calc
    _ ≤ ν*‖v‖^2*((k:ℝ)+1)^3/2 := by
      gcongr
      exact jSq_nonneg k
    _ ≤ _ := by
      have h := mul_nonneg (show 0≤((k:ℝ)+1)^3*‖v‖^2 by positivity) (show 0≤1+ν/2 by positivity)
      nlinarith

theorem stat_upper {ν : ℝ} (hν : 0≤ν) (k : ℕ) {v : V} (hv : 0≤v 1) (hr : ‖v‖≤1) :
    ⟪statistic ν k,v⟫_ℝ≤k := by
  rw [stat_eq]
  have h0 : v 0≤1 := (le_abs_self _).trans ((PiLp.norm_apply_le v 0).trans hr)
  exact (sub_le_self _ (mul_nonneg (mul_nonneg hν hv) (jSum_nonneg _))).trans
    (by simpa using mul_le_mul_of_nonneg_right h0 (Nat.cast_nonneg (α:=ℝ) k))

theorem approxWeight_ratio (ν η : ℝ) (k : ℕ) (v : V) :
    approxWeight ν (truth η+v) k/UnivariateML.CMP.weight η ν k =
      exp (⟪statistic ν k,v⟫_ℝ-secondTerm ν k v) := by
  unfold approxWeight UnivariateML.CMP.weight approxFall secondTerm
  rw [← exp_add,← exp_sub,stat_eq]
  congr 1
  simp only [PiLp.add_apply]
  change (η+v 0)*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k+
    (-ν*(0+v 1)*jSum k-ν*(0+v 1)^2*jSq k/2)-(η*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k)=_
  ring

theorem exp_quad_bound {ν : ℝ} (hν : 0≤ν) (k : ℕ) {v : V} (hv : 0≤v 1) (hr : ‖v‖≤1) :
    |exp (⟪statistic ν k,v⟫_ℝ-secondTerm ν k v)-
      (1+⟪statistic ν k,v⟫_ℝ+⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v)|≤
      10*((1+ν)*((k:ℝ)+1)^3)^3*exp (k:ℝ)*‖v‖^3 := by
  let u := ⟪statistic ν k,v⟫_ℝ
  let b := secondTerm ν k v
  let r := ‖v‖
  let C := (1+ν)*((k:ℝ)+1)^3
  have hC : 1≤C := by
    unfold C
    exact one_le_mul_of_one_le_of_one_le (by linarith) (one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k]))
  have hC0 : 0≤C := by linarith
  have hr0 : 0≤r := norm_nonneg _
  have hr2 : r^2≤r := by nlinarith [mul_nonneg hr0 (sub_nonneg.mpr hr)]
  have hu : |u|≤C*r := stat_abs_bound hν k v
  have ⟨hb,hbr⟩ : 0≤b ∧ b≤C*r^2 := second_bound hν k v
  have hb' : b≤C*r := hbr.trans (mul_le_mul_of_nonneg_left hr2 hC0)
  have hsub : |u-b|≤2*C*r := (abs_sub _ _).trans (by rw [abs_of_nonneg hb]; linarith)
  have hexp : exp (max (u-b) 0)≤exp (k:ℝ) := by
    apply exp_le_exp.mpr
    exact max_le ((sub_le_self _ hb).trans (stat_upper hν k hv hr)) (Nat.cast_nonneg _)
  have hE : |exp (u-b)-1-(u-b)-(u-b)^2/2|≤8*C^3*exp (k:ℝ)*r^3 := by
    calc
      _≤|u-b|^3*exp (max (u-b) 0) := CMPGeometric.exp_remainder _
      _≤(2*C*r)^3*exp (k:ℝ) := mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) hsub 3) hexp (exp_pos _).le (by positivity)
      _=_ := by ring
  have hc : |(u-b)^2/2-u^2/2|≤(3/2)*C^2*r^3 := by
    have hs : |b-2*u|≤3*C*r := by
      refine (abs_sub _ _).trans ?_
      rw [abs_of_nonneg hb,abs_mul,abs_of_pos (by norm_num : 0<(2:ℝ))]
      linarith
    rw [show (u-b)^2/2-u^2/2=b*(b-2*u)/2 by ring,abs_div,abs_mul,
      abs_of_nonneg hb,abs_of_pos (by norm_num : 0<(2:ℝ))]
    calc
      _ ≤ (C*r^2)*(3*C*r)/2 := by gcongr
      _ = _ := by ring
  have he : 1≤exp (k:ℝ) := Real.one_le_exp_iff.mpr (Nat.cast_nonneg _)
  have hc' : (3/2)*C^2*r^3≤2*C^3*exp (k:ℝ)*r^3 := by
    have hcc : C^2≤C^3 := by rw [pow_succ]; exact le_mul_of_one_le_right (sq_nonneg _) hC
    calc
      _ ≤ 2*C^3*r^3 := by gcongr <;> norm_num
      _ ≤ _ := by
        have := mul_le_mul_of_nonneg_left he (show 0≤2*C^3*r^3 by positivity)
        nlinarith
  change |exp (u-b)-(1+u+u^2/2-b)|≤_
  calc
    _=|(exp (u-b)-1-(u-b)-(u-b)^2/2)+((u-b)^2/2-u^2/2)| := by congr 1; ring
    _ ≤ 8*C^3*exp (k:ℝ)*r^3+2*C^3*exp (k:ℝ)*r^3 := (abs_add_le _ _).trans (add_le_add hE (hc.trans hc'))
    _ = 10*C^3*exp (k:ℝ)*r^3 := by ring

theorem weight_ratio_bound {ν : ℝ} (hν : 0≤ν) (η : ℝ) (k : ℕ) {v : V}
    (hv : 0≤v 1) (hr : ‖v‖≤1) :
    |cutWeight ν (truth η+v) k/UnivariateML.CMP.weight η ν k-
      (1+⟪statistic ν k,v⟫_ℝ+⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v)|≤
      ((2*ν+8)+10*(1+ν)^3)*((k:ℝ)+1)^9*exp (k:ℝ)*‖v‖^3 := by
  let W := UnivariateML.CMP.weight η ν k
  let q := truth η+v
  have hW : 0<W := exp_pos _
  have ht : q 1=v 1 := by simp [q,truth,PiLp.add_apply]
  have he : UnivariateML.CMP.weight (q 0) ν k/W=exp (v 0*(k:ℝ)) := by
    unfold W UnivariateML.CMP.weight
    rw [← exp_sub]
    congr 1
    change (η+v 0)*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k-(η*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k)=_
    ring
  have h0 : v 0≤1 := (le_abs_self _).trans ((PiLp.norm_apply_le v 0).trans hr)
  have hh : |cutWeight ν q k/W-approxWeight ν q k/W|≤
      (2*ν+8)*((k:ℝ)+1)^9*exp (k:ℝ)*‖v‖^3 := by
    rw [← sub_div,abs_div,abs_of_pos hW]
    have he' := div_le_div_of_nonneg_right (weight_error hν (ht ▸ hv) k) hW.le
    refine he'.trans ?_
    rw [ht,show UnivariateML.CMP.weight (q 0) ν k*(2*ν+8)*((k:ℝ)+1)^4*(v 1)^3/W =
      (UnivariateML.CMP.weight (q 0) ν k/W)*((2*ν+8)*((k:ℝ)+1)^4*(v 1)^3) by ring,he]
    have hpow : ((k:ℝ)+1)^4≤((k:ℝ)+1)^9 :=
      pow_le_pow_right₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k]) (by norm_num)
    have hv' : v 1≤‖v‖ := (le_abs_self _).trans (PiLp.norm_apply_le v 1)
    calc
      _ ≤ exp (k:ℝ)*((2*ν+8)*((k:ℝ)+1)^9*‖v‖^3) := by
        apply mul_le_mul
        · exact exp_le_exp.mpr (by simpa using mul_le_mul_of_nonneg_right h0 (Nat.cast_nonneg (α:=ℝ) k))
        · exact mul_le_mul (mul_le_mul_of_nonneg_left hpow (by positivity))
            (pow_le_pow_left₀ hv hv' 3) (by positivity) (by positivity)
        · positivity
        · positivity
      _ = _ := by ring
  have hA := exp_quad_bound hν k hv hr
  rw [← approxWeight_ratio ν η k v] at hA
  let b := 1+⟪statistic ν k,v⟫_ℝ+⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v
  change |cutWeight ν q k/W-b|≤_
  calc
    _ = |(cutWeight ν q k/W-approxWeight ν q k/W)+(approxWeight ν q k/W-b)| := by congr 1; ring
    _ ≤ _ := (abs_add_le _ _).trans (add_le_add hh hA) |>.trans (by
      rw [mul_pow,← pow_mul]
      norm_num only [Nat.reduceMul]
      generalize ((k:ℝ)+1)^9 = K
      ring_nf; exact le_rfl)

theorem Z_truth (ν η : ℝ) : Z ν (truth η)=∑' k,UnivariateML.CMP.weight η ν k := by
  unfold Z
  congr 1
  funext k
  unfold cutWeight
  have h : admissibleCount 0 k := by simp [admissibleCount]
  simp [truth,h,fallLog]

theorem tilted_power_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) (m : ℕ) :
    Integrable (fun k : ℕ ↦ ((k:ℝ)+1)^m*exp (k:ℝ)) (fitLaw ν hν (truth η)) := by
  rw [truth_law_density,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),integrable_count_iff]
  let z := ∑' j,UnivariateML.CMP.weight η ν j
  have hz : 0<z := UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν)
  have hs := (UnivariateML.CMP.summable_weight (η:=η+m+1) (Or.inl hν)).div_const z
  refine hs.of_nonneg_of_le (fun _ ↦ norm_nonneg _) ?_
  intro k
  have hk : 0<(k:ℝ)+1 := by positivity
  have he : ((k:ℝ)+1)^m≤exp ((m:ℝ)*k) := by
    rw [← Real.exp_log hk,← Real.exp_nat_mul]
    apply exp_le_exp.mpr
    have hh := log_le_sub_one_of_pos hk
    nlinarith [mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg (α:=ℝ) m)]
  rw [ENNReal.toReal_ofReal (mass_nonneg ν hν _ _),smul_eq_mul,Real.norm_of_nonneg
    (mul_nonneg (mass_nonneg ν hν _ _) (by positivity)),truth_mass]
  change UnivariateML.CMP.weight η ν k/z*(((k:ℝ)+1)^m*exp (k:ℝ))≤_
  calc
    _≤UnivariateML.CMP.weight η ν k/z*(exp ((m:ℝ)*k)*exp (k:ℝ)) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right he (exp_pos _).le) (by unfold UnivariateML.CMP.weight; positivity)
    _=_ := by
      unfold UnivariateML.CMP.weight
      rw [← exp_add,div_mul_eq_mul_div,← exp_add]
      congr 2
      ring

theorem jSq_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    Integrable jSq (fitLaw ν hν (truth η)) := by
  refine (truth_power_integrable ν hν η 3).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ ?_)
  rw [Real.norm_of_nonneg (jSq_nonneg k)]
  exact (jSq_le k).trans (pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) 3)

theorem second_integral (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :
    (∫ k,secondTerm ν k v ∂fitLaw ν hν (truth η)) =
      ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2 := by
  simp only [secondTerm,integral_div,integral_const_mul]

theorem stat_mean_inner (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :
    (∫ k,⟪statistic ν k,v⟫_ℝ ∂fitLaw ν hν (truth η))=⟪mean ν hν η,v⟫_ℝ := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((statistic_memLp ν hν η i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,mean_coord]

theorem ratio_integrable (ν : ℝ) (hν : 0<ν) (η : ℝ) {v : V} (hv : 0≤v 1) (hr : ‖v‖≤1) :
    Integrable (fun k ↦ cutWeight ν (truth η+v) k/UnivariateML.CMP.weight η ν k)
      (fitLaw ν hν (truth η)) := by
  refine (show Integrable (fun k : ℕ ↦ exp (k:ℝ)) (fitLaw ν hν (truth η)) by
    simpa using tilted_power_integrable ν hν η 0).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ ?_)
  have hW : 0<UnivariateML.CMP.weight η ν k := exp_pos _
  have h0 : v 0≤1 := (le_abs_self _).trans ((PiLp.norm_apply_le v 0).trans hr)
  have ht : (truth η+v) 1=v 1 := by simp [truth,PiLp.add_apply]
  rw [Real.norm_of_nonneg (div_nonneg (cutWeight_nonneg _ _ _) hW.le)]
  calc
    _ ≤ UnivariateML.CMP.weight ((truth η+v) 0) ν k/UnivariateML.CMP.weight η ν k :=
      div_le_div_of_nonneg_right (cutWeight_le hν.le (ht ▸ hv) k) hW.le
    _ = exp (v 0*(k:ℝ)) := by
      unfold UnivariateML.CMP.weight
      rw [← exp_sub]
      congr 1
      change (η+v 0)*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k-(η*(k:ℝ)-ν*UnivariateML.CMP.logFactorial k)=_
      ring
    _ ≤ _ := exp_le_exp.mpr (by simpa using mul_le_mul_of_nonneg_right h0 (Nat.cast_nonneg (α:=ℝ) k))

theorem ratio_integral (ν : ℝ) (hν : 0<ν) (η : ℝ) {v : V} (hv : 0≤v 1) (hr : ‖v‖≤1) :
    (∫ k,cutWeight ν (truth η+v) k/UnivariateML.CMP.weight η ν k ∂fitLaw ν hν (truth η))=
      Z ν (truth η+v)/Z ν (truth η) := by
  have h := DiscreteCommon.hasSum_integral_mass (mass ν hν · (truth η)) (fun _ ↦ rfl)
    (ratio_integrable ν hν η hv hr)
  have ht : (truth η+v) 1=v 1 := by simp [truth,PiLp.add_apply]
  have hh := (cutWeight_summable hν (ht ▸ hv)).hasSum.div_const (Z ν (truth η))
  apply h.unique
  convert hh using 1
  · funext k
    rw [truth_mass,CMPAtoms.cellMass,← Z_truth]
    field_simp [show UnivariateML.CMP.weight η ν k≠0 from exp_ne_zero _]
  · rfl

def quadMean (ν : ℝ) (hν : 0<ν) (η : ℝ) (v : V) :=
  (∫ k,⟪statistic ν k,v⟫_ℝ^2 ∂fitLaw ν hν (truth η))/2-
    (∫ k,secondTerm ν k v ∂fitLaw ν hν (truth η))

theorem ratio_remainder (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    ∃ C : ℝ, 0≤C ∧ ∀ v : V, 0≤v 1 → ‖v‖≤1 →
    |Z ν (truth η+v)/Z ν (truth η)-1-⟪mean ν hν η,v⟫_ℝ-quadMean ν hν η v|≤C*‖v‖^3 := by
  let B := fun k : ℕ ↦ ((2*ν+8)+10*(1+ν)^3)*((k:ℝ)+1)^9*exp (k:ℝ)
  have hB : Integrable B (fitLaw ν hν (truth η)) := by
    convert (tilted_power_integrable ν hν η 9).const_mul ((2*ν+8)+10*(1+ν)^3) using 1
    funext k
    simp [B,mul_assoc]
  refine ⟨∫ k,B k ∂fitLaw ν hν (truth η),integral_nonneg (fun k ↦ by unfold B; positivity),?_⟩
  intro v hv hr
  let u := fun k ↦ ⟪statistic ν k,v⟫_ℝ
  let f := fun k ↦ cutWeight ν (truth η+v) k/UnivariateML.CMP.weight η ν k
  let b := fun k ↦ secondTerm ν k v
  have hf := ratio_integrable ν hν η hv hr
  have hu := (stat_projection_memLp ν hν η v).integrable (by norm_num)
  have hu2 := (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mp (stat_projection_memLp ν hν η v)
  have hb : Integrable b (fitLaw ν hν (truth η)) := by
    unfold b secondTerm
    exact ((jSq_integrable ν hν η).const_mul _).div_const _
  have hbound := integral_mono_of_nonneg (μ:=fitLaw ν hν (truth η))
    (f:=fun k ↦ |f k-(1+u k+(u k)^2/2-b k)|)
    (ae_of_all _ fun k ↦ abs_nonneg _) (hB.mul_const (‖v‖^3))
      (ae_of_all _ fun k ↦ weight_ratio_bound hν.le η k hv hr)
  have hnorm := norm_integral_le_integral_norm (μ:=fitLaw ν hν (truth η))
    (f:=fun k ↦ f k-(1+u k+(u k)^2/2-b k))
  simp only [Real.norm_eq_abs] at hnorm
  have hlast := hnorm.trans hbound
  rw [integral_sub (f:=f) (g:=fun k ↦ 1+u k+(u k)^2/2-b k) hf (((integrable_const 1).add hu).add (hu2.div_const 2) |>.sub hb),
    integral_sub (f:=fun k ↦ 1+u k+(u k)^2/2) (g:=b) (((integrable_const 1).add hu).add (hu2.div_const 2)) hb,
    integral_add (f:=fun k ↦ 1+u k) (g:=fun k ↦ (u k)^2/2) ((integrable_const 1).add hu) (hu2.div_const 2),
    integral_add (f:=fun _ ↦ 1) (g:=u) (integrable_const 1) hu,integral_div,integral_const,integral_mul_const] at hlast
  have he : (∫ k,f k ∂fitLaw ν hν (truth η))=Z ν (truth η+v)/Z ν (truth η) :=
    ratio_integral ν hν η hv hr
  rw [he,show (∫ k,u k ∂fitLaw ν hν (truth η))=⟪mean ν hν η,v⟫_ℝ from stat_mean_inner ν hν η v] at hlast
  convert hlast using 1
  · congr 1
    simp only [quadMean,probReal_univ,smul_eq_mul,one_mul]
    dsimp [u,b]
    ring

theorem quadMean_bound (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    ∃ B : ℝ, 0≤B ∧ ∀ v : V, |quadMean ν hν η v|≤B*‖v‖^2 := by
  let F := fun k : ℕ ↦ ((k:ℝ)+1)^6
  let C := (1+ν)^2/2+(1+ν)
  have hF := truth_power_integrable ν hν η 6
  have hC : 0≤C := by unfold C; positivity
  refine ⟨C*(∫ k,F k ∂fitLaw ν hν (truth η)),mul_nonneg hC (integral_nonneg fun k ↦ by unfold F; positivity),?_⟩
  intro v
  have h2 := (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mp (stat_projection_memLp ν hν η v)
  have hb : Integrable (fun k ↦ secondTerm ν k v) (fitLaw ν hν (truth η)) :=
    ((jSq_integrable ν hν η).const_mul _).div_const _
  have he : quadMean ν hν η v = ∫ k,⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v ∂fitLaw ν hν (truth η) := by
    rw [integral_sub (h2.div_const 2) hb,integral_div]; rfl
  rw [he]
  have hnorm := norm_integral_le_integral_norm (μ:=fitLaw ν hν (truth η))
    (f:=fun k ↦ ⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v)
  simp only [Real.norm_eq_abs] at hnorm
  refine hnorm.trans ?_
  have h := integral_mono_of_nonneg (μ:=fitLaw ν hν (truth η))
    (f:=fun k ↦ |⟪statistic ν k,v⟫_ℝ^2/2-secondTerm ν k v|)
    (ae_of_all _ fun _ ↦ abs_nonneg _) ((hF.const_mul C).mul_const (‖v‖^2))
    (ae_of_all _ fun k ↦ ?_)
  · rw [integral_mul_const,integral_const_mul] at h
    exact h
  · have hs := stat_abs_bound hν.le k v
    have ⟨hb0,hb1⟩ := second_bound hν.le k v
    have hs2 : ⟪statistic ν k,v⟫_ℝ^2 ≤ (1+ν)^2*((k:ℝ)+1)^6*‖v‖^2 := by
      calc
        _=|⟪statistic ν k,v⟫_ℝ|^2 := (sq_abs _).symm
        _≤_ := (pow_le_pow_left₀ (abs_nonneg _) hs 2).trans (by ring_nf; exact le_rfl)
    have hpow : ((k:ℝ)+1)^3≤((k:ℝ)+1)^6 :=
      pow_le_pow_right₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k]) (by norm_num)
    have hb2 := hb1.trans (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hpow (by positivity : 0≤1+ν)) (sq_nonneg ‖v‖))
    exact (abs_sub _ _).trans (by rw [abs_of_nonneg (by positivity : 0≤⟪statistic ν k,v⟫_ℝ^2/2),abs_of_nonneg hb0]; dsimp [C]; nlinarith only [hs2,hb2])

theorem log_scalar_remainder {A B C : ℝ} (hA : 0≤A) (hB : 0≤B) (hC : 0≤C) :
    ∃ r D : ℝ, 0<r ∧ r≤1 ∧ 0≤D ∧ ∀ t m b e : ℝ, 0≤t → t≤r →
      |m|≤A*t → |b|≤B*t^2 → |e-m-b|≤C*t^3 →
      |log (1+e)-m-b+m^2/2|≤D*t^3 := by
  let K := A+B+C+1
  have hK : 0<K := by dsimp [K]; linarith
  let r := min 1 (1/(2*K))
  refine ⟨r,C+2*K^3+(B+C)*(K+A)/2,lt_min (by norm_num) (by positivity),min_le_left _ _,by positivity,?_⟩
  intro t m b e ht htr hm hb he
  have ht1 := htr.trans (min_le_left _ _)
  have ht3 : t^3≤t^2 := by nlinarith [mul_nonneg (sq_nonneg t) (sub_nonneg.mpr ht1)]
  have ht2 : t^2≤t := by nlinarith [mul_nonneg ht (sub_nonneg.mpr ht1)]
  have hem : |e-m|≤(B+C)*t^2 := by
    calc
      _ = |(e-m-b)+b| := by congr 1; ring
      _ ≤ |e-m-b|+|b| := abs_add_le _ _
      _ ≤ _ := by nlinarith [mul_le_mul_of_nonneg_left ht3 hC]
  have het : |e|≤K*t := by
    calc
      _ = |(e-m)+m| := by congr 1; ring
      _ ≤ |e-m|+|m| := abs_add_le _ _
      _ ≤ _ := by dsimp [K]; nlinarith [mul_le_mul_of_nonneg_left ht2 (add_nonneg hB hC)]
  have hehalf : |e|≤1/2 := het.trans (by
    have h := htr.trans (min_le_right _ _)
    have h' := (le_div_iff₀ (show 0<2*K by positivity)).mp h
    nlinarith)
  have hsum : |e+m|≤(K+A)*t := (abs_add_le _ _).trans (by linarith)
  have hsq : |e^2-m^2|≤(B+C)*(K+A)*t^3 := by
    rw [show e^2-m^2=(e-m)*(e+m) by ring,abs_mul]
    calc
      _ ≤ ((B+C)*t^2)*((K+A)*t) := mul_le_mul hem hsum (abs_nonneg _) (by positivity)
      _ = _ := by ring
  have hlog := CMPGeometric.log_remainder hehalf
  have hlog' : |log (1+e)-e+e^2/2|≤2*K^3*t^3 := by
    apply hlog.trans
    calc
      _ ≤ 2*(K*t)^3 := by gcongr
      _ = _ := by ring
  calc
    _ = |(log (1+e)-e+e^2/2)+(e-m-b)-(e^2-m^2)/2| := by congr 1; ring
    _ ≤ |log (1+e)-e+e^2/2|+|e-m-b|+|(e^2-m^2)/2| :=
      (abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)
    _ ≤ _ := by rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]; nlinarith

theorem log_partition_remainder (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    ∃ r C : ℝ, 0<r ∧ r≤1 ∧ 0≤C ∧ ∀ v : V, 0≤v 1 → ‖v‖≤r →
      |log (Z ν (truth η+v))-log (Z ν (truth η))-⟪mean ν hν η,v⟫_ℝ-
        ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information ν hν η) v,v⟫_ℝ/2+
        ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2|≤C*‖v‖^3 := by
  obtain ⟨B,hB,hquad⟩ := quadMean_bound ν hν η
  obtain ⟨C,hC,hR⟩ := ratio_remainder ν hν η
  obtain ⟨r,D,hr,hr1,hD,h⟩ := log_scalar_remainder (norm_nonneg (mean ν hν η)) hB hC
  refine ⟨r,D,hr,hr1,hD,?_⟩
  intro v hv hvr
  let e := Z ν (truth η+v)/Z ν (truth η)-1
  let m := ⟪mean ν hν η,v⟫_ℝ
  have he := h ‖v‖ m (quadMean ν hν η v) e (norm_nonneg _) hvr
    (abs_real_inner_le_norm _ _) (hquad v) (hR v hv (hvr.trans hr1))
  have ht : (truth η+v) 1=v 1 := by simp [truth,PiLp.add_apply]
  have hlog : log (Z ν (truth η+v))-log (Z ν (truth η))=log (1+e) := by
    rw [← log_div (Z_pos hν (ht ▸ hv)).ne' (Z_pos hν (by change (0:ℝ)≤0; exact le_rfl)).ne']
    congr 1
    dsimp [e]; ring
  have hvar := stat_variance ν hν η v
  rw [variance_eq_sub (stat_projection_memLp ν hν η v),stat_mean_inner ν hν η v] at hvar
  rw [hlog]
  convert he using 1
  congr 1
  unfold quadMean
  rw [second_integral]
  simp only [Pi.pow_apply] at hvar
  dsimp [m]
  linarith

end
end Asymptotics.CMBGrowingFace
end
