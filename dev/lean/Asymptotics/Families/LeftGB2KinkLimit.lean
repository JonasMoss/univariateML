module
public import Asymptotics.Families.LeftGB2CompetingProbability
public import Asymptotics.Special.Binet

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2KinkLimit
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4GedProfilePath Twopiece4ExponentialRace

noncomputable def hinge (t g : ℝ) := max (t-g) 0
noncomputable def raceExcess (n : ℕ) (x : ℕ→ℝ) (t : ℝ) :=
  hinge t 0+∑ i∈Finset.range (n-1),hinge t (raceGap n x i)
noncomputable def excess (x : ℕ→ℝ) (t : ℝ) :=
  hinge t 0+∑' i,hinge t (gap x i)

theorem hinge_lip (t g h : ℝ) : |hinge t g-hinge t h|≤|g-h| := by
  unfold hinge
  have H : |(t-g)-(t-h)|=|g-h| := by rw [show t-g-(t-h)=-(g-h) by ring,abs_neg]
  rw [← H]
  exact abs_max_sub_max_le_abs _ _ _

theorem gap_eventually_ge {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail) (R : ℝ) :
    ∃ J : ℕ,∀ i≥J,R≤gap x i := by
  obtain ⟨N,hN⟩ := hg
  obtain ⟨M,hM⟩ := exists_nat_ge (2*R)
  refine ⟨max N M,?_⟩
  intro i hi
  rw [gap_eq x hx]
  have H := hN i ((le_max_left _ _).trans hi)
  have H' : (M:ℝ) ≤ i := Nat.cast_le.mpr ((le_max_right _ _).trans hi)
  linarith [hx 1]

theorem excess_truncate {x : ℕ→ℝ} {R : ℝ} {J : ℕ}
    (hJ : ∀ i≥J,R≤gap x i) {t : ℝ} (ht : t≤R) :
    excess x t=hinge t 0+∑ i∈Finset.range J,hinge t (gap x i) := by
  unfold excess
  congr 1
  rw [tsum_eq_sum (s:=Finset.range J)]
  intro i hi
  unfold hinge
  exact max_eq_right (sub_nonpos.mpr (ht.trans (hJ i (by simpa using hi))))

theorem race_truncate {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} {J n : ℕ}
    (hJ : ∀ i≥J,R≤gap x i) (hn : J≤n-1) {t : ℝ} (ht : t≤R) :
    raceExcess n x t=hinge t 0+∑ i∈Finset.range J,hinge t (raceGap n x i) := by
  unfold raceExcess
  congr 1
  symm
  apply Finset.sum_subset (Finset.range_subset_range.mpr hn)
  intro i hi hnot
  unfold hinge
  have hi' : i+1<n := by have := Finset.mem_range.mp hi; omega
  exact max_eq_right (sub_nonpos.mpr (ht.trans ((hJ i (by simpa using hnot)).trans (gap_le_raceGap hx hi'))))

theorem excess_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail) (R : ℝ) :
    TendstoUniformlyOn (fun n t ↦ raceExcess n x t) (excess x) atTop (Iic R) := by
  obtain ⟨J,hJ⟩ := gap_eventually_ge hx hg R
  have hT : Tendsto (fun n ↦ ∑ i∈Finset.range J,|raceGap n x i-gap x i|) atTop (𝓝 0) := by
    have H := tendsto_finsetSum (Finset.range J) (fun i _ ↦ ((raceGap_tendsto x i).sub_const (gap x i)).abs)
    simpa using H
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  filter_upwards [eventually_ge_atTop (J+1),hT.eventually (Iio_mem_nhds hε)] with n hn hTn t ht
  rw [Real.dist_eq,excess_truncate hJ ht,race_truncate hx hJ (by omega) ht,add_sub_add_left_eq_sub,
    ← Finset.sum_sub_distrib]
  apply lt_of_le_of_lt _ hTn
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  exact Finset.sum_le_sum fun i _ ↦ by rw [abs_sub_comm]; exact hinge_lip t _ _

noncomputable def raceCriterion (n : ℕ) (x : ℕ→ℝ) (β t : ℝ) :=
  t-(n:ℝ)*log (1+1/((n:ℝ)*β))-(β+(n:ℝ)⁻¹)*raceExcess n x t
noncomputable def criterion (x : ℕ→ℝ) (β t : ℝ) :=
  t-β⁻¹-β*excess x t

theorem normalizer_limit {β : ℝ} (hβ : 0<β) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*log (1+1/((n:ℝ)*β))) atTop (𝓝 β⁻¹) := by
  have h := (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul β⁻¹
  have h' : Tendsto (fun n : ℕ ↦ 1/((n:ℝ)*β)) atTop (𝓝 0) := by
    simpa [one_div,mul_inv_rev,mul_zero] using h
  have H := ((Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto.comp h').const_mul β⁻¹
  rw [Binet.logQuot_zero,mul_one] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  change β⁻¹*Binet.logQuot (1/((n:ℝ)*β))=_
  rw [Binet.logQuot_formula (by positivity : 1/((n:ℝ)*β)≠0)]
  field_simp [hnR,hβ.ne']

theorem race_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail) {β : ℝ} (hβ : 0<β) (t : ℝ) :
    Tendsto (fun n ↦ raceCriterion n x β t) atTop (𝓝 (criterion x β t)) := by
  have H := excess_uniform hx hg t
  have h := H.tendsto_at (show t∈Iic t from le_rfl)
  have hr : Tendsto (fun n : ℕ ↦ β+(n:ℝ)⁻¹) atTop (𝓝 β) := by
    simpa using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_add β
  exact ((normalizer_limit hβ).const_sub t).sub (hr.mul h)

noncomputable def markExcess {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (t : ℝ) :=
  ∑ i,hinge t (x i-first hn x)

theorem markExcess_race {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i) (t : ℝ) :
    markExcess hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) t=raceExcess n x t := by
  cases n with
  | zero => omega
  | succ n =>
    unfold markExcess raceExcess
    rw [first_race hn x hx,Fin.sum_univ_succ]
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    rw [h0,sub_self]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj']
    change hinge t (arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) ⟨j+1,Nat.succ_lt_succ hj'⟩-x 0)=_
    rw [actual_gap hn x j (Nat.succ_lt_succ hj'),add_sub_cancel_left]

theorem sum_split {n : ℕ} (hn : 0<n) {a β : ℝ} (ha : 0<a) (hβ : 0<β)
    (x : Fin n→ℝ) (t : ℝ) :
    let y (i : Fin n) := -x i/((n:ℝ)*a)
    let M := -first hn x/((n:ℝ)*a)
    let v := M-t/((n:ℝ)*a)
    (∑ i,GB2DoubleParetoEnvelope.limitLog a ((n:ℝ)*a*β) v (y i))-
      LeftGB2PowerCompetingFace.sharp y a M =
      t-(n:ℝ)*log (1+1/((n:ℝ)*β))-(β+1/(n:ℝ))*markExcess hn x t := by
  dsimp only
  let A := a
  let B := (n:ℝ)*a*β
  let y (i : Fin n) := -x i/((n:ℝ)*a)
  let M := -first hn x/((n:ℝ)*a)
  let v := M-t/((n:ℝ)*a)
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hB : 0<B := by unfold B; positivity
  have hC : log (A*B/(A+B))-log A= -log (1+1/((n:ℝ)*β)) := by
    rw [← log_div (by positivity) ha.ne']
    rw [show A*B/(A+B)/A=(1+1/((n:ℝ)*β))⁻¹ by
      unfold A B
      field_simp [ha.ne',hnR.ne',hβ.ne']
      ring,log_inv]
  have he (i : Fin n) : GB2DoubleParetoEnvelope.limitLog A B v (y i)-(log A+A*(y i-M))=
      -log (1+1/((n:ℝ)*β))+t/(n:ℝ)-(β+1/(n:ℝ))*hinge t (x i-first hn x) := by
    have hY : y i-v=(t-(x i-first hn x))/((n:ℝ)*a) := by unfold y v M; ring
    have hH : max (y i-v) 0=hinge t (x i-first hn x)/((n:ℝ)*a) := by
      unfold hinge
      rw [hY]
      simpa only [zero_mul,div_eq_mul_inv] using (max_mul_of_nonneg (t-(x i-first hn x)) 0 (inv_nonneg.mpr (mul_pos hnR ha).le)).symm
    have hMax : max (v-y i) 0=max (y i-v) 0-(y i-v) := by
      rcases le_total (y i) v with h|h
      · rw [max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]
        ring
      · rw [max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h),sub_self]
    unfold GB2DoubleParetoEnvelope.limitLog
    rw [hMax,hH]
    have hT : A*(M-v)=t/(n:ℝ) := by unfold A v; field_simp [ha.ne',hnR.ne']; ring
    have hR : (A+B)/((n:ℝ)*a)=β+1/(n:ℝ) := by unfold A B; field_simp [ha.ne',hnR.ne']; ring
    linear_combination hC+hT-hR*hinge t (x i-first hn x)
  unfold LeftGB2PowerCompetingFace.sharp
  change (∑ i,GB2DoubleParetoEnvelope.limitLog A B v (y i))-(∑ i,(log A+A*(y i-M)))=_
  rw [← Finset.sum_sub_distrib]
  simp_rw [he]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  unfold markExcess
  field_simp [hnR.ne']
  ring

#print axioms sum_split
#print axioms race_limit
#print axioms excess_uniform
end Asymptotics.LeftGB2KinkLimit
