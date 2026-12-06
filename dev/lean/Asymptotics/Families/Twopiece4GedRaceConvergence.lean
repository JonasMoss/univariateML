module
public import Asymptotics.Families.Twopiece4ExponentialRace
public import Asymptotics.Families.Twopiece4UniformSoftmin
public import Asymptotics.Families.Twopiece4GedMarkProfile
import Mathlib.Analysis.Normed.Group.FunctionSeries

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedRaceConvergence
open Twopiece4ExponentialRace Twopiece4UniformSoftmin

noncomputable def gap (x : ℕ→ℝ) (i : ℕ) : ℝ :=
  ∑ j∈Finset.range (i+1),x (j+1)

noncomputable def raceGap (n : ℕ) (x : ℕ→ℝ) (i : ℕ) : ℝ :=
  ∑ j∈Finset.range (i+1),x (j+1)/((n-(j+1):ℕ):ℝ)*n

theorem actual_gap {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (i : ℕ) (hi : i+1<n) :
    arrivals n (1/(n:ℝ)) (fun j ↦ x j.val) ⟨i+1,hi⟩=
      x 0+raceGap n x i := by
  rw [arrivals_sum,Finset.sum_fin_eq_sum_range]
  have hsum : (∑ j∈Finset.range n, if j ≤ i+1 then x j/(((n-j:ℕ):ℝ)*(1/(n:ℝ))) else 0)=
      ∑ j∈Finset.range (i+2), x j/(((n-j:ℕ):ℝ)*(1/(n:ℝ))) := by
    rw [← Finset.sum_subset (Finset.range_subset_range.mpr (by omega : i+2 ≤ n))]
    · apply Finset.sum_congr rfl
      intro j hj
      simp only [Finset.mem_range] at hj
      rw [ite_eq_left (by omega : j ≤ i+1)]
    · intro j hj hnot
      rw [Finset.mem_range] at hnot
      rw [ite_eq_right (by omega : ¬j ≤ i+1)]
  -- The dependent finite sum is precisely the range sum above.
  rw [show (∑ j∈Finset.range n, if h : j<n then if (⟨j,h⟩:Fin n)≤⟨i+1,hi⟩ then x j/(((n-j:ℕ):ℝ)*(1/(n:ℝ))) else 0 else 0) =
    ∑ j∈Finset.range n, if j ≤ i+1 then x j/(((n-j:ℕ):ℝ)*(1/(n:ℝ))) else 0 by
      apply Finset.sum_congr rfl
      intro j hj
      rw [dite_eq_left (Finset.mem_range.mp hj)]
      rfl,hsum,Finset.sum_range_succ']
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  simp only [Nat.sub_zero,show (n:ℝ)*(1/(n:ℝ))=1 by field_simp [hn'.ne'],div_one]
  rw [add_comm (∑ j ∈ Finset.range (i+1), x (j+1)/_) (x 0)]
  congr 1
  apply Finset.sum_congr rfl
  intro j hj
  have hj' : 0< (n-(j+1):ℕ) := by simp only [Finset.mem_range] at hj; omega
  have hJ : (0:ℝ)<(n-(j+1):ℕ) := Nat.cast_pos.mpr hj'
  field_simp [hJ.ne',hn'.ne']

theorem gap_pos {x : ℕ→ℝ} (hx : ∀ j,0<x j) (i : ℕ) : 0<gap x i := by
  unfold gap
  exact (hx 1).trans_le (Finset.single_le_sum (fun j _ ↦ (hx (j+1)).le)
    (show 0∈Finset.range (i+1) by simp))

theorem gap_le_raceGap {x : ℕ→ℝ} (hx : ∀ j,0<x j) {n i : ℕ}
    (hi : i+1<n) : gap x i≤raceGap n x i := by
  unfold gap raceGap
  apply Finset.sum_le_sum
  intro j hj
  have hj' : 0<(n-(j+1):ℕ) := by simp only [Finset.mem_range] at hj; omega
  have hd : (0:ℝ)<(n-(j+1):ℕ) := Nat.cast_pos.mpr hj'
  have hle : ((n-(j+1):ℕ):ℝ)≤n := by exact_mod_cast Nat.sub_le n (j+1)
  rw [div_mul_eq_mul_div]
  apply (le_div_iff₀ hd).2
  exact mul_le_mul_of_nonneg_left hle (hx (j+1)).le

theorem raceGap_tendsto (x : ℕ→ℝ) (i : ℕ) :
    Tendsto (fun n : ℕ ↦ raceGap n x i) atTop (𝓝 (gap x i)) := by
  unfold raceGap gap
  apply tendsto_finsetSum
  intro j hj
  let a (n : ℕ) := 1-(j+1:ℝ)/(n:ℝ)
  have ha : Tendsto a atTop (𝓝 1) := by
    have h := (tendsto_const_nhds (x:=(1:ℝ)) (f:=atTop)).sub ((tendsto_const_nhds (x:=(j:ℝ)+1)).mul
      (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))))
    simpa [a,div_eq_mul_inv] using h
  have hg := (tendsto_const_nhds (x:=x (j+1))).div ha (one_ne_zero : (1:ℝ)≠0)
  change Tendsto (fun n : ℕ ↦ x (j+1)/a n) atTop (𝓝 (x (j+1)/1)) at hg
  rw [div_one] at hg
  apply hg.congr'
  filter_upwards [eventually_gt_atTop (j+1)] with n hn
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr (by omega)
  have hd : (0:ℝ)<(n-(j+1):ℕ) := Nat.cast_pos.mpr (by omega)
  dsimp [a]
  rw [Nat.cast_sub (by omega : j+1 ≤ n),Nat.cast_add,Nat.cast_one] at *
  have he : 1-((j:ℝ)+1)/(n:ℝ)≠0 := by
    apply sub_ne_zero.mpr
    intro h
    have hh := (eq_div_iff hn'.ne').mp h
    linarith
  field_simp [hn'.ne',hd.ne',he]


/-- Uniform continuity at zero temperature when the gap stays positive. -/
noncomputable def heat (a τ : ℝ) := if τ=0 then 0 else exp (-a/τ)

theorem heat_nonneg (a τ : ℝ) : 0≤heat a τ := by unfold heat; split <;> positivity

theorem heat_gap_bound {a b τ : ℝ} (hb : 0<b) (hab : b≤a) (hτ : 0≤τ) :
    |heat a τ-heat b τ|≤(a-b)/b := by
  by_cases hz : τ=0
  · simp [heat,hz,div_nonneg (sub_nonneg.mpr hab) hb.le]
  · have ht : 0<τ := lt_of_le_of_ne hτ (Ne.symm hz)
    have hle : exp (-a/τ)≤exp (-b/τ) := exp_le_exp.mpr (by
      rw [neg_div,neg_div]; exact neg_le_neg (div_le_div_of_nonneg_right hab ht.le))
    have he := add_one_le_exp (-(a-b)/τ)
    have heq : exp (-a/τ)=exp (-b/τ)*exp (-(a-b)/τ) := by
      rw [← exp_add]; congr 1; ring
    rw [heat,heat,ite_eq_right hz,ite_eq_right hz,abs_of_nonpos (sub_nonpos.mpr hle),heq]
    rw [neg_div] at he
    have h₁ : 1-exp (-(a-b)/τ)≤(a-b)/τ := by rw [neg_div]; linarith
    have h₂ : exp (-b/τ)≤τ/b := by
      rw [neg_div,exp_neg,← one_div]
      apply (div_le_div_iff₀ (exp_pos _) hb).2
      have h := add_one_le_exp (b/τ)
      have hh := (div_le_iff₀ ht).mp (show b/τ≤exp (b/τ) by linarith)
      simpa [mul_comm] using hh
    calc
      -(exp (-b/τ)*exp (-(a-b)/τ)-exp (-b/τ)) =
          exp (-b/τ)*(1-exp (-(a-b)/τ)) := by ring
      _ ≤ (τ/b)*((a-b)/τ) :=
        mul_le_mul h₂ h₁ (sub_nonneg.mpr (exp_le_one_iff.mpr
          (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sub_nonneg.mpr hab)) ht.le))) (by positivity)
      _ = (a-b)/b := by field_simp [hb.ne',ht.ne']

/-- Padded tail of the finite exponential race; omitted marks contribute
zero, rather than a fictitious zero-distance observation. -/
noncomputable def raceTerm (n : ℕ) (x : ℕ→ℝ) (i : ℕ) (τ : ℝ) :=
  if i+1 < n then heat (raceGap n x i) τ else 0

theorem raceTerm_bound {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (_hR : 0<R)
    (n i : ℕ) {τ : ℝ} (hτ : τ∈Icc 0 R) :
    0≤raceTerm n x i τ ∧ raceTerm n x i τ≤heat (gap x i) τ ∧
      heat (gap x i) τ≤exp (-gap x i/R) := by
  have hgap := gap_pos hx i
  have hlast : heat (gap x i) τ≤exp (-gap x i/R) := by
    by_cases hz : τ=0
    · simp [heat,hz,(exp_pos _).le]
    · rw [heat,ite_eq_right hz]; apply exp_le_exp.mpr
      rw [neg_div,neg_div]
      exact neg_le_neg (div_le_div_of_nonneg_left hgap.le (lt_of_le_of_ne hτ.1 (Ne.symm hz)) hτ.2)
  by_cases hi : i+1<n
  · refine ⟨by simp [raceTerm,hi,heat_nonneg],?_,hlast⟩
    rw [raceTerm,ite_eq_left hi]
    by_cases hz : τ=0
    · simp [heat,hz]
    · rw [heat,heat,ite_eq_right hz,ite_eq_right hz]
      apply exp_le_exp.mpr
      rw [neg_div,neg_div]
      exact neg_le_neg (div_le_div_of_nonneg_right (gap_le_raceGap hx hi) hτ.1)
  · exact ⟨by simp [raceTerm,hi],by simpa [raceTerm,hi] using heat_nonneg (gap x i) τ,hlast⟩

theorem raceTerm_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j) (i : ℕ) (R : ℝ) :
    TendstoUniformlyOn (fun n τ ↦ raceTerm n x i τ) (heat (gap x i)) atTop (Icc 0 R) := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have hg := (raceGap_tendsto x i).sub_const (gap x i)
  have hh := hg.div_const (gap x i)
  simp only [sub_self,zero_div] at hh
  filter_upwards [eventually_gt_atTop (i+1),hh.eventually (Iio_mem_nhds hε)] with n hn he τ hτ
  rw [dist_comm,Real.dist_eq,raceTerm,ite_eq_left hn]
  exact (heat_gap_bound (gap_pos hx i) (gap_le_raceGap hx hn) hτ.1).trans_lt he


noncomputable def raceTail (n : ℕ) (x : ℕ→ℝ) (τ : ℝ) :=
  ∑ i∈Finset.range (n-1),raceTerm n x i τ

noncomputable def limitTail (x : ℕ→ℝ) (τ : ℝ) :=
  ∑' i,heat (gap x i) τ

theorem raceTail_uniform {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R : ℝ} (hR : 0<R)
    (hs : Summable (fun i ↦ exp (-gap x i/R))) :
    TendstoUniformlyOn (fun n τ ↦ raceTail n x τ) (limitTail x) atTop (Icc 0 R) := by
  have hsum (τ : ℝ) (hτ : τ∈Icc 0 R) : Summable (fun i ↦ heat (gap x i) τ) :=
    Summable.of_nonneg_of_le (fun _ ↦ heat_nonneg _ _) (fun i ↦ (raceTerm_bound hx hR 0 i hτ).2.2) hs
  have htrunc := tendstoUniformlyOn_tsum_nat (f:=fun i τ ↦ heat (gap x i) τ) hs
    (s:=Icc 0 R) (fun i τ hτ ↦ by rw [Real.norm_of_nonneg (heat_nonneg _ _)]; exact (raceTerm_bound hx hR 0 i hτ).2.2)
  rw [Metric.tendstoUniformlyOn_iff] at htrunc ⊢
  intro ε hε
  obtain ⟨M,hM⟩ := (htrunc (ε/2) (half_pos hε)).exists
  have hfinite : ∀ᶠ n : ℕ in atTop,∀ i∈Finset.range M,∀ τ∈Icc 0 R,
      |raceTerm n x i τ-heat (gap x i) τ|<ε/(2*(M+1)) := by
    rw [Filter.eventually_all_finset]
    intro i hi
    exact ((Metric.tendstoUniformlyOn_iff.mp (raceTerm_uniform hx i R))
      (ε/(2*(M+1))) (by positivity)).mono fun n hn τ hτ ↦ by
        simpa [Real.dist_eq,abs_sub_comm] using hn τ hτ
  filter_upwards [hfinite,eventually_gt_atTop M] with n hn hMn τ ht
  have hle : raceTail n x τ≤limitTail x τ := by
    unfold raceTail limitTail
    exact (Finset.sum_le_sum fun i _ ↦ (raceTerm_bound hx hR n i ht).2.1).trans
      ((hsum τ ht).sum_le_tsum _ (fun i _ ↦ heat_nonneg _ _))
  have hsmall : limitTail x τ-(∑ i∈Finset.range M,heat (gap x i) τ)<ε/2 := by
    exact (le_abs_self _).trans_lt (by simpa [limitTail,Real.dist_eq,abs_sub_comm] using hM τ ht)
  have hsum' : (∑ i∈Finset.range M,heat (gap x i) τ)-
      (∑ i∈Finset.range M,raceTerm n x i τ)≤ε/2 := by
    rw [← Finset.sum_sub_distrib]
    calc
      _ ≤ ∑ i∈Finset.range M,ε/(2*(M+1)) := by
        apply Finset.sum_le_sum
        intro i hi
        exact (le_abs_self _).trans (by rw [abs_sub_comm]; exact (hn i hi τ ht).le)
      _ ≤ _ := by
        simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        have hd : 0<2*((M:ℝ)+1) := by positivity
        rw [← mul_div_assoc]
        apply (div_le_iff₀ hd).2
        nlinarith
  have hsub : (∑ i∈Finset.range M,raceTerm n x i τ)≤raceTail n x τ :=
    Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr (by omega))
      (fun i _ _ ↦ (raceTerm_bound hx hR n i ht).1)
  rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr hle)]
  linarith

#print axioms raceTail_uniform
#print axioms raceTerm_uniform
#print axioms actual_gap
#print axioms raceGap_tendsto
end Asymptotics.Twopiece4GedRaceConvergence
