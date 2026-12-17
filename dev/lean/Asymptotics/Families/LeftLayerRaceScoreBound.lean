module
public import Asymptotics.Families.LeftLayerSmallJoint
public import Asymptotics.Families.LeftPGWThresholdHazardScore

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftLayerRaceScoreBound
open LeftLayerSmallSplice LeftGammaJointRace Twopiece4ExponentialRace LeftPGWThresholdHazardScore
open Twopiece4GedPathLaw Twopiece4UniformSoftmin

noncomputable def scaledArrival (n : ℕ) (x : ℕ→ℝ) (i : Fin n) :=
  arrivals n (1/(n:ℝ)) (fun j ↦ x j.val) i/n

theorem scaled_eq {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (i : Fin n) :
    scaledArrival n x i= ∑ j : Fin n, if j ≤ i then x j.val/((n-j.val:ℕ):ℝ) else 0 := by
  unfold scaledArrival
  rw [arrivals_sum,Finset.sum_div]
  apply Finset.sum_congr rfl
  intro j _
  split_ifs
  · have h : ((n-j.val:ℕ):ℝ)≠0 := by exact_mod_cast Nat.sub_ne_zero_of_lt j.isLt
    have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    field_simp [h,hn']
  · simp

theorem scaled_nonneg {n : ℕ} (hn : 0<n) {x : ℕ→ℝ} (hx : ∀ j,0≤x j) (i : Fin n) :
    0≤scaledArrival n x i := by
  rw [scaled_eq hn]
  apply Finset.sum_nonneg
  intro j _
  split_ifs <;> positivity [hx j.val]

theorem scaled_total {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) :
    ∑ i, scaledArrival n x i=∑ i : Fin n,x i.val := by
  unfold scaledArrival
  rw [← Finset.sum_div,arrival_total hn,mul_div_cancel_left₀ _ (by exact_mod_cast hn.ne')]

noncomputable def prefixSum (n : ℕ) (w : ℕ→ℝ) :=
  ∑ j∈Finset.range (preLen n), (even w j+odd w j)

theorem arrival_diff {n : ℕ} (hn : 0<n) (hk : 2*preLen n≤n) (w : ℕ→ℝ)
    (hw : ∀ j,0≤w j) (i : Fin n) :
    |scaledArrival n (smallSplice n w) i-scaledArrival n (odd w) i| ≤ 2/n*prefixSum n w := by
  rw [scaled_eq hn,scaled_eq hn,← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  calc
    _ ≤ ∑ j : Fin n, if j.val < preLen n then (2/(n:ℝ))*(even w j.val+odd w j.val) else 0 := by
      apply Finset.sum_le_sum
      intro j _
      by_cases hj : j.val < preLen n
      · rw [if_pos hj]
        have hj' : j.val < Nat.sqrt (Nat.sqrt n) := hj
        simp only [smallSplice,splice,if_pos hj']
        by_cases hji : j ≤ i
        · simp only [if_pos hji,← sub_div,abs_div,abs_of_nonneg (Nat.cast_nonneg (α:=ℝ) (n-j.val))]
          have hd : 0<((n-j.val:ℕ):ℝ) := by exact_mod_cast Nat.sub_pos_of_lt j.isLt
          have hD : (n:ℝ)≤2*((n-j.val:ℕ):ℝ) := by
            exact_mod_cast (show n≤2*(n-j.val) by omega)
          have hb : |even w j.val-odd w j.val|≤even w j.val+odd w j.val := by
            exact (abs_sub _ _).trans_eq (by rw [abs_of_nonneg (show 0≤even w j.val from hw _),abs_of_nonneg (show 0≤odd w j.val from hw _)])
          apply (div_le_div_of_nonneg_right hb hd.le).trans
          have hc : 1/((n-j.val:ℕ):ℝ) ≤ 2/(n:ℝ) := by
            exact (div_le_div_iff₀ hd hn').mpr (by linarith)
          calc
            _ = 1/((n-j.val:ℕ):ℝ)*(even w j.val+odd w j.val) := by ring
            _ ≤ _ := mul_le_mul_of_nonneg_right hc (add_nonneg (hw _) (hw _))
        · simp only [if_neg hji,sub_self,abs_zero]
          exact mul_nonneg (by positivity) (add_nonneg (hw _) (hw _))
      · rw [if_neg hj]
        have hj' : ¬j.val < Nat.sqrt (Nat.sqrt n) := hj
        simp [smallSplice,splice,hj']
    _ = _ := by
      rw [Fin.sum_univ_eq_sum_range (f:=fun j : ℕ ↦ if j < preLen n then (2/(n:ℝ))*(even w j+odd w j) else 0)]
      rw [← Finset.sum_subset (Finset.range_subset_range.mpr (show preLen n≤n by omega))]
      · unfold prefixSum
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro j hj
        rw [if_pos (Finset.mem_range.mp hj)]
      · intro j hj hnot
        simp [Finset.mem_range.not.mp hnot]

/-- A normalized sum of marks of the ordered exponential observations. -/
noncomputable def markedScore (f : ℝ → ℝ) (n : ℕ) (w : ℕ → ℝ) :=
  (sqrt n)⁻¹ * ∑ i, f (scaledArrival n w i)

noncomputable def raceScore (a : ℝ) (n : ℕ) (w : ℕ→ℝ) :=
  (sqrt n)⁻¹*∑ i,hScore a (scaledArrival n w i)

theorem marked_diff {a : ℝ} (ha : 0 < a) {f : ℝ → ℝ}
    (h : ∀ {x y : ℝ}, 0 ≤ x → 0 ≤ y → |f x - f y| ≤ (1 + x + y) / a * |x - y|)
    {n : ℕ} (hn : 0 < n) (hk : 2 * preLen n ≤ n)
    (w : ℕ → ℝ) (hw : ∀ j, 0 ≤ w j) :
    |markedScore f n (smallSplice n w) - markedScore f n (odd w)| ≤
      (2 * prefixSum n w / (a * sqrt n)) * (1 + (∑ i : Fin n, smallSplice n w i.val) / n +
        (∑ i : Fin n, odd w i.val) / n) := by
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have h1 : ∀ j,0≤smallSplice n w j := by
    intro j; unfold smallSplice splice; split <;> exact hw _
  have h2 : ∀ j,0≤odd w j := fun j ↦ hw _
  have hp : 0≤prefixSum n w := Finset.sum_nonneg fun j _ ↦ add_nonneg (hw _) (hw _)
  unfold markedScore
  rw [← mul_sub,abs_mul,abs_of_pos (inv_pos.mpr hs),← Finset.sum_sub_distrib]
  apply (mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (inv_nonneg.mpr hs.le)).trans
  calc
    _ ≤ (sqrt (n:ℝ))⁻¹*(∑ i : Fin n,(1+scaledArrival n (smallSplice n w) i+
        scaledArrival n (odd w) i)/a*(2/n*prefixSum n w)) := by
      gcongr with i
      exact (h (scaled_nonneg hn h1 i) (scaled_nonneg hn h2 i)).trans
        (mul_le_mul_of_nonneg_left (arrival_diff hn hk w hw i)
          (div_nonneg (by positivity [scaled_nonneg hn h1 i,scaled_nonneg hn h2 i]) ha.le))
    _ = _ := by
      rw [← Finset.sum_mul,← Finset.sum_div,Finset.sum_add_distrib,Finset.sum_add_distrib,
        scaled_total hn,scaled_total hn]
      simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
      field_simp [ha.ne',hs.ne',hnR.ne']

theorem score_diff {a : ℝ} (ha : 0 < a) {n : ℕ} (hn : 0 < n) (hk : 2 * preLen n ≤ n)
    (w : ℕ → ℝ) (hw : ∀ j, 0 ≤ w j) :
    |raceScore a n (smallSplice n w) - raceScore a n (odd w)| ≤
      (2 * prefixSum n w / (a * sqrt n)) * (1 + (∑ i : Fin n, smallSplice n w i.val) / n +
        (∑ i : Fin n, odd w i.val) / n) :=
  marked_diff ha (f := hScore a) (hScore_lipschitz ha) hn hk w hw

theorem prefix_ratio :
    Tendsto (fun n : ℕ ↦ (preLen n:ℝ)/sqrt (n:ℝ)) atTop (𝓝 0) := by
  have hK := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp prefix_tends
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (tendsto_inv_atTop_zero.comp hK)
    (Eventually.of_forall fun n ↦ by positivity)
  filter_upwards [prefix_tends.eventually (eventually_gt_atTop (0:ℕ)),eventually_gt_atTop (0:ℕ)] with n hk hn
  have hK0 : 0<(preLen n:ℝ) := Nat.cast_pos.mpr hk
  have hS : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hK2 : (preLen n:ℝ)^2≤(Nat.sqrt n:ℝ) := by
    exact_mod_cast Nat.sqrt_le' (Nat.sqrt n)
  have hS2 : (Nat.sqrt n:ℝ)≤sqrt (n:ℝ) := by
    apply (le_sqrt (Nat.cast_nonneg _) (Nat.cast_nonneg _)).mpr
    exact_mod_cast Nat.sqrt_le' n
  apply (div_le_iff₀ hS).mpr
  apply (le_inv_mul_iff₀ hK0).mpr
  nlinarith only [hK2.trans hS2]

/-- Replacing an increasing prefix of clocks by independent copies costs
o(1) almost surely for any score with at most linear derivative growth. -/
theorem marked_splice_ae {a : ℝ} (ha : 0 < a) {f : ℝ → ℝ}
    (h : ∀ {x y : ℝ}, 0 ≤ x → 0 ≤ y → |f x - f y| ≤ (1 + x + y) / a * |x - y|) :
    ∀ᵐ w ∂stdExpSpace, Tendsto
      (fun n ↦ markedScore f n (smallSplice n w) - markedScore f n (odd w)) atTop (𝓝 0) := by
  let F (w : ℕ→ℝ) (n : ℕ) := (n:ℝ)⁻¹*∑ i∈Finset.range n,w i
  have hE : ∀ᵐ w ∂stdExpSpace,Tendsto (F (even w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun w ↦ Tendsto (F w) atTop (𝓝 1)) even_meas.aemeasurable
      (by rw [even_law]; exact raw_mean_ae)
  have hO : ∀ᵐ w ∂stdExpSpace,Tendsto (F (odd w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun w ↦ Tendsto (F w) atTop (𝓝 1)) odd_meas.aemeasurable
      (by rw [odd_law]; exact raw_mean_ae)
  filter_upwards [raw_positive,hE,hO] with w hw he ho
  have hMean := (he.comp prefix_tends).add (ho.comp prefix_tends)
  have hPre := (prefix_ratio.mul hMean).const_mul (2/a)
  have hPre' : Tendsto (fun n ↦ 2*prefixSum n w/(a*sqrt (n:ℝ))) atTop (𝓝 0) := by
    apply (show Tendsto (fun n ↦ 2/a*((preLen n:ℝ)/sqrt (n:ℝ)*(F (even w) (preLen n)+F (odd w) (preLen n)))) atTop (𝓝 0) by
      simpa [Function.comp_def] using hPre).congr'
    filter_upwards [prefix_tends.eventually (eventually_gt_atTop (0:ℕ))] with n hn
    unfold prefixSum F
    rw [Finset.sum_add_distrib]
    have hk : (preLen n:ℝ)≠0 := by exact_mod_cast hn.ne'
    field_simp [hk,ha.ne']
  have hU := hPre'.mul ((he.add (ho.const_mul 2)).const_add (1:ℝ))
  rw [zero_mul] at hU
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hU
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_ge_atTop (4:ℕ)] with n hn
  have hn0 : 0<n := by omega
  have hN : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hK : 2*preLen n≤n := by
    have h1 := Nat.sqrt_le_self (Nat.sqrt n)
    have h2 := Nat.sqrt_le' n
    unfold preLen
    nlinarith
  rw [Real.norm_eq_abs]
  apply (marked_diff ha h hn0 hK w (fun j ↦ (hw j).le)).trans
  have hP : 0≤prefixSum n w := Finset.sum_nonneg fun j _ ↦ add_nonneg (hw _).le (hw _).le
  apply mul_le_mul_of_nonneg_left _ (div_nonneg (by positivity) (by positivity))
  have hB : ∑ i : Fin n, smallSplice n w i.val ≤ ∑ i : Fin n,(even w i.val+odd w i.val) := by
    apply Finset.sum_le_sum
    intro j _
    unfold smallSplice splice
    split <;> unfold even odd <;> linarith [(hw (2*j.val)).le,(hw (2*j.val+1)).le]
  rw [Finset.sum_add_distrib] at hB
  have hB' := div_le_div_of_nonneg_right hB hN.le
  rw [add_div] at hB'
  rw [Fin.sum_univ_eq_sum_range (f:=even w),Fin.sum_univ_eq_sum_range (f:=odd w)] at hB'
  rw [Fin.sum_univ_eq_sum_range (f:=odd w)]
  unfold F
  simp only [div_eq_mul_inv] at *
  linarith only [hB']

theorem score_splice_ae {a : ℝ} (ha : 0 < a) :
    ∀ᵐ w ∂stdExpSpace, Tendsto
      (fun n ↦ raceScore a n (smallSplice n w) - raceScore a n (odd w)) atTop (𝓝 0) :=
  marked_splice_ae ha (f := hScore a) (hScore_lipschitz ha)

#print axioms score_splice_ae
#print axioms arrival_diff
#print axioms score_diff
#print axioms prefix_ratio
end Asymptotics.LeftLayerRaceScoreBound
