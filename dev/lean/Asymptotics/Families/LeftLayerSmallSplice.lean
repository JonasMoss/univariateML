module
public import Asymptotics.Families.LeftPGWThresholdLayerBound
public import Asymptotics.Families.LeftEWLayerJoint

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftLayerSmallSplice
open LeftGammaJointRace Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftLayerRace

def preLen (n : ℕ) := Nat.sqrt (Nat.sqrt n)
def smallSplice (n : ℕ) := splice (Nat.sqrt n)
theorem prefix_tends : Tendsto preLen atTop atTop := sqrt_tends.comp sqrt_tends
theorem small_meas (n : ℕ) : Measurable (smallSplice n) := splice_meas _
theorem small_law (n : ℕ) : stdExpSpace.map (smallSplice n)=stdExpSpace := splice_law _

theorem small_gap_eq (n : ℕ) (w : ℕ→ℝ) (i : ℕ) (hi : i+1<preLen n) :
    raceGap n (smallSplice n w) i=raceGap n (even w) i := by
  unfold raceGap
  apply Finset.sum_congr rfl
  intro j hj
  have hj' := Finset.mem_range.mp hj
  simp [smallSplice,splice,show j+1<Nat.sqrt (Nat.sqrt n) by unfold preLen at hi; omega]

theorem small_prefix_gap (n : ℕ) (w : ℕ→ℝ) (i : ℕ) (hi : i+1<preLen n) :
    gap (smallSplice n w) i=gap (even w) i := splice_prefix_gap (Nat.sqrt n) w i hi

theorem small_tail_vanishes {R : ℝ} (hR : 0<R) (w : ℕ→ℝ)
    (hw : ∀ j,0<w j) (hg : (headTail (even w)).1∈goodTail) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-gap (even w) (preLen n-2)/R)) atTop (𝓝 0) := by
  have hK := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp prefix_tends
  let u (n : ℕ) := (preLen n:ℝ)/(2*R)
  have hu : Tendsto u atTop atTop := hK.atTop_div_const (by positivity)
  have hlim := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 4).comp hu
  have hlim' : Tendsto (fun n : ℕ ↦ (256*R^4*exp (1/R))*(u n)^4*exp (-u n)) atTop (𝓝 0) := by
    have H := hlim.const_mul (256*R^4*exp (1/R))
    rw [mul_zero] at H
    refine H.congr fun n ↦ ?_
    simp only [Function.comp_apply]
    ring
  obtain ⟨N,hN⟩ := hg
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim'
    (Eventually.of_forall fun _ ↦ by positivity)
  filter_upwards [prefix_tends.eventually (eventually_ge_atTop (N+2))] with n hn
  let k := preLen n
  have hk : 2≤k := by omega
  have hgap : ((k:ℝ)-2)/2≤gap (even w) (k-2) := by
    rw [gap_eq (even w) (fun j ↦ hw (2*j)) (k-2)]
    have H := hN (k-2) (by omega)
    rw [Nat.cast_sub hk] at H
    have hh : 0<even w 1 := hw 2
    linarith
  have hkpos : (1:ℝ)≤k := by exact_mod_cast (show 1≤k by omega)
  have hnk : n < (Nat.sqrt n+1)^2 := by
    simpa [pow_two,Nat.succ_eq_add_one] using Nat.lt_succ_sqrt n
  have hk' : Nat.sqrt n < (k+1)^2 := by
    simpa [k,preLen,pow_two,Nat.succ_eq_add_one] using Nat.lt_succ_sqrt (Nat.sqrt n)
  have hh : (Nat.sqrt n+1:ℕ)≤(k+1)^2 := by omega
  have h1 : (n:ℝ)≤((Nat.sqrt n:ℝ)+1)^2 := by exact_mod_cast hnk.le
  have h2 : (Nat.sqrt n:ℝ)+1≤((k:ℝ)+1)^2 := by exact_mod_cast hh
  have h3 : ((Nat.sqrt n:ℝ)+1)^2≤((k:ℝ)+1)^4 := by
    have H := pow_le_pow_left₀ (show 0≤(Nat.sqrt n:ℝ)+1 by positivity) h2 2
    rwa [← pow_mul] at H
  have h4 : ((k:ℝ)+1)^4≤(2*(k:ℝ))^4 := pow_le_pow_left₀ (by positivity) (by linarith) 4
  have hn' : (n:ℝ)≤16*(k:ℝ)^4 := by
    exact (h1.trans (h3.trans h4)).trans_eq (by ring)
  have he : exp (-gap (even w) (k-2)/R)≤exp (1/R)*exp (-u n) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    unfold u
    change -gap (even w) (k-2)/R≤1/R- (k:ℝ)/(2*R)
    apply (le_trans (div_le_div_of_nonneg_right (neg_le_neg hgap) hR.le))
    field_simp
    ring_nf
    rfl
  calc
    _ ≤ 16*(k:ℝ)^4*(exp (1/R)*exp (-u n)) :=
      mul_le_mul hn' he (exp_pos _).le (by positivity)
    _ = _ := by unfold u; change _=256*R^4*exp (1/R)*((k:ℝ)/(2*R))^4*exp (-((k:ℝ)/(2*R))); field_simp; ring

theorem transformed_splice_diff {K : ℝ→ℝ} {C : ℝ} (hC : 0≤C)
    (hb : ∀ u≥0,‖K u‖≤C*u) {n : ℕ} {R S : ℝ} (hR : 0<R)
    (w : ℕ→ℝ) (hw : ∀ j,0<w j) (hk : 2≤preLen n)
    (p : ℝ×ℝ) (hp : p∈Icc 0 R ×ˢ Icc 0 S) :
    |transformedTail K n (smallSplice n w) p-transformedTail K n (even w) p|≤
      (2*C*exp S)*((n:ℝ)*exp (-gap (even w) (preLen n-2)/R)) := by
  let k := preLen n
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<smallSplice n w j := by intro j; unfold smallSplice LeftGammaJointRace.splice even odd; split <;> apply hw
  have he : gap (smallSplice n w) (k-2)=gap (even w) (k-2) :=
    small_prefix_gap n w _ (by omega)
  let B := exp (-gap (even w) (k-2)/R)
  unfold transformedTail
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ i∈Finset.range (n-1),2*C*exp S*B := by
      apply Finset.sum_le_sum
      intro i hi
      by_cases h : i+1<k
      · have H := small_gap_eq n w i h
        simp only [raceTerm,H,sub_self,abs_zero]
        positivity
      · have hb' : k - 2 ≤ i := by omega
        have heven := raceTerm_bound hx hR n i hp.1
        have hsplice := raceTerm_bound hy hR n i hp.1
        have h1 : raceTerm n (even w) i p.1≤B :=
          (heven.2.1.trans heven.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (gap_mono hx hb')) hR.le))
        have h2 : raceTerm n (smallSplice n w) i p.1≤B :=
          (hsplice.2.1.trans hsplice.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (by rw [← he]; exact gap_mono hy hb')) hR.le))
        have hbound (u : ℝ) (hu : 0≤u) (hU : u≤B) :
            |K (exp p.2*u)|≤C*exp S*B := by
          rw [← Real.norm_eq_abs]
          apply (hb _ (mul_nonneg (exp_pos _).le hu)).trans
          rw [mul_assoc]
          exact mul_le_mul_of_nonneg_left (mul_le_mul (exp_le_exp.mpr hp.2.2) hU hu (exp_pos _).le) hC
        exact (abs_sub _ _).trans (by linarith [hbound _ heven.1 h1,hbound _ hsplice.1 h2])
    _ ≤ _ := by
      simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      have hn : ((n-1:ℕ):ℝ)≤n := Nat.cast_le.mpr (Nat.sub_le n 1)
      unfold B k
      nlinarith only [mul_le_mul_of_nonneg_right hn (show 0≤2*C*exp S*exp (-gap (even w) (preLen n-2)/R) by positivity)]

theorem transformed_splice_vanishes {K : ℝ→ℝ} {C : ℝ} (hC : 0≤C)
    (hb : ∀ u≥0,‖K u‖≤C*u) {R S : ℝ} (hR : 0<R) (w : ℕ→ℝ)
    (hw : ∀ j,0<w j) (hg : (headTail (even w)).1∈goodTail) :
    TendstoUniformlyOn (fun n p ↦ transformedTail K n (smallSplice n w) p-
      transformedTail K n (even w) p) (fun _ ↦ 0) atTop (Icc 0 R ×ˢ Icc 0 S) := by
  have ht := (small_tail_vanishes hR w hw hg).const_mul (2*C*exp S)
  rw [mul_zero] at ht
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  filter_upwards [prefix_tends.eventually (eventually_ge_atTop 2),ht.eventually (Iio_mem_nhds hε)] with n hn hεn p hp
  rw [dist_comm,Real.dist_eq,sub_zero]
  exact (transformed_splice_diff hC hb hR w hw hn p hp).trans_lt hεn


section Kernel
open LeftLayerKernel LayerKernel
open Twopiece4GedProfilePath Twopiece4ExponentialRace LeftEWLayerLaw LeftEWLayerSample LeftEWLayerProcess
variable [LayerKernel] {d R S : ℝ}
local notation "T" => Window d R S
theorem splice_limit (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n (smallSplice n w)) atTop
      (𝓝 (limitPath d R S hd hR hS (even w))) := by
  have hgood : ∀ᵐ w ∂stdExpSpace,(headTail (even w)).1∈goodTail :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ (headTail x).1∈goodTail) even_meas.aemeasurable
      (by rw [even_law]; exact tail_good)
  have hC : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n (even w)) atTop
      (𝓝 (limitPath d R S hd hR hS (even w))) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ Tendsto (fun n ↦ LeftEWLayerLaw.racePath d R S hd n x) atTop
      (𝓝 (limitPath d R S hd hR hS x))) even_meas.aemeasurable (by rw [even_law]; exact coupled_limit hd hR hS)
  filter_upwards [raw_positive,hgood,hC] with w hw hg hc
  apply hc.congr_dist
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hvan := ((small_tail_vanishes hR w hw hg).const_mul (2*exp S*(1+R)))
  rw [mul_zero] at hvan
  filter_upwards [prefix_tends.eventually (eventually_ge_atTop 2),eventually_gt_atTop (0:ℕ),
    hvan.eventually (Iio_mem_nhds (half_pos hε))] with n hk hn hb
  rw [Real.dist_eq,sub_zero,abs_of_nonneg dist_nonneg,dist_comm,dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro p
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<smallSplice n w j := by intro j; unfold smallSplice splice even odd; split <;> apply hw
  let q : ℝ×ℝ := (p.1,p.2)
  have hq : q∈Icc 0 R ×ˢ Icc 0 S := ⟨⟨hd.le.trans p.1.prop.1,p.1.prop.2⟩,p.2.prop⟩
  have hq0 : 0<q.1 := hd.trans_le p.1.prop.1
  rw [ContinuousMap.sub_apply,Real.norm_eq_abs]
  simp only [LeftEWLayerLaw.racePath,LeftEWLayerLaw.markPath,dite_eq_left hn,ContinuousMap.coe_mk]
  change |markGain hn (arrivals n (1/(n:ℝ)) (fun i ↦ smallSplice n w i.val)) 1 q-
    markGain hn (arrivals n (1/(n:ℝ)) (fun i ↦ even w i.val)) 1 q|≤ε/2
  rw [markGain_race hn _ hy _ _ hq0,markGain_race hn _ hx _ _ hq0]
  unfold raceGain
  have he : (1*q.1*q.2-loss (exp q.2)-LeftLayerRace.transformedTail loss n (smallSplice n w) q+
      (1*q.1/n)*(err (exp q.2)+LeftLayerRace.transformedTail err n (smallSplice n w) q))-
      (1*q.1*q.2-loss (exp q.2)-LeftLayerRace.transformedTail loss n (even w) q+
      (1*q.1/n)*(err (exp q.2)+LeftLayerRace.transformedTail err n (even w) q))=
      -(LeftLayerRace.transformedTail loss n (smallSplice n w) q-LeftLayerRace.transformedTail loss n (even w) q)+
      (q.1/n)*(LeftLayerRace.transformedTail err n (smallSplice n w) q-LeftLayerRace.transformedTail err n (even w) q) := by ring
  rw [he]
  apply (abs_add_le _ _).trans
  rw [abs_neg,abs_mul,abs_of_nonneg (div_nonneg hq.1.1 (Nat.cast_nonneg n))]
  have hL := transformed_splice_diff zero_le_one (fun u hu ↦ by rw [one_mul]; exact loss_norm u hu) hR w hw hk q hq
  have hE := transformed_splice_diff zero_le_one (fun u hu ↦ by rw [one_mul]; exact err_norm u hu) hR w hw hk q hq
  have hnR : (1:ℝ)≤n := by exact_mod_cast hn
  have hR' : q.1/n≤R := (div_le_self hq.1.1 hnR).trans hq.1.2
  have hR'' : 0≤q.1/n := div_nonneg hq.1.1 (Nat.cast_nonneg n)
  have H := mul_le_mul hR' hE (abs_nonneg _) hR.le
  linarith only [hL,H,hb.le]


end Kernel
#print axioms splice_limit
end Asymptotics.LeftLayerSmallSplice
