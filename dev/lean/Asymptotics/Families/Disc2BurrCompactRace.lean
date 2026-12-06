module

public import Asymptotics.Families.Disc2BurrCriterion
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrCompactRace
open Disc2BurrPoissonPath Disc2BurrCompact Disc2BurrCriterion
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4ExponentialRace LeftGammaJointRace
local notation "sp" => UnivariateML.BurrHeld.softplus

theorem exp_lip {a b L : ℝ} (ha : a≤L) (hb : b≤L) :
    |exp a-exp b|≤exp L*|a-b| := by
  wlog hab : b≤a generalizing a b
  · rw [abs_sub_comm (exp a),abs_sub_comm a]
    exact this hb ha (le_of_not_ge hab)
  have hE : exp b≤exp a := exp_le_exp.mpr hab
  rw [abs_of_nonneg (sub_nonneg.mpr hE),abs_of_nonneg (sub_nonneg.mpr hab)]
  calc
    _ = exp a*(1-exp (b-a)) := by rw [exp_sub]; field_simp
    _ ≤ exp a*(a-b) := mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp (b-a)]) (exp_pos _).le
    _ ≤ _ := mul_le_mul_of_nonneg_right (exp_le_exp.mpr ha) (sub_nonneg.mpr hab)

noncomputable def rawArrivals (n : ℕ) (x : ℕ→ℝ) :=
  arrivals n (1/(n:ℝ)) (fun i ↦ x i.val)

/-- The first finitely many relative marks in the spliced race converge
jointly, hence are eventually bounded by a single deterministic-in-path
radius. This is the tail control needed at compactified infinity. -/
theorem first_gaps_bounded (x : ℕ→ℝ) (k : ℕ) :
    ∃ D≥0,∀ i<k,gap (even x) i≤D ∧
      ∀ᶠ n in atTop,∀ i<k,raceGap n (splice n x) i≤D := by
  let D := 1+∑ i∈Finset.range k,|gap (even x) i|
  have hD : 0<D := by unfold D; positivity
  have hbound (i : ℕ) (hi : i<k) : gap (even x) i<D := by
    have H := Finset.single_le_sum (f:=fun i ↦ |gap (even x) i|) (fun _ _ ↦ abs_nonneg _)
      (Finset.mem_range.mpr hi)
    unfold D
    linarith [le_abs_self (gap (even x) i)]
  have hlim : ∀ᶠ n in atTop,∀ i∈Finset.range k,raceGap n (even x) i<D := by
    rw [Filter.eventually_all_finset]
    intro i hi
    exact (raceGap_tendsto (even x) i).eventually (Iio_mem_nhds (hbound i (Finset.mem_range.mp hi)))
  refine ⟨D,hD.le,fun i hi ↦ ⟨(hbound i hi).le,?_⟩⟩
  filter_upwards [hlim,sqrt_tends.eventually (eventually_gt_atTop k)] with n hn hkn j hj
  rw [splice_gap_eq n x j (by omega)]
  exact (hn j (Finset.mem_range.mpr hj)).le

-- Use an explicit finite-index embedding for the first k survivors.
theorem spliced_loss_lower {x : ℕ→ℝ} (hx : ∀ i,0<x i) {n k : ℕ}
    (hn : k+1≤n) {D t v R : ℝ}
    (hv : 0<v) (hvR : v≤R) (ht : D≤t)
    (hD : ∀ i<k,raceGap n (splice n x) i≤D) :
    (k:ℝ)*((t-D)/R)≤sampleSoft (show 0<n by omega) (rawArrivals n (splice n x)) (t,v) := by
  let e : Fin k ↪ Fin n :=
    ⟨fun i ↦ ⟨i.val+1,by omega⟩,by intro i j h; apply Fin.ext; have H := congrArg Fin.val h; dsimp at H; omega⟩
  let S := Finset.univ.map e
  let z := rawArrivals n (splice n x)
  have hn0 : 0<n := by omega
  have hpos : ∀ i,0<splice n x i := by intro i; unfold splice even odd; split <;> apply hx
  have hf : Twopiece4GedProfilePath.first hn0 z=splice n x 0 :=
    Twopiece4GedProfilePath.first_race hn0 _ hpos
  have hS (i : Fin n) (hi : i∈S) : z i-Twopiece4GedProfilePath.first hn0 z≤D := by
    obtain ⟨j,hj,hji⟩ := Finset.mem_map.mp hi
    subst i
    rw [hf]
    change arrivals n (1/(n:ℝ)) (fun i ↦ splice n x i.val) ⟨j.val+1, _⟩-splice n x 0≤D
    rw [actual_gap hn0 (splice n x) j.val (by omega),add_sub_cancel_left]
    exact hD j.val j.isLt
  have H := finite_loss_lower (fun i ↦ z i-Twopiece4GedProfilePath.first hn0 z) hv hvR ht S hS
  simpa [S,sampleSoft,show ∀ i,t-(z i-Twopiece4GedProfilePath.first hn0 z)=
    t+Twopiece4GedProfilePath.first hn0 z-z i from fun _ ↦ by ring] using H

theorem splice_compact_limit {R : ℝ} (hR : 0<R) :
    ∀ᵐ x ∂stdExpSpace,Tendsto
      (fun n ↦ finitePath R n (rawArrivals n (splice n x))) atTop (𝓝 (Disc2BurrCriterion.poissonPath R hR (even x))) := by
  have hgood : ∀ᵐ x ∂stdExpSpace,even x∈good :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ x∈good) even_meas.aemeasurable (by rw [even_law]; exact good_ae)
  have hall : ∀ᵐ x ∂stdExpSpace,∀ k : ℕ,Tendsto (fun n ↦ racePathSoft ((k:ℝ)+1) n (splice n x)) atTop
      (𝓝 (limitPath ((k:ℝ)+1) (by positivity) (even x))) := by
    rw [ae_all_iff]
    intro k
    exact splice_path_soft_limit (by positivity)
  filter_upwards [raw_positive,hgood,hall] with x hx hg hpaths
  let F (n : ℕ) (p : ℝ×ℝ) := if hn : 0<n then finiteValue hn (rawArrivals n (splice n x)) p else 0
  let G := limitValue (even x)
  have hlocal (L : ℝ) (hL : 0<L) : TendstoUniformlyOn F G atTop (Icc 0 L×ˢ Icc (1/2) R) := by
    obtain ⟨k,hk⟩ := exists_nat_gt (max L R)
    let M := (k:ℝ)+1
    have hM : 0<M := by unfold M; positivity
    have H := (Metric.tendsto_nhds.mp (hpaths k))
    rw [Metric.tendstoUniformlyOn_iff]
    intro ε hε
    filter_upwards [H (ε/exp L) (by positivity),eventually_gt_atTop (0:ℕ)] with n hn hn0 p hp
    have hpm : p∈box M := ⟨⟨hp.1.1,hp.1.2.trans (by dsimp [M]; linarith [(le_max_left L R).trans_lt hk])⟩,
      hp.2.1,hp.2.2.trans (by dsimp [M]; linarith [(le_max_right L R).trans_lt hk])⟩
    let q : box M := ⟨p,hpm⟩
    rw [dist_eq_norm] at hn
    have hnorm := ContinuousMap.norm_coe_le_norm (racePathSoft M n (splice n x)-limitPath M hM (even x)) q
    rw [ContinuousMap.sub_apply,racePathSoft,samplePath_eval hn0,limitPath_eval hM hg] at hnorm
    have hdiff : |sampleSoft hn0 (rawArrivals n (splice n x)) p-
      (sp (p.1/p.2)+limitSoft (even x) p)|<ε/exp L := by
      have Hn : |sampleSoft hn0 (rawArrivals n (splice n x)) p-(sp (p.1/p.2)+limitSoft (even x) p)|≤‖racePathSoft M n (splice n x)-limitPath M hM (even x)‖ := by
        simpa [q,rawArrivals,racePathSoft,Real.norm_eq_abs] using hnorm
      exact Hn.trans_lt hn
    have hnneg : 0≤sampleSoft hn0 (rawArrivals n (splice n x)) p :=
      Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _
    have hgn : 0≤sp (p.1/p.2)+limitSoft (even x) p :=
      add_nonneg (BurrParetoEdge.softplus_nonneg _) (tsum_nonneg fun i ↦ term_nonneg (heat_nonneg _ _) _)
    have H' := exp_lip (a:=p.1-sampleSoft hn0 (rawArrivals n (splice n x)) p)
      (b:=p.1-(sp (p.1/p.2)+limitSoft (even x) p)) (L:=L)
      (by linarith [hp.1.2]) (by linarith [hp.1.2])
    have hE : exp L*|sampleSoft hn0 (rawArrivals n (splice n x)) p-
      (sp (p.1/p.2)+limitSoft (even x) p)|<ε := by
      have H := mul_lt_mul_of_pos_left hdiff (exp_pos L)
      rwa [show exp L*(ε/exp L)=ε by field_simp] at H
    rw [Real.dist_eq,abs_sub_comm]
    simp only [F,hn0,dif_pos,finiteValue,G,limitValue]
    rw [sub_sub] 
    refine H'.trans_lt ?_
    convert hE using 1
    congr 1
    rw [show p.1-sampleSoft hn0 (rawArrivals n (splice n x)) p-
      (p.1-(sp (p.1/p.2)+limitSoft (even x) p)) =
      - (sampleSoft hn0 (rawArrivals n (splice n x)) p-(sp (p.1/p.2)+limitSoft (even x) p)) by ring,abs_neg]
  have htail (ε : ℝ) (hε : 0<ε) : ∃ L>0,∀ᶠ n in atTop,∀ p∈positiveDomain R,L≤p.1 →
      ‖F n p‖<ε ∧ ‖G p‖<ε := by
    obtain ⟨k,hk⟩ := exists_nat_gt (3*R)
    -- Select a uniform bound simultaneously for all first k gaps.
    obtain ⟨D,hD,hb⟩ := first_gaps_bounded x k
    let L := max 1 (max D (3*D-log ε+1))
    refine ⟨L,one_pos.trans_le (le_max_left _ _),?_⟩
    have hbound : ∀ᶠ n in atTop,∀ i<k,raceGap n (splice n x) i≤D := by
      -- the bound from first_gaps_bounded is uniform for nonempty prefix
      have hk0 : 0<k := by exact_mod_cast ((by positivity : 0<3*R).trans hk)
      exact (hb 0 hk0).2
    filter_upwards [hbound,eventually_ge_atTop (k+1)] with n hn hnk p hp hL
    have hn0 : 0<n := by omega
    have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp.2.1
    have hDt : D≤p.1 := ((le_max_left _ _).trans (le_max_right _ _)).trans hL
    have hfin := spliced_loss_lower hx hnk hv hp.2.2 hDt hn
    have hlim := infinite_loss_lower hv hp.2.2 hDt (gap_summable (even x) hg.1 hg.2 hv)
      (fun i hi ↦ (hb i hi).1)
    rw [← limitSoft_eq hv] at hlim
    have H1 := exp_tail_bound (c:=1) (by norm_num) hp.1 hv hp.2.2 hDt hk.le hfin (z:=1) le_rfl
    have H2 := exp_tail_bound (c:=1) (by norm_num) hp.1 hv hp.2.2 hDt hk.le
      (hlim.trans (le_add_of_nonneg_left (BurrParetoEdge.softplus_nonneg (p.1/p.2)))) (z:=1) le_rfl
    have hE : exp (3*D-p.1)<ε := by
      rw [← exp_log hε,exp_lt_exp]
      linarith [(le_max_right D (3*D-log ε+1)).trans ((le_max_right 1 _).trans hL)]
    constructor
    · simp only [F,hn0,dif_pos,finiteValue,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
      exact (show exp (p.1-sampleSoft hn0 (rawArrivals n (splice n x)) p)≤exp (3*D-p.1) from by simpa using H1).trans_lt hE
    · simp only [G,limitValue,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
      exact (show exp (p.1-sp (p.1/p.2)-limitSoft (even x) p)≤exp (3*D-p.1) from by simpa [sub_sub] using H2).trans_lt hE
  have HU := Metric.tendstoUniformlyOn_iff.mp (extended_uniform hlocal htail)
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [HU (ε/2) (half_pos hε),eventually_gt_atTop (0:ℕ),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (3*R))] with n hn hn0 hnR
  rw [dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro q
  rw [ContinuousMap.sub_apply,finitePath_eval ⟨hn0,hnR⟩,poissonPath_eval hR hg,Real.norm_eq_abs]
  simpa [Real.dist_eq,abs_sub_comm,F,hn0,G] using (hn q.val q.property).le

#print axioms splice_compact_limit
end Asymptotics.Disc2BurrCompactRace
end
