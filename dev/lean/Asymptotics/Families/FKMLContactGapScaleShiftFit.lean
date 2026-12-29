module

public import Asymptotics.Families.FKMLContactGapScaleShift
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing FKML scales pinned to the same minimum

Issue #142. Standardizing all observations by the pinned scale changes
the likelihood by a term independent of the opposite shape. The density
rescaling includes the observation exactly at the lower endpoint.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Regular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {n : ℕ} {w : Ω} {q : Chart} {u : ℕ → ℝ}
  {t m b x R : ℝ}

private theorem contracted_domain (hb : b ∈ Ico (-1:ℝ) 1) (hm : 0 < 1-m) :
    ((1,1-m),1,b) ∈ domain :=
  ⟨hm,⟨by norm_num,le_rfl⟩,hb.1,hb.2.le⟩

private theorem contracted_density (hb : b ∈ Ico (-1:ℝ) 1) (hm : 0 < 1-m) (y : ℝ) :
    density y ((1,1-m),1,b) = density ((y-m)/(1-m)) (trueParam 1 b)/(1-m) := by
  have he (v : ℝ) :
      physical ((1,1-m),1,b) v = y ↔ physical (trueParam 1 b) v = (y-m)/(1-m) := by
    rw [eq_div_iff hm.ne']
    simp only [physical,trueParam,one_mul]
    constructor <;> intro h <;> linarith
  by_cases h : ∃ v ∈ Ioo (0:ℝ) 1, physical ((1,1-m),1,b) v = y
  · obtain ⟨v,hv,hg⟩ := h
    rw [← (he v).mp hg,← hg,density_on (contracted_domain hb hm) hv,
      density_on (truth_mem ⟨hb.1,hb.2.le⟩ locOpposite).1 hv]
    simp only [FKMLGlobal.weight,trueParam,one_mul,mul_inv,div_eq_mul_inv]
    ring
  have hn : ¬ ∃ v ∈ Ioo (0:ℝ) 1, physical (trueParam 1 b) v = (y-m)/(1-m) := by
    rintro ⟨v,hv,hg⟩
    exact h ⟨v,hv,(he v).mpr hg⟩
  rw [density,dite_eq_right h,density,dite_eq_right hn]
  simp [contact,trueParam,hb.2.ne,hm.ne',sub_eq_zero,div_eq_mul_inv,mul_comm]

theorem scale_shifted_compare (ht : t ∈ Ico (-1:ℝ) (1/2))
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hq : q ∈ holds t scaleOpposite)
    (hmax : IsMaxOn (logTotal s t n w) (holds t scaleOpposite) q)
    (hb : q.2.2 < 1) (hpin : 1-q.1.2 = m) (htrial : t+x ∈ Ico (-1:ℝ) 1)
    (hu : ScaleShiftSample (fun j ↦ s.obs j w) u t m n)
    (hpos : ∀ j < n, 0 < density ((leftGaps s 1 t).obs j w) ((1,1-m),1,t+x)) :
    (∀ j < n, 0 < density (physical (trueParam 1 t) (u j))
      (move (trueParam 1 t) ((q.2.2-t) • slowAxis))) ∧
      shiftedSum t n u x ≤ shiftedSum t n u (q.2.2-t) := by
  let g := leftGaps s 1 t
  have hs : 0 < 1-m := by linarith [hq.1.1]
  have he : ((1,1-m),1,q.2.2) = q := by
    exact Prod.ext (Prod.ext (hq.2.1 rfl).symm (by linarith)) (Prod.ext (hq.2.2.2.1 rfl).symm rfl)
  have hfit := fit_positive s ⟨ht.1,by linarith [ht.2]⟩ hq hmax
  have hy (j) (hj : j < n) : physical (trueParam 1 t) (u j) = (g.obs j w-m)/(1-m) := by
    rw [true_gap one_pos,(hu _ hj).2.2.1]
    simp only [g,leftGaps,inside,ite_eq_left (hp j)]
  have hd (d : ℝ) (hd : t+d ∈ Ico (-1:ℝ) 1) (j) (hj : j < n) :
      density (g.obs j w) ((1,1-m),1,t+d) =
      density (physical (trueParam 1 t) (u j)) (move (trueParam 1 t) (d • slowAxis))/(1-m) := by
    rw [contracted_density hd hs,hy _ hj,slow_move]
  have hreal (d : ℝ) (htd : t+d ∈ Ico (-1:ℝ) 1)
      (hz : ∀ j < n, 0 < density (g.obs j w) ((1,1-m),1,t+d)) :
      logTotal s t n w ((1,1-m),1,t+d) = ↑(shiftedSum t n u d - n*log (1-m)) := by
    rw [logTotal,total_real g n w _ hz]
    congr 1
    unfold shiftedSum
    rw [← Finset.card_range n,← nsmul_eq_mul,← Finset.sum_const,Finset.card_range,← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    have hh := hz j hj'
    rw [hd d htd _ hj'] at hh ⊢
    rw [Real.log_div ((div_pos_iff_of_pos_right hs).mp hh).ne' hs.ne',logAt]
  have htq : t+(q.2.2-t) ∈ Ico (-1:ℝ) 1 := by rw [add_sub_cancel];exact ⟨hq.1.2.2.1,hb⟩
  have hz (j) (hj : j < n) : 0 < density (g.obs j w) ((1,1-m),1,t+(q.2.2-t)) := by
    rw [add_sub_cancel,he]
    exact hfit _ hj
  constructor
  · intro j hj
    have hh := hz j hj
    rw [hd _ htq _ hj] at hh
    exact (div_pos_iff_of_pos_right hs).mp hh
  have h := hmax (show ((1,1-m),1,t+x) ∈ holds t scaleOpposite from
    ⟨contracted_domain htrial hs,fun _ ↦ rfl,by simp [scaleOpposite],fun _ ↦ rfl,
      by simp [scaleOpposite]⟩)
  change logTotal s t n w ((1,1-m),1,t+x) ≤ logTotal s t n w q at h
  have hh := hreal _ htq hz
  rw [add_sub_cancel,he] at hh
  rw [hreal _ htrial hpos,hh,EReal.coe_le_coe_iff,sub_le_sub_iff_right] at h
  exact h

variable [IsProbabilityMeasure P]

private theorem scale_guard (ht : t < 1/2) (hR : 0 < R) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      |guardSize t (1-s.obs j i.2)| < (2*R)⁻¹ * √(i.1:ℝ) := by
  let f := guardSize t ∘ fun p ↦ 1-p
  have hm : Measurable f := (guard_measurable t).comp reflection.measurable
  have hi : MemLp f 2 unitLaw := (guard_memLp ht).comp_measurePreserving reflection
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    simp only [ofPred_forall]
    exact NullMeasurableSet.iInter fun j ↦ NullMeasurableSet.iInter fun _ ↦
      nullMeasurableSet_lt (hm.comp_aemeasurable (s.law j).aemeasurable).norm aemeasurable_const
  filter_upwards [maximum_small s hm hi (by positivity : 0 < (2*R)⁻¹)] with w hw
  filter_upwards [hw] with n hn _
  exact hn

private theorem trial_positive {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) (hm : m ∈ Icc (0:ℝ) (1/2))
    (hb : t+x ∈ Ico (-1:ℝ) 1) (hy : m ≤ gap 1 t p)
    (hR : 0 < R) (hx : |x| ≤ R) (hm' : m ≤ R) (hg : 2*R*guardSize t (1-p) < 1) :
    0 < density (gap 1 t p) ((1,1-m),1,t+x) := by
  have hs : 0 < 1-m := by linarith [hm.2]
  have hq := contracted_domain hb hs
  rcases hy.eq_or_lt with he|he
  · rw [contact_eq hq (Or.inl ⟨rfl,by dsimp; linarith⟩)]
    change 0 < (2*(1-m))⁻¹
    positivity
  have hl : -(2*R) ≤ log (1-m) := by
    have hu := log_le_sub_one_of_pos (inv_pos.mpr hs)
    rw [log_inv] at hu
    have hi : (1-m)⁻¹ ≤ 1+2*m := by
      rw [inv_le_iff_one_le_mul₀ hs]
      nlinarith [hm.1,hm.2]
    linarith
  have hr := feasible_end (a:=t) (d:=gap 1 t p - 1) (m:=0) (t:=x)
    (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
    (by rw [contact_gap_eq]; linarith [hp.2]) (by positivity) hl
    (by linarith [(abs_le.mp hx).2]) hb.2.le hg (by positivity)
  rw [Real.exp_log hs] at hr
  obtain ⟨v,hv,hve⟩ := interior_witness (x:=gap 1 t p) hq
    (Or.inr (by change 1-gap 1 t p < (1-m)/1; linarith)) hr
  rw [← hve,density_on hq hv]
  exact weight_pos hq hv

theorem scale_shift_support (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      (n:ℝ)*m ≤ R → m ∈ Icc 0 (1/2) ∧
      (∃ u : ℕ → ℝ, ScaleShiftSample (fun j ↦ s.obs j w) u t m n) ∧
      ∀ x : ℝ, |x| ≤ R/√(n:ℝ) → t+x ∈ Ico (-1:ℝ) 1 →
      ∀ j < n, 0 < density ((leftGaps s 1 t).obs j w) ((1,1-m),1,t+x) := by
  have hN := tendsto_natCast_atTop_atTop (R:=ℝ)
  have hl := tendsto_sqrt_atTop.comp hN
  filter_upwards [trial_guard s ht (-1) (le_refl (0:ℝ)),scale_guard s ht.2 hR,
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hl.eventually (eventually_gt_atTop (max R (2:ℝ))))]
    with i htrial hg hn hs
  intro n w m hm
  have hn' : 0 < n := hn
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn'
  have hs' : max R (2:ℝ) < √(n:ℝ) := hs
  obtain ⟨hsR,hs2⟩ := max_lt_iff.mp hs'
  have hsq := sq_sqrt hn0.le
  have hs0 := sqrt_pos.mpr hn0
  have hm₀ : 0 ≤ m := loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn'
  have hm₁ : m ≤ 1/√(n:ℝ) := by
    rw [le_div_iff₀ hs0]
    apply le_of_mul_le_mul_right _ hs0
    rw [mul_assoc,← sq,hsq,mul_comm,one_mul]
    exact hm.trans hsR.le
  have hm₂ : m ∈ Icc (0:ℝ) (1/2) :=
    ⟨hm₀,hm₁.trans (one_div_le_one_div_of_le (by norm_num) hs2.le)⟩
  have hm₃ : m ≤ R/√(n:ℝ) := by
    rw [le_div_iff₀ hs0,mul_comm]
    exact (mul_le_mul_of_nonneg_right (by nlinarith : √(n:ℝ) ≤ n) hm₀).trans hm
  have ho (j) (hj : j < n) : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
    have hp : s.obs j w ∈ Ioo (0:ℝ) 1 := (htrial j hj).1
    simp only [leftGaps,inside,ite_eq_left hp]
  have hy (j) (hj : j < n) : m ≤ gap 1 t (s.obs j w) := by
    rw [← ho j hj]
    unfold m sampleMin
    rw [dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  refine ⟨hm₂,?_,?_⟩
  · have hu (j) (hj : j < n) : ∃ v ∈ Icc (0:ℝ) ((1+s.obs j w)/2),
        gap 1 t v = (gap 1 t (s.obs j w)-m)/(1-m) := by
      obtain ⟨hp,h⟩ := htrial j hj
      change s.obs j w ∈ Ioo (0:ℝ) 1 at hp
      have hd : 0 < 1-m := by linarith [hm₂.2]
      apply contact_gap_image t ⟨by linarith [hp.1],by linarith [hp.2]⟩
      refine ⟨div_nonneg (sub_nonneg.mpr (hy j hj)) hd.le,?_⟩
      change max 0 ((gap 1 t (s.obs j w)-0/(n:ℝ))/(1+ -1/√(n:ℝ))) ≤ _ at h
      rw [zero_div,sub_zero,neg_div,← sub_eq_add_neg] at h
      apply le_trans _ ((le_max_right _ _).trans h)
      exact (div_le_div_of_nonneg_right (sub_le_self _ hm₀) hd.le).trans
        (div_le_div_of_nonneg_left (hm₀.trans (hy j hj))
          (by rw [sub_pos,div_lt_iff₀ hs0];linarith) (by linarith))
    choose! v hv using hu
    refine ⟨v,fun j hj ↦ ?_⟩
    have hp := (htrial j hj).1
    have h := hv j hj
    exact ⟨hp,⟨h.1.1,h.1.2.trans_lt (by linarith [hp.2])⟩,h.2,h.1.2⟩
  intro x hx hb j hj
  rw [ho j hj]
  apply trial_positive (htrial j hj).1 hm₂ hb (hy j hj) (by positivity) hx hm₃
  rw [← mul_div_assoc]
  apply (mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity : 0 ≤ 2*R/√(n:ℝ))).trans_lt
  apply (mul_lt_mul_of_pos_left (hg j hj) (by positivity : 0 < 2*R/√(n:ℝ))).trans_eq
  change 2*R/√(n:ℝ) * ((2*R)⁻¹ * √(n:ℝ)) = 1
  field_simp

end Asymptotics.FKMLContact.Regular
