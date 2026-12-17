module

public import Asymptotics.Families.SgedMean
public import Asymptotics.Families.SgedDataRule
import Asymptotics.Families.GedPhysicalScore
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # A global measurable SGED fit at a prescribed mean

A symmetric trial of unit width centered at the prescribed mean gives
a finite benchmark for every sample. The mean constraint is closed at
nonnegative temperatures, so intersecting with it preserves compactness
of the upper levels used for the all-free fit.

## Deviations

Attainment is for nonconstant samples. The rule may select any global
maximizer on the closed chart, including fits with hard sides.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open SgedFree (Trial width)
open Rate2EndpointCriterion (totalWidth)
open SgedData (feasible ll value usc)

variable {n : ℕ} {y : Fin n → ℝ} {x : Trial}

theorem mean_cont (n : ℕ) : ContinuousOn (mean n) {x : Trial | 0 ≤ x.2.2} := by
  intro x hx
  have h := (GedPhysical.half_cont (div_nonneg hx (Nat.cast_nonneg n : (0 : ℝ) ≤ n))).comp
    (x := x) (f := fun z : Trial ↦ z.2.2 / n) (by fun_prop)
  apply ContinuousAt.continuousWithinAt
  unfold mean SgedFreeMoments.mean Rate2EndpointCriterion.join totalWidth
  exact ContinuousAt.add (by fun_prop) ((h.mul (by fun_prop)).mul (by fun_prop))

private theorem closed (m : ℝ) (n : ℕ) :
    IsClosed {x : Trial | 0 ≤ x.2.2 ∧ mean n x = m} :=
  (show IsClosed {x : Trial | 0 ≤ x.2.2} from isClosed_le continuous_const (by fun_prop))
    |>.isClosed_eq (mean_cont n) (continuousOn_const (c := m))

theorem box_sigma (m : ℝ) (n : ℕ) : IsSigmaCompact (box m n) := by
  have he : box m n = SgedData.box n ∩ {x : Trial | 0 ≤ x.2.2 ∧ mean n x = m} :=
    Set.ext fun _ ↦ ⟨fun h ↦ ⟨h.1,h.1.2.1.1,h.2⟩,fun h ↦ ⟨h.1,h.2.2⟩⟩
  rw [he]
  let := ((SgedData.box_lc n).inter (closed m n).isLocallyClosed).locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

private theorem benchmark (m : ℝ) (y : Fin n → ℝ) (hn : 0 < n) :
    ∃ q, feasible y q ∧ mean n q = m := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let q : Trial := ((n*(1/2-m),n*(m-1/2)),1/2,n)
  have hw : width n q = 1 := by
    simp only [width,totalWidth,q]
    field_simp
    ring
  refine ⟨q,⟨⟨by norm_num [q],⟨hn'.le,le_rfl⟩,by rw [hw]; norm_num⟩,?_,?_⟩,?_⟩
  · exact fun h ↦ ((mul_pos (by norm_num : (0 : ℝ) < 1/2) hn').ne' h).elim
  · exact fun h ↦ ((mul_pos (by norm_num : (0 : ℝ) < 1-1/2) hn').ne' h).elim
  · simp only [mean,SgedFreeMoments.mean,Rate2EndpointCriterion.join,totalWidth,q]
    field_simp
    ring

theorem box_ne (m : ℝ) (hn : 0 < n) : (box m n).Nonempty := by
  obtain ⟨q,hq,h⟩ := benchmark m (fun _ ↦ 0) hn
  exact ⟨q,hq.1,h⟩

theorem attain (m : ℝ) (hy : ∃ i j, y i ≠ y j) : ∃ x, win m y x := by
  classical
  have hn : 0 < n := Nat.zero_lt_of_lt hy.choose.isLt
  obtain ⟨q,hq,hqm⟩ := benchmark m y hn
  obtain ⟨K,hK,hs,hcomp⟩ := SgedData.compact hy (ll y q)
  obtain ⟨f,_,hf⟩ := exists_measurable_extended_argmax (F := value (n := n))
    (hK.inter_right (closed m n)) ⟨q,hcomp q hq le_rfl,hq.1.2.1.1,hqm⟩
    ((usc hn).mono (fun _ hz ↦ ⟨hz.1,hs hz.2.1⟩))
  have hm := isMaxOn_iff.mp (hf y).2
  have hq' := hm q ⟨hcomp q hq le_rfl,hq.1.2.1.1,hqm⟩
  rw [value,ite_eq_left hq] at hq'
  have ha : feasible y (f y) := by
    by_contra h
    simp [value,h] at hq'
  refine ⟨f y,ha,(hf y).1.2.2,isMaxOn_iff.mpr fun p h ↦ ?_⟩
  by_cases hp : feasible y p
  · rcases le_total (ll y p) (ll y q) with hl | hl
    · rw [value,ite_eq_left hp]
      exact (EReal.coe_le_coe_iff.mpr hl).trans hq'
    · exact hm p ⟨hcomp p hp hl,hp.1.2.1.1,h.2⟩
  · rw [value,ite_eq_right hp]
    exact bot_le

theorem win_meas (m : ℝ) (n : ℕ) (hn : 0 < n) :
    MeasurableSet {z : (Fin n → ℝ) × Trial | win m z.1 z.2} := by
  have h := (SgedData.feasible_meas n).inter
    (((closed m n).measurableSet.preimage measurable_snd).inter
      (measurableSet_isMaxOn_extended (box_sigma m n) (box_ne m hn) (SgedData.value_meas n)
        ((usc hn).mono (fun _ hz ↦ ⟨hz.1,hz.2.1⟩))))
  refine h.congr ?_
  exact Set.ext fun _ ↦ ⟨fun p ↦ ⟨p.1,p.2.1.2,p.2.2⟩,fun p ↦
    ⟨p.1,⟨p.1.1.2.1.1,p.2.1⟩,p.2.2⟩⟩

theorem rule (m : ℝ) (n : ℕ) : ∃ f : (Fin n → ℝ) → Trial, Measurable f ∧
    ∀ y, (∃ i j, y i ≠ y j) → win m y (f y) := by
  rcases n.eq_zero_or_pos with rfl|hn
  · exact ⟨fun _ ↦ 0,measurable_const,fun _ ⟨i,_⟩ ↦ Fin.elim0 i⟩
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained
    (F := value (n := n)) (box_sigma m n) (box_ne m hn)
    (fun _ hs _ _ ↦ (usc hn).mono (fun _ hz ↦ ⟨hz.1,(hs hz.2).1⟩))
  refine ⟨f,hf,?_⟩
  intro y hy
  obtain ⟨p,hp,hpm,hmax⟩ := attain m hy
  have h := (hm y).2 ⟨p,⟨hp.1,hpm⟩,hmax⟩
  refine ⟨?_,(hm y).1.2,h⟩
  by_contra hbad
  have hh := (isMaxOn_iff.mp h) p ⟨hp.1,hpm⟩
  simp [value,hp,hbad] at hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exists_global_ae_of_diffuse {μ : Measure ℝ} [NullSingletonClass μ]
    (m : ℝ) (s : IIDSample P μ) :
    ∃ e : EstimatorSequence Ω Trial, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win m (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) := by
  choose f hf hm using rule m
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ ho i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,Threshold.ae_injective_obs s] with ω hω hi
  simp_rw [hω]
  apply hm
  refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
  change obs 0 ω ≠ obs 1 ω
  rw [← hω,← hω]
  exact fun h ↦ Nat.zero_ne_one (hi h)

end Asymptotics.SgedMean
