module

public import Asymptotics.Families.EMGNormalAttainment
public import Asymptotics.Families.EMGNormalExponential
public import Asymptotics.Families.LeftEMGEdgeSelector
public import Asymptotics.Families.NormalFaceReport
import all Asymptotics.Families.LeftEMGEdgeSelector
import all Asymptotics.Families.EMGNormalAttainment
set_option linter.style.header false

/-! # A global EMG fit at normal truth

Choose the fitted normal at negative sample skewness. Otherwise use a
measurable finite EMG fit. With probability tending to one this rule
attains the maximum over all finite, normal and translated exponential
fits. The likelihood is compared on the original common log scale.

## Deviations

The sample is standardized using the true normal mean and SD. The rule
is total but the guarantee is asymptotic. Existence of this selector
does not require uniqueness of the finite fit.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.EMGNormalJoint
open Face NormalFaceFit EMGNormalChart EMGNormalSample EMGNormalDecision EMGRegular
open EMGNormalMoments (third)
open LeftEMGEdgeFull (Model feasible likelihood smoothFit smoothValue)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {n : ℕ} {x : Fin n → ℝ} {p : Point}
local notation "N" => gaussianReal 0 1

noncomputable def decode (p : Point) : Model :=
  if p.2.2 = 0 then .gaussian p.1 p.2.1 else .smooth (par p.1 p.2.1 p.2.2)

def Valid (p : Point) : Prop := 0 < p.2.1 ∧ 0 ≤ p.2.2 ∧ p.2.2 < 1

def Global (x : Fin n → ℝ) (p : Point) : Prop :=
  Valid p ∧ ∃ hn : 0 < n, IsMaxOn (likelihood x) (feasible hn x) (decode p)

theorem feasible_decode (hn : 0 < n) (x : Fin n → ℝ) (hp : Valid p) :
    decode p ∈ feasible hn x := by
  unfold decode
  split
  · exact hp.1
  · next h => exact par_mem _ hp.1 (lt_of_le_of_ne hp.2.1 (Ne.symm h)) hp.2.2

noncomputable def adjusted (x : Fin n → ℝ) (z : Model) :=
  likelihood x z / (n : ℝ) + log (2*π) / 2

theorem order (hn : 0 < n) (x : Fin n → ℝ) (z w : Model) :
    adjusted x z ≤ adjusted x w ↔ likelihood x z ≤ likelihood x w := by
  unfold adjusted
  rw [add_le_add_iff_right, div_le_div_iff_of_pos_right (Nat.cast_pos.mpr hn)]

theorem gaussian (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    adjusted x (.gaussian m s) = normal x m s := by
  have he (y : ℝ) :
      log (normalDensity m s y) = -log (2*π) / 2 - ((y-m)/s)^2/2 - log s := by
    have H := LeftEMGNormalConfine.truth_eq ((y-m)/s)
    rw [normal_logDensity_formula 0 one_pos, div_one, sub_zero] at H
    unfold LeftEMGNormalConfine.truthLog at H
    rw [normal_logDensity_formula m hs, log_div (UnivariateML.SkewLSGaussian.phi_pos _).ne'
      hs.ne']
    field_simp at H ⊢
    linarith
  unfold adjusted likelihood
  simp_rw [he]
  rw [average hn]
  ring

theorem smooth (x : Fin n → ℝ) (p : Parameter) :
    adjusted x (.smooth p) = finite x p := rfl

def Regular (x : Fin n → ℝ) : Prop :=
  0 < scale x (first x) ∧ (scale x (first x))^2 = second x - (first x)^2 ∧
  Decision x (first x) (values x) (√(n:ℝ) * score x)

theorem regular (s : IIDSample P N) :
    ∀ᶠ w in highProbability P, Regular (data s w.1 w.2) := by
  have h : ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      Decision x (first x) (values x) (√(w.1:ℝ) * score x) := agreement s
  filter_upwards [h, EMGNormalDecision.bounded s] with w hd hm
  obtain ⟨r,hr,hM⟩ := hm
  obtain ⟨_,_,hc⟩ := comparison
  have hn : 0 < w.1 := by
    by_contra! he
    have h₂ := hM.bhatt.2.1
    rw [Nat.eq_zero_of_le_zero he] at h₂
    norm_num at h₂
    linarith
  obtain ⟨hv,he,_⟩ := (hc _ hn hM hr le_rfl).normal_fit
  exact ⟨hv,he,hd⟩

theorem normal_le_best (h : Regular x) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    normal x m s ≤ best x (first x) := by
  have g := loss (m := m) (Or.inl rfl) h.1 h.2.1 hs
  rw [neg_div] at g
  unfold best
  have h' : 0 ≤ ((m-first x)^2 + (s-scale x (first x))^2)/(2*s^2) := by positivity
  linarith

noncomputable def rule (x : Fin n → ℝ) : Point :=
  if third x < 0 then (first x, scale x (first x), 0)
  else (total (smoothFit x), scaleOf (smoothFit x), fraction (smoothFit x))

theorem measurable_rule (n : ℕ) : Measurable (rule (n := n)) := by
  have h := LeftEMGEdgeFull.smooth_measurable n
  apply Measurable.ite
  · apply measurableSet_lt _ measurable_const
    unfold third EMGNormalMoments.moment EMGNormalMoments.centre
    simp only [Bool.false_eq_true, ite_false]
    fun_prop
  · unfold NormalFaceFit.scale first second
    fun_prop
  · unfold total fraction scaleOf
    fun_prop

theorem rule_finite (hn : 0 < n) (ha : Attained x) :
    IsMaxOn (finite x) domain (smoothFit x) := by
  obtain ⟨p,hp,hmax⟩ := ha
  have he (p q : Parameter) :
      finite x p ≤ finite x q ↔ smoothValue x p ≤ smoothValue x q :=
        order hn x (.smooth p) (.smooth q)
  have h := (LeftEMGEdgeFull.smooth_spec x).2
    ⟨p,hp,fun q hq ↦ (he q p).mp (hmax hq)⟩
  exact fun q hq ↦ (he _ _).mpr (h hq)

theorem selector (s : IIDSample P N) :
    ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      Global x (rule x) := by
  obtain ⟨G,hG,hg⟩ := EMGNormalExponential.excluded s
  have hu : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := hG
  filter_upwards [regular s, outcome s, hu, highProbability_atTop P (eventually_gt_atTop 0)]
    with w hr ho hw hn
  let x := data s w.1 w.2
  have hchoice : Valid (rule x) ∧ best x (first x) ≤ adjusted x (decode (rule x)) ∧
      ∀ q ∈ domain, finite x q ≤ adjusted x (decode (rule x)) := by
    by_cases hsign : third x < 0
    · have ha : ¬ Attained x := fun h ↦ (ho.2.1.mp h) hsign
      rw [rule, ite_eq_left hsign, decode, ite_eq_left rfl]
      dsimp only
      rw [gaussian hn x (first x) hr.1]
      exact ⟨⟨hr.1,le_rfl,one_pos⟩,le_rfl,fun q hq ↦ (ho.2.2 ha).1 ⟨q,hq,rfl⟩⟩
    · have ha : Attained x := ho.2.1.mpr hsign
      obtain ⟨v,⟨q,hq,rfl⟩,hlt⟩ := hr.2.2.2 (ho.1.mp ha)
      have hm := rule_finite hn ha
      obtain ⟨hs,ht,ht1,he⟩ := recover (LeftEMGEdgeFull.smooth_spec x).1
      rw [rule, ite_eq_right hsign, decode, ite_eq_right ht.ne']
      dsimp only
      rw [← he, smooth]
      exact ⟨⟨hs,ht.le,ht1⟩,hlt.le.trans (hm hq),fun _ h ↦ hm h⟩
  refine ⟨hchoice.1,hn,?_⟩
  intro z hz
  apply (order hn x _ _).mp
  cases z with
  | gaussian m u =>
    have hs : 0 < u := hz
    rw [gaussian hn x m hs]
    exact (normal_le_best hr m hs).trans hchoice.2.1
  | smooth q => exact hchoice.2.2 q hz
  | hard e c =>
    apply le_trans ((order hn x _ _).mpr (hg _ _ hw hn e c hz.1 hz.2).le)
    rw [gaussian hn x 0 one_pos]
    exact (normal_le_best hr 0 one_pos).trans hchoice.2.1

omit [IsProbabilityMeasure P] in
theorem data_ae (s : IIDSample P N) (n : ℕ) : AEMeasurable (data s n) P :=
  aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable

theorem exists_global (s : IIDSample P N) :
    ∃ m : EstimatorSequence Ω Point, (∀ n, ∀ᵐ ω ∂P, m.estimate n ω = rule (data s n ω)) ∧
      ∀ᶠ w in highProbability P, Global (data s w.1 w.2) (m.estimate w.1 w.2) := by
  let X n := rule ∘ data s n
  have hx (n) : AEMeasurable (X n) P := (measurable_rule n).comp_aemeasurable (data_ae s n)
  let m : EstimatorSequence Ω Point := ⟨fun n ↦ (hx n).mk (X n),fun n ↦ (hx n).measurable_mk⟩
  have hm (n) : ∀ᵐ ω ∂P, m.estimate n ω = rule (data s n ω) := (hx n).ae_eq_mk.symm
  refine ⟨m,hm,?_⟩
  have h : ∀ᶠ w in highProbability P, m.estimate w.1 w.2 = rule (data s w.1 w.2) := by
    apply highProbability_iff.mpr
    exact tendsto_const_nhds.congr' (.of_forall fun n ↦ (ae_iff.mp (hm n)).symm)
  filter_upwards [selector s, h] with w hw he
  rw [he]
  exact hw

end Asymptotics.EMGNormalJoint
