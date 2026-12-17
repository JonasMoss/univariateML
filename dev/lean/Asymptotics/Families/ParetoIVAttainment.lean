module

public import Asymptotics.Families.Disc2BurrGlobalRate
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Families.Disc2BurrMixedRate
import all UnivariateML.Family.BurrHeld

set_option linter.style.header false

/-! # Attainment on the sharp Pareto chart of Pareto IV

On the logarithmic excess scale we use rate, lower endpoint and
transition width. At zero width the endpoint density is inclusive.
A finite competitor can approximate any supported sharp likelihood,
including observations exactly at the endpoint. Thus confinement of
competitive positive-width fits yields attainment on the full chart.

## Deviations

The threshold is fixed, the scale and both shapes are free, and the
truth has exponential log excesses. This argument gives attainment
with probability tending to one on the chart in the Burr limit theorem.
It does not include the log-Weibull face as a separate parameter.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.ParetoIVAttainment
open Disc2BurrGlobalRate Disc2BurrMixedRate
open Burr (Chart)

local notation "sp" => UnivariateML.BurrHeld.softplus

def D : Set Chart := {p | 0 < p.1 ∧ 0 ≤ p.2.2}

def win {n : ℕ} (x : Fin n → ℝ) (q : Chart) : Prop :=
  admissible x q ∧ IsMaxOn (value x) {p | admissible x p} q

open Classical in
noncomputable def extended {n : ℕ} (x : Fin n → ℝ) (p : Chart) : EReal :=
  if admissible x p then (value x p : EReal) else ⊥

variable {n : ℕ} {x : Fin n → ℝ} {p : Chart}

theorem extended_eq (hp : admissible x p) : extended x p = value x p :=
  ite_eq_left hp

theorem extended_bot (hp : ¬admissible x p) : extended x p = ⊥ :=
  ite_eq_right hp

private noncomputable def base (z : (Fin n → ℝ) × Chart) : ℝ :=
  n * log z.2.1 - z.2.1 * (∑ i, z.1 i) + n * z.2.1 * z.2.2.1

private theorem smooth_value (x : Fin n → ℝ) (hp : 0 < p.2.2) :
    value x p = base (x,p) - (1 + p.1*p.2.2) * ∑ i, sp ((p.2.1-x i)/p.2.2) := by
  simp [value,base,edge,hp.ne',add_sub_assoc]

private theorem bound (hp : admissible x p) : value x p ≤ base (x,p) := by
  rcases hp.2.1.eq_or_lt with h | h
  · simp [value,base,h.symm]
  rw [smooth_value _ h]
  exact sub_le_self _ (mul_nonneg (by positivity [hp.1])
    (Finset.sum_nonneg fun _ _ ↦ BurrParetoEdge.softplus_nonneg _))

private theorem deficit (hp : admissible x p) (i : Fin n) :
    p.2.1 - x i ≤ (base (x,p) - value x p) * p.2.2 := by
  rcases hp.2.1.eq_or_lt with h | h
  · rw [← h,mul_zero]
    exact sub_nonpos.mpr (hp.2.2 h.symm i)
  rw [smooth_value _ h, sub_sub_cancel, ← div_le_iff₀ h]
  apply (BurrParetoEdge.softplus_ge _).trans
  have hs := Finset.single_le_sum (s := Finset.univ)
    (f := fun j ↦ sp ((p.2.1-x j)/p.2.2))
    (fun _ _ ↦ BurrParetoEdge.softplus_nonneg _) (Finset.mem_univ i)
  exact hs.trans (le_mul_of_one_le_left
    ((BurrParetoEdge.softplus_nonneg _).trans hs)
    (le_add_of_nonneg_right (mul_nonneg hp.1.le h.le)))

private theorem smooth_cont {z : (Fin n → ℝ) × Chart} (h : 0 < z.2.1) (hw : 0 < z.2.2.2) :
    ContinuousAt (fun y : (Fin n → ℝ) × Chart ↦ value y.1 y.2) z := by
  have hc : ContinuousAt (fun y : (Fin n → ℝ) × Chart ↦
      base y - (1 + y.2.1*y.2.2.2) * ∑ i, sp ((y.2.2.1-y.1 i)/y.2.2.2)) z := by
    unfold base UnivariateML.BurrHeld.softplus
    fun_prop (disch := first | exact h.ne' | exact hw.ne' | positivity)
  have hc' : Continuous (fun y : (Fin n → ℝ) × Chart ↦ y.2.2.2) := by fun_prop
  apply hc.congr_of_eventuallyEq
  filter_upwards [(hc'.tendsto z).eventually (lt_mem_nhds hw)] with y hy
  exact smooth_value y.1 hy

private theorem eventually_lt (z : (Fin n → ℝ) × Chart) (hz : z.2 ∈ D) {b : ℝ}
    (hb : extended z.1 z.2 < (b : EReal)) :
    ∀ᶠ y in 𝓝 z, admissible y.1 y.2 → value y.1 y.2 < b := by
  have hc : ContinuousAt base z := by unfold base; fun_prop (disch := exact hz.1.ne')
  rcases hz.2.eq_or_lt with hw | hw
  case inr =>
    rw [extended_eq ⟨hz.1,hw.le,fun he ↦ (hw.ne' he).elim⟩,EReal.coe_lt_coe_iff] at hb
    filter_upwards [(smooth_cont hz.1 hw).eventually (gt_mem_nhds hb)] with y hy _
    exact hy
  by_cases hs : ∀ i, z.2.2.1 ≤ z.1 i
  · rw [extended_eq ⟨hz.1,hz.2,fun _ ↦ hs⟩,EReal.coe_lt_coe_iff] at hb
    have hb' : base z < b := by simpa [value,base,hw.symm] using hb
    filter_upwards [hc.eventually (gt_mem_nhds hb')] with y hy hy'
    exact (bound hy').trans_lt hy
  push Not at hs
  obtain ⟨i,hi⟩ := hs
  let g (y : (Fin n → ℝ) × Chart) :=
    y.2.2.1 - y.1 i - (base y - b) * y.2.2.2
  have hg : ContinuousAt g z := by unfold g; fun_prop
  have hp : 0 < g z := by simpa [g,← hw] using (sub_pos.mpr hi)
  filter_upwards [hg.eventually (lt_mem_nhds hp)] with y hy hy'
  by_contra! h
  exact (sub_pos.mp hy).not_ge ((deficit hy' i).trans
    (mul_le_mul_of_nonneg_right (sub_le_sub_left h _) hy'.2.1))

theorem extended_usc (n : ℕ) :
    UpperSemicontinuousOn (Function.uncurry (extended (n := n))) (univ ×ˢ D) := by
  intro z hz b hb
  obtain ⟨r,hr,hrb⟩ := EReal.exists_between_coe_real hb
  filter_upwards [(eventually_lt z hz.2 hr).filter_mono nhdsWithin_le_nhds] with y hy
  apply lt_trans _ hrb
  change extended y.1 y.2 < (r : EReal)
  by_cases h : admissible y.1 y.2
  · rw [extended_eq h]
    exact EReal.coe_lt_coe_iff.mpr (hy h)
  rw [extended_bot h]
  exact EReal.bot_lt_coe _

private theorem softplus_left : Tendsto sp atBot (𝓝 0) := by
  unfold UnivariateML.BurrHeld.softplus
  have h := (tendsto_const_nhds (x := (1:ℝ))).add tendsto_exp_atBot
  simpa using h.log (by norm_num : (1:ℝ)+0 ≠ 0)

/-- Retreat the endpoint by one inverse unit and shrink the transition
width quadratically, recovering the full height at every contact. -/
theorem approach {A b : ℝ} (hx : ∀ i, b ≤ x i) :
    Tendsto (fun t : ℝ ↦ value x (A,b-t⁻¹,(t⁻¹)^2)) atTop (𝓝 (value x (A,b,0))) := by
  have hsp (i : Fin n) : Tendsto (fun t : ℝ ↦ sp ((b-t⁻¹-x i)/(t⁻¹)^2)) atTop (𝓝 0) := by
    apply softplus_left.comp
    apply tendsto_atBot_mono' atTop _ (tendsto_neg_atTop_atBot (G := ℝ))
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    calc
      _ ≤ (-t⁻¹)/(t⁻¹)^2 := by
        exact div_le_div_of_nonneg_right (by linarith [hx i]) (sq_nonneg _)
      _ = -t := by field_simp
  have hsum := tendsto_finsetSum Finset.univ (fun i _ ↦ hsp i)
  have h := (tendsto_const_nhds (x := (n:ℝ) * log A - A * ∑ i, x i)).add
    (((tendsto_inv_atTop_zero.const_sub b).const_mul (n*A)).sub
      ((((tendsto_inv_atTop_zero.pow 2).const_mul A).const_add 1).mul hsum))
  simp only [sub_zero,Finset.sum_const_zero,mul_zero] at h
  simp only [value,ite_true]
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
  rw [ite_eq_right (show (t⁻¹)^2 ≠ 0 by positivity)]
  rfl

theorem win_of_finite (hp : admissible x p)
    (h : ∀ A > 0, ∀ b : ℝ, ∀ w > 0, value x (A,b,w) ≤ value x p) : win x p := by
  refine ⟨hp,isMaxOn_iff.mpr ?_⟩
  rintro ⟨A,b,w⟩ hq
  change admissible x (A,b,w) at hq
  rcases (show 0 ≤ w from hq.2.1).eq_or_lt with hw | hw
  · subst w
    apply le_of_tendsto (approach (A := A) (hq.2.2 rfl))
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    exact h A hq.1 _ _ (by positivity)
  exact h _ hq.1 _ _ hw

private theorem extended_admissible {q : Chart} (hp : admissible x p)
    (h : extended x p ≤ extended x q) : admissible x q := by
  by_contra hn
  rw [extended_eq hp,extended_bot hn] at h
  exact (EReal.bot_lt_coe _).not_ge h

theorem win.max (hw : win x p) : IsMaxOn (extended x) D p := by
  apply isMaxOn_iff.mpr
  intro q _
  by_cases h : admissible x q
  · rw [extended_eq hw.1,extended_eq h]
    exact EReal.coe_le_coe_iff.mpr (hw.2 h)
  rw [extended_bot h]
  exact bot_le

theorem win_of_max (hm : IsMaxOn (extended x) D p) : win x p := by
  have hq : admissible x (1,0,1) := ⟨one_pos,zero_le_one,fun h ↦ (one_ne_zero h).elim⟩
  have ha := extended_admissible hq (hm (show (1,0,1) ∈ D from ⟨one_pos,zero_le_one⟩))
  refine ⟨ha,isMaxOn_iff.mpr fun q h ↦ ?_⟩
  have h' := hm (show q ∈ D from ⟨h.1,h.2.1⟩)
  change extended x q ≤ extended x p at h'
  rw [extended_eq ha,extended_eq h] at h'
  exact EReal.coe_le_coe_iff.mp h'

/-- A compact box containing the sharp benchmark and every finite
challenger suffices for global attainment. -/
theorem attained_of_compact {K : Set Chart} (hK : IsCompact K) (hsub : K ⊆ D)
    (hp : admissible x p) (hmem : p ∈ K)
    (h : ∀ A > 0, ∀ b : ℝ, ∀ w > 0, value x p ≤ value x (A,b,w) → (A,b,w) ∈ K) :
    ∃ q, win x q := by
  obtain ⟨f,_,hf⟩ := exists_measurable_extended_argmax hK ⟨p,hmem⟩ (F := extended (n := n))
    ((extended_usc n).mono (fun _ hy ↦ ⟨hy.1,hsub hy.2⟩))
  have hq := extended_admissible hp ((hf x).2 hmem)
  refine ⟨f x,win_of_finite hq ?_⟩
  intro A hA b w hw
  rcases le_total (value x (A,b,w)) (value x p) with hlo | hhi
  · have hb := (hf x).2 hmem
    change extended x p ≤ extended x (f x) at hb
    rw [extended_eq hp,extended_eq hq] at hb
    exact hlo.trans (EReal.coe_le_coe_iff.mp hb)
  · have hb := (hf x).2 (h A hA b w hw hhi)
    change extended x (A,b,w) ≤ extended x (f x) at hb
    rw [extended_eq ⟨hA,hw.le,fun h ↦ (hw.ne' h).elim⟩,extended_eq hq] at hb
    exact EReal.coe_le_coe_iff.mp hb

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem attained_whp (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ q, win (fun i : Fin n ↦ s.obs i.val ω) q}) atTop (𝓝 0) := by
  obtain ⟨G,hG,hnear⟩ := Disc2BurrGlobalCollar.finite_competitors_near ha s (half_pos ha)
  let K := Icc (a/2) (a + a/2) ×ˢ Icc (-(a/2)) (a/2) ×ˢ Icc 0 (a/2)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hs : K ⊆ D := fun _ h ↦ ⟨(half_pos ha).trans_le h.1.1,h.2.2.1⟩
  have hm : (a,0,0) ∈ K := by
    simp [K]
    grind
  have hp : ∀ᵐ ω ∂P, ∀ i, 0 ≤ s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0 ≤ d))).mpr
      (PowerLayerWidthBounds.exp_support ha)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono_ae
  filter_upwards [hp] with ω hω hbad hgood
  let x : Fin n → ℝ := fun i ↦ s.obs i.val ω
  have had : admissible x (a,0,0) := ⟨ha,le_rfl,fun _ i ↦ hω _⟩
  apply hbad
  apply attained_of_compact hK hs had hm
  intro A hA b w hw h
  have he : value x (a,0,0) = ∑ i, (log a - a*x i) := by
    simp [value,Finset.sum_sub_distrib,Finset.sum_const,← Finset.mul_sum]
  rw [he,value_finite x hA hw] at h
  have hq := hnear n ω hn hgood _ (BurrParetoEdge.chart_mem hA hw) h
  have heq : (BurrParetoEdge.chart A b w).1 * (BurrParetoEdge.chart A b w).2.1 = A := by
    unfold BurrParetoEdge.chart
    dsimp
    field_simp
  rw [heq] at hq
  have hb : |b| < a/2 := hq.2.1
  have hw' : w < a/2 := by simpa [BurrParetoEdge.chart] using hq.2.2
  have hA' := abs_lt.mp hq.1
  exact ⟨⟨by dsimp; linarith [hA'.1],by dsimp; linarith [hA'.2]⟩,abs_le.mp hb.le,hw.le,hw'.le⟩

theorem win_iff_finite : win x p ↔
    ∀ A > 0, ∀ b : ℝ, ∀ w > 0, (value x (A,b,w) : EReal) ≤ extended x p := by
  constructor
  · intro hw A hA b w h
    rw [extended_eq hw.1]
    exact EReal.coe_le_coe_iff.mpr (hw.2
      (show admissible x (A,b,w) from ⟨hA,h.le,fun e ↦ (h.ne' e).elim⟩))
  intro hm
  have hp : admissible x p := by
    by_contra hbad
    have h := hm 1 one_pos 0 1 one_pos
    rw [extended_bot hbad] at h
    exact (EReal.bot_lt_coe _).not_ge h
  rw [extended_eq hp] at hm
  exact win_of_finite hp fun A hA b w hw ↦ EReal.coe_le_coe_iff.mp (hm A hA b w hw)

theorem win_measurable (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × Chart | win z.1 z.2} := by
  let S : Set ((Fin n → ℝ) × Chart) := univ ×ˢ D
  have hS : MeasurableSet S := MeasurableSet.univ.prod
    ((measurableSet_lt measurable_const measurable_fst).inter
      (measurableSet_le measurable_const measurable_snd.snd))
  let F (z : S) := extended z.val.1 z.val.2
  have hu : UpperSemicontinuous F := upperSemicontinuousOn_iff_restrict.mpr (extended_usc n)
  have hclosed : IsClosed {z : S | win z.val.1 z.val.2} := by
    rw [← isOpen_compl_iff,isOpen_iff_mem_nhds]
    intro z hz
    have hbad : ¬win z.val.1 z.val.2 := hz
    rw [win_iff_finite] at hbad
    push Not at hbad
    obtain ⟨A,hA,b,w,hw,hlt⟩ := hbad
    let q := (A,b,w)
    have hc : ContinuousAt (fun y : S ↦ value y.val.1 q) z := by
      exact (smooth_cont (z := (z.val.1,q)) hA hw).comp
        (f := fun y : S ↦ (y.val.1,q)) (by fun_prop)
    obtain ⟨r,hr,hr'⟩ := EReal.exists_between_coe_real hlt
    have hf : ∀ᶠ y in 𝓝 z, F y < (r : EReal) := hu z _ hr
    filter_upwards [hf,hc.eventually (lt_mem_nhds (EReal.coe_lt_coe_iff.mp hr'))]
      with y hy hy' h
    exact (hy.trans (EReal.coe_lt_coe_iff.mpr hy')).not_ge
      (win_iff_finite.mp h A hA b w hw)
  convert (MeasurableEmbedding.subtype_coe hS).measurableSet_image.mpr
    hclosed.measurableSet using 1
  ext z
  constructor
  · intro hz
    exact ⟨⟨z,mem_univ _,hz.1.1,hz.1.2.1⟩,hz,rfl⟩
  · rintro ⟨z,hz,rfl⟩
    exact hz

def preferred (hard : Bool) (p : Chart) : Prop :=
  if hard then p.2.2 = 0 else 0 < p.2.2

private theorem candidate {S : Set Chart} (hS : IsLocallyClosed S) (hne : S.Nonempty)
    (hsub : S ⊆ D) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Chart, Measurable f ∧ ∀ x,
      f x ∈ S ∧ ((∃ q, win x q ∧ q ∈ S) ↔ win x (f x)) := by
  let := hS.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained hσ hne (F := extended (n := n))
    (fun K hk _ _ ↦ (extended_usc n).mono (fun _ h ↦ ⟨h.1,hsub (hk h.2)⟩))
  refine ⟨f,hf,fun x ↦ ⟨(hm x).1,?_,fun hw ↦ ⟨_,hw,(hm x).1⟩⟩⟩
  rintro ⟨q,hw,hq⟩
  have h := (hm x).2 ⟨q,hq,isMaxOn_iff.mpr fun p hp ↦ hw.max (hsub hp)⟩
  exact win_of_max (isMaxOn_iff.mpr fun p hp ↦ (isMaxOn_iff.mp hw.max p hp).trans (h hq))

private theorem domain_locallyClosed : IsLocallyClosed D :=
  (isOpen_lt continuous_const continuous_fst).isLocallyClosed.inter
    (isClosed_le continuous_const continuous_snd.snd).isLocallyClosed

theorem preferred_candidate (hard : Bool) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Chart, Measurable f ∧ ∀ x, preferred hard (f x) ∧
      ((∃ q, win x q ∧ preferred hard q) ↔ win x (f x)) := by
  let S := {q ∈ D | preferred hard q}
  have hP : IsLocallyClosed {q | preferred hard q} := by
    cases hard
    · exact (isOpen_lt continuous_const continuous_snd.snd).isLocallyClosed
    · exact (isClosed_eq continuous_snd.snd continuous_const).isLocallyClosed
  have hne : S.Nonempty := by
    cases hard
    · exact ⟨(1,0,1),by norm_num [S,preferred,D]⟩
    · exact ⟨(1,0,0),by norm_num [S,preferred,D]⟩
  obtain ⟨f,hf,hw⟩ := candidate (domain_locallyClosed.inter hP) hne
    (show S ⊆ D from fun _ h ↦ h.1) n
  refine ⟨f,hf,fun x ↦ ⟨(hw x).1.2,?_,fun h ↦ ⟨_,h,(hw x).1.2⟩⟩⟩
  rintro ⟨q,hq,hp⟩
  exact (hw x).2.mp ⟨q,hq,⟨hq.1.1,hq.1.2.1⟩,hp⟩

theorem preferred_measurable (hard : Bool) (n : ℕ) :
    MeasurableSet {x : Fin n → ℝ | ∃ q, win x q ∧ preferred hard q} := by
  obtain ⟨f,hf,hw⟩ := preferred_candidate hard n
  simp_rw [(hw _).2]
  exact (win_measurable n).preimage (measurable_id.prodMk hf)

/-- A single data-based rule for every true rate. In a tie it chooses
the requested side whenever a global maximizer there exists. -/
theorem prefer_rule (hard : Bool) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Chart, Measurable f ∧ ∀ x, (∃ q, win x q) →
      win x (f x) ∧ ((∃ q, win x q ∧ preferred hard q) ↔ preferred hard (f x)) := by
  classical
  obtain ⟨f,hf,hf'⟩ := preferred_candidate hard n
  obtain ⟨g,hg,hg'⟩ := candidate domain_locallyClosed
    ⟨(1,0,0),one_pos,le_rfl⟩ (Subset.refl D) n
  let W := {x | win x (f x)}
  have hW : MeasurableSet W := (win_measurable n).preimage (measurable_id.prodMk hf)
  refine ⟨W.piecewise f g,Measurable.piecewise hW hf hg,?_⟩
  rintro x ⟨q,hq⟩
  by_cases h : x ∈ W
  · rw [piecewise_eq_of_mem _ _ _ h]
    exact ⟨h,iff_of_true ((hf' x).2.mpr h) (hf' x).1⟩
  rw [piecewise_eq_of_notMem _ _ _ h]
  have hw := (hg' x).2.mp ⟨q,hq,hq.1.1,hq.1.2.1⟩
  exact ⟨hw,fun h' ↦ (h ((hf' x).2.mp h')).elim,fun h' ↦ ⟨_,hw,h'⟩⟩

theorem exists_prefer (hard : Bool) (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ e : EstimatorSequence Ω Chart, Tendsto (fun n ↦ P {ω | ¬ (fitEvent s e n ω ∧
      ((∃ q, win (fun i : Fin n ↦ s.obs i.val ω) q ∧ preferred hard q) ↔
        preferred hard (e.estimate n ω)))}) atTop (𝓝 0) := by
  choose f hf hw using prefer_rule hard
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let e : EstimatorSequence Ω Chart :=
    ⟨fun n ω ↦ f n (fun i ↦ obs i ω),
      fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩
  refine ⟨e,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (attained_whp ha s)
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono_ae ?_
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω hbad h
  apply hbad
  unfold fitEvent
  simp_rw [hω] at h ⊢
  exact hw n _ h

theorem exists_global (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    ∃ e : EstimatorSequence Ω Chart,
      Tendsto (fun n ↦ P {ω | ¬ fitEvent s e n ω}) atTop (𝓝 0) := by
  obtain ⟨e,he⟩ := exists_prefer true ha s
  refine ⟨e,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun _ ↦ measure_mono fun _ hbad h ↦ hbad h.1

#print axioms attained_whp
#print axioms preferred_measurable
#print axioms exists_prefer
#print axioms exists_global

end Asymptotics.ParetoIVAttainment
end
