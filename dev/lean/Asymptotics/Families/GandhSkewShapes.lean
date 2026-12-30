module

public import Asymptotics.Families.GandhSkewCompact
public import UnivariateML.Family.GandhSkewEnvelope
import all Asymptotics.Families.GandhTailConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global consistency for fitting Tukey skew and tail at a held median and scale

With both shapes free, a uniform bound on individual log densities
need not be integrable near the median. A fixed fraction of observations
on the opposite side pays for the spike. The strong law on the two sides
then excludes every competitor outside a fixed rectangle.

## Deviations

The median and scale are held at the truth. The tail may be held
or free on any closed subset of the nonnegative half-line. This argument
includes h = 0 and uses the zero density outside the support.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory UnivariateML GQuantile
open Asymptotics.GandhTail
open scoped ENNReal Matrix

namespace Asymptotics.GandhSkew

noncomputable section

variable {n : ℕ} {x : ℝ}

open UnivariateML.GandhSkew

variable {p q : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def mark (E : Set ℝ) := E.indicator (1 : ℝ → ℝ)

theorem mark_mass (hp : p ∈ domain) {E : Set ℝ} (hE : MeasurableSet E)
    {a b : ℝ} (ha : a < b) (hs : ∀ z ∈ Ioc a b, quantile p z ∈ E) :
    0 < ∫ x, mark E x ∂ν p := by
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  rw [mark,integral_indicator_one hE,measureReal_def]
  apply ENNReal.toReal_pos _ (measure_ne_top _ _)
  change (gaussianReal 0 1).map (Q p.2 p.1) E ≠ 0
  rw [Measure.map_apply (Q_cont _ _).measurable hE]
  intro hz
  have hu := measure_mono_null (show Ioc a b ⊆ Q p.2 p.1 ⁻¹' E from hs) hz
  have hv := gaussianReal_absolutelyContinuous' 0 one_ne_zero hu
  rw [Real.volume_Ioc, ENNReal.ofReal_eq_zero] at hv
  linarith

omit [IsProbabilityMeasure P] in
theorem sides (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    ∃ d a : ℝ, 0 < d ∧ 0 < a ∧ ∃ L R : Set ℝ,
      (∀ x ∈ L, x - p.1.1.1 ≤ -d) ∧ (∀ x ∈ R, d ≤ x - p.1.1.1) ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
        a ≤ empiricalMean s (mark L) n ω ∧ a ≤ empiricalMean s (mark R) n ω := by
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  let F := quantile p
  have hi : StrictMono F := mono (p := p.1) hp p.2
  have h₀ : F 0 = p.1.1.1 := by simp [F,quantile,Q,forward,(Gandh.regular p.2).center]
  let L := Iic (F (-1))
  let R := Ici (F 1)
  have hl := mark_mass hp (E := L) measurableSet_Iic (by norm_num : (-2:ℝ) < -1)
    (fun _ hz ↦ hi.monotone hz.2)
  have hr := mark_mass hp (E := R) measurableSet_Ici (by norm_num : (1:ℝ) < 2)
    (fun _ hz ↦ hi.monotone hz.1.le)
  let d := min (p.1.1.1 - F (-1)) (F 1 - p.1.1.1)
  have hd : 0 < d := lt_min
    (sub_pos.mpr ((hi (by norm_num : (-1:ℝ) < 0)).trans_eq h₀))
    (sub_pos.mpr (h₀.symm.trans_lt (hi zero_lt_one)))
  obtain ⟨a,ha,he⟩ := exists_between (lt_min hl hr)
  refine ⟨d,a,hd,ha,L,R,?_,?_,?_⟩
  · intro x hx
    change x ≤ F (-1) at hx
    have h : d ≤ p.1.1.1 - F (-1) := min_le_left _ _
    linarith
  · intro x hx
    change F 1 ≤ x at hx
    have h : d ≤ F 1 - p.1.1.1 := min_le_right _ _
    linarith
  have ht (E : Set ℝ) (hE : MeasurableSet E) := s.empiricalMean_tendsto_ae
    (f := mark E) (measurable_const.indicator hE) ((integrable_const (1:ℝ)).indicator hE)
  filter_upwards [ht L measurableSet_Iic,ht R measurableSet_Ici] with ω h₁ h₂
  exact ((h₁.eventually (lt_mem_nhds (he.trans_le (min_le_left _ _)))).and
    (h₂.eventually (lt_mem_nhds (he.trans_le (min_le_right _ _))))).mono
    fun _ h ↦ ⟨h.1.le,h.2.le⟩

def excess (p : P4) (a x : ℝ) :=
  budget p.1.1.2 a + 2 * (Icc (-1+p.1.1.1) (1+p.1.1.1)).indicator
    (fun y ↦ |log (y-p.1.1.1)|) x - log (f x p)

theorem excess_bound (hp : p ∈ domain) (s : IIDSample P (ν p)) {a : ℝ} (ha : 0 < a) :
    ∃ R : ℝ, 0 < R ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop, empiricalMean s (excess p a) n ω < R * a := by
  let _ : IsProbabilityMeasure (μ p.2 p.1) := prob (p := p.1) hp p.2
  have hi : Integrable (excess p a) (ν p) :=
    ((integrable_const (budget p.1.1.2 a)).add ((GandhTail.integrable_dip (p := p.1) hp p.2
      p.1.1.1).const_mul 2)).sub (entropy (p := p.1) hp p.2)
  have hm : Measurable (excess p a) := by
    have hm' : Measurable (GandhTail.dip p.1.1.1) :=
      ((measurable_log.comp (measurable_id.sub_const p.1.1.1)).norm).indicator measurableSet_Icc
    have hb : Measurable (fun _ : ℝ ↦ budget p.1.1.2 a) := measurable_const
    exact (hb.add (hm'.const_mul (2:ℝ))).sub
      (cont_x (p := p.1) hp p.2).measurable.log
  obtain ⟨R,h⟩ := exists_gt (max 0 ((∫ x, excess p a x ∂ν p) / a))
  refine ⟨R,(max_lt_iff.mp h).1,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
  exact hω.eventually (gt_mem_nhds ((div_lt_iff₀ ha).mp (max_lt_iff.mp h).2))

def held (p : P4) : Set P4 := {q | q.1.1 = p.1.1}

theorem off_center (hp : p ∈ domain) (hq : q ∈ domain) (hh : q ∈ held p)
    (he : x ≠ p.1.1.1) (hf : 0 < f x q) {a d R : ℝ} (ha : 0 < a) (hd : 0 < d)
    (ho : radius p.1.1.2 d R < |q.2| ∨ radius p.1.1.2 d R < q.1.2)
    {E : Set ℝ} (hE : x ∈ E → d ≤ |x - p.1.1.1| ∧ q.2 * (x - p.1.1.1) ≤ 0) :
    log (f x q) - log (f x p) ≤ excess p a x + a*toll q.2 q.1.2 a -
      (R + toll q.2 q.1.2 a) * mark E x := by
  have hs : 0 < p.1.1.2 := hp.1
  have ht : 0 ≤ q.1.2 := hq.2
  have hm : q.1.1 = p.1.1 := hh
  obtain ⟨z,hz⟩ := (pos_iff q.2 x q.1).mp hf
  have hlog : log (f x q) = score (Gandh.shape q.2) p.1.1.2 q.1.2 z := by
    rw [f,← hz,pdf_eq (p := q.1) hq,log_exp,hm]
  unfold Q at hz
  rw [hm] at hz
  have hD : UnivariateML.GandhSkew.dip p.1.1.1 x ≤ GandhTail.dip p.1.1.1 x := by
    refine max_le ?_ (GandhTail.dip_upper x _)
    unfold GandhTail.dip
    by_cases hx : x ∈ Icc (-1+p.1.1.1) (1+p.1.1.1)
    · rw [indicator_of_mem hx]
      exact abs_nonneg _
    rw [indicator_of_notMem hx]
  rw [hlog,excess,mark]
  unfold GandhTail.dip at hD
  by_cases h : x ∈ E
  · rw [indicator_of_mem h,Pi.one_apply]
    linarith [outside ha hs ht hz hd (hE h).1 (hE h).2 ho,mul_nonneg ha.le (toll_nn q.2 ht ha)]
  rw [indicator_of_notMem h]
  linarith [uniform ha hs ht hz he]

omit [IsProbabilityMeasure P] in
theorem average {s : IIDSample P (ν p)} {a R t : ℝ} {ω : Ω}
    {E : Set ℝ} (hn : 0 < n) (ht : 0 ≤ t) (hr : 0 < R)
    (h₁ : a ≤ empiricalMean s (mark E) n ω)
    (h₂ : empiricalMean s (excess p a) n ω < R * a)
    (hp : ∀ i, 0 < f (s.obs i ω) p)
    (hq : likelihood n (StrongCriterion.data s n ω) p ≤ likelihood n (StrongCriterion.data s n ω) q)
    (hb : ∀ i : Fin n, log (f (s.obs i ω) q) - log (f (s.obs i ω) p) ≤
      excess p a (s.obs i ω) + a*t - (R+t)*mark E (s.obs i ω)) : False := by
  have hpos := prod_pos (x := StrongCriterion.data s n ω) (p := p) (fun i ↦ hp i)
  have hpos' := feasible (hpos.trans_le hq)
  have hlog := log_le_log hpos hq
  rw [likelihood,likelihood,Real.log_prod (fun i : Fin n ↦ fun _ ↦
    (show 0 < f (StrongCriterion.data s n ω i) p from hp i).ne'),
    Real.log_prod (fun i _ ↦ (hpos' i).ne')] at hlog
  have hs := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hb i
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_add_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hs
  have hnon : 0 ≤ (∑ i : Fin n, excess p a (s.obs i ω)) + n*(a*t) -
      (R+t)*(∑ i : Fin n, mark E (s.obs i ω)) := (sub_nonneg.mpr hlog).trans hs
  simp only [empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range] at h₁ h₂
  rw [← div_eq_inv_mul,le_div_iff₀ (by positivity)] at h₁
  rw [← div_eq_inv_mul,div_lt_iff₀ (by positivity)] at h₂
  linarith [mul_le_mul_of_nonneg_left h₁ (add_nonneg hr.le ht)]

theorem tight (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    ∃ M : ℝ, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ domain ∩ held p, M < |q.2| ∨ M < q.1.2 →
      likelihood n (StrongCriterion.data s n ω) q <
        likelihood n (StrongCriterion.data s n ω) p := by
  obtain ⟨d,a,hd,ha,L,U,hL,hU,hside⟩ := sides hp s
  obtain ⟨R,hR,hb⟩ := excess_bound hp s ha
  refine ⟨radius p.1.1.2 d R,?_⟩
  filter_upwards [hside,hb,ordinary hp s] with ω hω hh hobs
  filter_upwards [hω,hh,eventually_gt_atTop 0] with n h₁ h₂ hn q hq hm
  by_contra! hbad
  have hf := feasible ((prod_pos (p := p) (x := StrongCriterion.data s n ω)
    (fun i ↦ (hobs i).1)).trans_le hbad)
  have ht := toll_nn q.2 (show 0 ≤ q.1.2 from hq.1.2) ha
  rcases le_total 0 q.2 with hg|hg
  · apply average hn ht hR h₁.1 h₂ (fun i ↦ (hobs i).1) hbad
    intro i
    refine off_center hp hq.1 hq.2 (hobs i).2 (hf i) ha hd hm ?_
    intro hi
    have hx := hL _ hi
    exact ⟨by linarith [neg_le_abs (s.obs i ω - p.1.1.1)],
      mul_nonpos_of_nonneg_of_nonpos hg (by linarith)⟩
  · apply average hn ht hR h₁.2 h₂ (fun i ↦ (hobs i).1) hbad
    intro i
    refine off_center hp hq.1 hq.2 (hobs i).2 (hf i) ha hd hm ?_
    intro hi
    have hx := hU _ hi
    exact ⟨hx.trans (le_abs_self _),mul_nonpos_of_nonpos_of_nonneg hg (hd.le.trans hx)⟩

theorem exclusion (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    StrongCriterion.Exclusion s likelihood (domain ∩ held p) p := by
  obtain ⟨M,hM⟩ := tight hp s
  intro ε hε
  let B := (({p.1.1} : Set (ℝ × ℝ)) ×ˢ Icc 0 M) ×ˢ Icc (-M) M
  have hc : IsCompact B := (isCompact_singleton.prod isCompact_Icc).prod isCompact_Icc
  have hd : B ⊆ domain := by
    intro q hq
    have he : q.1.1 = p.1.1 := hq.1.1
    exact ⟨by rw [he]; exact hp.1,hq.1.2.1⟩
  let K := B ∩ {q | ε ≤ dist q p}
  have hk : IsCompact K := hc.inter_right (isClosed_le continuous_const
    (continuous_id.dist continuous_const))
  have hn : p ∉ K := by
    intro h
    have he : ε ≤ dist p p := h.2
    rw [dist_self] at he
    exact hε.not_ge he
  filter_upwards [hM,compact hp s hk (inter_subset_left.trans hd) hn] with ω ht hu
  filter_upwards [ht,hu] with n ho hi q hq he
  rcases lt_or_ge M |q.2| with hg|hg
  · exact ho q hq (Or.inl hg)
  rcases lt_or_ge M q.1.2 with hh|hh
  · exact ho q hq (Or.inr hh)
  exact hi q ⟨⟨⟨hq.2,hq.1.2,hh⟩,abs_le.mp hg⟩,he⟩

def allowed (p : P4) (T : Set ℝ) : Set P4 :=
  domain ∩ held p ∩ {q | q.1.2 ∈ T}

variable {T : Set ℝ}

theorem closed (hp : p ∈ domain) (ht : IsClosed T) : IsClosed (allowed p T) := by
  have he : allowed p T = {q : P4 | q.1.1 = p.1.1} ∩
      {q : P4 | 0 ≤ q.1.2} ∩ {q : P4 | q.1.2 ∈ T} := by
    ext q
    constructor
    · exact fun h ↦ ⟨⟨h.1.2,h.1.1.2⟩,h.2⟩
    intro h
    have ha : 0 < q.1.1.2 := by rw [h.1.1]; exact hp.1
    exact ⟨⟨⟨ha,h.1.2⟩,h.1.1⟩,h.2⟩
  rw [he]
  exact ((isClosed_eq (by fun_prop) continuous_const).inter
    (isClosed_le continuous_const (by fun_prop))).inter (ht.preimage (by fun_prop))

theorem model (hp : p ∈ domain) (ht : IsClosed T) :
    StrongCriterion.Model univ (allowed p T) likelihood := by
  refine ⟨isOpen_univ,closed hp ht,?_⟩
  intro n
  apply continuousOn_finsetProd
  intro i _
  exact joint.comp (f := fun z : (Fin n → ℝ) × P4 ↦ (z.1 i,z.2))
    (by fun_prop) fun _ hz ↦ ⟨trivial,hz.2.2.1.1⟩

theorem exclude_allowed (hp : p ∈ domain) (s : IIDSample P (ν p)) (T : Set ℝ) :
    StrongCriterion.Exclusion s likelihood (univ ∩ allowed p T) p := by
  intro ε he
  filter_upwards [exclusion hp s ε he] with ω hw
  exact hw.mono fun _ hn q hq ↦ hn q hq.2.1

theorem consistent (hp : p ∈ domain) (s : IIDSample P (ν p))
    (ht : IsClosed T) (h : p.1.2 ∈ T) (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (allowed p T) m) :
    Consistent P m.estimate p := by
  rw [← univ_inter (allowed p T)] at hm
  exact StrongCriterion.consistent (model hp ht) ⟨trivial,⟨hp,rfl⟩,h⟩ s
    (exclude_allowed hp s T) m hm

theorem selection (hp : p ∈ domain) (s : IIDSample P (ν p)) (ht : IsClosed T) (h : p.1.2 ∈ T) :
    ∃ m : EstimatorSequence Ω P4,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ allowed p T ∧
        IsMaxOn (likelihood n (StrongCriterion.data s n ω)) (allowed p T) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      StrongCriterion.Maximizes s likelihood (allowed p T) m ∧ Consistent P m.estimate p := by
  simpa only [univ_inter] using StrongCriterion.selection (model hp ht)
    (p := p) ⟨trivial,⟨hp,rfl⟩,h⟩ s (exclude_allowed hp s T)

end
end Asymptotics.GandhSkew
end
