module
public import Mathlib.Analysis.Calculus.Monotone
public import Mathlib.MeasureTheory.MeasurableSpace.MeasurablyGenerated
public import Mathlib.MeasureTheory.Measure.Prod
import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.Analysis.Calculus.Deriv.Mul
import Mathlib.Analysis.Calculus.Deriv.Comp

set_option linter.style.header false

/-! # Uniqueness by shifting a single mark

When one arrival moves between its neighbours the maximum is monotone.
At a differentiability point all touching trials therefore have the same
slope. We use the difference of two secants as a measurable witness. This
avoids assuming measurability of an uncountable union over active trials,
or continuity in the infinitely many other marks.

## Deviations

The law must admit an absolutely continuous variation along each mark line.
The optimal value must be finite and measurable and monotone on each line.
The result gives uniqueness if attained. Existence, the specific arrival law
and identification for individual kernels are separate obligations.
-/

@[expose] public section
open MeasureTheory Set Filter Topology
namespace Asymptotics.SmoothingUnique

noncomputable def step (n : ℕ) : ℝ := 1 / ((n : ℝ) + 1)

private theorem step_pos (n : ℕ) : 0 < step n := by unfold step; positivity

private theorem step_lim : Tendsto step atTop (𝓝 0) :=
  tendsto_one_div_add_atTop_nhds_zero_nat

noncomputable def sec (f : ℝ → ℝ) (h : ℝ) := h⁻¹ * (f h - f 0)

def Balanced (f : ℝ → ℝ) : Prop :=
  Tendsto (fun n ↦ sec f (step n) - sec f (-step n)) atTop (𝓝 0)

private theorem sec_limits {f : ℝ → ℝ} {a : ℝ} (h : HasDerivAt f a 0) :
    Tendsto (fun n ↦ sec f (step n)) atTop (𝓝 a) ∧
    Tendsto (fun n ↦ sec f (-step n)) atTop (𝓝 a) := by
  have hr : Tendsto step atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨step_lim, Eventually.of_forall step_pos⟩
  have hl : Tendsto (fun n ↦ -step n) atTop (𝓝[<] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨by simpa using step_lim.neg,
      Eventually.of_forall fun n ↦ neg_neg_of_pos (step_pos n)⟩
  constructor
  · simpa [Function.comp_def, sec, smul_eq_mul] using h.tendsto_slope_zero_right.comp hr
  · simpa [Function.comp_def, sec, smul_eq_mul] using h.tendsto_slope_zero_left.comp hl

theorem balanced_of_diff {f : ℝ → ℝ} (h : DifferentiableAt ℝ f 0) : Balanced f := by
  obtain ⟨hr,hl⟩ := sec_limits h.hasDerivAt
  simpa [Balanced] using hr.sub hl

/-- An active trial represented by its response to local variation of a mark. -/
def Touch (V : ℝ → ℝ) (a : ℝ) : Prop :=
  ∃ f : ℝ → ℝ, f 0 = V 0 ∧ f ≤ᶠ[𝓝 0] V ∧ HasDerivAt f a 0

private theorem slope_le {V : ℝ → ℝ} (h : Balanced V) {a b : ℝ}
    (ha : Touch V a) (hb : Touch V b) : a ≤ b := by
  obtain ⟨f,hf,hfV,hd⟩ := ha
  obtain ⟨g,hg,hgV,hd'⟩ := hb
  have hh := (sec_limits hd).1.sub (sec_limits hd').2
  apply sub_nonpos.mp
  apply le_of_tendsto_of_tendsto hh h
  have hl : Tendsto (fun n ↦ -step n) atTop (𝓝 0) := by simpa using step_lim.neg
  filter_upwards [step_lim.eventually hfV, hl.eventually hgV] with n hfn hgn
  unfold sec
  rw [hf,hg]
  exact sub_le_sub
    (mul_le_mul_of_nonneg_left (sub_le_sub hfn le_rfl) (inv_nonneg.mpr (step_pos n).le))
    (mul_le_mul_of_nonpos_left (sub_le_sub hgn le_rfl)
      (inv_nonpos.mpr (neg_nonpos.mpr (step_pos n).le)))

theorem Balanced.eq {V : ℝ → ℝ} (h : Balanced V) {a b : ℝ}
    (ha : Touch V a) (hb : Touch V b) : a = b :=
  le_antisymm (slope_le h ha hb) (slope_le h hb ha)

variable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}

theorem measurableSet_balanced (V : Ω → ℝ → ℝ) (hm : ∀ h, Measurable (fun x ↦ V x h)) :
    MeasurableSet {x | Balanced (V x)} := by
  apply measurableSet_tendsto (l := atTop) (𝓝 (0 : ℝ))
    (f := fun n x ↦ sec (V x) (step n) - sec (V x) (-step n))
  intro n
  exact (measurable_const.mul ((hm _).sub (hm 0))).sub
    (measurable_const.mul ((hm _).sub (hm 0)))

/-- A single shift direction. The transfer condition expresses absolute
continuity along that direction, allowing the other marks to be dependent. -/
structure Line (μ : Measure Ω) where
  shift : Ω → ℝ → Ω
  measurable_shift : ∀ h, Measurable fun x ↦ shift x h
  zero_shift : ∀ x, shift x 0 = x
  add_shift : ∀ x s t, shift (shift x s) t = shift x (s + t)
  good : Set Ω
  open_fiber : ∀ x ∈ good, IsOpen {t | shift x t ∈ good}
  transfer : ∀ S : Set Ω, MeasurableSet S →
    (∀ x ∈ good, ∀ᵐ t : ℝ ∂volume, shift x t ∈ good → shift x t ∈ S) →
    ∀ᵐ x ∂μ, x ∈ S

/-- One way to check the transfer condition is to parametrize a sample
by a base point and an absolutely continuous displacement. The parameter
measure can depend on the other marks through its density. -/
theorem transfer_of_ac {A : Type*} [MeasurableSpace A] {ν : Measure A}
    {G : Set Ω} {shift : Ω → ℝ → Ω} (base : A → Ω)
    (hb : ∀ᵐ a ∂ν, base a ∈ G) (hg : ∀ᵐ x ∂μ, x ∈ G) (hmG : MeasurableSet G)
    (hm : Measurable (fun p : A × ℝ ↦ shift (base p.1) p.2))
    (hac : μ ≪ (ν.prod volume).map (fun p : A × ℝ ↦ shift (base p.1) p.2))
    (S : Set Ω) (hS : MeasurableSet S)
    (h : ∀ x ∈ G, ∀ᵐ t : ℝ ∂volume, shift x t ∈ G → shift x t ∈ S) :
    ∀ᵐ x ∂μ, x ∈ S := by
  have he : ∀ᵐ x ∂μ, x ∈ Gᶜ ∪ S := by
    apply hac.ae_le
    have hset := hmG.compl.union hS
    apply (ae_map_iff hm.aemeasurable hset).mpr
    apply (Measure.ae_prod_iff_ae_ae (hset.preimage hm)).mpr
    filter_upwards [hb] with a ha
    filter_upwards [h (base a) ha] with t ht
    exact or_iff_not_imp_left.mpr (fun hm' ↦ ht (not_not.mp hm'))
  filter_upwards [he, hg] with x hx hxG using Or.resolve_left hx (fun hc ↦ hc hxG)

/-- Differentiate the envelope along one line, recording just the measurable
equality of its right and left secants in the limit. -/
theorem Line.ae_balanced (L : Line μ) {V : Ω → ℝ} (hm : Measurable V)
    (hmono : ∀ x ∈ L.good, MonotoneOn (fun t ↦ V (L.shift x t))
      {t | L.shift x t ∈ L.good}) :
    ∀ᵐ x ∂μ, Balanced (fun h ↦ V (L.shift x h)) := by
  apply L.transfer _ (measurableSet_balanced _ fun h ↦ hm.comp (L.measurable_shift h))
  intro x hx
  filter_upwards [(hmono x hx).ae_differentiableWithinAt_of_mem] with t ht hgood
  have hd := (ht hgood).differentiableAt ((L.open_fiber x hx).mem_nhds hgood)
  have h0 : DifferentiableAt ℝ (fun h : ℝ ↦ t + h) 0 := by fun_prop
  apply balanced_of_diff
  simp only [Function.comp_apply, L.add_shift]
  exact DifferentiableAt.comp 0 (f := fun h ↦ t + h) (g := fun u ↦ V (L.shift x u))
    (by simpa using hd) h0

variable {ι P : Type*} [Countable ι]

/-- Countably many lines suffice, even for an arbitrary trial space.
No need to take a union of exceptional sets over the trials. -/
theorem ae_unique (L : ι → Line μ) {V : Ω → ℝ} (hm : Measurable V)
    (hmono : ∀ i, ∀ x ∈ (L i).good, MonotoneOn (fun t ↦ V ((L i).shift x t))
      {t | (L i).shift x t ∈ (L i).good})
    (active : Ω → Set P) (score : Ω → P → ι → ℝ)
    (htouch : ∀ᵐ x ∂μ, ∀ p ∈ active x, ∀ i,
      Touch (fun h ↦ V ((L i).shift x h)) (score x p i))
    (hsep : ∀ᵐ x ∂μ, InjOn (score x) (active x)) :
    ∀ᵐ x ∂μ, (active x).Subsingleton := by
  have hall := ae_all_iff.mpr fun i ↦ (L i).ae_balanced hm (hmono i)
  filter_upwards [hall, htouch, hsep] with x hx ht hs
  intro p hp q hq
  exact hs hp hq (funext fun i ↦ (hx i).eq (ht p hp i) (ht q hq i))

section Smoothing

variable {J X : Type*} {h : X} {S : Set X}
  {F : Ω → X → ℝ} {V : Ω → ℝ}

/-- The kernel score is minus the derivative of the penalty. After translating
and rescaling, its values arbitrarily far out identify both parameters. -/
structure Penalty where
  loss : ℝ → ℝ
  score : ℝ → ℝ
  derivative : ∀ z, HasDerivAt loss (-score z) z
  positive : ∀ z, 0 < score z
  decreasing : Antitone loss
  identifies : ∀ {d e a b : ℝ}, 0 < a → 0 < b →
    ∀ u : ℕ → ℝ, Tendsto u atTop atTop →
    (∀ᶠ n in atTop, score ((u n - d) / a) / a = score ((u n - e) / b) / b) →
    d = e ∧ a = b

/-- Work with the hard fit already subtracted. The displacement and width
on the soft trials can have constraints, including a common centre. Only
the change from *one* perturbed mark is needed, regardless of the number
of terms in the criterion. -/
structure Experiment (μ : Measure Ω) (J : Type*) (h : X) (S : Set X)
    (F : Ω → X → ℝ) (V : Ω → ℝ) where
  line : J × ℕ → Line μ
  mark : Ω → J → ℕ → ℝ
  diverges : ∀ᵐ x ∂μ, ∀ j, Tendsto (mark x j) atTop atTop
  admissible : ∀ᵐ x ∂μ, ∀ i, x ∈ (line i).good
  kernel : J → Penalty
  r : J → ℝ
  r_pos : ∀ j, 0 < r j
  d : X → J → ℝ
  t : X → ℝ
  t_pos : ∀ p ∈ S, 0 < t p
  separate : h ∉ S
  injective : ∀ p ∈ S, ∀ q ∈ S, d p = d q → t p = t q → p = q
  measurable : Measurable V
  optimum : ∀ i, ∀ x ∈ (line i).good, IsLUB (F x '' insert h S) (V x)
  hard : ∀ i, ∀ x ∈ (line i).good, F x h = 0
  change : ∀ j n, ∀ x ∈ (line (j,n)).good, ∀ p ∈ S, ∀ u : ℝ,
    (line (j,n)).shift x u ∈ (line (j,n)).good →
    F ((line (j,n)).shift x u) p =
      (F x p + (kernel j).loss ((mark x j n - d p j) / (r j * t p))) -
        (kernel j).loss ((mark x j n + u - d p j) / (r j * t p))

namespace Experiment

variable (E : Experiment μ J h S F V)

/-- The envelope is monotone because each individual criterion is. -/
theorem mono (i : J × ℕ) (x : Ω) (hx : x ∈ (E.line i).good) :
    MonotoneOn (fun u ↦ V ((E.line i).shift x u))
      {u | (E.line i).shift x u ∈ (E.line i).good} := by
  rcases i with ⟨j,n⟩
  intro u hu v hv huv
  apply (E.optimum (j,n) _ hu).2
  rintro _ ⟨p,hp,rfl⟩
  apply le_trans _ ((E.optimum (j,n) _ hv).1 (mem_image_of_mem _ hp))
  rcases hp with rfl | hs
  · rw [E.hard _ _ hu, E.hard _ _ hv]
  rw [E.change j n x hx p hs u hu, E.change j n x hx p hs v hv]
  exact sub_le_sub le_rfl ((E.kernel j).decreasing
    (div_le_div_of_nonneg_right (sub_le_sub (add_le_add le_rfl huv) le_rfl)
      (mul_pos (E.r_pos j) (E.t_pos p hs)).le))

open scoped Classical in
noncomputable def markScore (x : Ω) (p : X) (i : J × ℕ) : ℝ :=
  if p = h then 0 else
    (E.kernel i.1).score ((E.mark x i.1 i.2 - E.d p i.1) / (E.r i.1 * E.t p)) /
      (E.r i.1 * E.t p)

theorem positive {p : X} (hp : p ∈ S) (x : Ω) (i : J × ℕ) : 0 < E.markScore x p i := by
  rw [markScore, ite_eq_right (show p ≠ h from fun e ↦ E.separate (e ▸ hp))]
  exact div_pos ((E.kernel _).positive _) (mul_pos (E.r_pos _) (E.t_pos p hp))

theorem score_inj [Nonempty J] {x : Ω} (hx : ∀ j, Tendsto (E.mark x j) atTop atTop) :
    InjOn (E.markScore x) (insert h S) := by
  obtain ⟨j₀⟩ := ‹Nonempty J›
  intro p hp q hq he
  rcases hp with rfl | hp
  · rcases hq with rfl | hq
    · rfl
    · have hp' := E.positive hq x (j₀,0)
      rw [← he,markScore,ite_eq_left rfl] at hp'
      exact (lt_irrefl _ hp').elim
  rcases hq with rfl | hq
  · have hp' := E.positive hp x (j₀,0)
    rw [he,markScore,ite_eq_left rfl] at hp'
    exact (lt_irrefl _ hp').elim
  have hid (j : J) : E.d p j = E.d q j ∧ E.r j * E.t p = E.r j * E.t q := by
    apply (E.kernel j).identifies (mul_pos (E.r_pos j) (E.t_pos p hp))
      (mul_pos (E.r_pos j) (E.t_pos q hq)) (E.mark x j) (hx j)
    apply Eventually.of_forall
    intro n
    have heq := congrFun he (j,n)
    rw [markScore,markScore,ite_eq_right (show p ≠ h from fun e ↦ E.separate (e ▸ hp)),
      ite_eq_right (show q ≠ h from fun e ↦ E.separate (e ▸ hq))] at heq
    exact heq
  exact E.injective p hp q hq (funext fun j ↦ (hid j).1)
    (mul_left_cancel₀ (E.r_pos j₀).ne' (hid j₀).2)

theorem touch {x : Ω} {p : X} (hp : p ∈ insert h S) (hw : IsMaxOn (F x) (insert h S) p)
    (i : J × ℕ) (hx : x ∈ (E.line i).good) :
    Touch (fun u ↦ V ((E.line i).shift x u)) (E.markScore x p i) := by
  let L := E.line i
  have h0 : L.shift x 0 ∈ L.good := by rw [L.zero_shift]; exact hx
  have hg : ∀ᶠ u in 𝓝 0, L.shift x u ∈ L.good := (L.open_fiber x hx).mem_nhds h0
  refine ⟨fun u ↦ F (L.shift x u) p, ?_, ?_, ?_⟩
  · change F (L.shift x 0) p = V (L.shift x 0)
    rw [L.zero_shift]
    apply le_antisymm ((E.optimum i x hx).1 (mem_image_of_mem _ hp))
    apply (E.optimum i x hx).2
    rintro _ ⟨q,hq,rfl⟩
    exact hw hq
  · filter_upwards [hg] with u hu
    exact (E.optimum i _ hu).1 (mem_image_of_mem _ hp)
  rcases hp with rfl | hp
  · rw [markScore,ite_eq_left rfl]
    apply (hasDerivAt_const (0 : ℝ) (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [hg] with u hu using E.hard i _ hu
  rw [markScore,ite_eq_right (show p ≠ h from fun e ↦ E.separate (e ▸ hp))]
  let d := E.d p i.1
  let a := E.r i.1 * E.t p
  let m := E.mark x i.1 i.2
  let k := E.kernel i.1
  have hz := (((hasDerivAt_id' (0 : ℝ)).const_add m).sub_const d).div_const a
  have hd := ((k.derivative ((m + 0 - d)/a)).comp 0 hz).const_sub
    (F x p + k.loss ((m - d)/a))
  rw [add_zero, neg_mul, neg_neg, ← mul_div_assoc, mul_one] at hd
  apply hd.congr_of_eventuallyEq
  filter_upwards [hg] with u hu using E.change i.1 i.2 x hx p hp u hu

include E in
/-- Simultaneous almost-sure uniqueness for all maximizing choices, including
exact exclusion of ties between the hard and smooth components. -/
theorem ae_smoothing_unique [Nonempty J] [Countable J] :
    ∀ᵐ x ∂μ, {p | p ∈ insert h S ∧ IsMaxOn (F x) (insert h S) p}.Subsingleton := by
  apply ae_unique E.line E.measurable E.mono _ E.markScore
  · filter_upwards [E.admissible] with x hx p hp i using E.touch hp.1 hp.2 i (hx i)
  · filter_upwards [E.diverges] with x hx using (E.score_inj hx).mono fun _ hp ↦ hp.1

end Experiment
end Smoothing
end Asymptotics.SmoothingUnique
