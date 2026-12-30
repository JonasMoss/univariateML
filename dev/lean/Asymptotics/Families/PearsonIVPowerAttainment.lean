module

public import Asymptotics.Families.PearsonIVPowerCompact
public import Asymptotics.Families.PearsonIVPowerFloor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite attainment for Pearson IV with both scale and power free

The four masks differ in the allowed locations, skews, powers and
Gaussian means. Compare the score of a finite candidate with every
accessible Gaussian, inverse gamma and critical collapse limit. If a
candidate is beaten, the superior level has bounded power and is
compact in the skew chart.

## Deviations

This result is variational and allows a finite candidate tying
a limiting likelihood. It supplies no numerical equality test and
no uniqueness claim. The free-location fits enforce m ≥ 1.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {n : ℕ} {x : Fin n → ℝ} {B : ℝ} {U : Set ℝ}
variable {A C J : Set ℝ} {f : ℝ → ℝ} {b a v ν : ℝ}

def domain (A C J : Set ℝ) :=
  {p : V | p ∈ proper ∧ p 2 ∈ A ∧ p 0 ∈ C ∧ p 3 ∈ J}

def attained (x : Fin n → ℝ) (A C J : Set ℝ) : Prop :=
  ∃ p ∈ domain A C J, IsMaxOn (value x) (domain A C J) p

def freeOffset (m : ℝ) := 1 / (2*m)

/-- A, C, J and U are the powers, locations, skews and limiting
Gaussian means. The last parameter sets the central offset. -/
inductive Mask : Set ℝ → Set ℝ → Set ℝ → Set ℝ → (ℝ → ℝ) → Prop
  | both (t ν : ℝ) : Mask (Ioi (1/2)) {t} {ν} {t} (fun _ ↦ 0)
  | skew (ν : ℝ) : Mask (Ici 1) univ {ν} univ freeOffset
  | location (t : ℝ) : Mask (Ioi (1/2)) {t} univ univ (fun _ ↦ 0)
  | free : Mask (Ici 1) univ univ univ freeOffset

theorem Mask.region (h : Mask A C J U f) : Region A C J f := by
  have hh (t : ℝ) (J : Set ℝ) (hj : J = univ ∨ ∃ ν, J = {ν}) :
      Region (Ioi (1/2)) {t} J (fun _ ↦ 0) :=
    ⟨fun _ hm ↦ hm,hj,isClosed_singleton,fun _ _ ↦
      ⟨isClosed_singleton,by simp,Or.inr ⟨rfl,by simp⟩⟩,fun _ _ ↦ continuousAt_const⟩
  have hf (J : Set ℝ) (hj : J = univ ∨ ∃ ν, J = {ν}) :
      Region (Ici 1) univ J freeOffset := by
    refine ⟨fun _ hm ↦ lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) hm,hj,isClosed_univ,
      fun _ _ ↦ ⟨isClosed_univ,by simp,Or.inl rfl⟩,?_⟩
    intro m hm
    have h₁ : 0 < m := lt_of_lt_of_le one_pos (show 1 ≤ m from hm)
    unfold freeOffset
    fun_prop (disch := positivity)
  cases h with
  | both t ν => exact hh t _ (Or.inr ⟨ν,rfl⟩)
  | skew ν => exact hf _ (Or.inr ⟨ν,rfl⟩)
  | location t => exact hh t _ (Or.inl rfl)
  | free => exact hf _ (Or.inl rfl)

theorem Mask.centers (h : Mask A C J U f) : Centers (domain A C J) U := by
  cases h with
  | both t ν =>
    exact held_centers (ν := ν) (fun _ hp ↦ hp.1) (fun _ hp ↦ ⟨hp.2.2.1,hp.2.2.2⟩)
  | _ => exact centers_univ _

theorem Edges.avoid {t : ℝ} (hb : Edges x (Ioi (1/2)) {t} J (fun _ ↦ 0) b) :
    ∀ j, x j ≠ t := by
  intro j he
  let S := Finset.univ.filter fun i ↦ x i ≠ t
  have hs : (S.card:ℝ) < n := by
    have hsub : S ⊂ Finset.univ :=
      ⟨Finset.subset_univ _,fun h ↦ (Finset.mem_filter.mp (h (Finset.mem_univ j))).2 he⟩
    exact_mod_cast (show S.card < n by simpa using Finset.card_lt_card hsub)
  have hlim : ∀ᶠ q : ℝ in 𝓝[>] (1/2:ℝ), 2*q*S.card < n := by
    have hu := (show Continuous (fun q : ℝ ↦ 2*q*(S.card:ℝ)) by fun_prop).tendsto (1/2)
    exact (hu.mono_left nhdsWithin_le_nhds).eventually
      (eventually_lt_nhds (show 2*(1/2:ℝ)*(S.card:ℝ) < n by linarith))
  obtain ⟨q,hq,hl⟩ := (eventually_mem_nhdsWithin.and hlim).exists
  exact (sub_nonneg.mp (hb.margins q hq t rfl)).not_gt hl

theorem Mask.floor (h : Mask A C J U f) (hn : 0 < n)
    (hb : Edges x A C J f b) (B : ℝ) :
    ∃ a > 1 / 2, Ici a ⊆ A ∧ ∀ p ∈ domain A C J, B ≤ value x p → a ≤ p 2 := by
  have hh (t : ℝ) (J : Set ℝ) (hb : Edges x (Ioi (1/2)) {t} J (fun _ ↦ 0) b) :
      ∃ a > 1 / 2, Ici a ⊆ Ioi (1/2) ∧ ∀ p ∈ domain (Ioi (1/2)) {t} J,
        B ≤ value x p → a ≤ p 2 := by
    have hx := hb.avoid
    obtain ⟨a,ha,hh⟩ := Power.floor hn hx B
    exact ⟨a,ha,fun _ h ↦ lt_of_lt_of_le ha h,fun p hp ↦ hh p hp.1 hp.2.2.1⟩
  cases h with
  | both t _ => exact hh t _ hb
  | location t => exact hh t _ hb
  | _ => exact ⟨1,by norm_num,Subset.rfl,fun _ hp _ ↦ hp.2.1⟩

theorem Mask.normal_upper (h : Mask A C J U f)
    (hu : ∀ q ∈ domain A C J, value x q ≤ b) :
    ∀ c ∈ U, ∀ w > 0, normal x c w ≤ b := by
  have hs (t ν : ℝ) (ht : t ∈ C) (hj : ν ∈ J) (ha : Ici 1 ⊆ A) (w) (hw : 0 < w) :
      normal x t w ≤ b := by
    apply le_of_tendsto (skew_path t ν hw x)
    filter_upwards [power_large] with r hr
    exact hu !₂[t,w*r,r^2/2,ν] ⟨⟨mul_pos hw hr.1,
      lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) hr.2⟩,ha hr.2,ht,hj⟩
  have ha : Ici 1 ⊆ Ioi ((1:ℝ)/2) := fun _ hm ↦
    lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) hm
  cases h with
  | both t ν => exact fun c hc ↦ hs c ν hc rfl ha
  | skew ν => exact fun c hc ↦ hs c ν hc rfl Subset.rfl
  | free => exact fun c hc ↦ hs c 0 hc (mem_univ _) Subset.rfl
  | location t =>
    intro c _ w hw
    apply le_of_tendsto (location_path c t hw x)
    filter_upwards [power_large] with r hr
    exact hu _ ⟨⟨mul_pos hw hr.1,ha hr.2⟩,ha hr.2,rfl,mem_univ _⟩

theorem Mask.edges (h : Mask A C J U f)
    (hu : ∀ q ∈ domain A C J, value x q ≤ b) : Edges x A C J f b := by
  have hr := h.region
  have hmax (m) (hm : m ∈ A) (t) (ht : t ∈ C) (σ) (hs : 0 < σ) (ν) (hj : ν ∈ J) :
      logLik x t σ m ν ≤ b :=
    hu !₂[t,σ,m,ν] ⟨⟨hs,hr.proper _ hm⟩,hm,ht,hj⟩
  have hj : J.Nonempty := by
    rcases hr.choices with he|⟨ν,he⟩
    · exact ⟨0,he.symm ▸ mem_univ _⟩
    exact ⟨ν,he.symm ▸ mem_singleton ν⟩
  constructor
  · intro m hm t ht
    by_contra! hneg
    obtain ⟨ν,hν⟩ := hj
    obtain ⟨σ,hs,hh⟩ := scale_unbounded x t ν (hr.proper _ hm) (sub_neg.mp hneg) b
    exact hh.not_ge (hmax _ hm _ ht _ hs _ hν)
  · intro m hm t ht he ν hν
    apply le_of_tendsto (Collapse.path_limit he (ν*f m) ν)
    filter_upwards [self_mem_nhdsWithin] with s hs
    rw [← mul_assoc]
    exact hmax _ hm _ ((hr.policy _ hm).path _ ht _) _ hs _ hν
  · intro he m hm t ht e he' w hw
    have hl := Inverse.limit (l := 𝓝[>] (0:ℝ)) (M := fun _ ↦ t) (W := fun _ ↦ w)
      (hr.proper _ hm) he' tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ hw)
      hw tendsto_const_nhds x
    apply le_of_tendsto hl
    filter_upwards [self_mem_nhdsWithin] with d hd
    exact exp_le_exp.mpr (hmax _ hm _ ht _ (mul_pos hd hw) _ (he.symm ▸ mem_univ _))
  intro he m hm t ht hk e he'
  apply le_of_tendsto (Inverse.path_limit (hr.proper _ hm) he' hk (f m))
  filter_upwards [self_mem_nhdsWithin] with d hd
  exact exp_le_exp.mpr (hmax _ hm _ ((hr.policy _ hm).path _ ht _) _ (mul_pos hd hd)
    _ (he.symm ▸ mem_univ _))

def objective (x : Fin n → ℝ) (p : ℝ × P) := scoreAt x p.1 p.2

theorem objective_cont {p : ℝ × P} (hm : 1 / 2 < p.1)
    (hd : 0 < p.2.2.2.1) (hw : 0 < p.2.2.1) (x : Fin n → ℝ) :
    ContinuousAt (objective x) p := by
  have hμ : ContinuousAt (fun z : ℝ × P ↦ z.2.1) p := by fun_prop
  have hs : ContinuousAt (fun z : ℝ × P ↦ scale z.2) p := by unfold scale; fun_prop
  have hn : ContinuousAt (fun z : ℝ × P ↦ skew z.2) p := by
    unfold skew
    fun_prop (disch := exact hd.ne')
  exact score_limit hm (continuous_fst.tendsto p) hn.tendsto hμ.tendsto hs.tendsto
    (mul_pos hd hw) x

theorem criterion (hn : 0 < n) (h : Mask A C J U f) :
    attained x A C J ↔ ∃ p ∈ domain A C J, Edges x A C J f (value x p) ∧
      ∀ c ∈ U, ∀ w > 0, normal x c w ≤ value x p := by
  constructor
  · rintro ⟨p,hp,hmax⟩
    have hle : ∀ q ∈ domain A C J, value x q ≤ value x p := fun _ hq ↦ hmax hq
    exact ⟨p,hp,h.edges hle,h.normal_upper hle⟩
  rintro ⟨p,hp,hb,hu⟩
  by_cases htop : ∀ q ∈ domain A C J, value x q ≤ value x p
  · exact ⟨p,hp,fun _ hq ↦ htop _ hq⟩
  push Not at htop
  obtain ⟨q,hq,hlt⟩ := htop
  let B := value x q
  obtain ⟨a,ha,hsub,hlo⟩ := h.floor hn hb B
  obtain ⟨v,hhi⟩ := bounded hn (show domain A C J ⊆ proper from fun _ hr ↦ hr.1) h.centers
    (fun c hc w hw ↦ (hu c hc w hw).trans_lt hlt)
  have hav : Icc a v ⊆ A := fun _ hz ↦ hsub hz.1
  have hk := chart_compact hn h.region hb hlt ha hav
  have repr' (r : V) (hr : r ∈ domain A C J) (hl : B ≤ value x r) :
      ∃ z ∈ candidates x C J a v B, value x r = objective x z := by
    obtain ⟨z,hz,hw,hd,he,hs,hn'⟩ := Inverse.repr (r 0) (r 3) hr.1.1
    have hsc : value x r = scoreAt x (r 2) z := by
      change logLik x (r 0) (r 1) (r 2) (r 3) = _
      rw [scoreAt,hz,hs,hn']
    exact ⟨(r 2,z),⟨⟨hlo _ hr hl,hhi _ hr hl⟩,
      ⟨hz.symm ▸ hr.2.2.1,hw,hd,he,hl.trans_eq hsc⟩,hn'.symm ▸ hr.2.2.2⟩,hsc⟩
  obtain ⟨q',hq',_⟩ := repr' q hq le_rfl
  have hc : ContinuousOn (objective x) (candidates x C J a v B) := by
    intro z hz
    exact (objective_cont (ha.trans_le hz.1.1) hz.2.1.2.2.1.1 hz.2.1.2.1 x).continuousWithinAt
  obtain ⟨z,hz,hmax⟩ := hk.exists_isMaxOn ⟨q',hq'⟩ hc
  obtain ⟨hm,⟨ht,hw,hd,_,hle⟩,hj⟩ := hz
  let r : V := !₂[z.2.1,scale z.2,z.1,skew z.2]
  refine ⟨r,⟨⟨mul_pos hd.1 hw,ha.trans_le hm.1⟩,hav hm,ht,hj⟩,?_⟩
  intro u hu'
  rcases le_total B (value x u) with ht|ht
  · obtain ⟨y,hy,hval⟩ := repr' u hu' ht
    exact hval.trans_le (hmax hy)
  exact ht.trans hle

end Power

end
end Asymptotics.PearsonIV.Mixed
end
