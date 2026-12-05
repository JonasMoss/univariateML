module

public import Asymptotics.Families.GammaPowerLayer
import Mathlib.Analysis.Calculus.Monotone
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory

namespace Asymptotics.Disc2WidthUnique

/-- Condition on all Poisson spacings after the first arrival. The first
arrival x multiplies the tail shot-noise by exp(-x/w). -/
noncomputable def contrast (c : ℝ) (S : ℝ→ℝ) (x w : ℝ) :=
  if 0<w then c*w-exp (-x/w)*S w else 0

noncomputable def envelope (c R : ℝ) (S : ℝ→ℝ) (x : ℝ) :=
  sSup ((contrast c S x) '' Icc 0 R)

theorem bounded_above {c R : ℝ} (hc : 0<c) (hR : 0<R) {S : ℝ→ℝ}
    (hS : ∀ w∈Icc 0 R, 0≤S w) (x : ℝ) :
    BddAbove ((contrast c S x) '' Icc 0 R) := by
  refine ⟨c*R,?_⟩
  rintro z ⟨w,hw,rfl⟩
  unfold contrast
  split_ifs with h
  · have h1 := mul_le_mul_of_nonneg_left hw.2 hc.le
    linarith [mul_nonneg (exp_pos (-x/w)).le (hS w hw)]
  · positivity

theorem envelope_monotone {c R : ℝ} (hc : 0<c) (hR : 0<R) {S : ℝ→ℝ}
    (hS : ∀ w∈Icc 0 R, 0≤S w) : Monotone (envelope c R S) := by
  intro x y hxy
  apply csSup_le
  · exact ⟨_,mem_image_of_mem _ ⟨le_rfl,hR.le⟩⟩
  rintro z ⟨w,hw,rfl⟩
  apply le_trans _ (le_csSup (bounded_above hc hR hS y) (mem_image_of_mem _ hw))
  unfold contrast
  split_ifs with h
  · apply sub_le_sub_left
    exact mul_le_mul_of_nonneg_right (exp_le_exp.mpr (div_le_div_of_nonneg_right (by linarith) h.le)) (hS w hw)
  · rfl

theorem positive_value {c R B x : ℝ} (hc : 0<c) (hR : 0<R) (_hB : 0<B) (hx : 0<x)
    {S : ℝ→ℝ} (hS : ∀ w∈Icc 0 R, 0≤S w ∧ S w≤B) :
    0<envelope c R S x := by
  have hlim := (GammaPowerLayer.contact_ratio hx (show (1:ℝ)>0 by norm_num)).const_mul B
  have hl : Tendsto (fun w : ℝ ↦ B*(exp (-x/w)/w)) (𝓝[>] 0) (𝓝 0) := by simpa using hlim
  obtain ⟨w,hwpos,hwR,hwsmall⟩ :
      ∃ w : ℝ, 0<w ∧ w≤R ∧ B*(exp (-x/w)/w)<c := by
    have he := hl.eventually (Iio_mem_nhds hc)
    have hR' : ∀ᶠ w : ℝ in 𝓝[>] 0, w≤R := (eventually_le_nhds hR).filter_mono nhdsWithin_le_nhds
    obtain ⟨w,hw,hwR,hs⟩ := ((show ∀ᶠ w : ℝ in 𝓝[>] 0, 0<w from self_mem_nhdsWithin).and (hR'.and he)).exists
    exact ⟨w,hw,hwR,hs⟩
  have hw : w∈Icc 0 R := ⟨hwpos.le,hwR⟩
  have hb : exp (-x/w)*B<c*w := by
    rw [← mul_div_assoc] at hwsmall
    simpa [mul_comm] using (div_lt_iff₀ hwpos).mp hwsmall
  have hp : 0<contrast c S x w := by
    simp only [contrast,ite_eq_left hwpos]
    have h := mul_le_mul_of_nonneg_left (hS w hw).2 (exp_pos (-x/w)).le
    linarith
  exact hp.trans_le (le_csSup (bounded_above hc hR (fun w hw ↦ (hS w hw).1) x)
    (mem_image_of_mem _ hw))

theorem derivative {c x w : ℝ} (hw : 0<w) (S : ℝ→ℝ) :
    HasDerivAt (fun y ↦ contrast c S y w) (exp (-x/w)*S w/w) x := by
  have h := (((hasDerivAt_id x).neg.div_const w).exp.mul_const (S w)).const_sub (c*w)
  convert h using 1
  · funext y
    simp [contrast,hw]
  · simp
    ring

/-- At any positive-valued tie the slopes in the first-arrival
coordinate differ. Hence such a tie cannot occur at a differentiability
point of the value envelope. -/
theorem unique_of_differentiable {c R x : ℝ} (hc : 0<c) (hR : 0<R)
    {S : ℝ→ℝ} (hS : ∀ w∈Icc 0 R, 0≤S w)
    (hpos : 0<envelope c R S x)
    (hd : DifferentiableAt ℝ (envelope c R S) x)
    {u v : ℝ} (hu : u∈Icc 0 R) (hv : v∈Icc 0 R)
    (hmaxu : IsMaxOn (contrast c S x) (Icc 0 R) u)
    (hmaxv : IsMaxOn (contrast c S x) (Icc 0 R) v) :
    u=v := by
  have he (w : ℝ) (hw : w∈Icc 0 R) (hm : IsMaxOn (contrast c S x) (Icc 0 R) w) :
      envelope c R S x=contrast c S x w := by
    apply le_antisymm _ (le_csSup (bounded_above hc hR hS x) (mem_image_of_mem _ hw))
    exact csSup_le ⟨_,mem_image_of_mem _ hw⟩ (by rintro _ ⟨z,hz,rfl⟩; exact hm hz)
  have hup := he u hu hmaxu
  have hvp := he v hv hmaxv
  have hu0 : 0<u := by
    by_contra! h
    simp [contrast,not_lt.mpr h] at hup
    linarith
  have hv0 : 0<v := by
    by_contra! h
    simp [contrast,not_lt.mpr h] at hvp
    linarith
  have slope (w : ℝ) (hw : w∈Icc 0 R) (hw0 : 0<w) (hm : envelope c R S x=contrast c S x w) :
      deriv (envelope c R S) x=exp (-x/w)*S w/w := by
    have hd' := hd.hasDerivAt.sub (derivative (c:=c) (x:=x) hw0 S)
    have hmin : IsLocalMin (fun y ↦ envelope c R S y-contrast c S y w) x := by
      apply Filter.Eventually.of_forall
      intro y
      change envelope c R S x-contrast c S x w≤envelope c R S y-contrast c S y w
      rw [hm,sub_self]
      exact sub_nonneg.mpr (le_csSup (bounded_above hc hR hS y) (mem_image_of_mem _ hw))
    exact sub_eq_zero.mp (hmin.hasDerivAt_eq_zero hd')
  have hsu := slope u hu hu0 hup
  have hsv := slope v hv hv0 hvp
  have heq := hsu.symm.trans hsv
  have h1 : envelope c R S x=c*u-exp (-x/u)*S u := by simpa [contrast,hu0] using hup
  have h2 : envelope c R S x=c*v-exp (-x/v)*S v := by simpa [contrast,hv0] using hvp
  have h3 : (envelope c R S x)*(v-u)=0 := by
    field_simp [hu0.ne',hv0.ne'] at heq
    simp only [neg_div] at h1 h2
    linear_combination (norm := ring_nf) v*h1-u*h2-heq
  exact (sub_eq_zero.mp ((mul_eq_zero.mp h3).resolve_left hpos.ne')).symm

/-- A.e. uniqueness in the first-arrival coordinate for any bounded
nonnegative conditioned tail shot-noise, on every compact width window.
Attainment is a separate question. -/
theorem ae_unique {c R B : ℝ} (hc : 0<c) (hR : 0<R) (_hB : 0<B)
    {S : ℝ→ℝ} (hS : ∀ w∈Icc 0 R, 0≤S w ∧ S w≤B) :
    ∀ᵐ x : ℝ ∂volume, 0<x → ∀ u v : ℝ, u∈Icc 0 R → v∈Icc 0 R →
      IsMaxOn (contrast c S x) (Icc 0 R) u →
      IsMaxOn (contrast c S x) (Icc 0 R) v → u=v := by
  have hm := envelope_monotone hc hR (fun w hw ↦ (hS w hw).1)
  filter_upwards [hm.ae_differentiableAt] with x hd hx u v hu hv hmu hmv
  exact unique_of_differentiable hc hR (fun w hw ↦ (hS w hw).1)
    (positive_value hc hR _hB hx hS) hd hu hv hmu hmv

#print axioms ae_unique
end Asymptotics.Disc2WidthUnique
end
