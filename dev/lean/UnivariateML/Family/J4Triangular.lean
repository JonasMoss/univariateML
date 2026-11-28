module

public import UnivariateML.Family.LocScaleTriangular

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Complete positive knot argmax at either held endpoint. -/

@[expose] public section

namespace UnivariateML.J4Triangular

open Set Filter Real
open scoped Topology

open LocScaleTriangular Triangular

variable {n : ℕ}

private theorem from_widths {x : Fin n → ℝ} {c : ℝ} {q : ℝ × ℝ}
    (hq : q ∈ widthDomain x c) : (c-q.1,c+q.2,c) ∈ jointDomain x := by
  exact ⟨by linarith [hq.2.2.1], ⟨by linarith [hq.1],by linarith [hq.2.1]⟩,hq.2.2.2⟩

private theorem to_widths {x : Fin n → ℝ} {a b c : ℝ} (h : (a, b, c) ∈ jointDomain x) :
    (c-a,b-c) ∈ widthDomain x c := by
  have hw : a < b := h.1
  have hc : c ∈ Icc a b := h.2.1
  refine ⟨sub_nonneg.mpr hc.1,sub_nonneg.mpr hc.2,by linarith,fun i ↦ ?_⟩
  have he := h.2.2 i
  exact ⟨by linarith [he.1],by linarith [he.2]⟩

private theorem widths_joint_value (x : Fin n → ℝ) (a b c : ℝ) :
    widthLikelihood x c (c-a,b-c) = jointLikelihood x (a,b,c) := by
  unfold widthLikelihood jointLikelihood
  change likelihood (c-(c-a)) (c+(b-c)) x c = likelihood a b x c
  rw [show c-(c-a) = a by ring,show c+(b-c) = b by ring]

/-- Atlas triang / a / uniqueness. The complete positive
argmax retains every winning knot and exactly one endpoint at that knot. -/
theorem held_lower (hn : 0 < n) (x : Fin n → ℝ) {a : ℝ} :
    (∀ p ∈ heldLowerDomain x a, IsMaxOn (jointLikelihood x) (heldLowerDomain x a) p ↔
      0 < jointLikelihood x p ∧ (∃ j, x j = p.2.2) ∧
      ∀ q ∈ heldLowerDomain x a, (∃ j, x j = q.2.2) → jointLikelihood x q ≤ jointLikelihood x p) ∧
    (∀ p ∈ heldLowerDomain x a,
      IsMaxOn (jointLikelihood x) (heldLowerDomain x a) p →
      ∀ q ∈ heldLowerDomain x a,
      IsMaxOn (jointLikelihood x) (heldLowerDomain x a) q → q.2.2 = p.2.2 → q = p) := by
  have positive {p : ℝ × ℝ × ℝ} (hp : p ∈ heldLowerDomain x a)
      (hm : IsMaxOn (jointLikelihood x) (heldLowerDomain x a) p) : 0 < jointLikelihood x p := by
    obtain ⟨l,u,c⟩ := p
    have he : l = a := hp.2
    have hx (j : Fin n) : x j ∈ Icc a (u+1) :=
      ⟨he ▸ (hp.1.2.2 j).1, (hp.1.2.2 j).2.trans (by linarith)⟩
    have hu (j : Fin n) : x j < u+1 := (hp.1.2.2 j).2.trans_lt (by linarith)
    have ha : a < u+1 := by linarith [hp.1.1]
    have hc : a ∈ Icc a (u+1) := ⟨le_rfl, ha.le⟩
    have hw : (a,u+1,a) ∈ heldLowerDomain x a := ⟨⟨ha,hc,hx⟩,rfl⟩
    have hh := (likelihood_pos_iff ha hx hc).mpr ⟨fun _ _ ↦ rfl, fun j hj ↦ (hu j).ne hj |>.elim⟩
    exact hh.trans_le (hm hw)
  refine ⟨fun p hp ↦ ⟨fun hm ↦ ⟨positive hp hm,
    (held_lower_knot_maximizers hn x hp (positive hp hm)).mp hm⟩,
    fun ⟨hv, hm⟩ ↦ (held_lower_knot_maximizers hn x hp hv).mpr hm⟩, ?_⟩
  rintro ⟨a₁,b₁,c⟩ hp hpm ⟨a₂,b₂,c'⟩ hq hqm hc
  have hP := positive hp hpm
  have hQ := positive hq hqm
  change c' = c at hc
  subst c'
  have hep : a₁ = a := hp.2
  have heq : a₂ = a := hq.2
  have hpw : (c-a₁,b₁-c) ∈ heldLowerModeDomain x a c :=
    ⟨to_widths hp.1, by simp [hep]⟩
  have hqw : (c-a₂,b₂-c) ∈ heldLowerModeDomain x a c :=
    ⟨to_widths hq.1, by simp [heq]⟩
  have hwidth (r : ℝ × ℝ) (hr : r ∈ heldLowerModeDomain x a c) :
      (c-r.1,c+r.2,c) ∈ heldLowerDomain x a := by
    refine ⟨from_widths hr.1, ?_⟩
    change c - r.1 = a
    have h : r.1 = c-a := hr.2
    rw [h]
    ring
  have hslice (r : ℝ × ℝ) :
      widthLikelihood x c r = jointLikelihood x (c-r.1,c+r.2,c) := rfl
  have hpmax : IsMaxOn (widthLikelihood x c) (heldLowerModeDomain x a c) (c-a₁,b₁-c) := by
    intro r hr
    change widthLikelihood x c r ≤ widthLikelihood x c (c-a₁,b₁-c)
    rw [widths_joint_value, hslice]
    exact hpm (hwidth r hr)
  have hqmax : IsMaxOn (widthLikelihood x c) (heldLowerModeDomain x a c) (c-a₂,b₂-c) := by
    intro r hr
    change widthLikelihood x c r ≤ widthLikelihood x c (c-a₂,b₂-c)
    rw [widths_joint_value, hslice]
    exact hqm (hwidth r hr)
  have e := held_lower_mode_unique hn x hqw hpw (by rwa [widths_joint_value])
    (by rwa [widths_joint_value]) hqmax hpmax
  have ea : a₂ = a₁ := by linarith [congrArg Prod.fst e]
  have eb : b₂ = b₁ := by linarith [congrArg Prod.snd e]
  simp [ea, eb]

/-- Atlas triang / b / uniqueness. The complete positive
argmax retains every winning knot and exactly one endpoint at that knot. -/
theorem held_upper (hn : 0 < n) (x : Fin n → ℝ) {b : ℝ} :
    (∀ p ∈ heldUpperDomain x b, IsMaxOn (jointLikelihood x) (heldUpperDomain x b) p ↔
      0 < jointLikelihood x p ∧ (∃ j, x j = p.2.2) ∧
      ∀ q ∈ heldUpperDomain x b, (∃ j, x j = q.2.2) → jointLikelihood x q ≤ jointLikelihood x p) ∧
    (∀ p ∈ heldUpperDomain x b,
      IsMaxOn (jointLikelihood x) (heldUpperDomain x b) p →
      ∀ q ∈ heldUpperDomain x b,
      IsMaxOn (jointLikelihood x) (heldUpperDomain x b) q → q.2.2 = p.2.2 → q = p) := by
  have positive {p : ℝ × ℝ × ℝ} (hp : p ∈ heldUpperDomain x b)
      (hm : IsMaxOn (jointLikelihood x) (heldUpperDomain x b) p) : 0 < jointLikelihood x p := by
    obtain ⟨l,u,c⟩ := p
    have he : u = b := hp.2
    have hx (j : Fin n) : x j ∈ Icc (l-1) b :=
      ⟨(show l-1 ≤ l by linarith).trans (hp.1.2.2 j).1, he ▸ (hp.1.2.2 j).2⟩
    have hl (j : Fin n) : l-1 < x j := (show l-1 < l by linarith).trans_le (hp.1.2.2 j).1
    have hb : l-1 < b := by linarith [hp.1.1]
    have hc : b ∈ Icc (l-1) b := ⟨hb.le,le_rfl⟩
    have hw : (l-1,b,b) ∈ heldUpperDomain x b := ⟨⟨hb,hc,hx⟩,rfl⟩
    have hh := (likelihood_pos_iff hb hx hc).mpr
      ⟨fun j hj ↦ (hl j).ne hj.symm |>.elim, fun _ _ ↦ rfl⟩
    exact hh.trans_le (hm hw)
  refine ⟨fun p hp ↦ ⟨fun hm ↦ ⟨positive hp hm,
    (held_upper_knot_maximizers hn x hp (positive hp hm)).mp hm⟩,
    fun ⟨hv, hm⟩ ↦ (held_upper_knot_maximizers hn x hp hv).mpr hm⟩, ?_⟩
  rintro ⟨a₁,b₁,c⟩ hp hpm ⟨a₂,b₂,c'⟩ hq hqm hc
  have hP := positive hp hpm
  have hQ := positive hq hqm
  change c' = c at hc
  subst c'
  have hep : b₁ = b := hp.2
  have heq : b₂ = b := hq.2
  have hpw : (c-a₁,b₁-c) ∈ heldUpperModeDomain x b c :=
    ⟨to_widths hp.1, by simp [hep]⟩
  have hqw : (c-a₂,b₂-c) ∈ heldUpperModeDomain x b c :=
    ⟨to_widths hq.1, by simp [heq]⟩
  have hwidth (r : ℝ × ℝ) (hr : r ∈ heldUpperModeDomain x b c) :
      (c-r.1,c+r.2,c) ∈ heldUpperDomain x b := by
    refine ⟨from_widths hr.1, ?_⟩
    change c + r.2 = b
    have h : r.2 = b-c := hr.2
    rw [h]
    ring
  have hslice (r : ℝ × ℝ) :
      widthLikelihood x c r = jointLikelihood x (c-r.1,c+r.2,c) := rfl
  have hpmax : IsMaxOn (widthLikelihood x c) (heldUpperModeDomain x b c) (c-a₁,b₁-c) := by
    intro r hr
    change widthLikelihood x c r ≤ widthLikelihood x c (c-a₁,b₁-c)
    rw [widths_joint_value, hslice]
    exact hpm (hwidth r hr)
  have hqmax : IsMaxOn (widthLikelihood x c) (heldUpperModeDomain x b c) (c-a₂,b₂-c) := by
    intro r hr
    change widthLikelihood x c r ≤ widthLikelihood x c (c-a₂,b₂-c)
    rw [widths_joint_value, hslice]
    exact hqm (hwidth r hr)
  have e := held_upper_mode_unique hn x hqw hpw (by rwa [widths_joint_value])
    (by rwa [widths_joint_value]) hqmax hpmax
  have ea : a₂ = a₁ := by linarith [congrArg Prod.fst e]
  have eb : b₂ = b₁ := by linarith [congrArg Prod.snd e]
  simp [ea, eb]

end UnivariateML.J4Triangular
end
