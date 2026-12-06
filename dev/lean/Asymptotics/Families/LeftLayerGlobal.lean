module
public import Asymptotics.Families.LeftEWLayerWindowFit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftLayerGlobal
open LeftLayerKernel LayerKernel LeftEWLayerProcess LeftEWLayerLaw LeftEWLayerWindow
open LeftEWLayerCondition LeftEWLayerWindowFit Twopiece4GedPathLaw Twopiece4UniformSoftmin
open scoped LeftEWLayerWindow
variable [LayerKernel]

def domain : Set (ℝ×ℝ) := insert (0,0) (Ioi 0 ×ˢ (univ:Set ℝ))

noncomputable def criterion (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  if p=(0,0) then 0 else limitGain x p

noncomputable def radius (R : ℝ) := max 1 R

theorem radius_pos (R : ℝ) : 0<radius R := one_pos.trans_le (le_max_left _ _)
theorem radius_ge (R : ℝ) : R≤radius R := le_max_right _ _
theorem radius_half (R : ℝ) : (1/2:ℝ)≤radius R := (by norm_num : (1/2:ℝ)≤1).trans (le_max_left _ _)

noncomputable def win (R : ℝ) (x : ℕ→ℝ) :=
  LeftEWLayerWindowFit.windowStat (d:=1/2) (R:=radius R) (S:=8*radius R)
    (by norm_num) (radius_pos R) (mul_nonneg (by norm_num) (radius_pos R).le) x

theorem win_meas (R : ℝ) : Measurable (win R) :=
  windowStat_meas (by norm_num) (radius_pos R) (mul_nonneg (by norm_num) (radius_pos R).le)

local notation "U" R => ClosedWindow (1/2:ℝ) (radius R) (8*radius R)

noncomputable def winPath (R : ℝ) (x : ℕ→ℝ) : C(U R,ℝ) :=
  closePath (limitPath (1/2) (radius R) (8*radius R) (by norm_num) (radius_pos R)
    (mul_nonneg (by norm_num) (radius_pos R).le) x)

theorem winPath_eval {x : ℕ→ℝ} (hx : x∈good) (R : ℝ) (p : U R) :
    winPath R x p=criterion x (coords p) := by
  rcases p with u|p
  · simp [winPath,closePath,coords,criterion]
  · have h : ((p.1:ℝ),(p.2:ℝ))≠((0:ℝ),(0:ℝ)) := fun h ↦
      (show 0<(p.1:ℝ) from (by norm_num : 0<(1/2:ℝ)).trans_le p.1.prop.1).ne' (congrArg Prod.fst h)
    simp [winPath,closePath,limitPath,hx,criterion,coords,h]

theorem coords_domain (R : ℝ) (p : U R) : coords p∈domain := by
  rcases p with u|p
  · exact mem_insert _ _
  · exact mem_insert_of_mem _ ⟨(by norm_num : 0<(1/2:ℝ)).trans_le p.1.prop.1,mem_univ _⟩

/-- The sharp branch together with all nonnegative positive-width
competitors lies in a compact rectangle. A family supplies this
deterministic localization on almost every Poisson realization. -/
def localized (x : ℕ→ℝ) : Prop :=
  ∃ B>0,∀ p∈domain,0≤criterion x p →
    p=(0,0) ∨ (p.1∈Icc (1/2) B ∧ p.2∈Icc 0 B)

theorem nonnegative_mem {x : ℕ→ℝ} {B R : ℝ}
    (hB : ∀ p∈domain,0≤criterion x p → p=(0,0) ∨ (p.1∈Icc (1/2) B ∧ p.2∈Icc 0 B))
    (hR : B≤radius R) {p : ℝ×ℝ} (hp : p∈domain) (hv : 0≤criterion x p) :
    ∃ u : U R,coords u=p := by
  rcases hB p hp hv with rfl|h
  · exact ⟨Sum.inl (),rfl⟩
  · exact ⟨Sum.inr (⟨p.1,h.1.1,h.1.2.trans hR⟩,⟨p.2,h.2.1,
      h.2.2.trans (by linarith [radius_pos R])⟩),rfl⟩

theorem win_global {x : ℕ→ℝ} (hx : x∈good) {B R : ℝ}
    (hB : ∀ p∈domain,0≤criterion x p → p=(0,0) ∨ (p.1∈Icc (1/2) B ∧ p.2∈Icc 0 B)) (hR : B≤radius R) :
    win R x∈domain ∧ IsMaxOn (criterion x) domain (win R x) := by
  let t := selector (1/2) (radius R) (8*radius R) (winPath R x)
  have he : win R x=coords t := rfl
  have hmax := selector_max (winPath R x)
  have hnonneg : 0≤criterion x (coords t) := by
    have H := hmax (mem_univ (Sum.inl ()))
    change winPath R x (Sum.inl ())≤winPath R x t at H
    rw [winPath_eval hx,winPath_eval hx] at H
    simpa [coords,criterion] using H
  refine ⟨he ▸ coords_domain R t,?_⟩
  rw [he]
  intro p hp
  by_cases hp' : 0≤criterion x p
  · obtain ⟨u,hu⟩ := nonnegative_mem hB hR hp hp'
    have H := hmax (mem_univ u)
    change winPath R x u≤winPath R x t at H
    rwa [winPath_eval hx,winPath_eval hx,hu] at H
  · exact (le_of_not_ge hp').trans hnonneg

theorem global_unique_ae (hloc : ∀ᵐ x ∂stdExpSpace,localized x) : ∀ᵐ x ∂stdExpSpace,∃ t∈domain,IsMaxOn (criterion x) domain t ∧
    ∀ u∈domain,IsMaxOn (criterion x) domain u→u=t := by
  have hU : ∀ᵐ x ∂stdExpSpace,∀ k : ℕ,∀ p q : U (k:ℝ),
      IsMaxOn (winPath (k:ℝ) x) univ p → IsMaxOn (winPath (k:ℝ) x) univ q → p=q := by
    apply ae_all_iff.2
    intro k
    exact closePath_unique (by norm_num) (radius_pos k) (mul_nonneg (by norm_num) (radius_pos k).le)
  filter_upwards [good_ae,hloc,hU] with x hx hlocx hu
  obtain ⟨B,hB0,hB⟩ := hlocx
  obtain ⟨k,hk⟩ := exists_nat_gt B
  have hR : B≤radius (k:ℝ) := hk.le.trans (radius_ge _)
  have h := win_global hx hB hR
  refine ⟨win (k:ℝ) x,h.1,h.2,fun u hu0 hmax ↦ ?_⟩
  have hnonneg : 0≤criterion x u := by
    have H := hmax (mem_insert (0,0) _)
    change criterion x (0,0)≤criterion x u at H
    simpa [criterion] using H
  obtain ⟨p,hp⟩ := nonnegative_mem hB hR hu0 hnonneg
  let q := selector (1/2) (radius (k:ℝ)) (8*radius (k:ℝ)) (winPath (k:ℝ) x)
  have hq : win (k:ℝ) x=coords q := rfl
  have hm : IsMaxOn (winPath (k:ℝ) x) univ p := by
    intro v _
    change winPath (k:ℝ) x v≤winPath (k:ℝ) x p
    rw [winPath_eval hx,winPath_eval hx,hp]
    exact hmax (coords_domain _ v)
  rw [hq,← hp,hu k p q hm (selector_max _)]

noncomputable def globalStat (x : ℕ→ℝ) : ℝ×ℝ := by
  classical
  exact if h : ∃ t∈domain,IsMaxOn (criterion x) domain t then h.choose else (0,0)

theorem win_eventually (hloc : ∀ᵐ x ∂stdExpSpace,localized x) : ∀ᵐ x ∂stdExpSpace,∀ᶠ R : ℝ in atTop,win R x=globalStat x := by
  filter_upwards [good_ae,hloc,global_unique_ae hloc] with x hx hlocx hg
  obtain ⟨t,ht,hm,hu⟩ := hg
  have he : globalStat x=t := by
    have h : ∃ t∈domain,IsMaxOn (criterion x) domain t := ⟨t,ht,hm⟩
    unfold globalStat
    rw [dite_eq_left h]
    exact hu _ h.choose_spec.1 h.choose_spec.2
  obtain ⟨B,hB0,hB⟩ := hlocx
  filter_upwards [eventually_ge_atTop B] with R hR
  rw [he]
  have H := win_global hx hB (hR.trans (radius_ge _))
  exact hu _ H.1 H.2

theorem globalStat_meas (hloc : ∀ᵐ x ∂stdExpSpace,localized x) : AEMeasurable globalStat stdExpSpace := by
  apply aemeasurable_of_tendsto_metrizable_ae atTop (fun R ↦ (win_meas R).aemeasurable)
  filter_upwards [win_eventually hloc] with x hx
  exact tendsto_const_nhds.congr' (hx.mono fun _ h ↦ h.symm)


#print axioms global_unique_ae
#print axioms win_eventually
end Asymptotics.LeftLayerGlobal
