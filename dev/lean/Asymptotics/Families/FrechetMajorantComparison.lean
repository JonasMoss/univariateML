module

public import Asymptotics.Families.FrechetMajorantExpansion
public import Asymptotics.Families.FrechetClearance
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

/-!
# Fréchet likelihood comparison on fitted and ambient domains

## Deviations

Local equality needs positive shape. The exterior comparison uses the free-shape bound.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] noncomputable def VLogE (x : ℝ) (q : V) : EReal :=
  logDensity x (physicalV q)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

-- Use the same probability convention as MaximizesInProbability, but
-- with the extended likelihood on the full parameter domain.
@[expose] def ExtendedMaximizes {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    (s : IIDSample P ν) (L : ℝ → E → EReal) (D : Set E) (m : EstimatorSequence Ω E) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈D ∧
    IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n,L (s.obs i w) q) D (m.estimate n w))})
    atTop (𝓝 0)

/-- Total log-likelihood error tending to zero in probability is the
near-maximizer convention used for the Gaussian limit. -/
@[expose] def ExtendedNearMaximizes {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    (s : IIDSample P ν) (L : ℝ → E → EReal) (D : Set E) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈D ∧ ∀ q∈D,
    (∑ i ∈ Finset.range n,L (s.obs i w) q) ≤
      (∑ i ∈ Finset.range n,L (s.obs i w) (m.estimate n w))+(slack n w:EReal))})
    atTop (𝓝 0)

theorem ExtendedMaximizes.near_zero {E : Type*} [MeasurableSpace E] {ν : Measure ℝ}
    {s : IIDSample P ν} {L : ℝ → E → EReal} {D : Set E} {m : EstimatorSequence Ω E}
    (hm : ExtendedMaximizes s L D m) :
    ExtendedNearMaximizes s L D m (fun _ _ ↦ 0) := by
  simpa [ExtendedNearMaximizes,ExtendedMaximizes,IsMaxOn,IsMaxFilter,Filter.EventuallyLE] using hm

theorem coe_sum_ereal {ι : Type*} (S : Finset ι) (f : ι→ℝ) :
    ((∑ i∈S,f i : ℝ):EReal)=∑ i∈S,(f i:EReal) := by
  classical
  induction S using Finset.induction_on with
  | empty => simp
  | @insert i S hi ih => rw [Finset.sum_insert hi,Finset.sum_insert hi,EReal.coe_add,ih]

theorem physicalV_dist_bound (p q : V) : dist p q ≤ 3*dist (physicalV p) (physicalV q) := by
  have h0 : |p 0-q 0|≤dist (physicalV p) (physicalV q) := by
    rw [Prod.dist_eq,Real.dist_eq]
    exact le_max_left _ _
  have h1 : |p 1-q 1|≤dist (physicalV p) (physicalV q) := by
    rw [Prod.dist_eq,Prod.dist_eq,Real.dist_eq]
    exact (le_max_left _ _).trans (le_max_right _ _)
  have h2 : |p 2-q 2|≤dist (physicalV p) (physicalV q) := by
    rw [Prod.dist_eq,Prod.dist_eq,Real.dist_eq]
    exact (le_max_right _ _).trans (le_max_right _ _)
  rw [dist_eq_norm]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  change (p 0-q 0)^2+(p 1-q 1)^2+(p 2-q 2)^2≤_
  have h0' := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h1' := pow_le_pow_left₀ (abs_nonneg _) h1 2
  have h2' := pow_le_pow_left₀ (abs_nonneg _) h2 2
  rw [sq_abs] at h0' h1' h2'
  nlinarith [sq_nonneg (dist (physicalV p) (physicalV q))]

theorem all_above_truth_ae (p : V) (s : IIDSample P (law (physicalV p))) :
    ∀ᵐ w ∂P, ∀ i : ℕ, p 1<s.obs i w := by
  apply ae_all_iff.mpr
  intro i
  have h := ae_above_threshold (physicalV p)
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

theorem upper_majorizes {p q : V} (hp : p∈vectorDomain) (hq : q∈vectorDomain)
    {x : ℝ} (hx : p 1<x) (hs : p 2/2≤q 2) :
    VLogE x q ≤ (VUpper p x q : EReal) := by
  by_cases h : q 1<x
  · unfold VLogE logDensity
    rw [ite_eq_left (show (physicalV q).2.1<x from h)]
    exact EReal.coe_le_coe_iff.mpr (feasible_log_le_upperLog (physicalV_mem.mpr hp)
      (physicalV_mem.mpr hq) hx h hs)
  · unfold VLogE logDensity
    rw [ite_eq_right (show ¬(physicalV q).2.1<x from h)]
    exact bot_le

theorem extension_eq_when_close {p q : V} (hp : p ∈ vectorAmbient) {x : ℝ}
    (hx : p 1<x) (hclose : q 1-p 1≤(x-p 1)/2) :
    VLogE x q=(VUpper p x q : EReal) := by
  have hy : 0<x-p 1 := sub_pos.mpr hx
  have hq : q 1<x := by linarith
  have hc : cutoff (physicalV p) x≤(x-p 1)/2 := min_le_left _ _
  have hg : cutoff (physicalV p) x≤x-q 1 := by linarith
  unfold VLogE logDensity VUpper upperLog
  rw [ite_eq_left (show (physicalV q).2.1<x from hq),
    smoothGap_eq (cutoff_pos (physicalV_positive.mpr hp) hx)
      (show cutoff (physicalV p) x ≤ x - (physicalV q).2.1 from hg)]

theorem upper_eq_when_close {p q : V} (hp : p ∈ vectorDomain) {x : ℝ}
    (hx : p 1 < x) (hclose : q 1 - p 1 ≤ (x - p 1)/2) :
    VLogE x q = (VUpper p x q : EReal) :=
  extension_eq_when_close (vectorDomain_subset_ambient hp) hx hclose

variable [IsProbabilityMeasure P]

theorem vector_full_domain_excludes {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (extendedMeanGap s (truthLog (physicalV p)) VLogE)
      (vectorDomain ∩ {q | ε≤dist q p}) δ := by
  obtain ⟨δ,hδ,G,hG,h⟩ := full_domain_excludes (physicalV_mem.mpr hp) s (show 0<ε/3 by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact h n w hw (physicalV q) ⟨physicalV_mem.mpr hq.1,by
    have hh := physicalV_dist_bound q p
    have he : ε≤dist q p := hq.2
    change ε/3≤dist (physicalV q) (physicalV p)
    linarith⟩

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The full-domain extended likelihood exclusion restricts to any
affine isometric slice passing through the physical truth. -/
theorem slice_consistent_near {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m slack) :
    Consistent P m.estimate t := by
  let f := Held.chart A p t
  let D := f ⁻¹' vectorDomain
  let C := extendedMeanGap s (truthLog (physicalV p)) (fun x z ↦ VLogE x (f z))
  have hf : Isometry f := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  apply consistent_of_positive_excludes m (K:=D) (C:=C) (domain:=D)
    (slack:=slack) ?_ ?_ ?_ ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := vector_full_domain_excludes hp s hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    exact h n w hw (f z) ⟨hz.1,by
      change ε≤dist (f z) p
      rw [← hft,hf.dist_eq]
      exact hz.2⟩
  · exact hs
  · let G : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
    have hG : P Gᶜ=0 := mem_ae_iff.mp (all_above_truth_ae p s)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [hG] using hm.add (tendsto_const_nhds (x:=P Gᶜ)))
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hle : P {w | ¬(m.estimate n w∈D ∧ C n w (m.estimate n w)≤slack n w)} ≤
        P ({w | ¬(m.estimate n w∈D ∧ (∀ z∈D, (∑ i∈Finset.range n,VLogE (s.obs i w) (f z))≤
            (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal)))} ∪ Gᶜ) := by
      apply measure_mono
      intro w hw
      by_contra hh
      have hfit : m.estimate n w∈D ∧ (∀ z∈D, (∑ i∈Finset.range n,VLogE (s.obs i w) (f z))≤
          (∑ i∈Finset.range n,VLogE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal)) := by
        by_contra hbad
        exact hh (Or.inl hbad)
      have hobs : ∀ i : ℕ, p 1<s.obs i w := by
        by_contra hbad
        exact hh (Or.inr hbad)
      have ht : t∈D := by change f t∈vectorDomain; rwa [hft]
      have hcomp := hfit.2 t ht
      change (∑ i ∈ Finset.range n,VLogE (s.obs i w) (f t))≤_ at hcomp
      rw [hft] at hcomp
      have he : (∑ i ∈ Finset.range n,VLogE (s.obs i w) p)=
          ((∑ i ∈ Finset.range n,truthLog (physicalV p) (s.obs i w)):ℝ) := by
        rw [coe_sum_ereal]
        apply Finset.sum_congr rfl
        intro i hi
        exact truthLog_eq (physicalV_mem.mpr hp) (hobs i)
      rw [he] at hcomp
      apply hw
      refine ⟨hfit.1,?_⟩
      apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
      apply hcomp.trans
      apply add_le_add_right
      apply EReal.coe_le_coe_iff.mpr
      have hnR : (1:ℝ)≤n := by exact_mod_cast hn
      nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]
    exact hle.trans ((measure_union_le _ _).trans_eq (by rw [hG,add_zero]; simp [D,f,not_and]))

theorem slice_consistent {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m) :
    Consistent P m.estimate t :=
  slice_consistent_near hp s A ha t m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

end Asymptotics.Frechet

end
