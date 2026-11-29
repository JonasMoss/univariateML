module

public import UnivariateML.Generic.CT1GammaScoreProfile
public import UnivariateML.Generic.CT1ProfileContinuity
public import UnivariateML.Generic.CT1ProfileSeam
public import UnivariateML.Generic.CT1GapLimit

/-! Continuity of the weighted centered gamma profile when the weights
and log levels vary, including the zero-power endpoint. -/

@[expose] public section

namespace UnivariateML.CT1WeightedProfile

open Real Set Filter
open scoped Topology

noncomputable section

variable {n : ℕ}

def mean (x w : Fin n → ℝ) : ℝ := ∑ i, w i*x i

def variance (x w : Fin n → ℝ) : ℝ := ∑ i, w i*(x i-mean x w)^2

def rawMoment (x w : Fin n → ℝ) (p : ℝ) : ℝ := ∑ i, w i*exp (p*x i)

def cumulant (x w : Fin n → ℝ) (p : ℝ) : ℝ := log (rawMoment x w p)-p*mean x w

def normal (x w : Fin n → ℝ) : ℝ := -log (2*π)/2-log (variance x w)/2-1/2

def value (x w : Fin n → ℝ) (p k : ℝ) : ℝ :=
  log p+k*log k-k-log (Gamma k)-k*cumulant x w p

set_option maxHeartbeats 1800000 in
/-- The centered nuisance profile is attained at each strictly positive
power and extends continuously to the weighted lognormal fit at zero. -/
theorem continuous_fit {α : Type*} [TopologicalSpace α] {S : Set α}
    {x w : α → Fin n → ℝ}
    (hx : ∀ i, ContinuousOn (fun a ↦ x a i) S)
    (hw : ∀ i, ContinuousOn (fun a ↦ w a i) S)
    (hMass : ∀ a ∈ S, ∑ i, w a i = 1)
    (hV : ∀ a ∈ S, 0 < variance (x a) (w a))
    (hR : ∀ a ∈ S, ∀ p > 0, 0 < rawMoment (x a) (w a) p)
    (hK : ∀ a ∈ S, ∀ p > 0, 0 < cumulant (x a) (w a) p) :
    ∃ L : α × ℝ → ℝ, ContinuousOn L (S ×ˢ Ici 0) ∧
      (∀ a ∈ S, L (a,0)=normal (x a) (w a)) ∧
      ∀ a ∈ S, ∀ p > 0,
        (∃ k > 0, value (x a) (w a) p k = L (a,p)) ∧
        ∀ k > 0, value (x a) (w a) p k ≤ L (a,p) := by
  classical
  let D : Set (α × ℝ) := S ×ˢ Ioi 0
  let T : Set (α × ℝ) := S ×ˢ ({0} : Set ℝ)
  let K (z : α × ℝ) := cumulant (x z.1) (w z.1) z.2
  have hfit (z : α × ℝ) (hz : z ∈ D) :=
    CT1GammaScoreProfile.exists_score_profile (hK z.1 hz.1 z.2 hz.2)
  let k (z : α × ℝ) := if hz : z ∈ D then Classical.choose (hfit z hz) else 1
  have hk (z : α × ℝ) (hz : z ∈ D) :
      0 < k z ∧ Gamma.scoreGap (k z)=K z ∧
      ∀ b > 0, b*log b-b-log (Gamma b)-b*K z ≤
        k z*log (k z)-k z-log (Gamma (k z))-k z*K z := by
    simpa only [k,K,dif_pos hz] using Classical.choose_spec (hfit z hz)
  let F (z : α × ℝ) := value (x z.1) (w z.1) z.2 (k z)
  let N (a : α) := normal (x a) (w a)
  let L (z : α × ℝ) := if 0 < z.2 then F z else N z.1
  have hmean : ContinuousOn (fun a ↦ mean (x a) (w a)) S :=
    continuousOn_finsetSum _ (fun i _ ↦ (hw i).mul (hx i))
  have hVar : ContinuousOn (fun a ↦ variance (x a) (w a)) S :=
    continuousOn_finsetSum _ (fun i _ ↦ (hw i).mul (((hx i).sub hmean).pow 2))
  have hN : ContinuousOn N S := by
    unfold N normal
    exact (continuousOn_const.sub ((hVar.log (fun a ha ↦ (hV a ha).ne')).div_const 2)).sub
      continuousOn_const
  have hfst : MapsTo Prod.fst D S := fun _ hz ↦ hz.1
  have hcd : ContinuousOn Prod.snd D := continuous_snd.continuousOn
  have hxD (i : Fin n) : ContinuousOn (fun z : α × ℝ ↦ x z.1 i) D :=
    (hx i).comp continuous_fst.continuousOn hfst
  have hwD (i : Fin n) : ContinuousOn (fun z : α × ℝ ↦ w z.1 i) D :=
    (hw i).comp continuous_fst.continuousOn hfst
  have hraw : ContinuousOn (fun z : α × ℝ ↦ rawMoment (x z.1) (w z.1) z.2) D := by
    exact continuousOn_finsetSum _ (fun i _ ↦ (hwD i).mul (continuous_exp.comp_continuousOn (hcd.mul (hxD i))))
  have hCK : ContinuousOn K D :=
    (hraw.log (fun z hz ↦ (hR z.1 hz.1 z.2 hz.2).ne')).sub
      (hcd.mul (hmean.comp continuous_fst.continuousOn hfst))
  have hCk := CT1ProfileContinuity.continuous_score_inverse
    (fun z hz ↦ (hk z hz).1) (fun z hz ↦ (hk z hz).2.1) hCK
  have hCΓ : ContinuousOn (fun z ↦ log (Real.Gamma (k z))) D := by
    intro z hz
    exact (((Real.hasDerivAt_Gamma_of_pos (hk z hz).1).continuousAt.log
      (Gamma_pos_of_pos (hk z hz).1).ne')).comp_continuousWithinAt (hCk z hz)
  have hCF : ContinuousOn F D :=
    (((hcd.log (fun z hz ↦ (show 0 < z.2 from hz.2).ne')).add
      (hCk.mul (hCk.log (fun z hz ↦ (hk z hz).1.ne')))).sub hCk).sub hCΓ |>.sub (hCk.mul hCK)
  have hEq : EqOn L F D := fun z hz ↦ if_pos hz.2
  have hEqN : EqOn L (N ∘ Prod.fst) T := by
    rintro ⟨a,p⟩ hz
    have he : p=0 := hz.2
    simp [L,he]
  have hS : D ∪ T = S ×ˢ Ici 0 := by
    ext ⟨a,p⟩
    simp only [mem_union,D,T,mem_prod,mem_singleton_iff,mem_Ioi,mem_Ici]
    constructor
    · rintro (⟨ha,hp⟩ | ⟨ha,rfl⟩)
      · exact ⟨ha,hp.le⟩
      · exact ⟨ha,le_rfl⟩
    · rintro ⟨ha,hp⟩
      rcases hp.eq_or_lt with hp | hp
      · exact Or.inr ⟨ha,hp.symm⟩
      · exact Or.inl ⟨ha,hp⟩
  refine ⟨L,?_,fun _ _ ↦ by simp [L,N],?_⟩
  · rw [← hS]
    rintro ⟨a,p⟩ (hz | hz)
    · apply continuousWithinAt_union.mpr
      refine ⟨(hCF.congr hEq) _ hz, ?_⟩
      exact continuousWithinAt_of_notMem_closure (by
        intro hh
        have hc : closure T ⊆ (univ : Set α) ×ˢ ({0} : Set ℝ) :=
          closure_minimal (fun _ hz ↦ ⟨mem_univ _,hz.2⟩)
            (isClosed_univ.prod isClosed_singleton)
        exact (show 0 < p from hz.2).ne' (hc hh).2)
    · have hp : p=0 := hz.2
      subst p
      apply continuousWithinAt_union.mpr
      have hNT : ContinuousOn (N ∘ Prod.fst) T :=
        hN.comp continuous_fst.continuousOn (fun z (hz : z ∈ T) ↦ hz.1)
      refine ⟨?_,(hNT.congr hEqN) _ hz⟩
      let l := 𝓝[D] ((a,0) : α × ℝ)
      have hpos : ∀ᶠ z in l, z ∈ D := self_mem_nhdsWithin
      have ht : Tendsto Prod.snd l (𝓝 (0:ℝ)) :=
        continuous_snd.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
      have ht' : ∀ᶠ z in l, 0 < z.2 := hpos.mono (fun z hz ↦ hz.2)
      have ha : a ∈ S := hz.1
      have hfst' : Tendsto Prod.fst l (𝓝[S] a) := tendsto_nhdsWithin_iff.mpr
        ⟨continuous_fst.continuousAt.tendsto.mono_left nhdsWithin_le_nhds,
         hpos.mono fun z hz ↦ hz.1⟩
      have hx' (i : Fin n) :
          Tendsto (fun z : α × ℝ ↦ x z.1 i) l (𝓝 (x a i)) := by
        have h : Tendsto (fun a ↦ x a i) (𝓝[S] a) (𝓝 (x a i)) := hx i a ha
        exact h.comp hfst' 
      have hw' (i : Fin n) :
          Tendsto (fun z : α × ℝ ↦ w z.1 i) l (𝓝 (w a i)) := by
        have h : Tendsto (fun a ↦ w a i) (𝓝[S] a) (𝓝 (w a i)) := hw i a ha
        exact h.comp hfst' 
      have hKL : Tendsto (fun z ↦ K z/z.2^2) l (𝓝 (variance (x a) (w a)/2)) :=
        CT1GapLimit.weighted_limit hx' hw' (hpos.mono fun z hz ↦ hMass z.1 hz.1)
          ht (ht'.mono fun z hz ↦ hz.ne') (hpos.mono fun z hz ↦ hR z.1 hz.1 z.2 hz.2)
      have hlim := CT1ProfileSeam.profile_limit (hV a ha) ht ht'
        (hpos.mono (fun z hz ↦ (hk z hz).1)) (hpos.mono (fun z hz ↦ (hk z hz).2.1))
        hKL (tendsto_const_nhds (x := (0 : ℝ)))
      change Tendsto L l (𝓝 (L (a,0)))
      rw [show L (a,0)=N a by simp [L]]
      simp only [sub_zero] at hlim
      apply hlim.congr'
      exact hpos.mono (fun z hz ↦ (hEq hz).symm)
  · intro a ha p hp
    have hh := hk (a,p) ⟨ha,hp⟩
    rw [show L (a,p)=F (a,p) from if_pos hp]
    refine ⟨⟨k (a,p),hh.1,rfl⟩,fun b hb ↦ ?_⟩
    have h := hh.2.2 b hb
    unfold F value
    linarith only [h]

end
end UnivariateML.CT1WeightedProfile
end
