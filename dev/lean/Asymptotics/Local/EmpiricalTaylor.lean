module

public import Asymptotics.Basic.Empirical
public import Asymptotics.Confine.Basic
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false

/-! # Uniform and Taylor control of empirical means

Near a point of a finite-dimensional space, a dominated continuous
family of empirical means is uniformly close to its population mean
with probability tending to one. Empirical means of differentiable
summands have the expected first and second-order expansions.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace Matrix ENNReal

namespace Asymptotics.EmpiricalTaylor

section Uniform

variable {Ω X E F : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
  [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

theorem uniform_near (sample : IIDSample P ν) {p : E} {r : ℝ} (hr : 0 < r)
    {f : X → E → F}
    (hc : ∀ x, ContinuousOn (f x) (Metric.closedBall p r))
    (hm : ∀ q ∈ Metric.closedBall p r, Measurable (fun x ↦ f x q))
    {B : X → ℝ} (hBi : Integrable B ν)
    (hb : ∀ x q, q ∈ Metric.closedBall p r → ‖f x q‖ ≤ B x)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ρ ≤ r ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧
        ∀ q, dist q p ≤ ρ → ‖empiricalMean sample (fun x ↦ f x q) n ω-
          ∫ x, f x p ∂ν‖ ≤ ε := by
  let K := Metric.closedBall p r
  let : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_closedBall p r)
  let : Nonempty K := ⟨⟨p,Metric.mem_closedBall_self hr.le⟩⟩
  let t : K := ⟨p,Metric.mem_closedBall_self hr.le⟩
  let g (x : X) (q : K) := f x q
  let M (q : K) := ∫ x, g x q ∂ν
  let v (x : X) : C(K,F) := ⟨g x,(hc x).domRestrict⟩
  have hMc : Continuous M := continuous_of_dominated (bound := B)
    (fun q ↦ (hm q q.prop).aestronglyMeasurable)
    (fun q ↦ ae_of_all _ fun x ↦ hb x q q.prop) hBi
    (ae_of_all _ fun x ↦ (hc x).domRestrict)
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr fun q ↦ hm q q.prop
  have hvi : Integrable v ν := hBi.mono' hv.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x) ((norm_nonneg _).trans (hb x p t.prop))).mpr fun q ↦ hb x q q.prop)
  let w : C(K,F) := ⟨M,hMc⟩
  have he (q : K) : (∫ x, v x ∂ν) q = w q := by
    let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q
    exact (ev.integral_comp_comm hvi).symm
  have heq : (∫ x, v x ∂ν) = w := ContinuousMap.ext he
  have hLLN := sample.empiricalMean_tendsto_ae hv hvi
  obtain ⟨ρ,hρ,hnear⟩ := Metric.continuousAt_iff.mp (hMc.continuousAt (x := t)) (ε/2) (half_pos hε)
  let R := min (ρ/2) r
  let G (n : ℕ) : Set Ω := {ω | 0 < n ∧ ‖empiricalMean sample v n ω-w‖ < ε/2}
  refine ⟨R,lt_min (half_pos hρ) hr,min_le_right _ _,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have hh : AEMeasurable (fun ω ↦ ‖empiricalMean sample v n ω-w‖) P := by
          exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
            (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const w).norm
        simpa [G,hn] using (nullMeasurableSet_lt hh (aemeasurable_const (b := ε/2)))
      · simp [G,hn]
    · filter_upwards [hLLN] with ω hω
      rw [heq] at hω
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hω _ (half_pos hε)]
        with n hn ht
      exact ⟨hn,by simpa [dist_eq_norm] using ht⟩
  · intro n ω hw
    refine ⟨hw.1,?_⟩
    intro q hq
    let q' : K := ⟨q,Metric.mem_closedBall.mpr (hq.trans (min_le_right _ _))⟩
    have hq' : dist q' t < ρ := hq.trans_lt ((min_le_left _ _).trans_lt (half_lt_self hρ))
    have hpop : ‖M q'-M t‖ < ε/2 := by simpa [dist_eq_norm] using hnear hq' 
    have hmean : ‖empiricalMean sample (fun x ↦ f x q) n ω-M q'‖ < ε/2 := by
      let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q'
      have heval : ev (empiricalMean sample v n ω-w) =
          empiricalMean sample (fun x ↦ f x q) n ω-M q' := by
        unfold empiricalMean
        simp only [map_sub,map_smul,map_sum]
        rfl
      rw [← heval]
      exact (ContinuousMap.norm_coe_le_norm _ q').trans_lt hw.2
    change ‖empiricalMean sample (fun x ↦ f x q) n ω-M t‖ ≤ ε
    have hsplit : empiricalMean sample (fun x ↦ f x q) n ω-M t =
        (empiricalMean sample (fun x ↦ f x q) n ω-M q')+(M q'-M t) := by abel
    rw [hsplit]
    exact (norm_add_le _ _).trans (by linarith)

end Uniform


section Taylor

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] {P : Measure Ω} {ν : Measure X}

theorem mean_derivative (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {S : Set E}
    (hd : ∀ x q, q ∈ S → HasFDerivAt (L x) (innerSL ℝ (g x q)) q)
    (n : ℕ) (ω : Ω) {q : E} (hq : q ∈ S) :
    HasFDerivAt (fun q ↦ empiricalMean sample (fun x ↦ L x q) n ω)
      (innerSL ℝ (empiricalMean sample (fun x ↦ g x q) n ω)) q := by
  unfold empiricalMean
  rw [map_smul,map_sum]
  exact (HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ hd _ _ hq).const_smul (n:ℝ)⁻¹

theorem mean_gradient_derivative (sample : IIDSample P ν) {g : X → E → E}
    {H : X → E → E →L[ℝ] E} {S : Set E}
    (hd : ∀ x q, q ∈ S → HasFDerivAt (g x) (H x q) q)
    (n : ℕ) (ω : Ω) {q : E} (hq : q ∈ S) :
    HasFDerivAt (fun q ↦ empiricalMean sample (fun x ↦ g x q) n ω)
      (empiricalMean sample (fun x ↦ H x q) n ω) q := by
  unfold empiricalMean
  exact (HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ hd _ _ hq).const_smul (n:ℝ)⁻¹

theorem mean_first_order (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {p q : E} {r ε : ℝ} (hr : 0 ≤ r) (hε : 0 ≤ ε)
    (hq : q ∈ Metric.closedBall p r)
    (hd : ∀ x w, w ∈ Metric.closedBall p r →
      HasFDerivAt (L x) (innerSL ℝ (g x w)) w)
    (n : ℕ) (ω : Ω) (A : E)
    (hb : ∀ w ∈ Metric.closedBall p r,
      ‖empiricalMean sample (fun x ↦ g x w) n ω-A‖ ≤ ε) :
    |empiricalMean sample (fun x ↦ L x q) n ω-
      empiricalMean sample (fun x ↦ L x p) n ω-⟪A,q-p⟫_ℝ| ≤ ε*‖q-p‖ := by
  let F (w : E) := empiricalMean sample (fun x ↦ L x w) n ω-⟪A,w⟫_ℝ
  have hD (w : E) (hw : w ∈ Metric.closedBall p r) :
      HasFDerivWithinAt F
        (innerSL ℝ (empiricalMean sample (fun x ↦ g x w) n ω-A))
        (Metric.closedBall p r) w := by
    have h := (mean_derivative sample hd n ω hw).sub (innerSL ℝ A).hasFDerivAt
    rw [← map_sub] at h
    exact h.hasFDerivWithinAt
  have hB (w : E) (hw : w ∈ Metric.closedBall p r) :
      ‖innerSL ℝ (empiricalMean sample (fun x ↦ g x w) n ω-A)‖ ≤ ε := by
    rw [innerSL_apply_norm]
    exact hb w hw
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hD hB
    (convex_closedBall p r) (Metric.mem_closedBall_self hr) hq
  rw [Real.norm_eq_abs] at h
  have he : F q-F p =
      empiricalMean sample (fun x ↦ L x q) n ω-
        empiricalMean sample (fun x ↦ L x p) n ω-⟪A,q-p⟫_ℝ := by
    unfold F
    rw [inner_sub_right]
    ring
  rwa [he] at h

theorem mean_second_order (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E} {p q : E} {r ε : ℝ}
    (hr : 0 ≤ r) (hε : 0 ≤ ε) (hq : q ∈ Metric.closedBall p r)
    (hd : ∀ x w, w ∈ Metric.closedBall p r →
      HasFDerivAt (L x) (innerSL ℝ (g x w)) w)
    (hg : ∀ x w, w ∈ Metric.closedBall p r → HasFDerivAt (g x) (H x w) w)
    (n : ℕ) (ω : Ω) (J : E →L[ℝ] E)
    (hb : ∀ w ∈ Metric.closedBall p r,
      ‖empiricalMean sample (fun x ↦ H x w) n ω-J‖ ≤ ε) :
    |empiricalMean sample (fun x ↦ L x q) n ω-
      empiricalMean sample (fun x ↦ L x p) n ω-
      ⟪empiricalMean sample (fun x ↦ g x p) n ω,q-p⟫_ℝ-
      ⟪J (q-p),q-p⟫_ℝ/2| ≤ ε*‖q-p‖^2 := by
  let d := q-p
  let A := empiricalMean sample (fun x ↦ g x p) n ω
  let F (w : E) := empiricalMean sample (fun x ↦ g x w) n ω-J w
  have hD (w : E) (hw : w ∈ Metric.closedBall p r) :
      HasFDerivWithinAt F (empiricalMean sample (fun x ↦ H x w) n ω-J)
        (Metric.closedBall p r) w :=
    ((mean_gradient_derivative sample hg n ω hw).sub J.hasFDerivAt).hasFDerivWithinAt
  have hgrad (w : E) (hw : w ∈ Metric.closedBall p r) :
      ‖empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p)‖ ≤ ε*‖w-p‖ := by
    have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hD hb
      (convex_closedBall p r) (Metric.mem_closedBall_self hr) hw
    have he : F w-F p =
        empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p) := by
      simp only [F,A,map_sub]
      abel
    rwa [he] at h
  let line (t : ℝ) := p+t • d
  have hline (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : line t ∈ Metric.closedBall p r := by
    have he : line t = (1-t) • p+t • q := by
      dsimp [line,d]
      rw [smul_sub,sub_smul,one_smul]
      abel
    rw [he]
    exact convex_closedBall p r (Metric.mem_closedBall_self hr) hq
      (sub_nonneg.mpr ht.2) ht.1 (by ring)
  let l (t : ℝ) := empiricalMean sample (fun x ↦ L x (line t)) n ω-
    t*⟪A,d⟫_ℝ-t^2*⟪J d,d⟫_ℝ/2
  have hd' (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt l
        (⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ)
        (Icc 0 1) t := by
    have hl : HasDerivAt line d t := by
      exact ((hasDerivAt_id t).smul_const d).const_add p |>.congr_deriv (by simp)
    have h := (mean_derivative sample hd n ω (hline t ht)).comp_hasDerivAt t hl
    have h' := (h.sub ((hasDerivAt_id t).mul_const ⟪A,d⟫_ℝ)).sub
      ((((hasDerivAt_id t).pow 2).mul_const ⟪J d,d⟫_ℝ).div_const 2)
    apply h'.hasDerivWithinAt.congr_deriv
    simp only [line,add_sub_cancel_left,map_smul,inner_sub_left,real_inner_smul_left,
      one_mul,id_eq, Nat.cast_ofNat,pow_one,innerSL_apply_apply]
    ring
  have hb' (t : ℝ) (ht : t ∈ Ico (0:ℝ) 1) :
      ‖⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ‖ ≤
        ε*‖q-p‖^2 := by
    have hh := hgrad (line t) (hline t ⟨ht.1,ht.2.le⟩)
    have hnorm : ‖line t-p‖ ≤ ‖d‖ := by
      change ‖p+t • d-p‖ ≤ ‖d‖
      rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
      exact mul_le_of_le_one_left (norm_nonneg _) ht.2.le
    calc
      _ ≤ ‖empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p)‖*‖d‖ :=
        norm_inner_le_norm _ _
      _ ≤ ε*‖d‖*‖d‖ := mul_le_mul_of_nonneg_right
        (hh.trans (mul_le_mul_of_nonneg_left hnorm hε)) (norm_nonneg _)
      _ = _ := by unfold d; ring
  have h := norm_image_sub_le_of_norm_deriv_le_segment_01' hd' hb'
  have he1 : line 1 = q := by simp [line,d,add_comm p q]
  have he0 : line 0 = p := by simp [line]
  rw [Real.norm_eq_abs] at h
  simpa [l,he1,he0,d,A,sub_eq_add_neg,add_assoc,add_comm,add_left_comm] using h

end Taylor

end Asymptotics.EmpiricalTaylor
