module

public import Asymptotics.Families.FKMLContactRegularFaceStationary
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A uniform one-sided test of the fitted regular direction

Choose the test size before applying the two quadratic expansions.
The direction can depend on the sample. The same choice works on a
bounded window for both the fitted coordinates and that direction.

## Deviations
The score test is stated on bounded windows for the minimum, the
root-n fitted displacement and the test direction.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {b : Bool} {ε R : ℝ}

def scaled (t : ℝ) (n : ℕ) (q : Chart) : V := √(n : ℝ) • fitCoord t q

def J (t : ℝ) := Matrix.toEuclideanCLM (𝕜:=ℝ) (info t)

private theorem step_size {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {L : E →L[ℝ] E} (H : Information L) (B : ℝ) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ ∈ Ioc (0 : ℝ) 1, ∃ η > (0 : ℝ), ∀ Z x d : E, ‖d‖ ≤ R →
      criterion L Z (x + δ • d) ≤ criterion L Z x + B * δ ^ 2 + 4 * η →
      -ε ≤ ⟪Z - L x, d⟫ := by
  let C := B + ‖L‖ * R^2 + 1
  have ht : Tendsto (fun y : ℝ ↦ C * y) (𝓝[>] 0) (𝓝 0) := by
    have hc : Continuous (fun y : ℝ ↦ C * y) := by fun_prop
    simpa using hc.continuousWithinAt (x := 0) (s := Ioi 0) |>.tendsto
  obtain ⟨δ, hd, hc⟩ := ((show ∀ᶠ x : ℝ in 𝓝[>] 0, x ∈ Ioo 0 1 from
    (Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1))).and
    (ht.eventually_lt_const (half_pos he))).exists
  have hδ := hd.1
  refine ⟨δ, ⟨hδ, hd.2.le⟩, δ * ε / 8, by positivity, fun Z x d hr h ↦ ?_⟩
  have hi := criterion_sub H Z (x + δ • d) x
  rw [add_sub_cancel_left, map_smul, real_inner_smul_left, real_inner_smul_right,
    real_inner_smul_right, ← neg_sub Z (L x), inner_neg_left] at hi
  have hh := mul_le_mul_of_nonneg_right hc.le hδ.le
  have hl : -⟪L d,d⟫ ≤ ‖L‖ * R^2 := by
    rw [sq,← mul_assoc]
    exact ((neg_le_abs _).trans (abs_real_inner_le_norm _ _)).trans (mul_le_mul
      ((L.le_opNorm d).trans (mul_le_mul_of_nonneg_left hr (norm_nonneg _))) hr
      (norm_nonneg _) (by positivity))
  unfold C at hh
  apply le_of_mul_le_mul_left _ hδ
  linarith only [hh, hi, h, mul_le_mul_of_nonneg_right hl (sq_nonneg δ),
    show 0 ≤ ‖L‖ * R^2 * δ^2 by positivity, sq_nonneg δ]

private theorem root_step {n : ℕ} (hn : 0 < n) {d : V} {δ : ℝ} (hd : δ ∈ Ioc (0:ℝ) 1)
    (hr : ‖d‖ ≤ R) :
    let r := δ / √(n:ℝ)
    ‖r • d‖ ≤ R/√(n:ℝ) ∧ (n:ℝ) * ‖r • d‖ ^ 2 ≤ R^2 * δ^2 ∧
      √(n:ℝ) • (r • d) = δ • d := by
  intro r
  have hn' : 0 < √(n:ℝ) := by positivity
  have hδ := hd.1
  have hr' : 0 < r := by unfold r; positivity
  rw [norm_smul,Real.norm_of_nonneg hr'.le,smul_smul]
  have he : √(n:ℝ) * r = δ := mul_div_cancel₀ _ hn'.ne'
  rw [he]
  refine ⟨?_,?_,rfl⟩
  · rw [le_div_iff₀ hn',mul_comm,← mul_assoc,he]
    exact (mul_le_of_le_one_left (norm_nonneg _) hd.2).trans hr
  rw [← sq_sqrt (Nat.cast_nonneg n),← mul_pow,← mul_assoc,he,mul_pow,mul_comm]
  exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (norm_nonneg _) hr 2) (sq_nonneg _)

theorem slope (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ q, Near t f q →
      IsMaxOn (logTotal s t n w) (holds t f) q → ¬binds b q →
      0 ≤ fixedEdge s t n w → sampleMin (leftGaps s 1 t) n w - edge q ∈ Icc 0 (margin n) →
      (n:ℝ) * sampleMin (leftGaps s 1 t) n w ≤ R → ‖scaled t n q‖ ≤ R → ‖dir f b q‖ ≤ R →
      -ε ≤ ⟪normalizedScore s (scores t) n w - J t (scaled t n q), dir f b q⟫ := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hR' : 0 < 2*R := by positivity
  obtain ⟨B,hB,hctrl⟩ := control s ht hR
  obtain ⟨δ,hδ,η,hη,htest⟩ := step_size (matrixInformation (moments ht).posDef) (B*R^2) hR he
  have hl : Tendsto (fun n : ℕ ↦ δ / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [Clearance.separated s ht' hR,clamped s ht,support s ht hR',
      shifted_expansion_perturbed s ht hR' hη,hctrl η hη] with w hs hc hp hx hC
  filter_upwards [hs,hc,hp,hx,hC,eventually_gt_atTop 0,
    margin_small.eventually_lt_const (by norm_num : (0:ℝ) < 1/4),
    hl.eventually_lt_const (lt_min (by norm_num : (0:ℝ) < 1/4) (by positivity : 0 < η/64))]
    with n hs' hc' hp' hx' hC' hn hm hsmall q hq hmax hnb hf hd hg hfit hdir
  obtain ⟨j,hj⟩ := hs' hg
  let m := sampleMin (leftGaps s 1 t) n w
  let N := √(n:ℝ)
  have hn' : 0 < (n:ℝ) := by positivity
  have hN : 0 < N := by unfold N; positivity
  have hδ₀ := hδ.1
  let r := δ/N
  let x := fitCoord t q
  let d := r • dir f b q
  have hr : 0 < r := by unfold r; positivity
  have hm₀ : 0 ≤ m := (sub_nonneg.mp hf).trans' (margin_mem hn).1.le
  have hm' : m ≤ R/(n:ℝ) := (le_div_iff₀ hn').mpr ((mul_comm _ _).trans_le hg)
  obtain ⟨u,hu,hu₀,hu'⟩ := hc' j hj hf (edge q)
    ⟨sub_le_comm.mp hd.2,sub_nonneg.mp hd.1⟩
  have huj : u j ≤ margin n := by
    have h := hu' j hj.1
    have hj₀ : (leftGaps s 1 t).obs j w = sampleMin (leftGaps s 1 t) n w := hj.2.1
    rw [adjusted,ite_eq_left rfl,hj₀,fixedEdge,sub_sub_cancel,gap,rpow_one,one_mul] at h
    have hv := (hu j hj.1).2.1
    linarith only [h,hv.1,(FKMLWindows.opposite_bounds ht.1 ht'.2.le hv.1 hv.2).1]
  obtain ⟨hd₀,hd₁,hd₂⟩ := root_step hn hδ hdir
  have hx₀ : ‖x‖ ≤ R/N := by
    rw [le_div_iff₀ hN,mul_comm,← Real.norm_of_nonneg hN.le,← norm_smul]
    exact hfit
  have hz (c : ℝ) (hc : |c| ≤ 1) : ‖line t f b q (c*r)‖ ≤ 2*R/N := by
    rw [line,← smul_smul]
    apply (norm_add_le _ _).trans
    rw [norm_smul,Real.norm_eq_abs]
    have h := (mul_le_of_le_one_left (norm_nonneg d) hc).trans hd₀
    exact (add_le_add hx₀ h).trans_eq (by unfold N; ring)
  have hpos (c : ℝ) (hc : |c| ≤ 1) := hp' m u hu hu₀ _ (hz c hc)
  have h₀ := (inward_valid hb hq ⟨le_rfl,by norm_num⟩).ok
  have h₁ := (inward_valid hb hq ⟨hr.le,(lt_min_iff.mp hsmall).1⟩).ok
  have hpos₀ := hpos 0 (by norm_num)
  have hpos₁ := hpos 1 (by norm_num)
  simp only [zero_mul,one_mul,line,zero_smul,add_zero] at hpos₀ hpos₁ h₀ h₁
  have hc₀ := hC' m ⟨hm₀,hm'⟩ u hu hu₀ x d hx₀ hd₀ h₀.domain h₁.domain
  have hstat := stationarity s ht hb hq hmax hnb hr hj (hd.2.trans hm.le) huj hu' hpos hc₀
  have hx₁ : ‖N • (x + d)‖ ≤ 2*R := by
    have h := hz 1 (by norm_num)
    rw [one_mul] at h
    rw [norm_smul,Real.norm_of_nonneg hN.le,mul_comm]
    exact (le_div_iff₀ hN).mp h
  have hx₂ := hx' m ⟨hm₀,hm'.trans (div_le_div_of_nonneg_right (by linarith) hn'.le)⟩ u hu hu₀
  have h₁' := (abs_le.mp (hx₂ (x+d) hx₁ h₁.domain (hpos₁ h₁))).2
  have h₀' := (abs_le.mp (hx₂ x (hfit.trans (by linarith)) h₀.domain (hpos₀ h₀))).1
  have hcost : B * (n:ℝ) * ‖d‖^2 ≤ B*R^2*δ^2 := by
    rw [mul_assoc,mul_assoc]
    exact mul_le_mul_of_nonneg_left hd₁ hB.le
  have hsm : r < η/64 := (lt_min_iff.mp hsmall).2
  rw [cost_eq (moments ht),smul_add,show √(n:ℝ) • d = δ • dir f b q from hd₂] at h₁'
  rw [cost_eq (moments ht)] at h₀'
  apply htest _ _ _ hdir
  change shiftedSum t n u x ≤ shiftedSum t n u (x+d) + _ + _ + _ at hstat
  unfold scaled
  simp only [x,d,r,N] at hstat hcost hsm h₀' h₁'
  linarith only [hstat,hcost,hsm,h₀',h₁']

end RegularFace
end Asymptotics.FKMLContact
