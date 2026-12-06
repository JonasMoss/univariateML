module

public import Asymptotics.Families.NSBetaConditionalStatistics
public import Asymptotics.Families.NSBetaCriticalFit
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.NSBetaConditionalJoint

open NSBetaConditionalStatistics NSBetaCriticalJoint NSBetaMixedScores NSBetaMixedContrast
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def partition (p : V) := Beta.logPartition (p 0,p 1)

noncomputable def criterion (p : V) (n : ℕ) (T : ℝ×ℝ) (q : V) :=
  (q 0-p 0)*T.1+(q 1-p 1)*T.2-((n:ℝ)-1)*(partition q-partition p)

noncomputable def data (p : V) (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : ℝ×ℝ :=
  (leftSum s n w,rightSum s n w)

noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (v : F) :=
  criterion p n (data p s n w) (nuisance p e n v)

noncomputable def regularQuadratic (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (v : F) :=
  ⟪regularScore p e s n w,v⟫-⟪op (freeInfo p e) v,v⟫/2

theorem partition_continuousAt {p : V} (ha : 0<p 0) (hb : 0<p 1) :
    ContinuousAt partition p := by
  have hpos : ∀ᶠ q : V in 𝓝 p,0<q 0 ∧ 0<q 1 :=
    (((PiLp.continuous_apply 2 _ 0).continuousAt.eventually (Ioi_mem_nhds ha))).and
      ((PiLp.continuous_apply 2 _ 1).continuousAt.eventually (Ioi_mem_nhds hb))
  have hG (t : ℝ) (ht : 0<t) : ContinuousAt (log ∘ Gamma) t :=
    (Beta.analyticAt_logGamma ht).continuousAt
  have h := (((hG (p 0) ha).comp (f := fun x : V ↦ x 0) (PiLp.continuous_apply 2 _ 0).continuousAt).add
    ((hG (p 1) hb).comp (f := fun x : V ↦ x 1) (PiLp.continuous_apply 2 _ 1).continuousAt)).sub
    ((hG (p 0+p 1) (add_pos ha hb)).comp (f := fun x : V ↦ x 0+x 1)
      ((PiLp.continuous_apply 2 _ 0).add (PiLp.continuous_apply 2 _ 1)).continuousAt)
  apply h.congr_of_eventuallyEq
  filter_upwards [hpos] with q hq
  exact Beta.logPartition_eq (show (q 0,q 1)∈UnivariateML.Beta.domain from hq)

theorem partition_uniform {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (M δ : ℝ) (hM : 0<M) (hδ : 0<δ) :
    ∀ᶠ n : ℕ in atTop, ∀ v : F, ‖v‖≤M →
      |partition (nuisance p e n v)-partition p|<δ := by
  obtain ⟨ρ,hρ,hball⟩ := Metric.mem_nhds_iff.mp
    ((partition_continuousAt ha hb).tendsto (Metric.ball_mem_nhds (partition p) hδ))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M/ρ)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro v hv
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hnuis : dist (nuisance p e n v) p<ρ := by
    rw [dist_eq_norm]
    unfold nuisance
    rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs'),
      (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _) v]
    have H := (div_lt_iff₀ hρ).mp (show M/ρ<sqrt (n:ℝ) from hn)
    have hh : ‖v‖/sqrt (n:ℝ)<ρ := (div_lt_iff₀ hs').mpr (by linarith)
    simpa [div_eq_mul_inv,mul_comm] using hh
  have H := hball (Metric.mem_ball.mpr hnuis)
  exact Metric.mem_ball.mp H |>.trans_eq rfl

/-- Exact difference of the deleted-extreme likelihood contrast and
the original fixed-support likelihood contrast. -/
theorem contrast_difference {p : V} (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (v : F) :
    let q := nuisance p e n v
    jointContrast p e s n w v-
      (contrast (fun i : Fin n ↦ s.obs i w) (q 0) (q 1) 0 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0) =
      (q 0-p 0)*(leftSum s n w-∑ i : Fin n,log (s.obs i w))+
      (q 1-p 1)*(rightSum s n w-∑ i : Fin n,log (1-s.obs i w))+
      (partition q-partition p) := by
  dsimp only
  unfold jointContrast criterion data contrast partition
  simp only [add_zero,log_one,mul_zero,sub_zero]
  ring

theorem uniform_difference {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|jointContrast p e s n w v-
        (contrast (fun i : Fin n ↦ s.obs i w) (nuisance p e n v 0) (nuisance p e n v 1) 0 0-
           contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0)|}) atTop (𝓝 0) := by
  have hL := tendstoInMeasure_iff_norm.mp (left_error ha hb ha1 s) (ε/(4*M)) (by positivity)
  have hR := tendstoInMeasure_iff_norm.mp (right_error ha hb (by linarith) s) (ε/(4*M)) (by positivity)
  have H := hL.add hR
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [partition_uniform ha hb e M (ε/2) hM (by positivity),eventually_gt_atTop (0:ℕ)] with n hp hn
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  let q := nuisance p e n v
  let d0 := leftSum s n w-∑ i : Fin n,log (s.obs i w)
  let d1 := rightSum s n w-∑ i : Fin n,log (1-s.obs i w)
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have h0 : |(sqrt (n:ℝ))⁻¹*d0|<ε/(4*M) := by
    apply lt_of_not_ge
    intro hh
    apply hbad
    left
    simpa [Real.norm_eq_abs,d0] using hh
  have h1 : |(sqrt (n:ℝ))⁻¹*d1|<ε/(4*M) := by
    apply lt_of_not_ge
    intro hh
    apply hbad
    right
    simpa [Real.norm_eq_abs,d1] using hh
  have hq (i : Fin 2) : |q i-p i|≤M/sqrt (n:ℝ) :=
    (nuisance_norm e hn v i).trans (div_le_div_of_nonneg_right hv hs.le)
  rw [contrast_difference] at herr
  change ε≤|(q 0-p 0)*d0+(q 1-p 1)*d1+(partition q-partition p)| at herr
  have hsum := (abs_add_le ((q 0-p 0)*d0+(q 1-p 1)*d1) (partition q-partition p)).trans
    (add_le_add_left (abs_add_le ((q 0-p 0)*d0) ((q 1-p 1)*d1)) _)
  simp only [abs_mul] at hsum
  have hterm (i : Fin 2) (d : ℝ) (hd : |(sqrt (n:ℝ))⁻¹*d|<ε/(4*M)) :
      |q i-p i| * |d|<ε/4 := by
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs)] at hd
    calc
      _ ≤ (M/sqrt (n:ℝ))* |d| := mul_le_mul_of_nonneg_right (hq i) (abs_nonneg _)
      _ = M*((sqrt (n:ℝ))⁻¹* |d|) := by ring
      _ < M*(ε/(4*M)) := mul_lt_mul_of_pos_left hd hM
      _ = _ := by field_simp [hM.ne']
  linarith [herr.trans hsum,hterm 0 d0 h0,hterm 1 d1 h1,hp v hv]

theorem uniform_quadratic {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|jointContrast p e s n w v-regularQuadratic p e s n w v|}) atTop (𝓝 0) := by
  have hL := uniform_difference ha hb ha1 e s M (ε/2) hM (by positivity)
  have hR := uniform_regular ha hb e s M (ε/2) hM (by positivity)
  have H := hL.add hR
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨v,hv,hh⟩
  let q := nuisance p e n v
  let D := contrast (fun i : Fin n ↦ s.obs i w) (q 0) (q 1) 0 0-
    contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0
  by_contra hbad
  have hA : |jointContrast p e s n w v-D|<ε/2 := lt_of_not_ge fun h ↦ hbad (Or.inl ⟨v,hv,h⟩)
  have hB : |D-regularQuadratic p e s n w v|<ε/2 := by
    apply lt_of_not_ge
    intro h
    apply hbad
    right
    refine ⟨v,hv,?_⟩
    unfold regularQuadratic at h
    dsimp [D,q] at h
    convert h using 2 <;> ring
  have H := abs_add_le (jointContrast p e s n w v-D) (D-regularQuadratic p e s n w v)
  rw [sub_add_sub_cancel] at H
  linarith

end Asymptotics.NSBetaConditionalJoint
