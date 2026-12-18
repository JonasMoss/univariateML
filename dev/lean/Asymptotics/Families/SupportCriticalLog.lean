module

public import Asymptotics.Families.ParetoClanCriticalQuadratic
public import Asymptotics.Families.NSBetaMixedContrast
import all Asymptotics.Edge.General

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportCriticalLog

/-- Taylor expansion of the log-gap term using a relative clearance.
This bound does not depend on the true density. -/
theorem log_gap_error {d u δ : ℝ} (hd : 0<d) (hδ : 0≤δ) (hδ2 : δ≤1/2)
    (hu : |u|≤δ*d) :
    |log (d+u)-log d-u/d+(u/d)^2/2|≤6*δ*(u/d)^2 := by
  let f (t : ℝ) := log (d+t*u)-t*u/d
  let g (t : ℝ) := u*((d+t*u)⁻¹-d⁻¹)
  let h (t : ℝ) := -u^2*(d+t*u)⁻¹^2
  have hpos (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : 0<d+t*u := by
    have hb : |t*u|≤δ*d := by
      rw [abs_mul,abs_of_nonneg ht.1]
      exact (mul_le_of_le_one_left (abs_nonneg _) ht.2).trans hu
    nlinarith [neg_abs_le (t*u),mul_le_mul_of_nonneg_right hδ2 hd.le]
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    have hh := (((hasDerivAt_id t).mul_const u).const_add d).log (hpos t ht).ne'
    have H := hh.sub (((hasDerivAt_id t).mul_const u).div_const d)
    convert H using 1
    · rfl
    · unfold g; simp only [id_eq,one_mul]; ring
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (h t) t := by
    have hh := (((hasDerivAt_id t).mul_const u).const_add d).inv (hpos t ht).ne'
    have H := (hh.sub_const d⁻¹).const_mul u
    convert H using 1
    · rfl
    · unfold h; simp only [id_eq,one_mul,div_eq_mul_inv,inv_pow]; ring
  have hh (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : ‖h t+(u/d)^2‖≤6*δ*(u/d)^2 := by
    have hb : |t*u|≤δ*d := by
      rw [abs_mul,abs_of_nonneg ht.1]
      exact (mul_le_of_le_one_left (abs_nonneg _) ht.2).trans hu
    have H := ParetoClanCriticalQuadratic.reciprocal_square_shift hd hδ hδ2 hb
    rw [Real.norm_eq_abs,show h t+(u/d)^2 = -u^2*((d+t*u)⁻¹^2-d⁻¹^2) by unfold h; ring,
      abs_mul,abs_neg,abs_of_nonneg (sq_nonneg u)]
    exact (mul_le_mul_of_nonneg_left H (sq_nonneg u)).trans_eq (by ring)
  have H := quadratic_error_of_second_derivative hf hg hh (by positivity)
    (show g 0=0 by simp [g])
  have he : f 1-f 0+(u/d)^2/2=log (d+u)-log d-u/d+(u/d)^2/2 := by simp [f]; ring
  rw [Real.norm_eq_abs,he] at H
  exact H

theorem sum_log_gap_error {n : ℕ} (d : Fin n→ℝ) {u δ : ℝ} (hδ : 0≤δ) (hδ2 : δ≤1/2)
    (hd : ∀ i,0<d i) (hu : ∀ i,|u|≤δ*d i) :
    |(∑ i, (log (d i+u)-log (d i)))-u*∑ i,(d i)⁻¹+u^2/2*(∑ i,(d i)⁻¹^2)|≤
      6*δ*u^2*(∑ i,(d i)⁻¹^2) := by
  have he : (∑ i, (log (d i+u)-log (d i)))-u*∑ i,(d i)⁻¹+u^2/2*(∑ i,(d i)⁻¹^2) =
      ∑ i,(log (d i+u)-log (d i)-u/d i+(u/d i)^2/2) := by
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,div_eq_mul_inv,mul_pow,← Finset.mul_sum]
    rw [show (∑ i, u^2*(d i)⁻¹^2*2⁻¹) = u^2/2*(∑ i,(d i)⁻¹^2) by
      simp_rw [mul_assoc,mul_comm ((d _)⁻¹^2) (2:ℝ)⁻¹,← mul_assoc,← Finset.mul_sum,div_eq_mul_inv]]
    ring
  rw [he]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ i, 6*δ*(u/d i)^2 := Finset.sum_le_sum fun i _ ↦ log_gap_error (hd i) hδ hδ2 (hu i)
    _ = _ := by simp_rw [div_eq_mul_inv,mul_pow,← mul_assoc,← Finset.mul_sum]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

noncomputable def gapContrast (s : IIDSample P ν) (n : ℕ) (w : Ω) (v : ℝ) :=
  ∑ i : Fin n, (log (s.obs i w+v/Endpoint.criticalRate n)-log (s.obs i w))

omit [IsProbabilityMeasure ν] in
/-- Uniform expansion at any diverging scale with clearance and a
deterministic limit for the normalized sum of squared inverse gaps. -/
theorem uniform_log_gap_at (s : IIDSample P ν) {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    {c : ℝ} (hc : 0 < c)
    (hA : TendstoInMeasure P (fun n w ↦
      (∑ i ∈ Finset.range n, (s.obs i w)⁻¹^2)/(r n)^2) atTop (fun _ ↦ c))
    (hclear : ∀ K : ℝ, 0 < K → Tendsto
      (fun n ↦ P.real {w | ∃ i : Fin n, s.obs i w ≤ K/r n}) atTop (𝓝 0))
    (M ε : ℝ) (hM : 0 < M) (hε : 0 < ε) :
    Tendsto (fun n ↦ P.real {w | ∃ v, |v| ≤ M ∧
      ε ≤ |(∑ i : Fin n, (log (s.obs i w + v/r n) - log (s.obs i w))) -
        v/r n*(∑ i : Fin n, (s.obs i w)⁻¹) + c*v^2/2|}) atTop (𝓝 0) := by
  let A n w := (∑ i ∈ Finset.range n,(s.obs i w)⁻¹^2)/(r n)^2
  let gap (n : ℕ) (w : Ω) (v : ℝ) :=
    ∑ i : Fin n, (log (s.obs i w + v/r n) - log (s.obs i w))
  let τ := ε/(2*(M^2+1))
  let δ := min (1/2:ℝ) (τ/(12*(c+τ)))
  have hτ : 0<τ := by dsimp [τ]; positivity
  have hδ : 0<δ := lt_min (by norm_num) (by positivity)
  have hδ2 : δ≤1/2 := min_le_left _ _
  have hδA : 6*δ*(c+τ)≤τ/2 := by
    have H := (le_div_iff₀ (show 0<12*(c+τ) by positivity)).mp (min_le_right (1/2:ℝ) (τ/(12*(c+τ))))
    dsimp [δ]
    nlinarith
  have hE := tendstoInMeasure_iff_measureReal_norm.mp hA τ hτ
  have hF := hclear (M/δ) (div_pos hM hδ)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [zero_add] using hE.add hF) (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [hr.eventually (eventually_gt_atTop 0)] with n hn
  have hrn : 0<r n := hn
  let E := {w | τ≤‖A n w-c‖}
  let F := {w | ∃ i : Fin n,s.obs i w≤(M/δ)/r n}
  have hsub : {w | ∃ v,|v|≤M ∧ ε≤|gap n w v-v/r n*(∑ i : Fin n,(s.obs i w)⁻¹)+c*v^2/2|}⊆E∪F := by
    rintro w ⟨v,hv,herr⟩
    by_contra hbad
    have hA' : |A n w-c|<τ := lt_of_not_ge fun h ↦ hbad (Or.inl (by simpa [E,Real.norm_eq_abs] using h))
    have hF' (i : Fin n) : (M/δ)/r n<s.obs i w := lt_of_not_ge fun h ↦ hbad (Or.inr ⟨i,h⟩)
    have hpos (i : Fin n) : 0<s.obs i w := (div_pos (div_pos hM hδ) hn).trans (hF' i)
    have hshift (i : Fin n) : |v/r n|≤δ*s.obs i w := by
      rw [abs_div,abs_of_pos hn]
      have H := mul_lt_mul_of_pos_left (hF' i) hδ
      rw [show δ*((M/δ)/r n)=M/r n by field_simp [hδ.ne',hn.ne']] at H
      exact (div_le_div_of_nonneg_right hv hn.le).trans H.le
    have H := sum_log_gap_error (fun i : Fin n ↦ s.obs i w) hδ.le hδ2 hpos hshift
    have hsum : (∑ i : Fin n,(s.obs i w)⁻¹^2)=(r n)^2*A n w := by
      unfold A
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹^2)]
      field_simp [hrn.ne']
    rw [hsum] at H
    have HH : |gap n w v-v/r n*(∑ i : Fin n,(s.obs i w)⁻¹)+A n w*v^2/2|≤6*δ*v^2*A n w := by
      have he : (v/r n)^2/2*(r n^2*A n w)=A n w*v^2/2 := by field_simp [hrn.ne']
      have hf : 6*δ*(v/r n)^2*(r n^2*A n w)=6*δ*v^2*A n w := by field_simp [hrn.ne']
      rw [he,hf] at H
      exact H
    have htri := abs_add_le (gap n w v-v/r n*(∑ i : Fin n,(s.obs i w)⁻¹)+A n w*v^2/2)
      ((c-A n w)*v^2/2)
    rw [show gap n w v-v/r n*(∑ i : Fin n,(s.obs i w)⁻¹)+A n w*v^2/2+
      ((c-A n w)*v^2/2)=gap n w v-v/r n*(∑ i : Fin n,(s.obs i w)⁻¹)+c*v^2/2 by ring,
      abs_div,abs_mul,abs_sub_comm c (A n w),abs_of_nonneg (sq_nonneg v),abs_of_pos (by norm_num: (0:ℝ)<2)] at htri
    have hAv : A n w≤c+τ := by linarith [(abs_lt.mp hA').2]
    have hb := mul_le_mul_of_nonneg_right ((mul_le_mul_of_nonneg_left hAv (by positivity : 0≤6*δ)).trans hδA) (sq_nonneg v)
    have hv2 : v^2≤M^2 := by nlinarith [sq_abs v, (abs_le.mp hv).1, (abs_le.mp hv).2]
    have hτv : τ*v^2<ε := by
      have H := mul_le_mul_of_nonneg_left hv2 hτ.le
      have H' : τ*M^2<ε := by
        dsimp [τ]
        rw [div_mul_eq_mul_div]
        apply (div_lt_iff₀ (by positivity : 0<2*(M^2+1))).mpr
        nlinarith [mul_pos hε (show 0<M^2+2 by positivity)]
      exact H.trans_lt H'
    nlinarith [mul_le_mul_of_nonneg_right hA'.le (sq_nonneg v)]
  exact (measureReal_mono hsub).trans (measureReal_union_le _ _)

/-- Uniform critical expansion of the singular log-gap sum. The
logarithm of the density normalizer and any smooth residual terms
are handled separately. -/
theorem uniform_log_gap {c : ℝ} (he : Edge.EdgeLaw ν c 2) {p : ℝ→ℝ}
    (hd : Edge.EdgeDensity ν c 2 p) (s : IIDSample P ν) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {w | ∃ v,|v|≤M ∧
      ε≤|gapContrast s n w v-v/Endpoint.criticalRate n*(∑ i : Fin n,(s.obs i w)⁻¹)+c*v^2/2|})
      atTop (𝓝 0) := by
  exact uniform_log_gap_at s Endpoint.criticalRate_atTop he.coefficient_pos
    (Edge.Gaussian.critical_square_lln he hd s) (Edge.Gaussian.critical_clearance he s)
    M ε hM hε

end Asymptotics.SupportCriticalLog
