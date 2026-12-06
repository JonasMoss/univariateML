module
public import Asymptotics.Families.GB2DoubleParetoLayerDegenerate
public import Asymptotics.Families.LeftInvBurrReported

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2PowerCompetingFace
open GB2DoubleParetoEnvelope
open GB2LayerCommon

/-- The two-small-shape collar gives a *different* closure branch
from the zero-width one-sided power point. Uniform convergence in
the data and kink holds at any fixed finite pair of log-tail rates. -/
theorem double_trace (A B v : ℝ) (hA : 0<A) (hB : 0<B) (y : ℝ) :
    Tendsto (fun w : ℝ ↦ GB2LogLaw.logDensity v w⁻¹ (A*w) (B*w) y)
      (𝓝[>] 0) (𝓝 (limitLog A B v y)) := by
  have hw : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hc := (doublePareto_normalizer_ratio A B)
  have hC : Tendsto (fun w : ℝ ↦ correction (A*w) (B*w)) (𝓝[>] 0) (𝓝 0) := by
    have H := hc.mul hw
    simpa only [zero_mul] using H.congr' (by
      filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w h
      exact div_mul_cancel₀ _ (ne_of_gt h))
  have hR : Tendsto (fun w : ℝ ↦ (A+B)*w*GB2DoubleParetoLayerDegenerate.residual v w y)
      (𝓝[>] 0) (𝓝 0) := by
    have H : Tendsto (fun w : ℝ ↦ (A+B)*w) (𝓝[>] 0) (𝓝 0) := by simpa using hw.const_mul (A+B)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w h
      exact mul_nonneg (mul_nonneg (add_nonneg hA.le hB.le) h.le) (GB2DoubleParetoLayerDegenerate.residual_range v w y).1
    · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w h
      exact mul_le_of_le_one_right (mul_nonneg (add_nonneg hA.le hB.le) h.le) (GB2DoubleParetoLayerDegenerate.residual_range v w y).2
  have H := ((hC.const_add (limitLog A B v y)).sub hR)
  simp only [add_zero,sub_zero] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with w h
  rw [doublePareto_split (inv_pos.mpr h) (mul_pos hA h) (mul_pos hB h)]
  rw [show w⁻¹*(A*w)=A by field_simp [h.ne'],show w⁻¹*(B*w)=B by field_simp [h.ne']]
  unfold GB2DoubleParetoLayerDegenerate.residual
  rw [show (A*w+B*w)=(A+B)*w by ring,show w⁻¹*(y-v)=(y-v)/w by ring]

noncomputable def sharp {n : ℕ} (y : Fin n→ℝ) (A M : ℝ) :=
  ∑ i,(log A+A*(y i-M))

/-- An isolated upper contact can make the two-small-shape branch
strictly better than the one-sided sharp trace at the same rate.
The required data gap is only of order 1/n. -/
theorem competing_trace {n : ℕ} (hn : 4≤n) (y : Fin n→ℝ) (j : Fin n)
    {A M D : ℝ} (hA : 0<A) (hD : 8/A<D) (hj : y j=M)
    (hrest : ∀ i≠j,y i≤M-D/(n:ℝ)) :
    sharp y A M <
      ∑ i,limitLog A ((n:ℝ)*A/2) (M-D/(n:ℝ)) (y i) := by
  classical
  let B := (n:ℝ)*A/2
  let v := M-D/(n:ℝ)
  have hnR : (4:ℝ)≤n := by exact_mod_cast hn
  have hn0 : (0:ℝ)<n := by linarith
  have hB : 0<B := by dsimp [B]; positivity
  have hD0 : 0<D := (div_pos (by norm_num) hA).trans hD
  have hV : v<M := by dsimp [v]; linarith [div_pos hD0 hn0]
  let C := log (A*B/(A+B))-log A
  have he (i : Fin n) :
      limitLog A B v (y i)-(log A+A*(y i-M)) =
        C+A*(M-v)-if i=j then (A+B)*(M-v) else 0 := by
    unfold limitLog C
    by_cases hi : i=j
    · subst i
      rw [hj,max_eq_right (sub_nonpos.mpr hV.le),max_eq_left (sub_nonneg.mpr hV.le),if_pos rfl]
      ring
    · have hh := hrest i hi
      change y i≤v at hh
      rw [max_eq_left (sub_nonneg.mpr hh),max_eq_right (sub_nonpos.mpr hh),if_neg hi]
      ring
  have hsum : (∑ i,limitLog A B v (y i))-sharp y A M =
      (n:ℝ)*C+((n:ℝ)*A-(A+B))*(M-v) := by
    unfold sharp
    rw [← Finset.sum_sub_distrib]
    simp_rw [he]
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Finset.sum_ite_eq',Finset.mem_univ,ite_true]
    ring
  have hC : C= -log (1+2/(n:ℝ)) := by
    unfold C
    rw [← log_div (by positivity) hA.ne']
    rw [show A*B/(A+B)/A=(1+2/(n:ℝ))⁻¹ by
      dsimp [B]
      field_simp [hA.ne',hn0.ne']
      ring,log_inv]
  have hnorm : -2≤(n:ℝ)*C := by
    rw [hC]
    have H := log_le_sub_one_of_pos (show 0<1+2/(n:ℝ) by positivity)
    have H' := mul_le_mul_of_nonneg_left H hn0.le
    have hnC : (n:ℝ)*(1+2/(n:ℝ)-1)=2 := by field_simp [hn0.ne']; ring
    rw [hnC] at H'
    linarith
  have hgain : 2<((n:ℝ)*A-(A+B))*(M-v) := by
    have H := (div_lt_iff₀ hA).mp hD
    have H' : A*D/4≤((n:ℝ)*A-(A+B))*(M-v) := by
      dsimp [B,v]
      apply (le_of_mul_le_mul_right (a:=(n:ℝ)) _ hn0)
      have hE : ((n:ℝ)*A-(A+(n:ℝ)*A/2))*(M-(M-D/(n:ℝ)))*(n:ℝ)=
          ((n:ℝ)*A/2-A)*D := by field_simp [hn0.ne']; ring
      rw [hE]
      have h := mul_nonneg (sub_nonneg.mpr hnR) (mul_nonneg hA.le hD0.le)
      nlinarith only [h]
    linarith
  change sharp y A M < ∑ i,limitLog A B v (y i)
  linarith

/-- An actual finite GB2 parameter beats the one-sided sharp
trace whenever the separated-contact hypothesis holds. -/
theorem finite_competing_trace {n : ℕ} (hn : 4≤n) (y : Fin n→ℝ) (j : Fin n)
    {A M D : ℝ} (hA : 0<A) (hD : 8/A<D) (hj : y j=M)
    (hrest : ∀ i≠j,y i≤M-D/(n:ℝ)) :
    ∀ᶠ w : ℝ in 𝓝[>] 0,
      sharp y A M < ∑ i,GB2LogLaw.logDensity (M-D/(n:ℝ)) w⁻¹
        (A*w) (((n:ℝ)*A/2)*w) (y i) := by
  have hn0 : (0:ℝ)<n := Nat.cast_pos.mpr (by omega)
  have hB : 0<(n:ℝ)*A/2 := by positivity
  have H := tendsto_finsetSum Finset.univ (fun i _ ↦
    double_trace A ((n:ℝ)*A/2) (M-D/(n:ℝ)) hA hB (y i))
  exact H.eventually (Ioi_mem_nhds (competing_trace hn y j hA hD hj hrest))

#print axioms finite_competing_trace
end Asymptotics.LeftGB2PowerCompetingFace
