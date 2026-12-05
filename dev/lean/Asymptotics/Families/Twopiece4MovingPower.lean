module
public import Asymptotics.Families.Twopiece4GedHeldMLE
public import Asymptotics.Special.Binet

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece4MovingPower
open Twopiece4GedHeldMLE

/-- Logarithmic local edge shift for a converging mark. The exact
exponential transform of the radial coordinate is used. -/
theorem radial_tangent {u : ℕ→ℝ} {v : ℝ} (hu : Tendsto u atTop (𝓝 v)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(exp (-u n/n)-1)) atTop (𝓝 (-v)) := by
  obtain ⟨B,hB⟩ := (Metric.isBounded_range_of_tendsto _ hu).exists_norm_le
  let D := max 1 B
  have hD : 0<D := lt_of_lt_of_le one_pos (le_max_left _ _)
  have hU := exp_tangent_uniform hD
  have hd : Tendsto (fun n : ℕ ↦ (n:ℝ)*(exp (-u n/n)-1)- -u n) atTop (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [(Metric.tendstoUniformlyOn_iff.mp hU) ε hε] with n hn
    have hb : -u n∈Icc (-D) D := by
      apply abs_le.mp
      rw [abs_neg,← Real.norm_eq_abs]
      exact (hB _ (mem_range_self n)).trans (le_max_right _ _)
    have hh := hn (-u n) hb
    rw [dist_comm,Real.dist_eq] at hh
    simpa [dist_zero_right,Real.norm_eq_abs] using hh
  have h := hd.add hu.neg
  simpa only [zero_add, sub_add_cancel] using h

noncomputable def localLog (u : ℕ→ℝ) (n : ℕ) (q : ℝ×ℝ) :=
  ((n:ℝ)/q.2)*log (exp (-u n/n)+q.1/n)

/-- Uniform log-power convergence jointly in join displacement and
positive inverse shape. This supplies the actual moving-join kernel
on every positive-shape compact window. -/
theorem localLog_uniform {u : ℕ→ℝ} {v : ℝ} (hu : Tendsto u atTop (𝓝 v))
    {D a R : ℝ} (hD : 0≤D) (ha : 0<a) :
    TendstoUniformlyOn (localLog u) (fun q ↦ (q.1-v)/q.2) atTop
      (Icc (-D) D ×ˢ Icc a R) := by
  let A (n : ℕ) := (n:ℝ)*(exp (-u n/n)-1)
  have hA : Tendsto A atTop (𝓝 (-v)) := radial_tangent hu
  obtain ⟨B,hB⟩ := (Metric.isBounded_range_of_tendsto _ hA).exists_norm_le
  let C := max 1 (B+D)
  have hC : 0<C := zero_lt_one.trans_le (le_max_left _ _)
  have hc (n : ℕ) (d : ℝ) (hd : d∈Icc (-D) D) : |A n+d|≤C := by
    exact (abs_add_le _ _).trans ((add_le_add (by
      rw [← Real.norm_eq_abs]; exact hB _ (mem_range_self n)) (abs_le.mpr hd)).trans (le_max_right _ _))
  have hL : Tendsto Binet.logQuot (𝓝 0) (𝓝 1) := by
    simpa only [Binet.logQuot_zero] using (Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp (hL.eventually
    (Metric.ball_mem_nhds _ (show 0<ε*a/(2*C) by positivity)))
  filter_upwards [eventually_gt_atTop (0:ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (max (2*C) (C/δ))),
    Metric.tendsto_nhds.mp hA (ε*a/2) (by positivity)] with n hn hN hAn q hq
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let x := (A n+q.1)/(n:ℝ)
  have hx : |x|≤C/n := by dsimp [x]; rw [abs_div,abs_of_pos hn']; exact div_le_div_of_nonneg_right (hc n q.1 hq.1) hn'.le
  have hxδ : |x|<δ := hx.trans_lt ((div_lt_iff₀ hn').2 (by
    have h := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hN)
    nlinarith))
  have hxhalf : |x|<1/2 := hx.trans_lt ((div_lt_iff₀ hn').2 (by linarith [le_max_left (2*C) (C/δ)]))
  have hbase : 0<1+x := by linarith [neg_abs_le x]
  have hlog : log (1+x)=x*Binet.logQuot x := by
    by_cases hz : x=0
    · simp [hz]
    · rw [Binet.logQuot_formula hz]
      field_simp [hz]
  have he : exp (-u n/n)+q.1/n=1+x := by
    dsimp [x,A]
    field_simp [hn'.ne']
    ring
  have hq2 : 0<q.2 := ha.trans_le hq.2.1
  have hq2ne := hq2.ne'
  have hE : localLog u n q-(q.1-v)/q.2=
      ((A n+q.1)*(Binet.logQuot x-1)+(A n+v))/q.2 := by
    rw [localLog,he,hlog]
    dsimp [x]
    field_simp [hn'.ne',hq2ne]
    ring
  have hQ : |Binet.logQuot x-1|<ε*a/(2*C) := by
    have h := hδ' (show x∈Metric.ball 0 δ from by rw [Metric.mem_ball,Real.dist_eq,sub_zero]; exact hxδ)
    exact h
  rw [Real.dist_eq] at hAn
  rw [dist_comm,Real.dist_eq,hE,abs_div,abs_of_pos hq2]
  apply (div_lt_iff₀ hq2).2
  have h1 : |(A n+q.1)*(Binet.logQuot x-1)|<ε*a/2 := by
    rw [abs_mul]
    calc
      _ ≤ C*|Binet.logQuot x-1| := mul_le_mul_of_nonneg_right (hc n q.1 hq.1) (abs_nonneg _)
      _ < C*(ε*a/(2*C)) := mul_lt_mul_of_pos_left hQ hC
      _ = _ := by field_simp [hC.ne']
  have h2 : |A n+v|<ε*a/2 := by simpa [sub_neg_eq_add] using hAn
  have h3 : ε*a≤ε*q.2 := mul_le_mul_of_nonneg_left hq.2.1 hε.le
  exact (abs_add_le _ _).trans_lt (by linarith)

#print axioms radial_tangent
#print axioms localLog_uniform
end Asymptotics.Twopiece4MovingPower
