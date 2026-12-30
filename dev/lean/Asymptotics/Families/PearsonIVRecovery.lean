module

public import Asymptotics.Families.PearsonIVDerivatives
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Recovery of all four Pearson IV parameters

The spatial log derivative is a linear function divided by a quadratic.
Its numerator has fixed slope. Dividing the differences of all four
coefficients by one common factor makes them bounded. The mean value
theorem on intervals with endpoints in a dense set identifies any limit
of the normalized coefficients, even when the original ones are unbounded.

## Deviations

This is a deterministic recovery theorem for log densities on the full
proper domain. A likelihood argument is needed to establish convergence
of densities for a sequence of estimates.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

abbrev V := EuclideanSpace ℝ (Fin 4)

def proper : Set V := {p | 0 < p 1 ∧ 1 / 2 < p 2}

def L (x : ℝ) (p : V) := logDensity (p 0) (p 1) (p 2) (p 3) x

def mode (p : V) := p 0 - (p 1 * p 3) / (2 * p 2)

def coeff (p : V) : V :=
  !₂[mode p, (2 * p 2)⁻¹, -(p 0 / p 2), ((p 0)^2 + (p 1)^2) / (2 * p 2)]

def Q (u : V) (x : ℝ) := u 1 * x^2 + u 2 * x + u 3

variable {p : V}

theorem Q_eq (hp : p ∈ proper) (x : ℝ) :
    Q (coeff p) x = ((x - p 0)^2 + (p 1)^2) / (2 * p 2) := by
  have hm : 0 < p 2 := by linarith [hp.2]
  simp [coeff,Q]
  field_simp
  ring

theorem Q_pos (hp : p ∈ proper) (x : ℝ) : 0 < Q (coeff p) x := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have hs := hp.1
  rw [Q_eq hp]
  positivity

theorem deriv_L (hp : p ∈ proper) (x : ℝ) :
    HasDerivAt (fun y ↦ L y p) ((mode p - x) / Q (coeff p) x) x := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have hs := hp.1
  let a := (x - p 0) / p 1
  have hd := ((LocationScale.smooth (p 2) (p 3)).differentiable (by norm_num)
    a).hasDerivAt
  rw [LocationScale.first] at hd
  have h := (hd.comp x (((hasDerivAt_id' x).sub_const (p 0)).div_const (p 1))).sub_const
    (log (p 1))
  have he (y : ℝ) : L y p = LocationScale.base (p 2) (p 3) ((y - p 0) / p 1) - log (p 1) := by
    unfold L logDensity LocationScale.base
    ring
  simp_rw [he]
  rw [Q_eq hp]
  convert h using 1 <;> first | rfl | (dsimp [mode,a]; field_simp; ring)

def decode (v : V) : V :=
  let m := 1 / (2 * v 1)
  let μ := -(v 2 * m)
  let σ := sqrt (2 * m * v 3 - μ^2)
  !₂[μ,σ,m,(μ - v 0) * (2 * m) / σ]

theorem decode_eq (hp : p ∈ proper) : decode (coeff p) = p := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have hs := hp.1
  have h1 : 1 / (2 * (coeff p) 1) = p 2 := by
    simp [coeff]
    field_simp
  have h2 : -((coeff p) 2 * p 2) = p 0 := by
    simp [coeff]
    field_simp
  have h3 : 2 * p 2 * (coeff p) 3 - (p 0)^2 = (p 1)^2 := by
    simp [coeff]
    field_simp
    ring
  simp only [decode,h1,h2,h3,sqrt_sq hs.le]
  ext i
  fin_cases i <;> simp [coeff,mode]
  field_simp

theorem decode_cont (hp : p ∈ proper) : ContinuousAt decode (coeff p) := by
  have hm : 0 < p 2 := by linarith [hp.2]
  have ha : (coeff p) 1 ≠ 0 := by change (2 * p 2)⁻¹ ≠ 0; positivity
  have hs : sqrt (2 * (1 / (2 * (coeff p) 1)) * (coeff p) 3 -
      (-((coeff p) 2 * (1 / (2 * (coeff p) 1))))^2) ≠ 0 := by
    change decode (coeff p) 1 ≠ 0
    rw [decode_eq hp]
    exact hp.1.ne'
  simp only [one_div,mul_inv_rev,neg_sq] at hs
  unfold decode
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> simp only [one_div,mul_inv_rev,neg_sq,Matrix.cons_val_zero,
    Matrix.cons_val_one,Matrix.cons_val,Fin.reduceFinMk,Fin.mk_one,Fin.zero_eta] <;>
    fun_prop (disch := first | exact hs | positivity)

def discrepancy (p : V) (d : ℝ × V) (z : ℝ × ℝ) :=
  d.2 0 * Q (coeff p) z.1 - (mode p - z.1) * Q d.2 z.1 -
    z.2 * (Q d.2 z.1 + d.1 * Q (coeff p) z.1) * Q (coeff p) z.1

def step (p : V) (t : ℝ) (q : V) : ℝ × V := (t,t • (coeff q - coeff p))

theorem discrepancy_eq (hp : p ∈ proper) {q : V} (hq : q ∈ proper)
    (t x y : ℝ) (hy : HasDerivAt (fun u ↦ L u q - L u p) y x) :
    discrepancy p (step p t q) (x,y) = 0 := by
  have h := hy.unique ((deriv_L hq x).sub (deriv_L hp x))
  have he : Q (step p t q).2 x = t * (Q (coeff q) x - Q (coeff p) x) := by
    simp [step,Q]
    ring
  have h₀ : (step p t q).2 0 = t * (mode q - mode p) := by simp [step,coeff]
  have hq' := (Q_pos hq x).ne'
  have hp' := (Q_pos hp x).ne'
  rw [discrepancy,he,h₀,h]
  change _ - _ * (_ + t * _) * _ = 0
  field_simp
  ring

theorem discrepancy_zero (hp : p ∈ proper) {d : ℝ × V}
    (he : ∀ x, discrepancy p d (x, 0) = 0) : d.2 = 0 := by
  simp only [discrepancy,zero_mul,sub_zero,sub_eq_zero] at he
  have h₀ : d.2 0 = 0 := (mul_eq_zero.mp (show d.2 0 * Q (coeff p) (mode p) = 0 by
    rw [he,sub_self,zero_mul])).resolve_right (Q_pos hp _).ne'
  have hz (x : ℝ) (hx : mode p ≠ x) : Q d.2 x = 0 :=
    (mul_eq_zero.mp ((he x).symm.trans (by rw [h₀,zero_mul]))).resolve_left (sub_ne_zero.mpr hx)
  have ha := hz (mode p + 1) (by linarith)
  have hb := hz (mode p - 1) (by linarith)
  have hc := hz (mode p + 2) (by linarith)
  unfold Q at ha hb hc
  have h₁ : d.2 1 = 0 := by linear_combination (2 * hc + hb - 3 * ha) / 6
  rw [h₁,zero_mul,zero_add] at ha hb
  have h₂ : d.2 2 = 0 := by linear_combination (ha - hb) / 2
  rw [h₂,zero_mul,zero_add] at ha
  ext i
  fin_cases i
  · exact h₀
  · exact h₁
  · exact h₂
  · exact ha

theorem step_zero (hp : p ∈ proper) {q : ℕ → V} (hq : ∀ n, q n ∈ proper)
    {S : Set ℝ} (hd : Dense S) (h : ∀ x ∈ S, Tendsto (fun n ↦ L x (q n)) atTop (𝓝 (L x p)))
    {t : ℕ → ℝ} {d : ℝ × V} (he : Tendsto (fun n ↦ step p (t n) (q n)) atTop (𝓝 d)) :
    d.2 = 0 := by
  apply discrepancy_zero hp
  intro x
  by_contra hne
  have hc : Continuous (fun u : (ℝ × V) × ℝ × ℝ ↦ discrepancy p u.1 u.2) := by
    unfold discrepancy Q
    fun_prop
  have hn : {u : (ℝ × V) × ℝ × ℝ | discrepancy p u.1 u.2 ≠ 0} ∈ 𝓝 (d,x,0) :=
    hc.continuousAt.preimage_mem_nhds (compl_singleton_mem_nhds hne)
  rw [nhds_prod_eq] at hn
  obtain ⟨A,hA,B,hB,hab⟩ := mem_prod_iff.mp hn
  rw [nhds_prod_eq] at hB
  obtain ⟨U,hU,W,hW,hu⟩ := mem_prod_iff.mp hB
  obtain ⟨l,r,⟨hl,hr⟩,hlr⟩ := mem_nhds_iff_exists_Ioo_subset.mp hU
  obtain ⟨a,ha,ha'⟩ := hd.exists_between hl
  obtain ⟨b,hb,hb'⟩ := hd.exists_between hr
  have hab' := ha'.2.trans hb'.1
  let f (k : ℕ) (y : ℝ) := L y (q k) - L y p
  have hf (k : ℕ) (y : ℝ) := (deriv_L (hq k) y).sub (deriv_L hp y)
  have hm : Tendsto (fun n ↦ (f n b - f n a) / (b-a)) atTop (𝓝 0) := by
    simpa only [sub_self,zero_div] using
      (((h b hb).sub_const (L b p)).sub ((h a ha).sub_const (L a p))).div_const (b-a)
  obtain ⟨k,hk₁,hk₂⟩ := ((he.eventually hA).and (hm.eventually hW)).exists
  obtain ⟨y,hy,hy'⟩ := exists_hasDerivAt_eq_slope (f k)
    (fun z ↦ (mode (q k) - z) / Q (coeff (q k)) z - (mode p - z) / Q (coeff p) z)
    hab' (fun z _ ↦ (hf k z).continuousAt.continuousWithinAt) (fun z _ ↦ hf k z)
  have hyu := hlr (show y ∈ Ioo l r from ⟨ha'.1.trans hy.1,hy.2.trans hb'.2⟩)
  have hbmem : (y,(f k b - f k a) / (b-a)) ∈ B := hu ⟨hyu,hk₂⟩
  have hc' : (step p (t k) (q k),y,(f k b - f k a) / (b-a)) ∈
      {u : (ℝ × V) × ℝ × ℝ | discrepancy p u.1 u.2 ≠ 0} := hab ⟨hk₁,hbmem⟩
  exact hc' (discrepancy_eq hp (hq k) (t k) y _ (hy' ▸ hf k y))

theorem recovery (hp : p ∈ proper) {q : ℕ → V} (hq : ∀ n, q n ∈ proper)
    {S : Set ℝ} (hd : Dense S) (h : ∀ x ∈ S, Tendsto (fun n ↦ L x (q n)) atTop (𝓝 (L x p))) :
    Tendsto q atTop (𝓝 p) := by
  have hc : Tendsto (fun n ↦ coeff (q n)) atTop (𝓝 (coeff p)) := by
    by_contra hbad
    rw [Metric.tendsto_nhds] at hbad
    push Not at hbad
    obtain ⟨ε,hε,he⟩ := hbad
    obtain ⟨φ,hφ,hφ'⟩ := extraction_of_frequently_atTop he
    let t (k : ℕ) := ‖coeff (q (φ k)) - coeff p‖⁻¹
    have hmem (k : ℕ) :
        step p (t k) (q (φ k)) ∈ Icc (0 : ℝ) ε⁻¹ ×ˢ Metric.sphere (0 : V) 1 := by
      have hk := hφ' k
      rw [dist_eq_norm] at hk
      have hp' := hε.trans_le hk
      refine ⟨⟨(inv_pos.mpr hp').le,inv_anti₀ hε hk⟩,?_⟩
      · rw [Metric.mem_sphere,dist_zero_right]
        change ‖t k • (coeff (q (φ k)) - coeff p)‖ = _
        rw [norm_smul,Real.norm_of_nonneg (inv_pos.mpr hp').le,inv_mul_cancel₀ hp'.ne']
    obtain ⟨d,hd',ψ,hψ,hψ'⟩ := (isCompact_Icc.prod (isCompact_sphere _ _)).tendsto_subseq hmem
    have hh : d.2 = 0 := step_zero hp (q := fun k ↦ q (φ (ψ k))) (fun _ ↦ hq _)
      hd (fun x hx ↦ (h x hx).comp (hφ.tendsto_atTop.comp hψ.tendsto_atTop))
      (t := fun k ↦ t (ψ k)) hψ'
    have hs := hd'.2
    simp [hh] at hs
  simpa only [Function.comp_def,decode_eq hp,decode_eq (hq _)] using
    (decode_cont hp).tendsto.comp hc

end
end Asymptotics.PearsonIV.Mixed
end
