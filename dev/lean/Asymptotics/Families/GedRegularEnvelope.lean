module

public import Asymptotics.Families.GedRegularDerivatives
public import Asymptotics.Local.Likelihood
public import Asymptotics.Families.BurrLocal
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GedRegular

theorem smoothDomain_open : IsOpen {p : V | 0 < p 1 ∧ 2 < p 2} :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem term_growth (a M : ℝ) (ha : 0 < a) (N : ℕ) (hN : M+2 ≤ N) :
    ∃ B ≥ (1:ℝ), ∀ (o : Bool) (k : ℕ), k ≤ 2 → ∀ p : ℝ × ℝ,
      a ≤ p.2 → p.2 ≤ M → |GedKernel.term o k p| ≤ B*(1+|p.1|)^N := by
  let δ := a/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let B := 1+δ⁻¹+δ⁻¹^2
  have hB : 1 ≤ B := by dsimp [B]; linarith [inv_nonneg.mpr hδ.le,sq_nonneg δ⁻¹]
  refine ⟨B,hB,?_⟩
  intro o k hk p hpa hpM
  by_cases hz : |p.1| ≤ 1
  · have hk' : (k:ℝ) ≤ 2 := by exact_mod_cast hk
    have h := GedKernel.small_bound o k (half_pos ha) hδ
      (show a/2+(k:ℝ)*δ ≤ p.2 by
        dsimp [δ]; nlinarith only [hpa, mul_nonneg (sub_nonneg.mpr hk') ha.le]) hz
    have hpow : |p.1|^(a/2) ≤ 1 := rpow_le_one (abs_nonneg _) hz (by positivity)
    have hcoef : δ⁻¹^k ≤ B := by
      have hδi : 0 ≤ δ⁻¹ := inv_nonneg.mpr hδ.le
      interval_cases k
      · simpa using hB
      · rw [pow_one]
        change δ⁻¹ ≤ 1+δ⁻¹+δ⁻¹^2
        linarith only [sq_nonneg (δ⁻¹)]
      · change δ⁻¹^2 ≤ 1+δ⁻¹+δ⁻¹^2
        linarith only [hδi]
    have hW : 1 ≤ (1+|p.1|)^N := one_le_pow₀ (by linarith [abs_nonneg p.1])
    exact h.trans ((mul_le_mul hcoef hpow (rpow_nonneg (abs_nonneg _) _) (by linarith)).trans
      (by simpa using mul_le_mul_of_nonneg_left hW (show 0 ≤ B by linarith)))
  · have hz' : 1 ≤ |p.1| := le_of_lt (lt_of_not_ge hz)
    have hpos : 0 < |p.1| := lt_of_lt_of_le one_pos hz'
    have hl : |log (|p.1|)| ≤ |p.1| := by
      rw [abs_of_nonneg (log_nonneg hz')]
      linarith [log_le_sub_one_of_pos hpos]
    rw [GedKernel.abs_term]
    calc
      _ ≤ |p.1|^p.2 * |p.1|^k :=
        mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hl k) (rpow_nonneg (abs_nonneg _) _)
      _ = |p.1|^(p.2+(k:ℝ)) := by rw [rpow_add hpos,rpow_natCast]
      _ ≤ |p.1|^N := by
        rw [← rpow_natCast]
        exact rpow_le_rpow_of_exponent_le hz' (by linarith [show (k:ℝ) ≤ 2 by exact_mod_cast hk])
      _ ≤ (1+|p.1|)^N := pow_le_pow_left₀ (abs_nonneg _) (by linarith) _
      _ ≤ _ := by simpa using mul_le_mul_of_nonneg_right hB (show 0 ≤ (1+|p.1|)^N by positivity)

/-- A single coefficient bound suffices on compact parameter sets. -/
theorem compact_abs_bound {K : Set V} (hK : IsCompact K) {f : V → ℝ}
    (hf : ContinuousOn f K) : ∃ B ≥ (1:ℝ), ∀ q ∈ K, |f q| ≤ B := by
  obtain ⟨R,hR⟩ := (hK.image_of_continuousOn hf).isBounded.exists_norm_le
  exact ⟨|R|+1,by linarith [abs_nonneg R],fun q hq ↦
    (by simpa [Real.norm_eq_abs] using hR (f q) ⟨q,hq,rfl⟩ : |f q| ≤ R).trans
      (by linarith [le_abs_self R])⟩

theorem compact_bounds {S : Set V} (hS : IsCompact S) {J : ℝ} (hJ : 0 ≤ J)
    (hdom : S ⊆ {q : V | 0 < q 1 ∧ J < q 2}) :
    ∃ B ≥ (1:ℝ), ∃ N : ℕ, ∀ x q, q ∈ S →
      let Y := B*(1+|x|)^N
      |q 0| ≤ Y ∧ |q 2| ≤ Y ∧ |(q 1)⁻¹| ≤ Y ∧
      |C (q 2)| ≤ Y ∧ |deriv C (q 2)| ≤ Y ∧ |deriv (deriv C) (q 2)| ≤ Y ∧
      |deriv A (q 2)| ≤ Y ∧ |deriv (deriv A) (q 2)| ≤ Y ∧
      (∀ o k, k ≤ 2 → ∀ j ∈ Icc (0:ℝ) J, |K o k j x q| ≤ Y) := by
  by_cases hn : S.Nonempty
  · obtain ⟨q₀,hq₀,hmin⟩ := hS.exists_isMinOn hn (PiLp.continuous_apply 2 _ 2).continuousOn
    let a := q₀ 2-J
    have ha : 0 < a := sub_pos.mpr (hdom hq₀).2
    obtain ⟨B0,hB0,h0⟩ := compact_abs_bound hS (PiLp.continuous_apply 2 _ 0).continuousOn
    obtain ⟨B2,hB2,h2⟩ := compact_abs_bound hS (PiLp.continuous_apply 2 _ 2).continuousOn
    obtain ⟨Bi,hBi,hi⟩ := compact_abs_bound hS
      (f := fun q ↦ (q 1)⁻¹) (fun q hq ↦
        ((PiLp.continuous_apply 2 _ 1).continuousAt.inv₀ (hdom hq).1.ne').continuousWithinAt)
    have hC (q : V) (hq : q ∈ S) : AnalyticAt ℝ C (q 2) :=
      analytic_C (by linarith [(hdom hq).2])
    have hA (q : V) (hq : q ∈ S) : AnalyticAt ℝ A (q 2) :=
      analytic_A (by linarith [(hdom hq).2])
    obtain ⟨Bc,hBc,hc⟩ := compact_abs_bound hS (f := fun q ↦ C (q 2)) (fun q hq ↦
      ((hC q hq).continuousAt.comp (f := fun w : V ↦ w 2) (x := q)
        (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt)
    obtain ⟨Bc',hBc',hc'⟩ := compact_abs_bound hS (f := fun q ↦ deriv C (q 2)) (fun q hq ↦
      ((hC q hq).deriv.continuousAt.comp (f := fun w : V ↦ w 2) (x := q)
        (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt)
    obtain ⟨Bc'',hBc'',hc''⟩ := compact_abs_bound hS (f := fun q ↦ deriv (deriv C) (q 2)) (fun q hq ↦
      ((hC q hq).deriv.deriv.continuousAt.comp (f := fun w : V ↦ w 2) (x := q)
        (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt)
    obtain ⟨Ba',hBa',ha'⟩ := compact_abs_bound hS (f := fun q ↦ deriv A (q 2)) (fun q hq ↦
      ((hA q hq).deriv.continuousAt.comp (f := fun w : V ↦ w 2) (x := q)
        (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt)
    obtain ⟨Ba'',hBa'',ha''⟩ := compact_abs_bound hS (f := fun q ↦ deriv (deriv A) (q 2)) (fun q hq ↦
      ((hA q hq).deriv.deriv.continuousAt.comp (f := fun w : V ↦ w 2) (x := q)
        (PiLp.continuous_apply 2 _ 2).continuousAt).continuousWithinAt)
    obtain ⟨N,hN⟩ := exists_nat_ge (B2+2)
    obtain ⟨Bk,hBk,hk⟩ := term_growth a B2 ha N hN
    let Z := 1+Bi*(1+B0)
    let B := B0+B2+Bi+Bc+Bc'+Bc''+Ba'+Ba''+Bk*Z^N
    have hZ : 1 ≤ Z := by dsimp [Z]; nlinarith
    have hB : 1 ≤ B := by dsimp [B]; nlinarith [show 0 ≤ Bk*Z^N by positivity]
    refine ⟨B,hB,N,?_⟩
    intro x q hq
    let W := (1+|x|)^N
    have hW : 1 ≤ W := one_le_pow₀ (by linarith [abs_nonneg x])
    have hY : B ≤ B*W := by nlinarith
    have hBz : Bk*Z^N ≤ B := by dsimp [B]; linarith
    have hbound : 1+|z x q| ≤ Z*(1+|x|) := by
      rw [z,div_eq_mul_inv,abs_mul]
      have ht : |x-q 0| ≤ |x|+B0 := (abs_sub x (q 0)).trans (by linarith [h0 q hq])
      have h := mul_le_mul ht (hi q hq)
        (abs_nonneg _) (by linarith [abs_nonneg x] : 0 ≤ |x|+B0)
      refine (add_le_add (le_refl (1:ℝ)) h).trans ?_
      dsimp [Z]
      nlinarith only [abs_nonneg x,show 0 ≤ Bi*B0*|x| by positivity,show 0 ≤ Bi by linarith]
    have hbase : ∀ t, t ≤ B → t ≤ B*W := fun _ h ↦ h.trans hY
    refine ⟨hbase _ ((h0 q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((h2 q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((hi q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((hc q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((hc' q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((hc'' q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((ha' q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),
      hbase _ ((ha'' q hq).trans (by dsimp [B]; linarith [show 0 ≤ Bk*Z^N by positivity])),?_⟩
    intro o k hk' j hj
    have hmin' : q₀ 2 ≤ q 2 := hmin hq
    have hh := hk o k hk' (z x q,q 2-j)
      (by dsimp [a]; linarith [hj.2]) (by linarith [hj.1,(h2 q hq).trans' (le_abs_self _)])
    calc
      _ ≤ Bk*(1+|z x q|)^N := hh
      _ ≤ Bk*(Z*(1+|x|))^N :=
        mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hbound N) (by linarith)
      _ = (Bk*Z^N)*W := by rw [mul_pow,mul_assoc]
      _ ≤ B*W := mul_le_mul_of_nonneg_right hBz (by positivity)
  · exact ⟨1,le_rfl,0,fun x q hq ↦ (hn ⟨q,hq⟩).elim⟩

private theorem norm_hessian_le (x : ℝ) (p : V) {B : ℝ} (hB : 0 ≤ B)
    (hb : ∀ i j, |hessEntry x p i j| ≤ B) : ‖hessian x p‖ ≤ 9*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hi (i : Fin 3) : ‖(hessian x p v) i‖ ≤ 3*B*‖v‖ := by
    rw [hess_apply,Real.norm_eq_abs]
    calc
      _ ≤ ∑ j : Fin 3, |hessEntry x p i j*v j| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _j : Fin 3, B*‖v‖ := by
        apply Finset.sum_le_sum
        intro j _
        rw [abs_mul]
        exact mul_le_mul (hb i j) (PiLp.norm_apply_le v j) (abs_nonneg _) hB
      _ = _ := by simp; ring
  have hn : ‖hessian x p v‖^2 = ∑ i : Fin 3, ‖(hessian x p v) i‖^2 :=
    EuclideanSpace.norm_sq_eq _
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [hn,Fin.sum_univ_three]
  have h0 := pow_le_pow_left₀ (norm_nonneg _) (hi 0) 2
  have h1 := pow_le_pow_left₀ (norm_nonneg _) (hi 1) 2
  have h2 := pow_le_pow_left₀ (norm_nonneg _) (hi 2) 2
  nlinarith only [h0,h1,h2,sq_nonneg (B*‖v‖)]

set_option maxHeartbeats 800000 in
theorem compact_derivative_envelopes {S : Set V} (hS : IsCompact S)
    (hdom : S ⊆ {q : V | 0 < q 1 ∧ 2 < q 2}) :
    ∃ B > (0:ℝ), ∃ N : ℕ, ∀ x q, q ∈ S →
        ‖hessian x q‖ ≤ B*(1+|x|)^N ∧ ‖gradient x q‖^2 ≤ B*(1+|x|)^N := by
  obtain ⟨M,hM,N,hbound⟩ := compact_bounds hS (J := 2) (by norm_num) hdom
  refine ⟨1000*M^8,by positivity,8*N,?_⟩
  intro x q hq
  let Y := M*(1+|x|)^N
  have hy : 1 ≤ Y := by
    apply one_le_mul_of_one_le_of_one_le hM
    exact one_le_pow₀ (by linarith [abs_nonneg x])
  have hy0 : 0 ≤ Y := by linarith
  obtain ⟨hm,hv,hs,hc,hc',hc'',ha',ha'',hk⟩ := hbound x q hq
  have h0 := hk false 0 (by decide) 0 (by norm_num)
  have h1 := hk true 0 (by decide) 1 (by norm_num)
  have h2 := hk false 0 (by decide) 2 (by norm_num)
  have hl := hk false 1 (by decide) 0 (by norm_num)
  have hol := hk true 1 (by decide) 1 (by norm_num)
  have hll := hk false 2 (by decide) 0 (by norm_num)
  have hvm : |q 2-1| ≤ 2*Y := by
    refine (abs_sub _ _).trans ?_
    simp only [abs_one]
    linarith
  have hvp : |q 2+1| ≤ 2*Y := by
    refine (abs_add_le _ _).trans ?_
    simp only [abs_one]
    linarith
  have hpow (k : ℕ) (hk : k ≤ 8) : Y^k ≤ Y^8 :=
    pow_le_pow_right₀ hy hk
  have hgrad (i : Fin 3) : |scoreCoord x q i| ≤ 3*Y^4 := by
    fin_cases i
    · change |C (q 2)*q 2*K true 0 1 x q/q 1| ≤ _
      simp only [div_eq_mul_inv,abs_mul]
      calc
        _ ≤ Y*Y*Y*Y := by gcongr
        _ ≤ _ := by nlinarith [show 0 ≤ Y^4 by positivity]
    · change |(-1+C (q 2)*q 2*K false 0 0 x q)/q 1| ≤ _
      simp only [div_eq_mul_inv,abs_mul]
      rw [show |-1+C (q 2)*q 2*K false 0 0 x q| =
        |C (q 2)*q 2*K false 0 0 x q-1| by congr 1; ring]
      calc
        _ ≤ (|C (q 2)*q 2*K false 0 0 x q|+1)*|(q 1)⁻¹| := by
          gcongr
          simpa using abs_sub (C (q 2)*q 2*K false 0 0 x q) 1
        _ ≤ (Y*Y*Y+1)*Y := by simp only [abs_mul]; gcongr
        _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 1 ≤ 4 by decide)]
    · change |-deriv A (q 2)-deriv C (q 2)*K false 0 0 x q-C (q 2)*K false 1 0 x q| ≤ _
      calc
        _ ≤ |deriv A (q 2)|+|deriv C (q 2)*K false 0 0 x q|+
          |C (q 2)*K false 1 0 x q| := by
          simpa only [abs_neg] using (abs_sub _ _).trans
            (add_le_add (abs_sub (-deriv A (q 2)) (deriv C (q 2)*K false 0 0 x q)) le_rfl)
        _ ≤ Y+Y*Y+Y*Y := by simp only [abs_mul]; gcongr
        _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 1 ≤ 4 by decide),
          pow_le_pow_right₀ hy (show 2 ≤ 4 by decide)]
  have hD : |(deriv C (q 2)*q 2+C (q 2))*K true 0 1 x q+
      C (q 2)*q 2*K true 1 1 x q| ≤ 3*Y^3 := by
    calc
      _ ≤ (|deriv C (q 2)*q 2|+|C (q 2)|)*|K true 0 1 x q|+
          |C (q 2)*q 2*K true 1 1 x q| := by
        refine (abs_add_le _ _).trans ?_
        rw [abs_mul (deriv C (q 2)*q 2+C (q 2))]
        gcongr
        exact abs_add_le _ _
      _ ≤ (Y*Y+Y)*Y+Y*Y*Y := by simp only [abs_mul]; gcongr
      _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 2 ≤ 3 by decide)]
  have hE : |(deriv C (q 2)*q 2+C (q 2))*K false 0 0 x q+
      C (q 2)*q 2*K false 1 0 x q| ≤ 3*Y^3 := by
    calc
      _ ≤ (|deriv C (q 2)*q 2|+|C (q 2)|)*|K false 0 0 x q|+
          |C (q 2)*q 2*K false 1 0 x q| := by
        refine (abs_add_le _ _).trans ?_
        rw [abs_mul (deriv C (q 2)*q 2+C (q 2))]
        gcongr
        exact abs_add_le _ _
      _ ≤ (Y*Y+Y)*Y+Y*Y*Y := by simp only [abs_mul]; gcongr
      _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 2 ≤ 3 by decide)]
  have hs2 : |(q 1)^2|⁻¹ ≤ Y^2 := by
    rw [abs_pow,← inv_pow,← abs_inv]
    exact pow_le_pow_left₀ (abs_nonneg _) hs 2
  have h00 : |hessEntry x q 0 0| ≤ 5*Y^8 := by
    change |-C (q 2)*q 2*(q 2-1)*K false 0 2 x q/(q 1)^2| ≤ _
    simp only [div_eq_mul_inv,abs_mul,abs_neg,abs_inv]
    calc
      _ ≤ Y*Y*(2*Y)*Y*Y^2 := by gcongr
      _ ≤ _ := by nlinarith [hpow 6 (by decide),show 0 ≤ Y^8 by positivity]
  have h01 : |hessEntry x q 0 1| ≤ 5*Y^8 := by
    change |-C (q 2)*q 2^2*K true 0 1 x q/(q 1)^2| ≤ _
    simp only [div_eq_mul_inv,abs_mul,abs_neg,abs_inv,abs_pow]
    have hs2' : (|q 1|^2)⁻¹ ≤ Y^2 := by simpa only [abs_pow] using hs2
    calc
      _ ≤ Y*Y^2*Y*Y^2 := by gcongr
      _ ≤ _ := by nlinarith [hpow 6 (by decide),show 0 ≤ Y^8 by positivity]
  have h02 : |hessEntry x q 0 2| ≤ 5*Y^8 := by
    change |((deriv C (q 2)*q 2+C (q 2))*K true 0 1 x q+
      C (q 2)*q 2*K true 1 1 x q)/q 1| ≤ _
    simp only [div_eq_mul_inv,abs_mul]
    calc
      _ ≤ (3*Y^3)*Y := by gcongr
      _ ≤ _ := by nlinarith [hpow 4 (by decide),show 0 ≤ Y^8 by positivity]
  have h11 : |hessEntry x q 1 1| ≤ 5*Y^8 := by
    change |(1-C (q 2)*q 2*(q 2+1)*K false 0 0 x q)/(q 1)^2| ≤ _
    simp only [div_eq_mul_inv,abs_mul,abs_inv]
    calc
      _ ≤ (1+|C (q 2)*q 2*(q 2+1)*K false 0 0 x q|)*|(q 1)^2|⁻¹ := by
        gcongr
        simpa only [abs_one] using abs_sub 1 (C (q 2)*q 2*(q 2+1)*K false 0 0 x q)
      _ ≤ (1+Y*Y*(2*Y)*Y)*Y^2 := by simp only [abs_mul]; gcongr
      _ ≤ _ := by nlinarith [hpow 6 (by decide),hpow 2 (by decide),show 0 ≤ Y^8 by positivity]
  have h12 : |hessEntry x q 1 2| ≤ 5*Y^8 := by
    change |((deriv C (q 2)*q 2+C (q 2))*K false 0 0 x q+
      C (q 2)*q 2*K false 1 0 x q)/q 1| ≤ _
    simp only [div_eq_mul_inv,abs_mul]
    calc
      _ ≤ (3*Y^3)*Y := by gcongr
      _ ≤ _ := by nlinarith [hpow 4 (by decide),show 0 ≤ Y^8 by positivity]
  have h22 : |hessEntry x q 2 2| ≤ 5*Y^8 := by
    change |-deriv (deriv A) (q 2)-deriv (deriv C) (q 2)*K false 0 0 x q-
      2*deriv C (q 2)*K false 1 0 x q-C (q 2)*K false 2 0 x q| ≤ _
    calc
      _ ≤ |deriv (deriv A) (q 2)|+|deriv (deriv C) (q 2)*K false 0 0 x q|+
        |2*deriv C (q 2)*K false 1 0 x q|+|C (q 2)*K false 2 0 x q| := by
        refine (abs_sub _ _).trans (add_le_add ?_ le_rfl)
        refine (abs_sub _ _).trans (add_le_add ?_ le_rfl)
        simpa only [abs_neg] using abs_sub (-deriv (deriv A) (q 2))
          (deriv (deriv C) (q 2)*K false 0 0 x q)
      _ ≤ Y+Y*Y+2*Y*Y+Y*Y := by simp only [abs_mul,abs_of_nonneg (show (0:ℝ) ≤ 2 by norm_num)]; gcongr
      _ ≤ _ := by nlinarith [hpow 1 (by decide),hpow 2 (by decide)]
  have hh : ∀ i j, |hessEntry x q i j| ≤ 5*Y^8 := by
    intro i j
    fin_cases i <;> fin_cases j <;> first | exact h00 | exact h01 | exact h02 | exact h11 | exact h12 | exact h22
  have hg : ‖gradient x q‖^2 ≤ 27*Y^8 := by
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖gradient x q i‖^2 ≤ (3*Y^4)^2 := by
      rw [Real.norm_eq_abs]
      exact pow_le_pow_left₀ (abs_nonneg _) (hgrad i) 2
    nlinarith only [h 0,h 1,h 2]
  have he : (1000*M^8)*(1+|x|)^(8*N) = 1000*Y^8 := by
    dsimp [Y]
    rw [mul_pow,← pow_mul, Nat.mul_comm N 8]
    ring
  rw [he]
  exact ⟨(norm_hessian_le x q (by positivity) hh).trans (by nlinarith [show 0 ≤ Y^8 by positivity]),
    hg.trans (by nlinarith [show 0 ≤ Y^8 by positivity])⟩

/-- Score domination on compact sets of shapes strictly above one. -/
theorem compact_score_envelope {S : Set V} (hS : IsCompact S)
    (hdom : S ⊆ domain) :
    ∃ B > (0:ℝ), ∃ N : ℕ, ∀ x q, q ∈ S → ‖gradient x q‖ ≤ B*(1+|x|)^N := by
  obtain ⟨M,hM,N,hbound⟩ := compact_bounds hS (J := 1) (by norm_num) hdom
  refine ⟨9*M^4,by positivity,4*N,?_⟩
  intro x q hq
  let Y := M*(1+|x|)^N
  have hy : 1 ≤ Y := by
    apply one_le_mul_of_one_le_of_one_le hM
    exact one_le_pow₀ (by linarith [abs_nonneg x])
  have hy0 : 0 ≤ Y := by linarith
  obtain ⟨hm,hv,hs,hc,hc',hc'',ha',ha'',hk⟩ := hbound x q hq
  have h0 := hk false 0 (by decide) 0 (by norm_num)
  have h1 := hk true 0 (by decide) 1 (by norm_num)
  have hl := hk false 1 (by decide) 0 (by norm_num)
  have hgrad (i : Fin 3) : |scoreCoord x q i| ≤ 3*Y^4 := by
    fin_cases i
    · change |C (q 2)*q 2*K true 0 1 x q/q 1| ≤ _
      simp only [div_eq_mul_inv,abs_mul]
      calc
        _ ≤ Y*Y*Y*Y := by gcongr
        _ ≤ _ := by nlinarith [show 0 ≤ Y^4 by positivity]
    · change |(-1+C (q 2)*q 2*K false 0 0 x q)/q 1| ≤ _
      simp only [div_eq_mul_inv,abs_mul]
      rw [show |-1+C (q 2)*q 2*K false 0 0 x q| =
        |C (q 2)*q 2*K false 0 0 x q-1| by congr 1; ring]
      calc
        _ ≤ (|C (q 2)*q 2*K false 0 0 x q|+1)*|(q 1)⁻¹| := by
          gcongr
          simpa using abs_sub (C (q 2)*q 2*K false 0 0 x q) 1
        _ ≤ (Y*Y*Y+1)*Y := by simp only [abs_mul]; gcongr
        _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 1 ≤ 4 by decide)]
    · change |-deriv A (q 2)-deriv C (q 2)*K false 0 0 x q-C (q 2)*K false 1 0 x q| ≤ _
      calc
        _ ≤ |deriv A (q 2)|+|deriv C (q 2)*K false 0 0 x q|+
          |C (q 2)*K false 1 0 x q| := by
          simpa only [abs_neg] using (abs_sub _ _).trans
            (add_le_add (abs_sub (-deriv A (q 2)) (deriv C (q 2)*K false 0 0 x q)) le_rfl)
        _ ≤ Y+Y*Y+Y*Y := by simp only [abs_mul]; gcongr
        _ ≤ _ := by nlinarith [pow_le_pow_right₀ hy (show 1 ≤ 4 by decide),
          pow_le_pow_right₀ hy (show 2 ≤ 4 by decide)]
  have hg : ‖gradient x q‖^2 ≤ 27*Y^8 := by
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    have h (i : Fin 3) : ‖gradient x q i‖^2 ≤ (3*Y^4)^2 := by
      rw [Real.norm_eq_abs]
      exact pow_le_pow_left₀ (abs_nonneg _) (hgrad i) 2
    nlinarith only [h 0,h 1,h 2]
  have he : (9*M^4)*(1+|x|)^(4*N) = 9*Y^4 := by
    dsimp [Y]
    rw [mul_pow,← pow_mul,Nat.mul_comm N 4]
    ring
  rw [he]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  nlinarith only [hg,show 0 ≤ Y^8 by positivity]

end Asymptotics.GedRegular
end
