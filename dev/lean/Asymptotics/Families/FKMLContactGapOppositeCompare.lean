module

public import Asymptotics.Families.FKMLContactGapOppositeAux
public import Asymptotics.Families.FKMLContactRegularOppositeNorm
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing normalized FKML shape scores at the same distance

Issue #142. After multiplication by distance the change is bounded by
a constant times the change in reciprocal shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {a b d u v δ t : ℝ}

private theorem distance_norm (ha : 0 < a) (hu : u ∈ Ioc (0:ℝ) 1)
    (hd : d = gap a 1 u/a) :
    d*(-a*leftScore a 1 u) = normScore (1/a) ((u^a)^(1/a-1)) d := by
  let z := (u^a)^(1/a-1)
  have hz : 0 < z := rpow_pos_of_pos (rpow_pos_of_pos hu.1 _) _
  have he : d = u^a*(1/a+z) := hd.trans (contact_distance ha hu.1)
  have h : d/(1/a+z) = u^a := by rw [he,mul_div_cancel_right₀ _ (by positivity)]
  have hl : (d*log d-d*log (1/a+z))/(1/a+z) = u^a*log (u^a) := by
    rw [← mul_sub,← log_div (by rw [he]; have := hu.1; positivity) (by positivity),
      div_eq_mul_inv,mul_right_comm,← div_eq_mul_inv,h]
  rw [distance_score ha hu hd]
  unfold normScore
  change _ = (1/a+z)*(((d*log d-d*log (1/a+z))/(1/a+z))/(1+z) +
    (1/a-1)*(1-d/(1/a+z)+(d*log d-d*log (1/a+z))/(1/a+z))/(1+z)^2)
  rw [hl,h]

theorem distance_comparison (hδ : 0 < δ) :
    ∃ K > (0:ℝ), ∀ a ∈ Ioo (0:ℝ) 1, ∀ b ∈ Ioo (0:ℝ) 1,
      1+δ ≤ 1/b → 1/b ≤ 1/a → 1/a ≤ 4 → ∀ u ∈ Ioc (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1,
      ∀ d, d = gap a 1 u/a → d = gap b 1 v/b →
        |d*(-a*leftScore a 1 u)| ≤ K ∧
        |d*(-a*leftScore a 1 u) - d*(-b*leftScore b 1 v)| ≤ K*(1/a-1/b) := by
  obtain ⟨C,hC,hL⟩ := normScore_lipschitz
  obtain ⟨B,hB,hb⟩ := normScore_bound
  refine ⟨B+C*(1+(1/δ+3)),by positivity,?_⟩
  intro a ha b hb' h₀ h₁ h₂ u hu v hv d hda hdb
  have hA : 1/a ∈ Icc (1:ℝ) 4 := ⟨by linarith,h₂⟩
  have hB' : 1/b ∈ Icc (1:ℝ) 4 := ⟨by linarith,by linarith⟩
  have hx : u^a ∈ Ioc (0:ℝ) 1 :=
    ⟨rpow_pos_of_pos hu.1 _,rpow_le_one hu.1.le hu.2 ha.1.le⟩
  have hy : v^b ∈ Ioc (0:ℝ) 1 :=
    ⟨rpow_pos_of_pos hv.1 _,rpow_le_one hv.1.le hv.2 hb'.1.le⟩
  have hz : (u^a)^(1/a-1) ∈ Icc (0:ℝ) 1 :=
    ⟨rpow_nonneg hx.1.le _,rpow_le_one hx.1.le hx.2 (by linarith)⟩
  have hw : (v^b)^(1/b-1) ∈ Icc (0:ℝ) 1 :=
    ⟨rpow_nonneg hy.1.le _,rpow_le_one hy.1.le hy.2 (by linarith)⟩
  have hea := hda.trans (contact_distance ha.1 hu.1)
  have heb := hdb.trans (contact_distance hb'.1 hv.1)
  have hd : d ∈ Ioc (0:ℝ) 5 := by
    rw [hea]
    refine ⟨mul_pos hx.1 (by linarith [hz.1]),?_⟩
    exact (mul_le_of_le_one_left (by linarith [hz.1]) hx.2).trans (by linarith [hz.2])
  rw [distance_norm ha.1 hu hda,distance_norm hb'.1 hv hdb]
  refine ⟨(hb _ hA _ hz _ hd).trans (le_add_of_nonneg_right (by positivity)),?_⟩
  apply (hL _ hA _ hz _ hB' _ hw _ hd).trans
  rw [abs_of_nonneg (sub_nonneg.mpr h₁)]
  have h := distance_power hδ h₀ h₂ h₁ hx hy (hea.symm.trans heb)
  nlinarith only [mul_le_mul_of_nonneg_left h hC.le,mul_nonneg hB.le (sub_nonneg.mpr h₁)]

def oppositeChart (a : ℝ) : Chart := ((0,1),a,1)

theorem oppositeChart_mem (ha : a ∈ Ioo (0:ℝ) 1) : oppositeChart a ∈ domain :=
  ⟨one_pos,⟨by change -1 ≤ a; linarith [ha.1],ha.2.le⟩,by constructor <;> norm_num [oppositeChart]⟩

theorem opposite_coefficient (ht : t ∈ Ioo (0:ℝ) 1) :
    ∃ L > (0:ℝ), ∀ᶠ a in 𝓝 t,
      |coefficient (oppositeChart t) (oppositeChart a)-1| ≤ L*|t/a-1| := by
  let f := fun a ↦ coefficient (oppositeChart t) (oppositeChart a)
  have ht0 := ht.1
  have h₁ : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hf : DifferentiableAt ℝ f t := by
    unfold f coefficient unit oppositeChart
    dsimp only
    fun_prop (disch := positivity)
  have he : f t = 1 := by
    unfold f coefficient unit oppositeChart
    dsimp only
    rw [div_self (by positivity),one_mul,div_self h₁.ne']
  obtain ⟨L,hL,h⟩ := hf.isBigO_sub.exists_pos
  refine ⟨L,hL,?_⟩
  filter_upwards [h.bound,Ioo_mem_nhds ht.1 ht.2] with a ha ha'
  simp only [he,norm_eq_abs] at ha
  apply ha.trans
  have h' : |a-t| = a*|t/a-1| := by
    rw [abs_sub_comm]
    conv_rhs => lhs; rw [← abs_of_pos ha'.1]
    rw [← abs_mul,mul_sub,mul_div_cancel₀ _ ha'.1.ne',mul_one]
  rw [h']
  exact mul_le_mul_of_nonneg_left (mul_le_of_le_one_left (abs_nonneg _) ha'.2.le) hL.le

end Asymptotics.FKMLContact
