module

public import Asymptotics.Families.FKMLContactGapProfile
public import Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLContactGapProfile
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML profile with fixed left endpoint and prescribed span, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def spanScale (t e H a : ℝ) := (1+H+t*(1-e))/(t*(1/a+1/t))

def spanChart (t e H a : ℝ) : Chart :=
  let σ := spanScale t e H a
  ((e+σ/a,σ),a,t)

variable {t e H x a : ℝ}

theorem span_deriv (ht : t ∈ Ioo (0:ℝ) 1) (ha : a ∈ Ioc (0:ℝ) 1)
    (hs : 0 < spanScale t e H a) (he : e < x) (hx : t*(x-1)<1+H) :
    let q := spanChart t e H a
    ∃ v ∈ Ioo (0:ℝ) 1, physical q v = x ∧ 0 < density x q ∧
      q.1.2 * gap t a (1-v) = 1+H-t*(x-1) ∧
      HasDerivAt (fun y ↦ log (density x (spanChart t e y a)))
        ((scaleScore a t v+locationScore a t v/a)/(1+H+t*(1-e))) H ∧
      log (density x q) = endpointLog a t (1+(1+H)/t-e) (x-e) 0 ∧
      v = FKMLJoint.trialProb (1+(1+H)/t-e) (x-e) a t := by
  intro q
  have ht₀ := ht.1
  have ha₀ := ha.1
  have hq : q ∈ domain := ⟨hs,⟨by change -1 ≤ a; linarith,ha.2⟩,
    ⟨by change -1 ≤ t; linarith,ht.2.le⟩⟩
  let L := 1+(1+H)/t-e
  have hd : x-e ∈ Ioo 0 L := by
    refine ⟨sub_pos.mpr he,sub_lt_sub_right ?_ _⟩
    have hh := (lt_div_iff₀ ht₀).mpr (show (x-1)*t < 1+H by linarith)
    linarith
  have hL := hd.1.trans hd.2
  let v := FKMLJoint.trialProb L (x-e) a t
  obtain ⟨hv,hv'⟩ := FKMLJoint.trial_eq ha₀ ht₀ hL hd
  have hn : 1+H+t*(1-e) = t*L := by unfold L; field_simp; ring
  have hσ : spanScale t e H a = L/(1/a+1/t) := by
    rw [spanScale,hn,mul_div_mul_left _ _ ht₀.ne']
  have hp : physical q v = x := by
    have hd' : x-e = L*gap a t v/(1+a/t) := by
      unfold v
      rw [hv']
      field_simp
    rw [show x = e + (x-e) by ring,hd']
    simp only [q,spanChart,hσ,physical,tail,gap,FKMLWindows.opposite,ha₀.ne',ht₀.ne',↓reduceIte]
    field_simp
    ring
  have hw := density_on hq hv
  rw [hp] at hw
  refine ⟨v,hv,hp,hw.symm ▸ weight_pos hq hv,?_,?_,?_,rfl⟩
  · have hb : t*(q.1.1-1)+q.1.2 = 1+H := by
      simp only [q,spanChart,spanScale]
      field_simp
      ring
    rw [physical,show q.2.2 = t by rfl,
      show tail t (1-v) = (1-(1-v)^t)/t by rw [tail,ite_eq_right ht₀.ne']] at hp
    change q.1.2*((1-v)^t+t*tail q.2.1 (1-(1-v))) = _
    rw [sub_sub_cancel,← hp,← hb]
    field_simp
    ring
  · have hσ' := (((hasDerivAt_id' H).const_add 1).add_const (t*(1-e))).div_const
      (t*(1/a+1/t))
    have hμ := (hσ'.div_const a).const_add e
    have h := profile_deriv (t:=t) hμ hσ' (hasDerivAt_const H a) hs hv hp
    convert h using 1 <;> try rfl
    rw [hn]
    field_simp
    ring
  · rw [hw]
    have hv₀ := hv.1
    have hv₁ := sub_pos.mpr hv.2
    simp only [q,spanChart,FKMLGlobal.weight,hσ,endpointLog,add_zero,FKMLFractionalDensity.logDensity]
    rw [log_inv,log_mul (by positivity) (by positivity)]
    unfold FKMLJoint.trialProb L
    ring

end Asymptotics.FKMLContact
