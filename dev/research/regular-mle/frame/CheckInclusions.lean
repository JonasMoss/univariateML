import Asymptotics.Families.BurrMargins
import Asymptotics.Families.BurrTransfer
import Asymptotics.ExpFamily.Basic
import Asymptotics.Families.ParetoIIHeld
import Asymptotics.Families.GedUnitReportedLimit
import Asymptotics.Families.GPDHeldPositive
import Asymptotics.Families.GedUnitShape
import Asymptotics.Families.LomaxHeld

#print axioms Asymptotics.GedUnitShape.mle_limit
#print axioms Asymptotics.GedUnitShape.held_sd_mle_limit
#print axioms Asymptotics.Lomax.Held.sliceLocal
#print axioms Asymptotics.Lomax.Held.mle_limit
#print axioms Asymptotics.InvPareto.Held.mle_limit

#print axioms Asymptotics.Held.mean_curve_second
open Asymptotics.Endpoint.GPDJoint
#print axioms positive_lomax_slice
#print axioms positive_joint_mle_limit
#print axioms positiveHeldMeanHessian
#print axioms positive_held_scale_mle_limit
#print axioms held_scale_regular_mle_limit

#print axioms Asymptotics.Held.consistent_near_isometry
#print axioms Asymptotics.Held.coordinate_mle_limit_of_consistent
#print axioms Asymptotics.GedRegular.symmetricScore
#print axioms Asymptotics.GedRegular.symmetricInformation
#print axioms Asymptotics.GedRegular.symmetricMaximizes
#print axioms Asymptotics.GedRegular.held_unit_shape_mle_limit
#print axioms Asymptotics.SgedRegular.scoreIdentities
#print axioms Asymptotics.SgedRegular.mean_hessian
#print axioms Asymptotics.GedRegular.near_mle_limit_smooth
#print axioms Asymptotics.GedRegular.mle_limit_smooth
#print axioms Asymptotics.GedRegular.held_mle_limit_smooth
#print axioms Asymptotics.GedRegular.wald_local_witness
#print axioms Asymptotics.SgedRegular.near_mle_limit_smooth
#print axioms Asymptotics.SgedRegular.mle_limit_smooth
#print axioms Asymptotics.SgedRegular.held_mle_limit_smooth
#print axioms Asymptotics.SgedRegular.wald_local_witness
#print axioms Asymptotics.Lomax.burr_map_exp
#print axioms Asymptotics.Lomax.confines
#print axioms Asymptotics.Lomax.compact_separation
#print axioms Asymptotics.Lomax.expected_logDensity_gap
#print axioms Asymptotics.Lomax.mle_limit
#print axioms Asymptotics.ParetoII.mle_limit_held
#print axioms Asymptotics.IIDSample.isMaxOn_pullback_iff
#print axioms Asymptotics.IIDSample.maximizes_pullback_iff
#print axioms Asymptotics.IIDSample.maximizes_shift_iff
#print axioms Asymptotics.IIDSample.isMaxOn_mapObservations_iff
#print axioms Asymptotics.IIDSample.maximizesInProbability_mapObservations_iff
#print axioms Asymptotics.ExpFamily.maximizesInProbability_iff_add
#print axioms Asymptotics.InvPareto.maximizes_transfer
#print axioms Asymptotics.BurrTransfer.transfer_inversion
#print axioms Asymptotics.Excludes.pullback
#print axioms Asymptotics.compact_confinement_pullback
#print axioms Asymptotics.compact_confinement_of_leftInvOn
#print axioms Asymptotics.compact_separation_pullback
#print axioms Asymptotics.excludes_away_of_compact
#print axioms Asymptotics.Lomax.consistent_chart
#print axioms Asymptotics.InvPareto.confines
#print axioms Asymptotics.Ged.reported_confines
#print axioms Asymptotics.Burr.reported_confines
#print axioms Asymptotics.Burr.reported_compact_separation
#print axioms Asymptotics.Burr.consistent
#print axioms Asymptotics.Burr.mle_limit_held_log
#print axioms Asymptotics.Burr.mle_limit_affine_log
#print axioms Asymptotics.Burr.physical_confines
#print axioms Asymptotics.InvBurr.confines
#print axioms Asymptotics.Paralogis.confines
#print axioms Asymptotics.InvParalogis.confines
