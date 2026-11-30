package de.dnpm.bfarm.model.rd


import de.dnpm.bfarm.model.base.{
  DiagnosticType,
  EnumMappings
}
import de.dnpm.dip.model.NGSReport
import de.dnpm.dip.rd.model._
//import RDNGSReport.Conclusion._
import Hospitalization.{
  NumberOfStays,
  NumberOfDays
}
//import RDCase.PriorRD.Hospitalizations
//import RDCase.PriorRD.HospitalizationDays



trait RDEnumMappings extends EnumMappings
{

  implicit val diagnosisExtent: Map[RDDiagnosis.FamilyControlLevel.Value,RDCase.Diagnosis.Extent.Value] =
    Map(
      RDDiagnosis.FamilyControlLevel.Single -> RDCase.Diagnosis.Extent.SingleGenome,
      RDDiagnosis.FamilyControlLevel.Duo    -> RDCase.Diagnosis.Extent.DuoGenome,
      RDDiagnosis.FamilyControlLevel.Trio   -> RDCase.Diagnosis.Extent.TrioGenome
    )

  implicit val familyControlLevel: Map[RDCase.Diagnosis.Extent.Value,RDDiagnosis.FamilyControlLevel.Value] =
    inverse(diagnosisExtent)


  implicit val prioRdExtent: Map[RDDiagnosis.FamilyControlLevel.Value,RDCase.PriorRD.Extent.Value] =
    Map(
      RDDiagnosis.FamilyControlLevel.Single -> RDCase.PriorRD.Extent.Single,
      RDDiagnosis.FamilyControlLevel.Duo    -> RDCase.PriorRD.Extent.Duo,
      RDDiagnosis.FamilyControlLevel.Trio   -> RDCase.PriorRD.Extent.Trio
    )


  implicit val diagnosisStatus: Map[RDDiagnosis.VerificationStatus.Value,RDCase.Diagnosis.Status.Value] =
    Map(
      RDDiagnosis.VerificationStatus.Confirmed   -> RDCase.Diagnosis.Status.ConfirmedGeneticDiagnosis,
      RDDiagnosis.VerificationStatus.Partial     -> RDCase.Diagnosis.Status.PartialGeneticDiagnosis,
      RDDiagnosis.VerificationStatus.Provisional -> RDCase.Diagnosis.Status.SuspectedGeneticDiagnosis,
      RDDiagnosis.VerificationStatus.Unconfirmed -> RDCase.Diagnosis.Status.NoGeneticDiagnosis
    )

//  implicit val verificationStatus: Map[RDCase.Diagnosis.Status.Value,RDDiagnosis.VerificationStatus.Value] =
  implicit val verificationStatus: RDCase.Diagnosis.Status.Value => RDDiagnosis.VerificationStatus.Value =
    inverse(diagnosisStatus)
      .orElse { 
        case RDCase.Diagnosis.Status.FurtherGeneticDiagnosisRecommended => RDDiagnosis.VerificationStatus.Unconfirmed
      }


/*
  implicit val disgnosticAssessment: RDNGSReport.Conclusion.Value => PriorRD.DiagnosticAssessment.Value =
    Map(
      PartialPhenotype                       -> PriorRD.DiagnosticAssessment.PhenotypeNotCompletelyClarified,
      StructuralVariantWithUnclearBreakpoint -> PriorRD.DiagnosticAssessment.StructuralVariantWithUnclearBreakpoint,
      UnclearVariantInDisease                -> PriorRD.DiagnosticAssessment.UnclearVariantInGeneticDisease,
      NoPathogenicVariantDetected            -> PriorRD.DiagnosticAssessment.NoPathogenicVariantDetected,
    )
    .orElse(
      _ => PriorRD.DiagnosticAssessment.Other
    )
*/

   implicit val diagnosticType: Map[NGSReport.Type.Value,DiagnosticType.Value] =
     Map(
       NGSReport.Type.Array           -> DiagnosticType.Array,
       NGSReport.Type.Single          -> DiagnosticType.Single,
       NGSReport.Type.Karyotyping     -> DiagnosticType.Karyotyping,
       NGSReport.Type.Panel           -> DiagnosticType.Panel,
       NGSReport.Type.Exome           -> DiagnosticType.Exome,
       NGSReport.Type.GenomeShortRead -> DiagnosticType.GenomeShortRead,
       NGSReport.Type.GenomeLongRead  -> DiagnosticType.GenomeLongRead,
       NGSReport.Type.Other           -> DiagnosticType.Other
     )


  implicit val hospitalizations: Map[NumberOfStays.Value,RDCase.PriorRD.Hospitalizations.Value] =
    Map(
      NumberOfStays.Zero            -> RDCase.PriorRD.Hospitalizations.Zero,
      NumberOfStays.UpToFive        -> RDCase.PriorRD.Hospitalizations.UpToFive,
      NumberOfStays.UpToTen         -> RDCase.PriorRD.Hospitalizations.UpToTen,
      NumberOfStays.UpToFifteen     -> RDCase.PriorRD.Hospitalizations.UpToFifteen,
      NumberOfStays.OverFifteen     -> RDCase.PriorRD.Hospitalizations.MoreThanFifteen,
      NumberOfStays.Unknown         -> RDCase.PriorRD.Hospitalizations.Unknown
    )

  implicit val hospitalizationDays: Map[NumberOfDays.Value,RDCase.PriorRD.HospitalizationDays.Value] =
    Map(
      NumberOfDays.Zero          -> RDCase.PriorRD.HospitalizationDays.Zero,
      NumberOfDays.UpToFive      -> RDCase.PriorRD.HospitalizationDays.UpToFive,
      NumberOfDays.UpToFifteen   -> RDCase.PriorRD.HospitalizationDays.UpToFifteen,
      NumberOfDays.UpToFifty     -> RDCase.PriorRD.HospitalizationDays.UpToFifty,
      NumberOfDays.OverFifty     -> RDCase.PriorRD.HospitalizationDays.MoreThanFifty,
      NumberOfDays.Unknown       -> RDCase.PriorRD.HospitalizationDays.Unknown
    )

/*
  implicit val hpoTermStatus: Map[HPOTerm.Status.Value,RDFollowUp.PhenotypeChange.Value] =
    Map(
      HPOTerm.Status.Unchanged -> RDFollowUp.PhenotypeChange.Unchanged,
      HPOTerm.Status.Improved  -> RDFollowUp.PhenotypeChange.Improved,
      HPOTerm.Status.Degraded  -> RDFollowUp.PhenotypeChange.Degraded,
      HPOTerm.Status.Abated    -> RDFollowUp.PhenotypeChange.NoLongerObserved
    )
*/
}

//object RDEnumMappings extends RDEnumMappings
