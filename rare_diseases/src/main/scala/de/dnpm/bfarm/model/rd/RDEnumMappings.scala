package de.dnpm.bfarm.model.rd


import de.dnpm.bfarm.model.base.{
  DiagnosticType,
  EnumMappings
}
import de.dnpm.dip.model.NGSReport
import de.dnpm.dip.rd.model._
import Hospitalization.{
  NumberOfStays,
  NumberOfDays
}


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

  implicit val numberOfStays: Map[RDCase.PriorRD.Hospitalizations.Value,NumberOfStays.Value] =
    inverse(hospitalizations)

  implicit val hospitalizationDays: Map[NumberOfDays.Value,RDCase.PriorRD.HospitalizationDays.Value] =
    Map(
      NumberOfDays.Zero          -> RDCase.PriorRD.HospitalizationDays.Zero,
      NumberOfDays.UpToFive      -> RDCase.PriorRD.HospitalizationDays.UpToFive,
      NumberOfDays.UpToFifteen   -> RDCase.PriorRD.HospitalizationDays.UpToFifteen,
      NumberOfDays.UpToFifty     -> RDCase.PriorRD.HospitalizationDays.UpToFifty,
      NumberOfDays.OverFifty     -> RDCase.PriorRD.HospitalizationDays.MoreThanFifty,
      NumberOfDays.Unknown       -> RDCase.PriorRD.HospitalizationDays.Unknown
    )

  implicit val numberOfDays: Map[RDCase.PriorRD.HospitalizationDays.Value,NumberOfDays.Value] =
    inverse(hospitalizationDays)

  implicit val hpoTermStatus: Map[HPOTerm.Status.Value,RDFollowUp.PhenotypeChange.Value] =
    Map(
      HPOTerm.Status.Unchanged -> RDFollowUp.PhenotypeChange.Unchanged,
      HPOTerm.Status.Improved  -> RDFollowUp.PhenotypeChange.Improved,
      HPOTerm.Status.Degraded  -> RDFollowUp.PhenotypeChange.Degraded,
      HPOTerm.Status.Abated    -> RDFollowUp.PhenotypeChange.NoLongerObserved
    )

  implicit val phenotypechange: Map[RDFollowUp.PhenotypeChange.Value,HPOTerm.Status.Value] =
    inverse(hpoTermStatus)


  implicit val recommendationStrategy: Map[RDTherapy.Type.Value,RDPlan.TherapyRecommendation.Strategy.Value] = {
    import RDPlan.TherapyRecommendation.Strategy._
    Map(
      RDTherapy.Type.SystemicMedication   -> SystemicMedication,
      RDTherapy.Type.TargetedMedication   -> TargetedMedication,
      RDTherapy.Type.PreventionMedication -> PreventionMedication,
      RDTherapy.Type.Genetic              -> Genetic,
      RDTherapy.Type.Prophylactic         -> Prophylactic,
      RDTherapy.Type.EarlyDetection       -> EarlyDetection,
      RDTherapy.Type.Combination          -> Combination,
      RDTherapy.Type.Nutrition            -> Nutrition,
      RDTherapy.Type.Other                -> Other
    )
  }

  implicit val therapyStrategyType: Map[RDPlan.TherapyRecommendation.Strategy.Value,RDTherapy.Type.Value] = 
    inverse(recommendationStrategy)

 
  implicit val clinicalManagementDescription: Map[ClinicalManagementRecommendation.Type.Value,RDPlan.CarePlan.ClinicalManagementDescription.Value] =
    Map(
      ClinicalManagementRecommendation.Type.DiseaseSpecificAmbulatoryCare -> RDPlan.CarePlan.ClinicalManagementDescription.DiseaseSpecificAmbulatoryCare,
      ClinicalManagementRecommendation.Type.UniversityAmbulatoryCare      -> RDPlan.CarePlan.ClinicalManagementDescription.UniversityAmbulatoryCare,
      ClinicalManagementRecommendation.Type.OtherAmbulatoryCare           -> RDPlan.CarePlan.ClinicalManagementDescription.OtherAmbulatoryCare,
      ClinicalManagementRecommendation.Type.LocalCRD                      -> RDPlan.CarePlan.ClinicalManagementDescription.LocalCrd,
      ClinicalManagementRecommendation.Type.OtherCRD                      -> RDPlan.CarePlan.ClinicalManagementDescription.OtherCrd,
      ClinicalManagementRecommendation.Type.GP                            -> RDPlan.CarePlan.ClinicalManagementDescription.GP,
      ClinicalManagementRecommendation.Type.Specialist                    -> RDPlan.CarePlan.ClinicalManagementDescription.Specialist
    )

  implicit val clinicalManagementType: Map[RDPlan.CarePlan.ClinicalManagementDescription.Value,ClinicalManagementRecommendation.Type.Value] =
    inverse(clinicalManagementDescription)
 
}
