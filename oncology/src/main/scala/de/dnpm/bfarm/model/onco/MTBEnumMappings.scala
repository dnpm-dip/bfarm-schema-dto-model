package de.dnpm.bfarm.model.onco


import de.dnpm.bfarm.model.base.{
  DiagnosticType,
  EnumMappings
}
import de.dnpm.dip.model.BaseVariant
import de.dnpm.dip.mtb.model.{
  CNV,
  MTBMedicationRecommendation,
  MolecularDiagnosticReport,
  MTBRecommendation,
  MTBTherapy,
  RECIST
}
import OncologyPlan.SystemicTherapyRecommendation
import OncologyMolecular.CopyNumberVariant


trait MTBEnumMappings extends EnumMappings
{

  implicit val diagnosticType: MolecularDiagnosticReport.Type.Value => DiagnosticType.Value = {
    import DiagnosticType._
    Map(
      MolecularDiagnosticReport.Type.Array           -> Array,
      MolecularDiagnosticReport.Type.Single          -> Single,
      MolecularDiagnosticReport.Type.Karyotyping     -> Karyotyping,
      MolecularDiagnosticReport.Type.GenePanel       -> Panel,
      MolecularDiagnosticReport.Type.Panel           -> Panel,
      MolecularDiagnosticReport.Type.Exome           -> Exome,
      MolecularDiagnosticReport.Type.GenomeShortRead -> GenomeShortRead,
      MolecularDiagnosticReport.Type.GenomeLongRead  -> GenomeLongRead
    )
    .orElse {
      case _ => Other
    }
  }


  implicit val reportType: DiagnosticType.Value => MolecularDiagnosticReport.Type.Value = {
    import DiagnosticType._
    Map(
      Array           -> MolecularDiagnosticReport.Type.Array, 
      Single          -> MolecularDiagnosticReport.Type.Single,
      Karyotyping     -> MolecularDiagnosticReport.Type.Karyotyping,
      Panel           -> MolecularDiagnosticReport.Type.Panel,
      Exome           -> MolecularDiagnosticReport.Type.Exome,
      GenomeShortRead -> MolecularDiagnosticReport.Type.GenomeShortRead,
      GenomeLongRead  -> MolecularDiagnosticReport.Type.GenomeLongRead
    )
    .orElse {
      case _ => MolecularDiagnosticReport.Type.Other
    }
  }


  implicit val terminationReason: MTBTherapy.StatusReason.Value => TerminationReason.Value = {
    import MTBTherapy.StatusReason._
    Map(
      PatientRefusal                       -> TerminationReason.V,
      PatientDeath                         -> TerminationReason.T,
      Progression                          -> TerminationReason.P,
      Toxicity                             -> TerminationReason.A,
      RegularCompletion                    -> TerminationReason.E,
      RegularCompletionWithDosageReduction -> TerminationReason.R,
      RegularCompletionWithSubstanceChange -> TerminationReason.W
    )
    .orElse {
      _ => TerminationReason.S
    }
  }


  implicit val statusReason: TerminationReason.Value => MTBTherapy.StatusReason.Value = {
    import MTBTherapy.StatusReason._
    Map(
      TerminationReason.V -> PatientRefusal,
      TerminationReason.T -> PatientDeath,
      TerminationReason.P -> Progression,
      TerminationReason.A -> Toxicity,
      TerminationReason.E -> RegularCompletion,
      TerminationReason.R -> RegularCompletionWithDosageReduction,
      TerminationReason.W -> RegularCompletionWithSubstanceChange,
      TerminationReason.S -> Other,
      TerminationReason.U -> Other 
    )
  }


  implicit val priorityToInt: Map[MTBRecommendation.Priority.Value,Int] =
    Map(
      MTBRecommendation.Priority.One    -> 1,
      MTBRecommendation.Priority.Two    -> 2,
      MTBRecommendation.Priority.Three  -> 3,
      MTBRecommendation.Priority.Four   -> 4,
      MTBRecommendation.Priority.Five   -> 5,
      MTBRecommendation.Priority.Six    -> 6,
      MTBRecommendation.Priority.Seven  -> 7,
      MTBRecommendation.Priority.Eight  -> 8,
      MTBRecommendation.Priority.Nine   -> 9,
      MTBRecommendation.Priority.Ten    -> 10,
      MTBRecommendation.Priority.Eleven -> 11,
      MTBRecommendation.Priority.Twelve -> 12
    )

  implicit val intToPriority: Int => MTBRecommendation.Priority.Value =
    Map(
      1  -> MTBRecommendation.Priority.One,
      2  -> MTBRecommendation.Priority.Two,
      3  -> MTBRecommendation.Priority.Three,
      4  -> MTBRecommendation.Priority.Four,
      5  -> MTBRecommendation.Priority.Five,
      6  -> MTBRecommendation.Priority.Six,
      7  -> MTBRecommendation.Priority.Seven,
      8  -> MTBRecommendation.Priority.Eight,
      9  -> MTBRecommendation.Priority.Nine,
      10 -> MTBRecommendation.Priority.Ten,
      11 -> MTBRecommendation.Priority.Eleven
    )
    .orElse {
      case _ => MTBRecommendation.Priority.Twelve
    }


  implicit val recommendationType: Map[MTBMedicationRecommendation.UseType.Value,SystemicTherapyRecommendation.Type.Value] =
    Map(
      MTBMedicationRecommendation.UseType.InLabel       -> SystemicTherapyRecommendation.Type.InLabel,
      MTBMedicationRecommendation.UseType.OffLabel      -> SystemicTherapyRecommendation.Type.OffLabel,
      MTBMedicationRecommendation.UseType.Compassionate -> SystemicTherapyRecommendation.Type.Compassionate,
      MTBMedicationRecommendation.UseType.SecPreventive -> SystemicTherapyRecommendation.Type.SecPreventive,
      MTBMedicationRecommendation.UseType.Unknown       -> SystemicTherapyRecommendation.Type.Unknown
    )

  implicit val medicationUseType: Map[SystemicTherapyRecommendation.Type.Value,MTBMedicationRecommendation.UseType.Value] =
    inverse(recommendationType)



  implicit val recommendationStrategy: Set[MTBMedicationRecommendation.Category.Value] => SystemicTherapyRecommendation.Strategy.Value = {
    import MTBMedicationRecommendation.Category._
    Map(
      Set(CH,IM,ZS) -> SystemicTherapyRecommendation.Strategy.CIZ,
      Set(CH,IM)    -> SystemicTherapyRecommendation.Strategy.CI,
      Set(CH,ZS)    -> SystemicTherapyRecommendation.Strategy.CZ,
      Set(IM,ZS)    -> SystemicTherapyRecommendation.Strategy.IZ,
      Set(CH)       -> SystemicTherapyRecommendation.Strategy.CH,
      Set(HO)       -> SystemicTherapyRecommendation.Strategy.HO,
      Set(IM)       -> SystemicTherapyRecommendation.Strategy.IM,
      Set(ZS)       -> SystemicTherapyRecommendation.Strategy.ZS,
      Set(SZ)       -> SystemicTherapyRecommendation.Strategy.SZ,
    )
    .orElse {
      case _ => SystemicTherapyRecommendation.Strategy.SO
    }
  }


  implicit val recommendationCategory: SystemicTherapyRecommendation.Strategy.Value => Set[MTBMedicationRecommendation.Category.Value] = {
    import MTBMedicationRecommendation.Category._
    Map(
      SystemicTherapyRecommendation.Strategy.CIZ -> Set(CH,IM,ZS),
      SystemicTherapyRecommendation.Strategy.CI  -> Set(CH,IM),   
      SystemicTherapyRecommendation.Strategy.CZ  -> Set(CH,ZS),   
      SystemicTherapyRecommendation.Strategy.IZ  -> Set(IM,ZS),   
      SystemicTherapyRecommendation.Strategy.CH  -> Set(CH),   
      SystemicTherapyRecommendation.Strategy.HO  -> Set(HO),   
      SystemicTherapyRecommendation.Strategy.IM  -> Set(IM),   
      SystemicTherapyRecommendation.Strategy.ZS  -> Set(ZS),   
      SystemicTherapyRecommendation.Strategy.SZ  -> Set(SZ),   
      SystemicTherapyRecommendation.Strategy.SO  -> Set(SO)
    )
  }


  val variantLocalization: Map[OncologyMolecular.Localization.Value,BaseVariant.Localization.Value] =
    Map(
      OncologyMolecular.Localization.Coding     -> BaseVariant.Localization.CodingRegion,
      OncologyMolecular.Localization.Regulatory -> BaseVariant.Localization.RegulatoryRegion
    )


  implicit val copyNumberVariantType: CNV.Type.Value => CopyNumberVariant.Type.Value =
    Map(
      CNV.Type.LowLevelGain  -> CopyNumberVariant.Type.LowLevelGain,
      CNV.Type.HighLevelGain -> CopyNumberVariant.Type.HighLevelGain
    )
    .orElse {
      case _ => CopyNumberVariant.Type.Loss
    }
  

  implicit val cnvType: CopyNumberVariant.Type.Value => CNV.Type.Value =
    Map(
      CopyNumberVariant.Type.LowLevelGain     -> CNV.Type.LowLevelGain,
      CopyNumberVariant.Type.HighLevelGain    -> CNV.Type.HighLevelGain, 
      CopyNumberVariant.Type.Gain             -> CNV.Type.LowLevelGain,
      CopyNumberVariant.Type.CompleteLoss     -> CNV.Type.Loss,
      CopyNumberVariant.Type.HeterozygousLoss -> CNV.Type.Loss,
      CopyNumberVariant.Type.Loss             -> CNV.Type.Loss
    ) 
    

  // Source value set contains non-standard values MR, NA introduced by MTB working group.
  // Hence the partial mapping onto the standard value set in the target model
  implicit val targetRecist: PartialFunction[RECIST.Value,FollowUp.RECIST.Value] = {
    import RECIST._
    Map(
      CR -> FollowUp.RECIST.CR,
      PR -> FollowUp.RECIST.PR,
      SD -> FollowUp.RECIST.SD,
      PD -> FollowUp.RECIST.PD,
    )
  }
  
  implicit val inverseRecist: Map[FollowUp.RECIST.Value,RECIST.Value] = {
    import RECIST._
    Map(
       FollowUp.RECIST.CR -> CR,
       FollowUp.RECIST.PR -> PR,
       FollowUp.RECIST.SD -> SD,
       FollowUp.RECIST.PD -> PD,
    )
  }




}
