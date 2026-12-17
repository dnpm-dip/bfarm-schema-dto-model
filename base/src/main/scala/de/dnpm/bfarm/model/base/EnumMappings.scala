package de.dnpm.bfarm.model.base


import de.dnpm.dip.coding.{
  CodedEnum,
  CodeSystem,
  Coding
}
import de.dnpm.dip.model
import model.{
  CarePlan,
  NGSReport
}
import de.dnpm.dip.service.mvh


trait EnumMappingOps
{

  def inverse[T <: Enumeration, U <: Enumeration](
    mapping: Map[T#Value,U#Value]
  ): Map[U#Value,T#Value] =
    mapping.map {
      case (t,u) => u -> t
    }

  implicit def widenEnumValueMappingToCoding[In <: Enumeration, Out <: Enumeration](
    implicit
    f: In#Value => Out#Value,
    cs: CodeSystem[Out#Value]
  ): In#Value => Coding[Out#Value] =
    f.andThen(Coding(_))

 implicit def narrowCodingEnumValueMapping[In <: CodedEnum, Out <: Enumeration](
    implicit
    f: In#Value => Out#Value,
    companion: shapeless.Witness.Aux[In]
  ): Coding[In#Value] => Out#Value =
    f.compose(_.code.enumValue)

  implicit def enumCodingMappingFromValueMapping[In <: CodedEnum, Out <: CodedEnum](
    implicit 
    f: In#Value => Out#Value,
    companion: shapeless.Witness.Aux[In],
    cs: CodeSystem[Out#Value]
  ): Coding[In#Value] => Coding[Out#Value] =
    f.compose[Coding[In#Value]](_.code.enumValue).andThen(Coding(_))

}


trait EnumMappings extends EnumMappingOps
{
  

  implicit val diseaseType: Map[mvh.UseCase.Value,Metadata.DiseaseType.Value] =
    Map(
      mvh.UseCase.MTB -> Metadata.DiseaseType.Oncological,
      mvh.UseCase.RD  -> Metadata.DiseaseType.Rare
    )

  implicit val useCaseMapping: Map[Metadata.DiseaseType.Value,mvh.UseCase.Value] =
    inverse(diseaseType)


  implicit val bfarmChromosomeMapping: model.Chromosome.Value => Chromosome.Value =
    chr => Chromosome.withName(chr.toString.replace("chr",""))

  implicit val modelChromosomeMapping: Chromosome.Value => model.Chromosome.Value =
    chr => model.Chromosome.withName(s"chr$chr")



  val libraryType: Map[NGSReport.Type.Value,LibraryType.Value] =
    Map(
      NGSReport.Type.GenomeLongRead  -> LibraryType.WGSLr,
      NGSReport.Type.GenomeShortRead -> LibraryType.WGS,
      NGSReport.Type.Exome           -> LibraryType.WES, 
      NGSReport.Type.Panel           -> LibraryType.Panel
    )

  val sequencingType: Map[LibraryType.Value,NGSReport.Type.Value] =
    inverse(libraryType)


  implicit val rejectionJustification: Map[CarePlan.NoSequencingPerformedReason.Value,Metadata.RejectionJustification.Value] = {
    import CarePlan.NoSequencingPerformedReason._

    Map(
      TargetedDiagnosticsRecommended -> Metadata.RejectionJustification.TargetDiagnosisRecommended,
      Pyschosomatic                  -> Metadata.RejectionJustification.ProbablyPsychosomaticIllness,
      NotRareDisease                 -> Metadata.RejectionJustification.ProbablyCommonDisease,
      NonGeneticCause                -> Metadata.RejectionJustification.ProbablyNotGeneticCause,
      Other                          -> Metadata.RejectionJustification.OtherReason
    )
  }

  implicit val noSequencingPerformedReason: Map[Metadata.RejectionJustification.Value,CarePlan.NoSequencingPerformedReason.Value] =
    inverse(rejectionJustification)


  implicit val consentProvisionType: Map[mvh.Consent.Provision.Type.Value,Metadata.MVConsent.Scope.Type.Value] =
    Map(
      mvh.Consent.Provision.Type.Permit -> Metadata.MVConsent.Scope.Type.Permit,
      mvh.Consent.Provision.Type.Deny   -> Metadata.MVConsent.Scope.Type.Deny
    )

  implicit val consentPurpose: Map[mvh.ModelProjectConsent.Purpose.Value,Metadata.MVConsent.Scope.Domain.Value] =
    Map(
      mvh.ModelProjectConsent.Purpose.Sequencing         -> Metadata.MVConsent.Scope.Domain.MvSequencing,
      mvh.ModelProjectConsent.Purpose.Reidentification   -> Metadata.MVConsent.Scope.Domain.ReIdentification,
      mvh.ModelProjectConsent.Purpose.CaseIdentification -> Metadata.MVConsent.Scope.Domain.CaseIdentification
    )


  implicit val vitalStatus: Map[model.VitalStatus.Value,VitalStatus.Value] =
    Map(
      model.VitalStatus.Alive    -> VitalStatus.Living,
      model.VitalStatus.Deceased -> VitalStatus.Deceased
    )

}

object EnumMappings extends EnumMappings
