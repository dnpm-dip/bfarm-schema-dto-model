package de.dnpm.bfarm.model.base


import java.net.URI
import java.time.YearMonth
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{
  ExternalId,
  Id,
  PatientRecord,
  Site
}
import de.dnpm.dip.model.Study.Registries._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.service.mvh.{
  Submission,
  UseCase
}
import de.dnpm.dip.util.mapping.syntax._

trait Mappings[
  RecordType <: PatientRecord,
  UseCaseSubmission <: de.dnpm.bfarm.model.base.Submission[_,_,_,_]
]
extends EnumMappings
{

  import mvh.extensions._

  val config: Config

  val useCase: UseCase.Value


  protected implicit def stringToId[T](id: String): Id[T] = Id(id)

  protected implicit def extIdToId[T,U](id: ExternalId[T,U]): Id[T] = id.value

  protected implicit def idToOther[T,U](id: Id[T]): Id[U] = id.asInstanceOf[Id[U]]

  protected val studyRegisters: URI => String =
    Map(
      Coding.System[NCT].uri     -> "NCT",
      Coding.System[DRKS].uri    -> "DRKS",
      Coding.System[EudraCT].uri -> "Eudra-CT/CTIS",
    )
    .orElse {
      case _ => "other"
    }

  protected def performedSequencingType(record: RecordType): LibraryType.Value =
    record.mvhSequencingReports
      .maxByOption(_.issuedOn)
      .map(_.`type`.code.enumValue)
      .collect { libraryType }
      .getOrElse(LibraryType.None)


  protected implicit val metadataMapping: Submission[RecordType] => Metadata = {

    case Submission(record,metadata,datetime) =>
    
      import Metadata._

      val consentPackageVersions =
        Set( 
          "2025.0.0",
          "2025.0.1",
          "2025.0.2",
          "2025.0.3",
          "2026.0.0"
          //"2026.0.1" // Occurs in BfArM schema although not released yet
        )

      val consentProfileVersionMappings =
        Map(
          "1.0.8" -> "2025.0.3",
          "1.0.9" -> "2026.0.0"
        )


    val indicationCarePlan = record.indicationCarePlan.get  // .get safe here, because validation ensures non-empty careplan list for MVH submissions 

    val site = record.patient.managingSite.getOrElse(Site.local).code


    Metadata(
      submission = Metadata.Submission(
        date                = datetime.toLocalDate,
        `type`              = metadata.`type`,
        submitterId         = config.submitterId(site),
        clinicalDataNodeId  = config.dataNodeIds(useCase),
        genomicDataCenterId = Option.when(performedSequencingType(record) != LibraryType.None)(config.gdcId(site)),
        diseaseType         = useCase.mapTo[DiseaseType.Value]
      ),
      coverageType = record.patient.healthInsurance.`type`.code,
      mvConsent = Metadata.MVConsent(
        metadata.modelProjectConsent.date,
        metadata.modelProjectConsent.version,
        metadata.modelProjectConsent.provisions.map(
          p => MVConsent.Scope(
            p.date,
            p.purpose.mapTo[MVConsent.Scope.Domain.Value],
            p.`type`.mapTo[MVConsent.Scope.Type.Value]
          )
        )
      ),
      researchConsents = metadata.reasonResearchConsentMissing match {
        case None =>
          metadata.researchConsents.map(
            _.map(
              consent => ResearchConsent(
                schemaVersion = consent.version.collect { 
                  case version if consentPackageVersions contains version        => version
                  case version if consentProfileVersionMappings contains version => consentProfileVersionMappings(version)
                },
                presentationDate = consent.date,
                scope = Some(consent),
                noScopeJustification = None
              )
            )
          )
          .getOrElse(List.empty)
        case Some(_) => List.empty
      },
      tanC = metadata.transferTAN,
      localCaseId = None,  // Don't transmit Patient.id (for now)
      gender = record.patient.gender.code,
      birthDate = YearMonth.from(record.patient.birthDate),
      addressAGS = record.patient.address.map(_.municipalityCode.value).getOrElse(""),
      decisionToInclude = indicationCarePlan.noSequencingPerformedReason.isEmpty,
      molecularBoardDecisionDate = indicationCarePlan.issuedOn,
      rejectionJustification = indicationCarePlan.noSequencingPerformedReason.map(_.code.enumValue.mapTo[RejectionJustification.Value]),
    )
  }


  implicit val useCaseSubmission: Submission[RecordType] => UseCaseSubmission

}
