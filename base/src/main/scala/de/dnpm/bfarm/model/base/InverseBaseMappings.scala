package de.dnpm.bfarm.model.base


import java.net.URI
import java.util.UUID.nameUUIDFromBytes
import scala.reflect.ClassTag
import cats.data.Ior
import cats.syntax.either._
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{
  Address,
  HealthInsurance,
  Id,
  Patient,
  PatientRecord,
  Reference,
  Site
}
import de.dnpm.dip.model.Study.Registries._
import de.dnpm.dip.service.mvh


trait InverseBaseMappings[
  UseCaseSubmission <: de.dnpm.bfarm.model.base.Submission[_,_,_,_],
  RecordType <: PatientRecord
]
{

  val config: Config


  protected implicit def toReference[T <: { def id: Id[T]}](t: T): Reference[T] =
    Reference.to(t)

  protected def newId[T](idx: Int)(implicit tag: ClassTag[T]): Id[T] =
    Id(s"${tag.runtimeClass.getSimpleName}_$idx")

  protected def newId[T](suffix: String)(implicit tag: ClassTag[T]): Id[T] =
    Id(s"${tag.runtimeClass.getSimpleName}_$suffix")


  protected implicit def idToOther[T,U](id: Id[T]): Id[U] =
    id.asInstanceOf[Id[U]]

  protected val studyRegistryURIs: String => URI =
    Map(
      "NCT"           -> Coding.System[NCT].uri,
      "DRKS"          -> Coding.System[DRKS].uri,
      "Eudra-CT/CTIS" -> Coding.System[EudraCT].uri
    )
    .orElse { 
      case _ => Coding.System[Unspecified].uri
    }


  implicit val metadataMapping: Metadata => mvh.Submission.Metadata = {
    metadata => 

      val (reasonResearchConsentMissing,researchConsents) =
        metadata.researchConsents match { 
          // Case: At least one entry
          case items @ _ :: _ => 
            val (justifications,scopes) = items.partitionMap(item =>
              Ior.fromOptions(
                item.noScopeJustification.map { 
                  case Metadata.ResearchConsent.NoScopeJustification.PatientUnable        => mvh.BroadConsent.ReasonMissing.PatientInability
                  case Metadata.ResearchConsent.NoScopeJustification.PatientRefuses       => mvh.BroadConsent.ReasonMissing.PatientRefusal
                  case Metadata.ResearchConsent.NoScopeJustification.NotReturned          => mvh.BroadConsent.ReasonMissing.NonReturnedConsent
                  case Metadata.ResearchConsent.NoScopeJustification.OtherPatientReason   => mvh.BroadConsent.ReasonMissing.OtherPatientReason
                  case Metadata.ResearchConsent.NoScopeJustification.TechnicalReason      => mvh.BroadConsent.ReasonMissing.TechnicalIssues
                  case Metadata.ResearchConsent.NoScopeJustification.OrganizationalIssues => mvh.BroadConsent.ReasonMissing.OrganizationalIssues
                },
                item.scope
              )
              .map(_.toEither)
              .getOrElse(mvh.BroadConsent.ReasonMissing.OrganizationalIssues.asLeft)
            )

            (justifications,scopes) match { 
              case (Nil,scopes @ _ :: _)     => None -> Some(scopes)
              case (justification :: _, Nil) => Some(justification) -> None

              // When both lists are empty, either "reasonResearchConsentMissing" value should be pulled out of thin air, or an exception thrown
              case _ => throw new IllegalStateException("Both researchConsents and noScopeJustification are undefined")
            }          
          
          // WARNING: In case items empty, "reasonResearchConsentMissing" value must be pulled out of thin air
          case Nil => Some(mvh.BroadConsent.ReasonMissing.OrganizationalIssues) -> None
        }
 
    mvh.Submission.Metadata(
      `type`        = metadata.submission.`type`,
      transferTAN   = metadata.tanC,
      // TODO: mvh.Submission.Metadata.episodeOfCare is not modelled in BfArM schema.
      // In principle, Metadata.localCaseId matches this better than Id[Patient]. Consider re-modelling!
      episodeOfCare = None,
      modelProjectConsent = mvh.ModelProjectConsent(
        metadata.mvConsent.version,
        metadata.mvConsent.presentationDate,
        metadata.mvConsent.scope.map { 
          case Metadata.MVConsent.Scope(date,domain,typ) => mvh.Consent.Provision(
            date,
            domain match { 
              case Metadata.MVConsent.Scope.Domain.MvSequencing       => mvh.ModelProjectConsent.Purpose.Sequencing
              case Metadata.MVConsent.Scope.Domain.ReIdentification   => mvh.ModelProjectConsent.Purpose.Reidentification
              case Metadata.MVConsent.Scope.Domain.CaseIdentification => mvh.ModelProjectConsent.Purpose.CaseIdentification
            },
            typ match { 
              case Metadata.MVConsent.Scope.Type.Permit => mvh.Consent.Provision.Type.Permit
              case Metadata.MVConsent.Scope.Type.Deny   => mvh.Consent.Provision.Type.Deny
            }
          )
        }       
      ),
      researchConsents = researchConsents,
      reasonResearchConsentMissing = reasonResearchConsentMissing
    )

  }


  implicit val patientMapping: Metadata => Patient =
    metadata => Patient(
      // The Patient-ID is not represented in the BfArM-Schema, so attempt to get it from the Patient reference on Consent resources,
      // else fall back to generate one from attributes (submitterId,gender,birthdate,addressAGS) 
      id              = metadata.researchConsents.flatMap(_.scope.flatMap(_.patient).map(_.id)).headOption.getOrElse(
        Id[Patient](
          nameUUIDFromBytes(s"${metadata.submission.submitterId}${metadata.gender}${metadata.birthDate}${metadata.addressAGS}".getBytes).toString
        )
      ),
      gender          = Coding(metadata.gender),
      birthDate       = metadata.birthDate,
      dateOfDeath     = None, // Check FollowUps for presence of dateOfDeath and update accordingly
      managingSite    = config.site(metadata.submission.submitterId).map(code => Coding[Site](code.value)),
      healthInsurance = Patient.Insurance(
        `type`    = Coding[HealthInsurance.Type.Value](metadata.coverageType.value),
        reference = None
      ),
      address         = Some(Address(Address.MunicipalityCode(metadata.addressAGS)))
    )



  implicit val submissionMapping: UseCaseSubmission => mvh.Submission[RecordType]

}
