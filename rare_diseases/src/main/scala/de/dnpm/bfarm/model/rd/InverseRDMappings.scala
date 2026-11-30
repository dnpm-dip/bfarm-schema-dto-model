package de.dnpm.bfarm.model.rd


import cats.data.NonEmptyList
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{
  History,
  Id,
  Patient,
  Reference
}
import de.dnpm.dip.rd.model._
import de.dnpm.bfarm.model.base.{
  InverseBaseMappings
}
import RDFollowUp.PhenotypeChange._


trait InverseRDMappings extends InverseBaseMappings[RDSubmission,RDPatientRecord] with RDEnumMappings
{

  override implicit val submissionMapping: RDSubmission => mvh.Submission[RDPatientRecord] = {
    case RDSubmission(metaData,RDCase(diagnosisRd,_),_,_,followUp) =>

      @annotation.unused
      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      @annotation.unused
      val patient  = metaData.mapTo[Patient]

      @annotation.unused
      val diagnoses = NonEmptyList.one(
        RDDiagnosis(
          id                 = Id[RDDiagnosis]("TODO"),   //TODO: Generate ID
          patient            = Reference.to(patient),
          recordedOn         = diagnosisRd.molecularBoardDecisionDate,  //TODO: How to infer recording date?
          onsetDate          = Some(diagnosisRd.symptomOnsetDate),
          familyControlLevel = Some(Coding(diagnosisRd.diagnosticExtent.mapTo[RDDiagnosis.FamilyControlLevel.Value])),
          verificationStatus = Coding(diagnosisRd.diagnosticAssessment.mapTo[RDDiagnosis.VerificationStatus.Value]),
          codes              = diagnosisRd.diagnoses,
          missingCodeReason  = diagnosisRd.noMatchingCodeExists collect { case true => Coding(RDDiagnosis.MissingCodeReason.NoMatchingCode) },
          notes              = None
        )
      )

    @annotation.unused
    val rawHpoTerms = diagnosisRd.phenotypes.map(
      hpoCoding => HPOTerm(
        id         = Id[HPOTerm]("TODO"),   //TODO: Generate ID
        patient    = Reference.to(patient),
        recordedOn = Some(diagnosisRd.molecularBoardDecisionDate),
        onsetDate  = Some(diagnosisRd.symptomOnsetDate),
        value      = hpoCoding,
        status     = None 
      )
    )

    @annotation.unused
    val hpoTermsWithStatus = followUp match { 

      case Some(RDFollowUps(followUpRds)) => 
        followUpRds.foldLeft(rawHpoTerms)(
          (hpoTerms,fu) => fu.phenotypes match { 
            case Some(changes) if changes.nonEmpty =>
              changes.foldLeft(hpoTerms){

                // Append "NewlyAdded" HPO-Term accordingly...
                case (acc,RDFollowUp.PhenotypeChange(coding,NewlyAdded)) =>
                  acc :+ HPOTerm(
                    id         = Id[HPOTerm]("TODO"),   //TODO: Generate ID
                    patient    = Reference.to(patient),
                    recordedOn = Some(diagnosisRd.molecularBoardDecisionDate),
                    onsetDate  = Some(diagnosisRd.symptomOnsetDate),
                    value      = coding,
                    status     = None 
                  )

                // ... else add HPOTerm.Status entry to this terms status history
                case (acc,RDFollowUp.PhenotypeChange(coding,change)) =>
                  acc.map( 
                    hpoTerm =>
                      if (hpoTerm.value.code == coding.code){
                        val newStatus = HPOTerm.Status(
                          date = fu.followUpDate,
                          status = Coding(
                            change match { 
                              case Improved         => HPOTerm.Status.Unchanged
                              case Degraded         => HPOTerm.Status.Degraded
                              case NoLongerObserved => HPOTerm.Status.Abated
                              case Unchanged        => HPOTerm.Status.Unchanged
                            }
                          )
                        )

                        hpoTerm.copy(
                          status = hpoTerm.status.map(_ :+ newStatus).orElse(Some(History(newStatus))) 
                        )

                      } else hpoTerm
                  )
                }

            case _ => hpoTerms
          }
        )

      case None => rawHpoTerms 
    }

    ???
  }

}
