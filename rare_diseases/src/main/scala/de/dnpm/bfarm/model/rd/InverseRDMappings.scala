package de.dnpm.bfarm.model.rd


import scala.reflect.ClassTag 
import scala.util.chaining._
import cats.data.NonEmptyList
import cats.Semigroup
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model
import de.dnpm.dip.model.{
  History,
  Id,
  Patient,
  Period,
  Reference
}
import de.dnpm.dip.rd.model._
import de.dnpm.bfarm.model.base.{
  InverseBaseMappings
}
import RDFollowUp.PhenotypeChange._


trait InverseRDMappings extends InverseBaseMappings[RDSubmission,RDPatientRecord] with RDEnumMappings
{

  protected def newId[T](idx: Int)(implicit tag: ClassTag[T]): Id[T] =
    Id(s"${tag.runtimeClass.getSimpleName}_$idx")


  implicit val hospitalizationsMapping: NonEmptyList[RDCase.PriorRD] => Hospitalization = {

    import Hospitalization.{NumberOfStays,NumberOfDays}

    implicit val numStays: Semigroup[NumberOfStays.Value] = {
      import NumberOfStays._
      Semigroup.instance { 
        case (Zero | Unknown,any)   => any
        case (any,Zero | Unknown)   => any
        case (UpToFive,UpToFive)    => UpToTen
        case (UpToFive,UpToTen)     => UpToFifteen
        case (UpToFive,UpToFifteen) => OverFifteen 
        case (UpToFive,OverFifteen) => OverFifteen 
        case (UpToTen,UpToFive)     => UpToFifteen 
        case (UpToTen,UpToTen)      => OverFifteen 
        case (UpToTen,_)            => OverFifteen 
        case (UpToFifteen,_)        => OverFifteen 
        case (_,OverFifteen)        => OverFifteen
        case (OverFifteen,_)        => OverFifteen
      }
    }

    implicit val numDays: Semigroup[NumberOfDays.Value] = {
      import NumberOfDays._
      Semigroup.instance { 
        case (Zero | Unknown,any)      => any
        case (any,Zero | Unknown)      => any
        case (UpToFive,UpToFive)       => UpToFifteen
        case (UpToFive,UpToFifteen)    => UpToFifty
        case (UpToFive,UpToFifty)      => OverFifty
        case (UpToFive,OverFifty)      => OverFifty
        case (UpToFifteen,UpToFive)    => UpToFifty
        case (UpToFifteen,UpToFifteen) => UpToFifty
        case (UpToFifteen,UpToFifty)   => OverFifty
        case (_,OverFifty)             => OverFifty
        case (OverFifty,_)             => OverFifty
      }
    }

 
    priorRds => Hospitalization(
      numberOfStays = Coding(priorRds.map(_.hospitalizationPeriods.mapTo[NumberOfStays.Value]).reduce),
      numberOfDays  = Coding(priorRds.map(_.hospitalizationDuration.mapTo[NumberOfDays.Value]).reduce)
    )

  }

  override implicit val submissionMapping: RDSubmission => mvh.Submission[RDPatientRecord] = {
    case RDSubmission(metaData,RDCase(diagnosisRd,priorRds),_,_,followUp) =>

      @annotation.unused
      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      val dateOfDeath =
        followUp.flatMap(
          _.followUpRds.collectFirst { case fu if fu.deathDate.isDefined => fu.deathDate.map(_.atEndOfMonth) }.flatten
        )

      @annotation.unused
      val patient = metaData.mapTo[Patient].pipe(_.copy(dateOfDeath = dateOfDeath))

      @annotation.unused
      val episodeOfCare = RDEpisodeOfCare(
        id = newId[RDEpisodeOfCare](1),
        patient = Reference.to(patient),
        period = Period(
          start = diagnosisRd.molecularBoardDecisionDate,
          end   = dateOfDeath
        )
      )

      @annotation.unused
      val diagnoses = NonEmptyList.one(
        RDDiagnosis(
          id                 = newId[RDDiagnosis](1),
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
      val hpoTermsWithStatus = diagnosisRd.phenotypes.zipWithIndex.map {
        case (hpoCoding,idx) => HPOTerm(
          id         = newId[HPOTerm](idx+1),
          patient    = Reference.to(patient),
          recordedOn = Some(diagnosisRd.molecularBoardDecisionDate), //TODO: How to infer recording date?
          onsetDate  = Some(diagnosisRd.symptomOnsetDate),
          value      = hpoCoding,
          status     = None 
        )
      }
      .pipe(
        rawHpoTerms => followUp match { 
          case Some(RDFollowUps(followUpRds)) => 
            followUpRds.foldLeft(rawHpoTerms)(
              (hpoTerms,fu) => fu.phenotypes match { 
                case Some(changes) if changes.nonEmpty =>
                  changes.foldLeft(hpoTerms){
        
                    // Append a "NewlyAdded" HPO-Term accordingly...
                    case (acc,RDFollowUp.PhenotypeChange(coding,NewlyAdded)) =>
                      acc :+ HPOTerm(
                        id         = newId[HPOTerm](acc.size+1),
                        patient    = Reference.to(patient),
                        recordedOn = Some(fu.followUpDate),
                        onsetDate  = Some(diagnosisRd.symptomOnsetDate),
                        value      = coding,
                        status     = None 
                      )
        
                    // ... else add HPOTerm.Status entry to the HPOTerm's status history
                    case (acc,RDFollowUp.PhenotypeChange(coding,change)) =>
                      acc.map( 
                        hpoTerm => if (hpoTerm.value.code == coding.code){
                          val newStatus = HPOTerm.Status(
                            date = fu.followUpDate,
                            status = Coding(change.mapTo[HPOTerm.Status.Value])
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
      )


      @annotation.unused
      val gmfcsStatus =
        diagnosisRd.diagnosisGmfcs.zip(Some(diagnosisRd.molecularBoardDecisionDate))
          .map(_ :: followUp.map(_.followUpRds.toList.flatMap(fu => fu.gmfcs.map(_ -> fu.followUpDate))).getOrElse(Nil))
          .map(
            _.zipWithIndex.map { 
              case ((code,date),idx) => GMFCSStatus(
                id            = newId[GMFCSStatus](idx),
                patient       = Reference.to(patient),
                effectiveDate = date,
                value         = Coding[GMFCS.Value](code.value)
              )
            }
          )


      @annotation.unused
      val followUps = followUp.map(
        _.followUpRds.toList.map(
          fu => model.FollowUp(
            date            = fu.followUpDate,
            patient         = Reference.to(patient),
            lastContactDate = None, // WARNING: not inferable
            patientStatus   = None  // WARNING: not inferable
          )
        )
      )

      @annotation.unused
      val hospitalization = priorRds.flatMap(NonEmptyList.fromList).map(_.mapTo[Hospitalization])

    ???
  }

}
