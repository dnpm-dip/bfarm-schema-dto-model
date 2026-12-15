package de.dnpm.bfarm.model.onco

/*
import java.time.LocalDateTime
import scala.util.chaining._
import de.dnpm.dip.coding.hgnc.HGNC
import de.dnpm.dip.model
import de.dnpm.dip.model.{
  BaseVariant,
  CarePlan,
  ExternalId,
  ExternalReference,
  GeneAlterationReference,
  History,
  Patient,
  Study
}
*/

import cats.data.NonEmptyList
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{
  History,
  Patient,
  Period,
  Reference,
}
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.mtb.model._
import de.dnpm.bfarm.model.base.InverseBaseMappings


trait InverseMTBMappings extends InverseBaseMappings[OncologySubmission,MTBPatientRecord]
{

/*
final case class MTBDiagnosis
(
  id: Id[MTBDiagnosis],
  patient: Reference[Patient],
  recordedOn: LocalDate,
  `type`: History[MTBDiagnosis.Type],
  code: Coding[ICD10GM],
  germlineCodes: Option[Set[Coding[ICD10GM]]],
  topography: Coding[ICDO3.T],
  grading: Option[History[TumorGrading]],
  staging: Option[History[TumorStaging]],
  guidelineTreatmentStatus: Option[Coding[MTBDiagnosis.GuidelineTreatmentStatus.Value]],
  histology: Option[List[Reference[HistologyReport]]],
  notes: Option[List[String]]
)
*/
/*
  implicit def diagnosesFromCase(
    implicit patient: Patient
  ): OncologyCase.Diagnosis => NonEmptyList[MTBDiagnosis] = { 
    oncoDiagnosis =>

    val mainDiagnosis = MTBDiagnosis(
      id         = newId[MTBDiagnosis](1),
      patient    = patient,
      recordedOn = oncoDiagnosis.mainDiagnosis.date,
      `type`     = History(
        MTBDiagnosis.Type(
          value = Coding(MTBDiagnosis.Type.Main),
          date  = oncoDiagnosis.mainDiagnosis.date
        )
      ),
      code          = oncoDiagnosis.mainDiagnosis.coding,
      germlineCodes = oncoDiagnosis.germlineDiagnoses,
      topography    = oncoDiagnosis.topography,
      grading       = oncoDiagnosis.grading.map(code =>
        History(
          TumorGrading(
            date = oncoDiagnosis.mainDiagnosis.date,
            codes = NonEmptyList.one(Coding[TumorGrading.Systems].from(Coding(code.enumValue)))
          )
        )
      ), 
      staging = oncoDiagnosis.tnmClassifications.map(
        codes => History(
          TumorStaging(
            date   = oncoDiagnosis.mainDiagnosis.date,
            method = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in ource model but required, so default value used
            tnmClassification = for { 
              tnm <- oncoDiagnosis.tnmClassifications
              t   <- tnm.find(_.code.value contains "T")
              n   <- tnm.find(_.code.value contains "N")
              m   <- tnm.find(_.code.value contains "M")
            } yield TumorStaging.TNM(t,n,m),
            otherClassifications = oncoDiagnosis.additionalClassification.map(
              _.map { case KeyCoding(code,sys) => Coding(code,None,sys,None) }
            )
          )   
        )
      ),
      guidelineTreatmentStatus = None, // WARNING: Not represented in source model
      histology = None, //TODO Option[List[Reference[HistologyReport]]],
      notes = None
    )

    NonEmptyList.of(mainDiagnosis)
  }
*/
  override implicit val submissionMapping: OncologySubmission => mvh.Submission[MTBPatientRecord] = {
    case OncologySubmission(metaData,OncologyCase(diagnosisOd,_,_),_,_,followUp) =>

      @annotation.unused
      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      val dateOfDeath =
        followUp.flatMap(_.followUpOds.toList.flatMap(_.deathDate).maxOption)

      @annotation.unused
      implicit val patient = metaData.mapTo[Patient].copy(dateOfDeath = dateOfDeath)


      @annotation.unused
      val episodeOfCare = MTBEpisodeOfCare(
        id = newId[MTBEpisodeOfCare](1),
        patient = Reference.to(patient),
        period = Period(
          start = metaData.molecularBoardDecisionDate,
          end   = dateOfDeath
        ),
        diagnoses = None   //TODO?? 
      )

      val mainDiagnosisId = newId[MTBDiagnosis](1)

      val tumorSpecimen = TumorSpecimen(
        id         = newId[TumorSpecimen](1),
        patient    = patient,
        diagnosis  = Reference[MTBDiagnosis](mainDiagnosisId),
        `type`     = Coding(TumorSpecimen.Type.Unknown),
        collection = None
      )

      val histologyReport = HistologyReport(
        id = newId[HistologyReport](1),
        patient = patient,
        specimen = tumorSpecimen,
        issuedOn = diagnosisOd.mainDiagnosis.date,  // WARNING: Questionale date inference
        results = HistologyReport.Results(
          tumorMorphology = TumorMorphology(
            id       = newId[TumorMorphology](1),
            patient  = patient,
            specimen = tumorSpecimen,
            value    = diagnosisOd.histology,
            note     = None
          ),
          tumorCellContent = None
        ) 
      ) 

      @annotation.unused
      val mainDiagnosis = MTBDiagnosis(
        id         = newId[MTBDiagnosis](1),
        patient    = patient,
        recordedOn = diagnosisOd.mainDiagnosis.date,
        `type`     = History(
          MTBDiagnosis.Type(
            value = Coding(MTBDiagnosis.Type.Main),
            date  = diagnosisOd.mainDiagnosis.date
          )
        ),
        code          = diagnosisOd.mainDiagnosis.coding,
        germlineCodes = diagnosisOd.germlineDiagnoses,
        topography    = diagnosisOd.topography,
        grading       = diagnosisOd.grading.map(code =>
          History(
            TumorGrading(
              date = diagnosisOd.mainDiagnosis.date,
              codes = NonEmptyList.one(Coding[TumorGrading.Systems].from(Coding(code.enumValue)))
            )
          )
        ), 
        staging = diagnosisOd.tnmClassifications.map(
          codes => History(
            TumorStaging(
              date   = diagnosisOd.mainDiagnosis.date,
              method = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in ource model but required, so default value used
              tnmClassification = for { 
                tnm <- diagnosisOd.tnmClassifications
                t   <- tnm.find(_.code.value contains "T")
                n   <- tnm.find(_.code.value contains "N")
                m   <- tnm.find(_.code.value contains "M")
              } yield TumorStaging.TNM(t,n,m),
              otherClassifications = diagnosisOd.additionalClassification.map(
                _.map { case KeyCoding(code,sys) => Coding(code,None,sys,None) }
              )
            )   
          )
        ),
        guidelineTreatmentStatus = None, // WARNING: Not represented in source model
        histology = Some(List(Reference.to(histologyReport))),
        notes = None
      )

      @annotation.unused
      val diagnoses =
        NonEmptyList.one(mainDiagnosis) ++ diagnosisOd.additionalDiagnoses.map(_.toList.map(coding =>
          MTBDiagnosis(
            id         = newId[MTBDiagnosis](1),
            patient    = patient,
            recordedOn = coding.date,
            `type`     = History(
              MTBDiagnosis.Type(
                value = Coding(MTBDiagnosis.Type.Secondary),
                date  = coding.date
              )
            ),
            code          = coding.coding,
            germlineCodes = None,
            topography    = diagnosisOd.topography, // WARNING: Topography only present for main tumor/diagnosis in source model 
            grading       = None,
            staging       = None, 
            guidelineTreatmentStatus = None,        // WARNING: Not represented in source model
            histology = Some(List(Reference.to(histologyReport))),
            notes = None
          )
        )).getOrElse(List.empty)

      ???

  }
}
