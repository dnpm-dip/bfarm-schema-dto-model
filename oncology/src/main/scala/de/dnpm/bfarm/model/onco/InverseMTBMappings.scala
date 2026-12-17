package de.dnpm.bfarm.model.onco


import java.net.URI
import cats.data.NonEmptyList
import de.dnpm.dip.coding.{
  Coding,
  UnregisteredMedication
}
import de.dnpm.dip.model.{
  CarePlan,
  Chromosome,
  ExternalId,
  FollowUp,
  History,
  Medications,
  Patient,
  Period,
  Reference,
  Therapy
}
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.mtb.model._
import de.dnpm.bfarm.model.base.InverseBaseMappings


trait InverseMTBMappings extends InverseBaseMappings[OncologySubmission,MTBPatientRecord] with MTBEnumMappings
{

  implicit val substanceMapping: Substance => Coding[Medications] = { 
    case CodedSubstance(code) => code
    case NamedSubstance(name) => Coding[Medications].from(Coding[UnregisteredMedication](name))
  }

  implicit def simpleVariantMapping(
    implicit patient: Patient
  ): OncologyMolecular.SmallVariant => SNV = 
    variant => SNV(
      id               = variant.identifier,
      patient          = patient,
      externalIds      = None, // WARNING: COSMIC or dbDNP Id not in source model
      chromosome       = variant.chromosome.mapTo[Chromosome.Value],
      gene             = variant.gene,
      localization     = variantLocalization.get(variant.localization).map(value => Set(Coding(value))),
      transcriptId     = variant.transcriptId.map(id => ExternalId[Transcript,Transcript.Systems](id.code.value,id.system))
        .getOrElse(???),  //TODO: How to handle optionality in source model but required in target?
      exonId           = None,
      position         = Variant.PositionRange(variant.startPosition,Some(variant.endPosition)),
      altAllele        = SNV.Allele(variant.alt),
      refAllele        = SNV.Allele(variant.ref),
      dnaChange        = variant.dnaChange,
      proteinChange    = variant.proteinChange,
      readDepth        = SNV.ReadDepth(0),        // WARNING: Not in source model
      allelicFrequency = SNV.AllelicFrequency(0), // WARNING: Not in source model
      interpretation   = None                     // WARNING: Not in source model
    )


  implicit def cnvMapping(
    implicit patient: Patient
  ): OncologyMolecular.CopyNumberVariant => CNV = 
    variant => CNV(
      id                    = variant.identifier,
      patient               = patient,
      externalIds           = None, // WARNING: COSMIC or dbDNP Id not in source model
      chromosome            = variant.chromosome.map(_.mapTo[Chromosome.Value])
        .getOrElse(???),  //TODO: How to handle optionality in source model but required in target?
      localization          = variantLocalization.get(variant.localization).map(value => Set(Coding(value))),
      startRange            = variant.startPosition.map(Variant.PositionRange(_,None)),
      endRange              = variant.endPosition.map(Variant.PositionRange(_,None)),
      totalCopyNumber       = None, //WARNING: Not in source model
      relativeCopyNumber    = None, //WARNING: Not in source model
      cnA                   = None, //WARNING: Not in source model
      cnB                   = None, //WARNING: Not in source model
      reportedAffectedGenes = variant.gene.map(Set(_)),
      reportedFocality      = None, //WARNING: Not in source model
      `type`                = variant.cnvType.mapTo[Coding[CNV.Type.Value]],
      copyNumberNeutralLoH = None //WARNING: Not in source model
    )

/*
  // TODO
  implicit def tmbMapping(
    implicit 
    patient: Patient,
    tumorSpecimen: TumorSpecimen
  ): OncologyMolecular.ComplexBiomarker => Option[TMB] =
    marker => marker.tmb.map(
      tmb => TMB(
        id = marker.identifier, // TODO: ID handling
        patient = patient,
        specimen = tumorSpecimen,
        value = TMB.Result(tmb),
        interpretation = None // Not in source model
      )
    )
*/


  override implicit val submissionMapping: OncologySubmission => mvh.Submission[MTBPatientRecord] = {
    case OncologySubmission(metaData,OncologyCase(diagnosisOd,priorDiagnostics,priorTherapies),molecularData,_,followUp) =>

      @annotation.unused
      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      val dateOfDeath = followUp.flatMap(_.followUpOds.toList.flatMap(_.deathDate).maxOption)

      implicit val patient = metaData.mapTo[Patient].copy(dateOfDeath = dateOfDeath)


      @annotation.unused
      val episodeOfCare = MTBEpisodeOfCare(
        id = newId[MTBEpisodeOfCare](1),
        patient = Reference.to(patient),
        period = Period(
          start = metaData.molecularBoardDecisionDate,
          end   = dateOfDeath
        ),
        diagnoses = None 
      )


      val mainDiagnosisId = newId[MTBDiagnosis](1)

      // WARNING: The source model doesn't contain TumorSpecimen.
      // This is just a dummy TumorSpecimen pulled out of thin air, given that
      // DiagnosticReports have a required reference to a TumorSpecimen
      val tumorSpecimen = TumorSpecimen(
        id         = newId[TumorSpecimen](1),
        patient    = patient,
        diagnosis  = Reference[MTBDiagnosis](mainDiagnosisId),
        `type`     = Coding(TumorSpecimen.Type.Unknown),
        collection = None
      )

      // WARNING: The source model doesn't contain HistologyReports per se.
      // This is a dummy HistologyReport inferred solely from the tumor morphology code given on OncologyCase.Diagnosis
      val histologyReport = HistologyReport(
        id = newId[HistologyReport](1),
        patient = patient,
        specimen = tumorSpecimen,
        issuedOn = diagnosisOd.mainDiagnosis.date,  // WARNING: Questionable date inference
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
              method = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in source model but required, so default value used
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
        histology                = Some(List(Reference.to(histologyReport))),
        notes                    = None
      )

      @annotation.unused
      val diagnoses = NonEmptyList.one(mainDiagnosis) ++
        diagnosisOd.additionalDiagnoses.map(_.toList.map(coding =>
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
            guidelineTreatmentStatus = None, // WARNING: Not represented in source model
            histology = Some(List(Reference.to(histologyReport))),
            notes = None
          )
        ))
        .getOrElse(List.empty)


      @annotation.unused
      val ecogStatus = (
        (diagnosisOd.mainDiagnosis.date -> diagnosisOd.ecogPerformanceStatusScore) :: followUp.map(_.followUpOds.toList).getOrElse(List.empty).map(
          fu => fu.followUpDate -> fu.ecogPerformanceStatusScore
        )
      )
      .zipWithIndex
      .map { 
        case ((date,ecog),idx) => PerformanceStatus(
          id            = newId[PerformanceStatus](idx+2), 
          patient       = patient,
          effectiveDate = date,
          value         = Coding[ECOG.Value](ecog.value)
        ) 
      } 
      

      @annotation.unused
      val guidelineTherapies = priorTherapies.map(
        _.zipWithIndex.map {
          case (therapy,idx) => MTBSystemicTherapy(
            id           = newId[MTBSystemicTherapy](idx+1),
            patient      = patient,
            reason       = None, // WARNING: Not represented in source model
            therapyLine  = None, // WARNING: Not represented in source model
            intent       = therapy.intention.map(code => Coding(code.enumValue)),
            category     = Some(Coding(therapy.treatmentType.enumValue)),
            basedOn      = None, // WARNING: Not represented in source model
            recordedOn   = therapy.therapyStartDate,  // WARNING: Actual recording date not represented in source model
            status       = Coding(Therapy.Status.Stopped),
            statusReason = therapy.terminationReasonOBDS.map(_.mapTo[Coding[MTBTherapy.StatusReason.Value]]),
            recommendationFulfillmentStatus = None,
            dosage     = None, // WARNING: Not represented in source model
            period     = Some(Period(therapy.therapyStartDate,therapy.therapyEndDate)),
            medication = therapy.substances.map(_.mapAllTo[Coding[Medications]]),
            notes      = None // WARNING: Not represented in source model
          )
        }
      )


      @annotation.unused
      val priorDiagnosticReports = priorDiagnostics.map(
        _.zipWithIndex.map {
          case (diagnostics,idx) => MolecularDiagnosticReport(
            id        = newId[MolecularDiagnosticReport](idx+1),
            patient   = patient,
            performer = None, // WARNING: Not represented in source model
            issuedOn  = diagnostics.date.getOrElse(diagnosisOd.mainDiagnosis.date),  // WARNING: Fallback logic required for date
            specimen  = tumorSpecimen, // WARNING: Specimen not modelled in source model, but required here
            `type`    = diagnostics.`type`.mapTo[Coding[MolecularDiagnosticReport.Type.Value]],
            results   = None
          )
        }
      )


      @annotation.unused
      val ngsReport = for {
        ngs     <- molecularData
        seqType <- sequencingType.get(diagnosisOd.libraryType)
      } yield SomaticNGSReport(
        id       = newId[SomaticNGSReport](1),
        patient  = patient ,
        specimen = tumorSpecimen,
        issuedOn = metaData.molecularBoardDecisionDate, // WARNING: DiagnosticReport issue date not in source model
        `type`   = Coding(seqType),
        // WARNING: Not in source model but required, so dummy data must be pulled out of thin air
        metadata = NonEmptyList.one(
          SomaticNGSReport.Metadata(
            kitType         = "N/A",
            kitManufacturer = "N/A",
            sequencer       = "N/A",
            referenceGenome = "N/A",
            pipeline        = URI.create("N/A")
          )
        ),
        results = SomaticNGSReport.Results(
          tumorCellContent   = None, // WARNING: Not in source model
          tmb                = None, // TODO
          brcaness           = None, // WARNING: Not in source model
          hrdScore           = None, // WARNING: Not in source model
          simpleVariants     = ngs.smallVariants.map(_.mapAllTo[SNV]),
          copyNumberVariants = ngs.copyNumberVariants.map(_.mapAllTo[CNV]),
          dnaFusions         = None, // WARNING: Not in source model
          rnaFusions         = None, // WARNING: Not in source model
          rnaSeqs            = None  // WARNING: Not in source model
        )
      )


      @annotation.unused
      val followUps = followUp.map(
        _.followUpOds.toList.map(
          fu => FollowUp(
            date            = fu.followUpDate,
            patient         = patient,
            lastContactDate = None, // WARNING: not inferable
            patientStatus   = None  // WARNING: not inferable
          )
        )
      )


      @annotation.unused
      val indicationBoardPlan = MTBCarePlan(
        id                               = newId[MTBCarePlan](1),
        patient                          = patient,
        issuedOn                         = metaData.molecularBoardDecisionDate,
        boardType                        = Some(Coding(CarePlan.BoardType.IndicationBoard)),
        reason                           = Some(Reference.to(mainDiagnosis)), //TODO: 
        noSequencingPerformedReason      = metaData.rejectionJustification.map(_.mapTo[Coding[CarePlan.NoSequencingPerformedReason.Value]]),
        recommendationsMissingReason     = None,
        geneticCounselingRecommendation  = None,
        medicationRecommendations        = None,
        procedureRecommendations         = None,
        studyEnrollmentRecommendations   = None,
        histologyReevaluationRequests    = None,
        rebiopsyRequests                 = None,
        notes                            = None 
      )



/*
final case class MTBCarePlan
(
  id: Id[MTBCarePlan],
  patient: Reference[Patient],
  reason: Option[Reference[MTBDiagnosis]],
  issuedOn: LocalDate,
  boardType: Option[Coding[CarePlan.BoardType.Value]],
  noSequencingPerformedReason: Option[Coding[CarePlan.NoSequencingPerformedReason.Value]],
  recommendationsMissingReason: Option[Coding[MTBCarePlan.RecommendationsMissingReason.Value]],
  geneticCounselingRecommendation: Option[GeneticCounselingRecommendation],
  medicationRecommendations: Option[List[MTBMedicationRecommendation]],
  procedureRecommendations: Option[List[MTBProcedureRecommendation]],
  studyEnrollmentRecommendations: Option[List[MTBStudyEnrollmentRecommendation]],
  histologyReevaluationRequests: Option[List[HistologyReevaluationRequest]],
  rebiopsyRequests: Option[List[RebiopsyRequest]],
  notes: Option[List[String]]
)
*/

/*
final case class MTBPatientRecord
(
  patient: Patient,
  episodesOfCare: NonEmptyList[MTBEpisodeOfCare],
  diagnoses: NonEmptyList[MTBDiagnosis],
  familyMemberHistories: Option[List[FamilyMemberHistory]],
  guidelineTherapies: Option[List[MTBSystemicTherapy]],
  guidelineProcedures: Option[List[OncoProcedure]],
  performanceStatus: Option[List[PerformanceStatus]],
  specimens: Option[List[TumorSpecimen]],
  priorDiagnosticReports: Option[List[MolecularDiagnosticReport]],
  histologyReports: Option[List[HistologyReport]],
  ihcReports: Option[List[IHCReport]],
  msiFindings: Option[List[MSI]],
  ngsReports: Option[List[SomaticNGSReport]],
  carePlans: Option[List[MTBCarePlan]],
  followUps: Option[List[FollowUp]],
  claims: Option[List[Claim]],
  claimResponses: Option[List[ClaimResponse]],
  systemicTherapies: Option[List[History[MTBSystemicTherapy]]],
  studyInclusions: Option[List[History[StudyInclusion]]],
  responses: Option[List[Response]]
)
*/
      ???

  }
}
