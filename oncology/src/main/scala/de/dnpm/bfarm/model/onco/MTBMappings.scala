package de.dnpm.bfarm.model.onco


import java.net.URI
import java.util.UUID.randomUUID
import scala.util.chaining._
import cats.data.NonEmptyList
import de.dnpm.bfarm.model.base.{
  Chromosome,
  Config,
  DiagnosticType,
  Mappings,
  Metadata,
  VitalStatus
}
import de.dnpm.dip.coding.{
  Code,
  Coding
}
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.model.{
  BaseVariant,
  CarePlan,
  ExternalId,
  Id,
  Medications
}
import de.dnpm.dip.coding.atc.ATC
import de.dnpm.dip.model.FollowUp.PatientStatus
import PatientStatus.LostToFU
import de.dnpm.dip.mtb.model._


trait MTBMappings extends Mappings[MTBPatientRecord,OncologySubmission] with MTBEnumMappings
{

  override val useCase: mvh.UseCase.Value = mvh.UseCase.MTB


  protected implicit def extIdToCoding[T,S](extId: ExternalId[T,S]): Coding[S] =
    Coding(
      code = Code[S](extId.value),
      system = extId.system,
      display = None,
      version = None
    )


  protected implicit val medicationCodingToSubstance: Coding[Medications] => Substance =
    coding =>
      coding.system match { 
        case sys if sys == Coding.System[ATC].uri => CodedSubstance(coding)
        case _                                    => NamedSubstance(coding.display.getOrElse(coding.code.value))
      }


  protected implicit def oncoDiagnosis: MTBPatientRecord => OncologyCase.Diagnosis = {

    val tnmVersions = 
      Map(
        Coding.System[TumorStaging.TNM.UICC].uri -> "8th ed.",
        Coding.System[TumorStaging.TNM.AJCC].uri -> "8th ed."
      )


    record =>

      val diagnoses = record.diagnoses.toList

      val (mainDiagnosis,otherDiagnoses) = 
        diagnoses.partition(_.`type`.latestBy(_.date).value.code.enumValue == MTBDiagnosis.Type.Main)
          .pipe { case (mains,others) => (mains.head,others) }

      val germlineDiagnosisCodes =
        Option(
          diagnoses
            .flatMap(_.germlineCodes.getOrElse(Set.empty))
            .toSet
        )
        .filter(_.nonEmpty)

      val tumorStaging = mainDiagnosis.staging.map(_.latestBy(_.date))

      OncologyCase.Diagnosis(
        mainDiagnosis = CodingWithDate(mainDiagnosis.code,mainDiagnosis.recordedOn),
        additionalDiagnoses = Option.when(otherDiagnoses.nonEmpty)(
          otherDiagnoses.map(d => CodingWithDate(d.code,d.recordedOn)).toSet
        ),
        ecogPerformanceStatusScore = record.getPerformanceStatus.minByOption(_.effectiveDate)
          .map(_.value.code)
          .getOrElse(Code[ECOG.Value]("unknown")),
        germlineDiagnosisConfirmed = germlineDiagnosisCodes.isDefined,
        germlineDiagnoses = germlineDiagnosisCodes,
        histology = mainDiagnosis.histology
          .get.head  // Safe here because presence and integrity of Reference[HistologyReport] is enforced by validation
          .resolveOn(record.getHistologyReports)
          .get // Safe: see above
          .results.tumorMorphology.value,
        topography = mainDiagnosis.topography,
        grading = mainDiagnosis.grading.map(_.latestBy(_.date)).flatMap(
          _.codes.collectFirst {
            case c if c.system == Coding.System[OBDSGrading.Value].uri =>
              c.code.asInstanceOf[Code[OBDSGrading.Value]]
          }
        ),
        tnmClassifications = tumorStaging.flatMap(_.tnmClassification)
          .collect { 
            case TumorStaging.TNM(t,n,m) =>
              Set(t,n,m).map(
                coding => coding.copy(
                  display = coding.display.orElse(Some(coding.code.value)),
                  // Version default value added as a (temporary) hack, because it is required even though
                  // no unified value set of versions has been defined
                  version = coding.version.orElse(tnmVersions.get(coding.system)),
                  // Override 'system' as requested in BfArM message from 2026-08-24
                  system = URI.create("https://www.uicc.org/resources/tnm")
                )
              )
          },
        additionalClassification = tumorStaging.flatMap(
            _.otherClassifications
             .map(_.map(c => KeyCoding(c.code,c.system)))
          ),
        libraryType = performedSequencingType(record)
      )
  }


  protected implicit val priorDiagnostics: MolecularDiagnosticReport => OncologyCase.PriorDiagnostics =
    report => OncologyCase.PriorDiagnostics(
      `type`          = report.`type`.code.enumValue.mapTo[DiagnosticType.Value],
      date            = Some(report.issuedOn),
      // Simple Variants and Copy Number Variants not represented in MTB-KDS PRIOR molecular diagnostics
      simpleVariants  = None,
      complexVariants = None
    ) 


  protected implicit def priorTherapy(
    implicit responses: List[Response]
  ): MTBSystemicTherapy => Option[OncologyCase.PriorTherapy] = 
    therapy =>Option.when(therapy.period.isDefined)(
      OncologyCase.PriorTherapy(
        treatmentType         = therapy.category.getOrElse(Coding(MTBSystemicTherapy.Category.S)).code,
        intention             = therapy.intent.map(_.code),
        therapyStartDate      = therapy.period.get.start,
        therapyEndDate        = therapy.period.flatMap(_.endOption),
        substances            = therapy.medication.map(_.mapAllTo[Substance]),
        terminationReasonOBDS = therapy.statusReason.map(_.code.enumValue.mapTo[TerminationReason.Value]),
        therapyResponse       = responses.collectFirst { case r if r.therapy.id == therapy.id => r.value }.map(_.code.enumValue).collect(targetRecist)
      )
    )


  protected implicit val oncologyCase: mvh.Submission[MTBPatientRecord] => OncologyCase = {

    case mvh.Submission(record,metadata,_) =>

      implicit val responses = record.getResponses

      OncologyCase(
        record.mapTo[OncologyCase.Diagnosis],
        record.priorDiagnosticReports.map(_.mapAllTo[OncologyCase.PriorDiagnostics]),
        record.guidelineTherapies.map(_.mapAllTo[Option[OncologyCase.PriorTherapy]].flatten)
      )

  }


  import OncologyMolecular._

  protected implicit val oncologyMolecular: List[SomaticNGSReport] => OncologyMolecular = {

    implicit val localizationMapping: Set[Coding[BaseVariant.Localization.Value]] => Localization.Value =
      _.collect { case BaseVariant.Localization(l) => l} match {
        case locs if locs contains BaseVariant.Localization.CodingRegion     => Localization.Coding
        case locs if locs contains BaseVariant.Localization.RegulatoryRegion => Localization.Regulatory
        case _                                                               => Localization.Neither
      }
  
    implicit val snvMapping: SNV => SmallVariant = 
      snv => SmallVariant(
        identifier    = snv.id,
        genomicSource = GenomicSource.Somatic,
        chromosome    = snv.chromosome.mapTo[Chromosome.Value],
        gene          = snv.gene,
        localization  = snv.localization.getOrElse(Set.empty).mapTo[Localization.Value],
        startPosition = snv.position.start,
        endPosition   = snv.position.end.getOrElse(snv.position.start),
        ref           = snv.refAllele.value,
        alt           = snv.altAllele.value,
        dnaChange     = snv.dnaChange,
        proteinChange = snv.proteinChange,
        transcriptId  = Some(snv.transcriptId),
        variantTypes  = None,  // Not defind in MTB-KDS
        loh           = None   // Not defind in MTB-KDS
      )

    implicit val cnvMapping: CNV => Set[CopyNumberVariant] =
      cnv => cnv.reportedAffectedGenes.getOrElse(Set.empty).map(
        gene => CopyNumberVariant(
          identifier    = Id(s"${cnv.id.value}_${gene.display.getOrElse("")}"),
          genomicSource = GenomicSource.Somatic,
          gene          = Some(gene),
          localization  = cnv.localization.getOrElse(Set.empty).mapTo[Localization.Value],
          cnvType       = cnv.`type`.mapTo[CopyNumberVariant.Type.Value],
          chromosome    = Some(cnv.chromosome.mapTo[Chromosome.Value]),
          startPosition = cnv.startRange.map(_.start),
          endPosition   = cnv.endRange.map(_.start)
        )
      )
    

    implicit val complexBiomarkerMapping: SomaticNGSReport => ComplexBiomarker = {
      report =>
    
        import HRDScore.Interpretation._
    
        // No differentiated interpretation for HRDSCore components LOH, LST, TAI,
        // so use the overall interpetation on HRDSCore object itself
        val hrdHigh =
          report.results
            .hrdScore
            .flatMap(_.interpretation)
            .collect { case HRDScore.Interpretation(High) => true }
   
        ComplexBiomarker(
          identifier = report.id,
          ploidy     = None,
          tmb        = report.results.tmb.map(_.value.value),
          hrdHigh    = hrdHigh,
          lstHigh    = hrdHigh,
          taiHigh    = hrdHigh
        )
    
    }


    reports => OncologyMolecular(
      smallVariants      = Option(reports.flatMap(_.results.simpleVariants.getOrElse(List.empty)).mapAllTo[SmallVariant]).filter(_.nonEmpty),
      copyNumberVariants = Option(reports.flatMap(_.results.copyNumberVariants.getOrElse(List.empty).flatMap(_.mapTo[Set[CopyNumberVariant]]))).filter(_.nonEmpty),
      complexBiomarkers  = Option(reports.mapAllTo[ComplexBiomarker]).filter(_.nonEmpty)
    )

  }

  protected implicit val oncoCarePlan: List[MTBCarePlan] => Option[OncologyPlan] = {

    import OncologyPlan.{
      StudyRecommendation,
      SystemicTherapyRecommendation
    }

    implicit val therayRecommendation: MTBMedicationRecommendation => SystemicTherapyRecommendation = 
      recommendation => OncologyPlan.SystemicTherapyRecommendation(
        identifier = recommendation.id,
        `type` = recommendation
          .useType
          .getOrElse(Coding(MTBMedicationRecommendation.UseType.Unknown))
          .code.enumValue
          .mapTo[SystemicTherapyRecommendation.Type.Value],
        substances = recommendation.medication.mapAllTo[Substance],
        evidenceLevel = recommendation.levelOfEvidence
          .map(_.grading)
          .getOrElse(Coding(LevelOfEvidence.Grading.Undefined))
          .code,
        evidenceLevelDetails = recommendation
          .levelOfEvidence
          .flatMap(_.addendums.map(_.map(_.code)))
          .getOrElse(Set.empty),
        priority = recommendation.priority.code.enumValue.mapTo[Int],
        variants = recommendation.supportingVariants.map(_.map(_.variant.id)),
        therapeuticStrategy = recommendation
          .category
          .getOrElse(Set.empty)
          .collect { case MTBMedicationRecommendation.Category(value) => value }
          .mapTo[SystemicTherapyRecommendation.Strategy.Value]
      )
  
 
    implicit val studyRecommendation: MTBStudyEnrollmentRecommendation => StudyRecommendation = {
 
      import de.dnpm.dip.model.Study.Registries.NCT

      recommendation =>
 
        val studyRef = 
          recommendation.study.find(_.system == Coding.System[NCT].uri)
            .getOrElse(recommendation.study.head)
 
        StudyRecommendation(
          identifier = recommendation.id,
          register = studyRegisters(studyRef.system),
          name = studyRef.display.getOrElse("N/A") ,
          id = studyRef.id,
          substances = recommendation.medication.map(_.mapAllTo[Substance]),
          evidenceLevel = recommendation.levelOfEvidence
            .map(_.grading)
            .getOrElse(Coding(LevelOfEvidence.Grading.Undefined))
            .code,
          evidenceLevelDetails = recommendation
            .levelOfEvidence
            .flatMap(_.addendums.map(_.map(_.code)))
            .getOrElse(Set.empty),
          priority = recommendation.priority.code.enumValue.mapTo[Int],
          variants = recommendation.supportingVariants.map(_.map(_.variant.id))
        )
    }
 
 
    implicit val oncoCarePlan: List[MTBCarePlan] => Option[OncologyPlan.CarePlan] = {

      import CarePlan.BoardType.TherapyBoard

      carePlans =>

        val therapyBoardPlans = carePlans match {

          // If the new attribute "CarePlan.BoardType" is used to identify CarePlans, base the filtering on this
          case cps if cps.exists(_.boardType.isDefined) =>
            cps.filter(_.boardType.exists(_.code.enumValue == TherapyBoard))

          // Else fall back to pick all CarePlans with any kind of recommendation as "therapy board plans"  
          case cps =>
            cps.filter(cp => 
              cp.geneticCounselingRecommendation.isDefined ||
              cp.medicationRecommendations.exists(_.nonEmpty) ||
              cp.procedureRecommendations.exists(_.nonEmpty) ||
              cp.studyEnrollmentRecommendations.exists(_.nonEmpty) ||
              cp.histologyReevaluationRequests.exists(_.nonEmpty) ||
              cp.rebiopsyRequests.exists(_.nonEmpty)
            )
        }

      // Pick the last CarePlan by date for molecularBoardDecisionDate
      therapyBoardPlans.maxByOption(_.issuedOn).map(_.issuedOn).map(
        boardDate => OncologyPlan.CarePlan(
          molecularBoardDecisionDate = boardDate,
          studyRecommended           = therapyBoardPlans.exists(_.studyEnrollmentRecommendations.exists(_.nonEmpty)),
          counsellingRecommended     = therapyBoardPlans.exists(_.geneticCounselingRecommendation.isDefined),
          reEvaluationRecommended    = therapyBoardPlans.exists(_.histologyReevaluationRequests.exists(_.nonEmpty)),
          interventionRecommended    = false,  // Not in MTB-KDS
          suitableInterventions      = None,    // Not in MTB-KDS
          otherRecommendations       = therapyBoardPlans.flatMap(_.procedureRecommendations.getOrElse(List.empty))
            .map(_.code)
            .pipe { 
              case codings if codings.nonEmpty => Some(codings.map(_.code))
              case _                           => None
            }
        )
      )
    }

    carePlans => carePlans.mapTo[Option[OncologyPlan.CarePlan]].map(
      plan => OncologyPlan(
        carePlanOd = plan,
        recommendedSystemicTherapies = Option(carePlans.flatMap(_.medicationRecommendations.getOrElse(List.empty)))
          .collect {
            case recs if recs.nonEmpty => recs.mapAllTo[SystemicTherapyRecommendation]
          },
        recommendedStudies = Option(carePlans.flatMap(_.studyEnrollmentRecommendations.getOrElse(List.empty)))
          .collect {
            case recs if recs.nonEmpty => recs.mapAllTo[StudyRecommendation]
          }
      )
    )

  }


  protected implicit val followUpMapping: MTBPatientRecord => Option[OncologyFollowUps] = {

    implicit def therapiesMapping(
      implicit responses: List[Response]
    ): List[MTBSystemicTherapy] => List[FollowUp.Therapy] = 
      _.collect {
    
        case therapy if therapy.period.isDefined =>

          val response = responses.filter(_.therapy.id == therapy.id).maxByOption(_.effectiveDate)
        
          FollowUp.Therapy(
            // See https://github.com/BfArM-MVH/MVGenomseq_KDK/blob/0bcf96267d938272ba625ba6a568c213db978415/KDK/OncologyFollowUp.json#L148
            reference             = therapy.basedOn.map(_.id).getOrElse(Id(randomUUID.toString)),
            therapyStartDate      =  therapy.period.get.start,
            therapyEndDate        = therapy.period.flatMap(_.endOption),
            terminationReasonOBDS = therapy.statusReason.map(_.code.enumValue.mapTo[TerminationReason.Value]),
            substances            = therapy.medication.map(_.mapAllTo[Substance]),
            therapyResponseDate   = response.map(_.effectiveDate),
            therapyResponse       =response.map(_.value.code.enumValue).collect(targetRecist)
          )
    
      }

   record =>
     if (
       record.followUps.exists(
         fu => fu.nonEmpty && fu.maxBy(_.date).patientStatus.collect { case PatientStatus(LostToFU) => true }.isEmpty
       )
     ){
          
       implicit val responses = record.getResponses

       val metachronousTumors =
         record.diagnoses.filter(_.`type`.latestBy(_.date).value.code.enumValue == MTBDiagnosis.Type.Metachronous)

       Some(
         OncologyFollowUps(
           NonEmptyList.of(
             FollowUp(
               followUpDate        = record.followUps.get.maxBy(_.date).date,
               metachroneDiagnoses = metachronousTumors.nonEmpty,
               additionalDiagnoses = NonEmptyList.fromList(
                 metachronousTumors.map(
                   diag => CodingWithDate(
                     diag.code,
                     diag.`type`.latestBy(_.date).date
                   )
                 )
               ),
               ecogPerformanceStatusScore = record.getPerformanceStatus.maxByOption(_.effectiveDate)
                 .map(_.value.code)
                 .getOrElse(Code[ECOG.Value]("unknown")),
               vitalStatus     = record.patient.vitalStatus.code.enumValue.mapTo[VitalStatus.Value],
               lastContactDate = record.followUps
                 .getOrElse(List.empty)
                 .filter(_.patientStatus.collect { case PatientStatus(LostToFU) => true }.isDefined)
                 .maxByOption(_.date)
                 .map(_.date),
               deathDate = record.patient.dateOfDeath,
               therapies = Option(record.getSystemicTherapies.map(_.latest).mapTo[List[FollowUp.Therapy]]).filter(_.nonEmpty)
             )
           )
         )
       )

     } else None
  }


  implicit val useCaseSubmission: mvh.Submission[MTBPatientRecord] => OncologySubmission =
    submission => OncologySubmission(
      metaData  = submission.mapTo[Metadata],
      `case`    = submission.mapTo[OncologyCase],
      molecular = submission.record.ngsReports.flatMap(
        reports => Option.when(reports.nonEmpty)(reports.mapTo[OncologyMolecular])
      ),
      plan     = submission.record.getCarePlans.mapTo[Option[OncologyPlan]],
      followUp = submission.record.mapTo[Option[OncologyFollowUps]]
    )

}

object MTBMappings extends MTBMappings
{
   override lazy val config = Config.instance
}
