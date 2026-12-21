package de.dnpm.bfarm.model.onco


import java.net.URI
import java.time.LocalDateTime
import cats.data.Ior
import cats.data.NonEmptyList
import de.dnpm.dip.coding.{
  Coding,
  UnregisteredMedication
}
import de.dnpm.dip.model.{
  CarePlan,
  Chromosome,
  ExternalId,
  ExternalReference,
  FollowUp,
  GeneAlterationReference,
  History,
  Medications,
  Patient,
  Period,
  Reference,
  Study,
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
        // WARNING: Due to optionality in the source model but required cardinality in the target model,
        // fall back to an undefined/meaningless transcriptId when missing.
        // But the alternative to skip variants without transcriptId would be an even greater information loss. 
        .getOrElse(ExternalId[Transcript,Transcript.Systems]("-",URI.create("N/A"))),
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


  // WARNING: Due to the optionality of CNV.chromosome in the source model, but required cardinality in the target model,
  // the mapping is only defined on input CNVs with a chromosome
  implicit def cnvMapping(
    implicit patient: Patient
  ): OncologyMolecular.CopyNumberVariant => CNV = 
    variant => CNV(
      id                    = variant.identifier,
      patient               = patient,
      externalIds           = None, // WARNING: COSMIC or dbDNP Id not in source model
      chromosome            = variant.chromosome.mapTo[Chromosome.Value],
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
  implicit def tmbMapping(
    implicit 
    patient: Patient,
    tumorSpecimen: TumorSpecimen
  ): Double => Option[TMB] =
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
    case OncologySubmission(metaData,OncologyCase(diagnosisOd,priorDiagnostics,priorTherapies),molecularData,plan,followUp) =>

      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      val dateOfDeath = followUp.flatMap(_.followUpOds.toList.flatMap(_.deathDate).maxOption)

      implicit val patient = metaData.mapTo[Patient].copy(dateOfDeath = dateOfDeath)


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
        staging = Ior.fromOptions(
          diagnosisOd.additionalClassification.collect { case codings if codings.nonEmpty => codings.map(_.toCoding) },
          for { 
            tnm <- diagnosisOd.tnmClassifications.filter(_.nonEmpty)
            t   <- tnm.find(_.code.value contains "T")
            n   <- tnm.find(_.code.value contains "N")
            m   <- tnm.find(_.code.value contains "M")
          } yield TumorStaging.TNM(t,n,m),
        )
        .map {
          case Ior.Both(other,tnm) => TumorStaging(
            date                 = diagnosisOd.mainDiagnosis.date,
            method               = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in source model but required, so default value used
            tnmClassification    = Some(tnm), 
            otherClassifications = Some(other)
          )   
          case Ior.Left(other) => TumorStaging(
            date                 = diagnosisOd.mainDiagnosis.date,
            method               = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in source model but required, so default value used
            tnmClassification    = None,
            otherClassifications = Some(other)
          )   
          case Ior.Right(tnm) => TumorStaging(
            date                 = diagnosisOd.mainDiagnosis.date,
            method               = Coding(TumorStaging.Method.Clinical), // WARNING: Not represented in source model but required, so default value used
            tnmClassification    = Some(tnm),
            otherClassifications = None
          )   
        }
        .map(History(_)),
        guidelineTreatmentStatus = None, // WARNING: Not represented in source model
        histology                = Some(List(Reference.to(histologyReport))),
        notes                    = None
      )

      val diagnoses = NonEmptyList.one(mainDiagnosis) ++
        diagnosisOd.additionalDiagnoses.map(_.toList.zipWithIndex.map {
          case (coding,idx) => MTBDiagnosis(
            id         = newId[MTBDiagnosis](idx+2), // mainDiagnosis has index 1, thus idx+2 here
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
        })
        .getOrElse(List.empty)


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
      

      val (guidelineTherapies,guidelineTherapyResponses) = priorTherapies.map(
        _.zipWithIndex.map {
          case (therapy,idx) =>
            val guidelineTherapy = MTBSystemicTherapy(
              id           = newId[MTBSystemicTherapy](idx+1),
              patient      = patient,
              reason       = None, // WARNING: Not represented in source model
              therapyLine  = None, // WARNING: Not represented in source model
              intent       = therapy.intention.map(code => Coding(code.enumValue)),
              category     = Some(Coding(therapy.treatmentType.enumValue)),
              basedOn      = None, // WARNING: Not represented in source model
              recordedOn   = therapy.therapyStartDate, // WARNING: Actual recording date not represented in source model
              status       = Coding(Therapy.Status.Stopped),
              statusReason = therapy.terminationReasonOBDS.map(_.mapTo[Coding[MTBTherapy.StatusReason.Value]]),
              recommendationFulfillmentStatus = None, // WARNING: Not represented in source model
              dosage     = None, // WARNING: Not represented in source model
              period     = Some(Period(therapy.therapyStartDate,therapy.therapyEndDate)),
              medication = therapy.substances.map(_.mapAllTo[Coding[Medications]]),
              notes      = None // WARNING: Not represented in source model
            )

            val response = for {
              value <- therapy.therapyResponse
              date  <- therapy.therapyEndDate // WARNING: The effective response date is not in the source model, so use therapy end date
            } yield Response(
              id            = newId[Response](idx+1),
              patient       = patient,
              therapy       = guidelineTherapy,
              effectiveDate = date, 
              method        = None,  // WARNING: Not in source model
              value         = Coding(value)
            )

           guidelineTherapy -> response
        }
        .unzip
      )
      .unzip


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
          tmb                = ngs.complexBiomarkers.flatMap(
            _.flatMap(marker => marker.tmb.map(value => marker.identifier -> value)) match { 
              case tmbWithId :: Nil => Some(tmbWithId)
              // In case not exactly 1 TMB value occurs, use the maximum one
              case tmbsWithId => tmbsWithId.maxByOption { case (_,value) => value }
            }
          )
          .map {
            case (id,value) => TMB(
              id = id,
              patient = patient,
              specimen = tumorSpecimen,
              value = TMB.Result(value),
              interpretation = None // Not in source model
            )
          },
          brcaness           = None, // WARNING: Not in source model
          hrdScore           = None, // WARNING: Not in source model
          simpleVariants     = ngs.smallVariants.map(_.mapAllTo[SNV]),
          copyNumberVariants = ngs.copyNumberVariants.map(_.mapAllTo[CNV]),
          dnaFusions         = None, // WARNING: Not in source model
          rnaFusions         = None, // WARNING: Not in source model
          rnaSeqs            = None  // WARNING: Not in source model
        )
      )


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

      val therapyBoardPlan = plan.map {
        case OncologyPlan(carePlan,therapyRecommendations,studyRecommendations) => MTBCarePlan(
          id = newId[MTBCarePlan](2),
          patient = patient,
          reason = Some(Reference.to(mainDiagnosis)),
          issuedOn = carePlan.molecularBoardDecisionDate,
          boardType = Some(Coding(CarePlan.BoardType.TherapyBoard)),
          noSequencingPerformedReason = None,
          recommendationsMissingReason = Option.when(!therapyRecommendations.exists(_.nonEmpty) && !studyRecommendations.exists(_.nonEmpty))(
            Coding(MTBCarePlan.RecommendationsMissingReason.NoTarget)
          ),
          geneticCounselingRecommendation = Option.when(carePlan.counsellingRecommended)(
            GeneticCounselingRecommendation(
              id = newId[GeneticCounselingRecommendation](1),
              patient = patient,
              issuedOn = carePlan.molecularBoardDecisionDate,
              reason = Coding(GeneticCounselingRecommendation.Reason.Unknown)  // WARNING: Not in source model
            )
          ),
          medicationRecommendations = therapyRecommendations.map(
            _.map(
              rec => MTBMedicationRecommendation(
                id              = rec.identifier,
                patient         = patient,
                reason          = Some(Reference.to(mainDiagnosis)),
                issuedOn        = carePlan.molecularBoardDecisionDate,
                priority        = Coding(rec.priority.mapTo[MTBRecommendation.Priority.Value]),
                levelOfEvidence = Some(
                  LevelOfEvidence(
                    grading      = Coding(rec.evidenceLevel.enumValue),
                    addendums    = Some(rec.evidenceLevelDetails.map(code => Coding(code.enumValue))).filter(_.nonEmpty),
                    publications = None
                  )
                ),
                category           = Some(rec.therapeuticStrategy.mapTo[Set[MTBMedicationRecommendation.Category.Value]].map(Coding(_))),
                medication         = rec.substances.mapAllTo[Coding[Medications]],
                useType            = Some(Coding(rec.`type`.mapTo[MTBMedicationRecommendation.UseType.Value])),
                supportingVariants = rec.variants.map(_.map(id => GeneAlterationReference(Reference(id),None))),
                supportingFindings = None // WARNING: Not in source model
              )
            )
          ),
          procedureRecommendations = carePlan.otherRecommendations.map(
            _.zipWithIndex.map {
              case (code,idx) => MTBProcedureRecommendation( 
                id                 = newId[MTBProcedureRecommendation](idx+1),
                patient            = patient,
                reason             = Some(Reference.to(mainDiagnosis)),
                issuedOn           = carePlan.molecularBoardDecisionDate,
                priority           = Coding(MTBRecommendation.Priority.Twelve), // WARNING: Not in source model but required: default to lowest priority
                levelOfEvidence    = None, // WARNING: Not in source model
                code               = Coding(code.enumValue),
                supportingVariants = None, // WARNING: Not in source model
                supportingFindings = None  // WARNING: Not in source model
              )
            }
          ),
          studyEnrollmentRecommendations = studyRecommendations.map(
            _.map(
              rec => MTBStudyEnrollmentRecommendation(
                id              = rec.identifier,
                patient         = patient,
                reason          = Some(Reference.to(mainDiagnosis)),
                issuedOn        = carePlan.molecularBoardDecisionDate,
                levelOfEvidence = Some(
                    LevelOfEvidence(
                      grading      = Coding(rec.evidenceLevel.enumValue),
                      addendums    = Some(rec.evidenceLevelDetails.map(code => Coding(code.enumValue))).filter(_.nonEmpty),
                      publications = None
                    )
                  ),
                priority         = Coding(rec.priority.mapTo[MTBRecommendation.Priority.Value]),
                study            = NonEmptyList.one(
                  ExternalReference[Study,Study.Registries](
                    id      = rec.id,
                    system  = studyRegistryURIs(rec.register),
                    display = Some(rec.name)
                  )
                ),
                medication         = rec.substances.map(_.mapAllTo[Coding[Medications]]),
                supportingVariants = rec.variants.map(_.map(id => GeneAlterationReference(Reference(id),None))),
                supportingFindings = None
              )
            )
          ),
          histologyReevaluationRequests  = None, // WARNING: Not in source model
          rebiopsyRequests               = None, // WARNING: Not in source model
          notes                          = None  // WARNING: Not in source model
        )
      }

      val followUps = followUp.map(
        _.followUpOds.toList.map(
          fu => FollowUp(
            date            = fu.followUpDate,
            patient         = patient,
            lastContactDate = fu.lastContactDate,
            patientStatus   = None  // WARNING: not inferable
          )
        )
      )

      val (mtbTherapies,mtbTherapyResponses) = followUp.map(
        _.followUpOds.toList.flatMap(
          fu => fu.therapies.getOrElse(List.empty).zipWithIndex.map {
            case (therapy,idx) =>
              val mtbTherapy = MTBSystemicTherapy(
                id           = newId[MTBSystemicTherapy](therapy.reference.value),
                patient      = patient,
                reason       = None, // WARNING: Not represented in source model
                therapyLine  = None, // WARNING: Not represented in source model
                intent       = None, // WARNING: Not represented in source model
                category     = None, // WARNING: Not represented in source model
                basedOn      = Some(Reference(therapy.reference)), 
                recordedOn   = fu.followUpDate,
                status       = Coding(
                  if      (therapy.terminationReasonOBDS.isDefined) Therapy.Status.Stopped
                  else if (therapy.therapyEndDate.isDefined) Therapy.Status.Completed
                  else    Therapy.Status.Ongoing
                ),
                statusReason = therapy.terminationReasonOBDS.map(_.mapTo[Coding[MTBTherapy.StatusReason.Value]]),
                recommendationFulfillmentStatus = None, // WARNING: Not represented in source model
                dosage     = None, // WARNING: Not represented in source model
                period     = Some(Period(therapy.therapyStartDate,therapy.therapyEndDate)),
                medication = therapy.substances.map(_.mapAllTo[Coding[Medications]]),
                notes      = None // WARNING: Not represented in source model
              )
             
              val response = for {
                value <- therapy.therapyResponse
                date  <- therapy.therapyResponseDate
              } yield Response(
                id            = newId[Response](idx+1),
                patient       = patient,
                therapy       = mtbTherapy,
                effectiveDate = date,
                method        = None,  // WARNING: Not in source model
                value         = Coding(value)
              )
             
              mtbTherapy -> response
          }
        )
        .unzip
      )
      .unzip

      @annotation.unused
      // Group mtbTherapies by ID into a History, assuming their ID obtained via
      // the referenced recommendation (see above in CarePlan mapping)retained accross FollowUps,
      // so that the conceptually same therapy over time keeps the same ID.
      val mtbTherapyHistories: Option[List[History[MTBSystemicTherapy]]] =
         mtbTherapies.map(
          _.groupBy(_.id)
           .collect { case (_,therapy :: therapies) => History(therapy,therapies: _*) }
           .toList
         )

      val responses = Some(
        guidelineTherapyResponses.map(_.flatten).getOrElse(List.empty) ++
        mtbTherapyResponses.map(_.flatten).getOrElse(List.empty)
      )
      .filter(_.nonEmpty)

      mvh.Submission(
        record = MTBPatientRecord(
          patient                = patient,
          episodesOfCare         = NonEmptyList.of(episodeOfCare),
          diagnoses              = diagnoses,
          familyMemberHistories  = None, // WARNING: Not in source model
          guidelineTherapies     = guidelineTherapies,
          guidelineProcedures    = None, // WARNING: Not in source model
          performanceStatus      = Some(ecogStatus),
          specimens              = Some(List(tumorSpecimen)),
          priorDiagnosticReports = priorDiagnosticReports,
          histologyReports       = Some(List(histologyReport)),
          ihcReports             = None, // WARNING: Not in source model
          msiFindings            = None, // WARNING: Not in source model
          ngsReports             = ngsReport.map(List(_)),
          carePlans              = Some(indicationBoardPlan :: therapyBoardPlan.toList),
          followUps              = followUps,
          claims                 = None, // WARNING: Not in source model
          claimResponses         = None, // WARNING: Not in source model
          systemicTherapies      = mtbTherapyHistories,
          studyInclusions        = None, // WARNING: Not in source model,
          responses = responses
        ),
        metadata,
        LocalDateTime.now
      )

  }

}
