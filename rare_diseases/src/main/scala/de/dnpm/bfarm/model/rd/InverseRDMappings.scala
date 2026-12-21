package de.dnpm.bfarm.model.rd


import java.time.LocalDateTime
import scala.util.chaining._
import cats.data.NonEmptyList
import cats.Semigroup
import de.dnpm.dip.util.mapping.syntax._
import de.dnpm.dip.service.mvh
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.coding.hgnc.HGNC
import de.dnpm.dip.model
import de.dnpm.dip.model.{
  BaseVariant,
  CarePlan,
  ExternalId,
  ExternalReference,
  GeneAlterationReference,
  History,
  NGSReport,
  Patient,
  Period,
  Reference,
  Study
}
import de.dnpm.dip.rd.model._
import RDDiagnosis.VerificationStatus
import de.dnpm.bfarm.model.base.InverseBaseMappings
import RDFollowUp.PhenotypeChange._


trait InverseRDMappings extends InverseBaseMappings[RDSubmission,RDPatientRecord] with RDEnumMappings
{

  implicit val hospitalizationsMapping: NonEmptyList[RDCase.PriorRD] => Hospitalization = {

    import Hospitalization.{NumberOfStays,NumberOfDays}

    implicit val numStays: Semigroup[NumberOfStays.Value] = {
      import NumberOfStays._
      Semigroup.instance { 
        case (Zero | Unknown,any)          => any
        case (any,Zero | Unknown)          => any
        case (UpToFive,UpToFive)           => UpToTen
        case (UpToFive,UpToTen)            => UpToFifteen
        case (UpToFive,UpToFifteen)        => OverFifteen 
        case (UpToTen,UpToFive)            => UpToFifteen 
        case (UpToTen,UpToTen)             => OverFifteen 
        case (UpToTen,_)                   => OverFifteen 
        case (_,UpToFifteen | OverFifteen) => OverFifteen
        case (UpToFifteen | OverFifteen,_) => OverFifteen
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
        case (UpToFifteen,UpToFive)    => UpToFifty
        case (UpToFifteen,UpToFifteen) => UpToFifty
        case (UpToFifteen,UpToFifty)   => OverFifty
        case (_,UpToFifty | OverFifty) => OverFifty
        case (UpToFifty | OverFifty,_) => OverFifty
      }
    }

 
    priorRds => Hospitalization(
      numberOfStays = Coding(priorRds.map(_.hospitalizationPeriods.mapTo[NumberOfStays.Value]).reduce),
      numberOfDays  = Coding(priorRds.map(_.hospitalizationDuration.mapTo[NumberOfDays.Value]).reduce)
    )

  }


  private implicit val acmgCriterion: RDMolecular.ACMGCriterion => ACMG.Criterion =
    acmg => ACMG.Criterion(
      value    = acmg.value.mapTo[Coding[ACMG.Criterion.Type.Value]],
      modifier = acmg.modifier.map(_.mapTo[Coding[ACMG.Criterion.Modifier.Value]])
    )


  implicit def smallVariantMapping(
    implicit patient: Patient
  ): RDMolecular.SmallVariant => SmallVariant =
    variant => SmallVariant(
      id                  = variant.identifier, 
      patient             = Reference.to(patient),
      chromosome          = variant.chromosome.mapTo[model.Chromosome.Value],
      genes               = variant.genes.map(_.mapAllTo[Coding[HGNC]]),
      localization        = variant.localization.map(_.mapAllTo[Coding[BaseVariant.Localization.Value]]),
      startPosition       = variant.startPosition,
      endPosition         = variant.endPosition,
      ref                 = variant.ref,
      alt                 = variant.alt,
      cDNAChange          = variant.cdnaChange,
      gDNAChange          = variant.gdnaChange,
      proteinChange       = variant.proteinChange,
      acmgClass           = variant.acmgClass.map(_.mapTo[Coding[ACMG.Class.Value]]),
      acmgCriteria        = variant.acmgCriteria.map(_.mapAllTo[ACMG.Criterion]),
      zygosity            = variant.zygosity.map(_.mapTo[Coding[Variant.Zygosity.Value]]),
      segregationAnalysis = variant.segregationAnalysis.map(_.mapTo[Coding[Variant.SegregationAnalysis.Value]]),
      modeOfInheritance   = variant.modeOfInheritance.map(_.mapTo[Coding[Variant.ModeOfInheritance.Value]]),
      significance        = variant.diagnosticSignificance.map(_.mapTo[Coding[Variant.Significance.Value]]),
      externalIds         = variant.externalId.map(id => List(ExternalId[Variant,ClinVar](id.value))),
      publications        = variant.publications.map(_.map(Reference(_)))
    )

  implicit def structuralVariantMapping(
    implicit patient: Patient
  ): RDMolecular.StructuralVariant => StructuralVariant =
    variant => StructuralVariant(
      id                  = variant.identifier, 
      patient             = Reference.to(patient),
      genes               = variant.genes.map(_.mapAllTo[Coding[HGNC]]),
      localization        = variant.localization.map(_.mapAllTo[Coding[BaseVariant.Localization.Value]]),
      iscnDescription     = variant.description,
      cDNAChange          = variant.cdnaChange,
      gDNAChange          = variant.gdnaChange,
      proteinChange       = variant.proteinChange,
      acmgClass           = variant.acmgClass.map(_.mapTo[Coding[ACMG.Class.Value]]),
      acmgCriteria        = variant.acmgCriteria.map(_.mapAllTo[ACMG.Criterion]),
      zygosity            = variant.zygosity.map(_.mapTo[Coding[Variant.Zygosity.Value]]),
      segregationAnalysis = variant.segregationAnalysis.map(_.mapTo[Coding[Variant.SegregationAnalysis.Value]]),
      modeOfInheritance   = variant.modeOfInheritance.map(_.mapTo[Coding[Variant.ModeOfInheritance.Value]]),
      significance        = variant.diagnosticSignificance.map(_.mapTo[Coding[Variant.Significance.Value]]),
      externalIds         = variant.externalId.map(id => List(ExternalId[Variant,ClinVar](id.value))),
      publications        = variant.publications.map(_.map(Reference(_)))
    )

  implicit def copyNumberVariantMapping(
    implicit patient: Patient
  ): RDMolecular.CopyNumberVariant => CopyNumberVariant =
    variant => CopyNumberVariant(
      id                  = variant.identifier, 
      patient             = Reference.to(patient),
      chromosome          = variant.chromosome.mapTo[model.Chromosome.Value],
      genes               = variant.genes.map(_.mapAllTo[Coding[HGNC]]),
      localization        = variant.localization.map(_.mapAllTo[Coding[BaseVariant.Localization.Value]]),
      startPosition       = variant.startPosition,
      endPosition         = variant.endPosition,
      `type`              = Coding(variant.`type`),
      cDNAChange          = variant.cdnaChange,
      gDNAChange          = variant.gdnaChange,
      proteinChange       = variant.proteinChange,
      acmgClass           = variant.acmgClass.map(_.mapTo[Coding[ACMG.Class.Value]]),
      acmgCriteria        = variant.acmgCriteria.map(_.mapAllTo[ACMG.Criterion]),
      zygosity            = variant.zygosity.map(_.mapTo[Coding[Variant.Zygosity.Value]]),
      segregationAnalysis = variant.segregationAnalysis.map(_.mapTo[Coding[Variant.SegregationAnalysis.Value]]),
      modeOfInheritance   = variant.modeOfInheritance.map(_.mapTo[Coding[Variant.ModeOfInheritance.Value]]),
      significance        = variant.diagnosticSignificance.map(_.mapTo[Coding[Variant.Significance.Value]]),
      externalIds         = variant.externalId.map(id => List(ExternalId[Variant,ClinVar](id.value))),
      publications        = variant.publications.map(_.map(Reference(_)))
    )



  override implicit val submissionMapping: RDSubmission => mvh.Submission[RDPatientRecord] = {
    case RDSubmission(metaData,RDCase(diagnosisRd,priorRds),molecularData,plan,followUp) =>

      val metadata = metaData.mapTo[mvh.Submission.Metadata]

      val dateOfDeath =
        followUp.flatMap(
          _.followUpRds.toList.flatMap(_.deathDate).maxOption
        )
        .map(_.atEndOfMonth)

      implicit val patient = metaData.mapTo[Patient].copy(dateOfDeath = dateOfDeath)

      val episodeOfCare = RDEpisodeOfCare(
        id = newId[RDEpisodeOfCare](1),
        patient = Reference.to(patient),
        period = Period(
          start = diagnosisRd.molecularBoardDecisionDate,
          end   = dateOfDeath
        )
      )

      val diagnoses = NonEmptyList.one(
        RDDiagnosis(
          id                 = newId[RDDiagnosis](1),
          patient            = Reference.to(patient),
          recordedOn         = diagnosisRd.molecularBoardDecisionDate,  //WARNING: How to infer Diagnosis recording date?
          onsetDate          = Some(diagnosisRd.symptomOnsetDate),
          familyControlLevel = Some(Coding(diagnosisRd.diagnosticExtent.mapTo[RDDiagnosis.FamilyControlLevel.Value])),
          verificationStatus = Coding(
            if (followUp.exists(_.followUpRds.exists(_.diagnosisEstablished))) VerificationStatus.Confirmed
            else diagnosisRd.diagnosticAssessment.mapTo[VerificationStatus.Value]
          ),
          codes              = diagnosisRd.diagnoses,
          missingCodeReason  = diagnosisRd.noMatchingCodeExists.collect { case true => Coding(RDDiagnosis.MissingCodeReason.NoMatchingCode) },
          notes              = None
        )
      )


      val hpoTermsWithStatus = diagnosisRd.phenotypes.zipWithIndex.map {
        case (coding,idx) => HPOTerm(
          id         = newId[HPOTerm](idx+1),
          patient    = Reference.to(patient),
          recordedOn = Some(diagnosisRd.molecularBoardDecisionDate), //WARNING: How to infer recording date?
          onsetDate  = Some(diagnosisRd.symptomOnsetDate),
          value      = coding,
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
                    case (acc,RDFollowUp.PhenotypeChange(coding,NewlyAdded)) if !acc.exists(_.value.code == coding.code) =>
                      acc :+ HPOTerm(
                        id         = newId[HPOTerm](acc.size+1),
                        patient    = Reference.to(patient),
                        recordedOn = Some(fu.followUpDate),
                        onsetDate  = Some(diagnosisRd.symptomOnsetDate), // WARNING: Not in source model for specific HPO term, so use diagnosis.symptomOnsetDate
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


      val gmfcsStatus = Option(
        diagnosisRd.diagnosisGmfcs.map(_ -> diagnosisRd.molecularBoardDecisionDate).toList ++
        followUp.map(_.followUpRds.toList.flatMap(fu => fu.gmfcs.map(_ -> fu.followUpDate))).getOrElse(Nil)
      )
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

      val hospitalization = priorRds.flatMap(NonEmptyList.fromList).map(_.mapTo[Hospitalization])

      val priorDiagnosticReports =
        priorRds.map(
          _.zipWithIndex.flatMap {
            case (priorRd,idx) => for {
              date <- priorRd.diagnosticDate
            } yield RDNGSReport(
              id             = newId[RDNGSReport](idx+1),
              patient        = Reference.to(patient),
              issuedOn       = date,
              `type`         = Coding(priorRd.genomicTestType.mapTo[NGSReport.Type.Value]),
              sequencingInfo = None, // WARNING: Not represented in source model
              conclusion     = diagnosticConclusion.get(priorRd.diagnosticResult).map(Coding(_)),
              results        = None
            )
          }
        )
        .getOrElse(List.empty)
          

      val ngsReport = for {
        molecular <- molecularData
        seqType   <- sequencingType.get(diagnosisRd.libraryType) 
      } yield RDNGSReport(
        id             = newId[RDNGSReport](priorDiagnosticReports.size+1),
        patient        = Reference.to(patient),
        issuedOn       = diagnosisRd.molecularBoardDecisionDate, // WARNING: How to infer date?
        `type`         = Coding(seqType),
        sequencingInfo = None, // WARNING: Not represented in source model
        conclusion     = None, // WARNING: Not represented in source model 
        results        = Option( 
          RDNGSReport.Results(
            autozygosity = None, // WARNING: Not represented in source model
            smallVariants = molecular.smallVariants.map(_.mapAllTo[SmallVariant]),
            copyNumberVariants = molecular.copyNumberVariants.map(_.mapAllTo[CopyNumberVariant]),
            structuralVariants = molecular.structuralVariants.map(_.mapAllTo[StructuralVariant]),
          )
        ) 
      )

      val indicationBoardPlan = RDCarePlan(
        id                               = newId[RDCarePlan](1),
        patient                          = Reference.to(patient),
        issuedOn                         = metaData.molecularBoardDecisionDate,
        boardType                        = Some(Coding(CarePlan.BoardType.IndicationBoard)),
        noSequencingPerformedReason      = metaData.rejectionJustification.map(_.mapTo[Coding[CarePlan.NoSequencingPerformedReason.Value]]),
        geneticCounselingRecommended     = None,
        reevaluationRecommended          = None,
        therapyRecommendations           = None,
        studyEnrollmentRecommendations   = None,
        clinicalManagementRecommendation = None,
        notes                            = None
      )

      val therapyBoardPlan = plan.map {
        case RDPlan(carePlan,recommendedStudies,recommendedTherapies) =>
          RDCarePlan(
            id                           = newId[RDCarePlan](2),
            patient                      = Reference.to(patient),
            issuedOn                     = carePlan.molecularBoardDecisionDate,
            boardType                    = Some(Coding(CarePlan.BoardType.TherapyBoard)),
            noSequencingPerformedReason  = None,
            geneticCounselingRecommended = Some(carePlan.counsellingRecommended),
            reevaluationRecommended      = Some(carePlan.reEvaluationRecommended),
            therapyRecommendations       = recommendedTherapies.map(
              _.map(
                recommendation => RDTherapyRecommendation(
                  id                 = recommendation.identifier,
                  patient            = Reference.to(patient),
                  issuedOn           = carePlan.molecularBoardDecisionDate,
                  category           = Coding[RDTherapy.Category.Value](recommendation.`type`.value),
                  `type`             = recommendation.strategy.mapTo[Coding[RDTherapy.Type.Value]],
                  medication         = None,
                  supportingVariants = recommendation.variants.map(_.map(id => GeneAlterationReference(variant = Reference(id),gene = None)))
                )
              )
            ),
            studyEnrollmentRecommendations = recommendedStudies.map(
              _.map(
                recommendation => RDStudyEnrollmentRecommendation(
                  id                 = recommendation.identifier,
                  patient            = Reference.to(patient),
                  issuedOn           = carePlan.molecularBoardDecisionDate,
                  supportingVariants = recommendation.variants.map(_.map(id => GeneAlterationReference(variant = Reference(id),gene = None))),
                  study              = NonEmptyList.one(
                    ExternalReference[Study,Study.Registries](
                      id      = recommendation.id,
                      system  = studyRegistryURIs(recommendation.register),
                      display = Some(recommendation.name)
                    )
                  )
                )
              )
            ),
            clinicalManagementRecommendation = carePlan.clinicalManagementDescriptions.flatMap(
              _.maxOption.map(
                value => ClinicalManagementRecommendation( 
                  id       = newId[ClinicalManagementRecommendation](1),
                  patient  = Reference.to(patient),
                  issuedOn = carePlan.molecularBoardDecisionDate,
                  `type`   = value.mapTo[Coding[ClinicalManagementRecommendation.Type.Value]],
                  notes    = None
                )
              )
            ),
            notes = None
          )

      }

      val carePlans = NonEmptyList.one(indicationBoardPlan) ++ therapyBoardPlan.toList

      mvh.Submission(
        RDPatientRecord(
          patient         = patient,
          episodesOfCare  = NonEmptyList.one(episodeOfCare),
          diagnoses       = diagnoses,
          gmfcsStatus     = gmfcsStatus,
          hospitalization = hospitalization,
          hpoTerms        = hpoTermsWithStatus,
          ngsReports      = Option(priorDiagnosticReports ++ ngsReport).filter(_.nonEmpty),
          carePlans       = carePlans,
          followUps       = followUps,
          therapies       = None // Not represented in source model
        ),
        metadata,
        submittedAt = LocalDateTime.now
      )
  }

}
