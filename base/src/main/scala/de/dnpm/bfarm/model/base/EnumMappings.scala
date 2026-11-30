package de.dnpm.bfarm.model.base


trait EnumMappings
{

  def inverse[T <: Enumeration, U <: Enumeration](
    mapping: Map[T#Value,U#Value]
  ): Map[U#Value,T#Value] =
    mapping.map {
      case (t,u) => u -> t
    }

/*
  implicit val consentProvisionType: Map[mvh.Consent.Provision.Type.Value,MVConsent.Scope.Type.Value] =
    Map(
      mvh.Consent.Provision.Type.Permit -> MVConsent.Scope.Type.Permit,
      mvh.Consent.Provision.Type.Deny   -> MVConsent.Scope.Type.Deny
    )

  implicit val consentPurpose: Map[mvh.ModelProjectConsent.Purpose.Value,MVConsent.Scope.Domain.Value] =
    Map(
      mvh.ModelProjectConsent.Purpose.Sequencing         -> MVConsent.Scope.Domain.MvSequencing,
      mvh.ModelProjectConsent.Purpose.Reidentification   -> MVConsent.Scope.Domain.ReIdentification,
      mvh.ModelProjectConsent.Purpose.CaseIdentification -> MVConsent.Scope.Domain.CaseIdentification
    )

  implicit val vitalStatus: Map[model.VitalStatus.Value,VitalStatus.Value] =
    Map(
      model.VitalStatus.Alive    -> VitalStatus.Living,
      model.VitalStatus.Deceased -> VitalStatus.Deceased
    )
*/
}
