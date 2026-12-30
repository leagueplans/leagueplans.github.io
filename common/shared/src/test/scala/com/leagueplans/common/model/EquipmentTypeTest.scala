package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class EquipmentTypeTest extends JsonSpec {
  "EquipmentType" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(equipmentType: EquipmentType, name: String): Assertion =
        testRoundTripSerialisation(equipmentType, Json.obj(name -> Json.obj()))

      "Head" in test(EquipmentType.Head, "Head")
      "Cape" in test(EquipmentType.Cape, "Cape")
      "Neck" in test(EquipmentType.Neck, "Neck")
      "Ammo" in test(EquipmentType.Ammo, "Ammo")
      "Weapon" in test(EquipmentType.Weapon, "Weapon")
      "Shield" in test(EquipmentType.Shield, "Shield")
      "TwoHanded" in test(EquipmentType.TwoHanded, "TwoHanded")
      "Body" in test(EquipmentType.Body, "Body")
      "Legs" in test(EquipmentType.Legs, "Legs")
      "Hands" in test(EquipmentType.Hands, "Hands")
      "Feet" in test(EquipmentType.Feet, "Feet")
      "Ring" in test(EquipmentType.Ring, "Ring")
    }

    "refuses an unknown type" in {
      Json.obj("Pocket" -> Json.obj()).as[EquipmentType].isLeft shouldBe true
    }
  }
}
