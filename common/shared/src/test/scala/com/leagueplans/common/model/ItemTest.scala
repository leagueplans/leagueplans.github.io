package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import org.scalatest.Assertion

final class ItemTest extends CodecSpec {
  "Item" - {
    "ID" - {
      "encoding values to and decoding values from an expected encoding" - {
        def test(id: Int, expectedEncoding: Array[Byte]): Assertion =
          testRoundTripSerialisation[Item.ID](
            Item.ID(id),
            Decoder.decodeVarint,
            expectedEncoding
          )

        "ID(0)" in test(0, Array(0))
        "ID(1)" in test(1, Array(0b1))
        "ID(5234)" in test(5234, Array(-0b1110, 0b101000))
        "ID(175320)" in test(175320, Array(-0b101000, -0b100111, 0b1010))
      }
    }

    def item(id: Int, name: String, version: List[String] = List.empty, examine: String = "", bins: List[Int] = List(1)): Item =
      Item(
        Item.ID(id),
        gameID = None,
        name,
        examine,
        NonEmptyList.fromListUnsafe(bins.map(bin => (Item.Image.Bin(bin), Item.Image.Path(s"$bin.png")))),
        Item.Bankable.Yes(stacks = true),
        stackable = true,
        noteable = false,
        equipmentType = None,
        infobox = InfoboxKey(1, version)
      )

    "fullName" - {
      "is the name alone for the only item on its page" in {
        item(1, "Coins").fullName shouldBe "Coins"
      }

      "has the versions in brackets" in {
        item(1, "Coins", List("Mage Training Arena")).fullName shouldBe "Coins (Mage Training Arena)"
        item(1, "Bronze axe", List("Normal", "Broken")).fullName shouldBe "Bronze axe (Normal, Broken)"
      }

      "doesn't double the brackets of a version that has its own" in {
        item(1, "Waterskin", List("(4)")).fullName shouldBe "Waterskin (4)"
        item(1, "Black mask (i)", List("Soul Wars", "(9)")).fullName shouldBe "Black mask (i) (Soul Wars, 9)"
      }

      "keeps brackets that are only around part of a version" in {
        item(1, "Candle lantern", List("Lit (black candle)")).fullName shouldBe "Candle lantern (Lit (black candle))"
        item(1, "Lantern", List("(lit) (black)")).fullName shouldBe "Lantern ((lit) (black))"
      }
    }

    "imageFor" - {
      val coins = item(1, "Coins", bins = List(2, 5, 25))

      def test(quantity: Int, expected: String): Assertion =
        coins.imageFor(quantity) shouldBe Item.Image.Path(expected)

      "is the last image whose quantity is reached" in {
        test(4, "2.png")
        test(5, "5.png")
        test(24, "5.png")
        test(1000, "25.png")
      }

      "is the first image for fewer than any is for" in test(1, "2.png")
    }

    "are ordered by full name, then examine text, then ID" in {
      val inOrder = List(
        item(4, "Coins", examine = "Lovely money!"),
        item(5, "Coins", examine = "Lovely money!"),
        item(3, "Coins", examine = "Tokens"),
        item(2, "Coins", List("Shades of Mort'ton")),
        item(1, "Logs")
      )
      inOrder.reverse.sorted shouldBe inOrder
    }
  }
}
