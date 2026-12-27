package com.leagueplans.uicommon.utils.scala

import com.leagueplans.uicommon.utils.scala.IntOps.{ordinal, withCommas, withoutCommas}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class IntOpsTest extends AnyFreeSpec with Matchers {
  "IntOps" - {
    "withCommas" - {
      "separates thousands" in {
        1234567.withCommas shouldBe "1,234,567"
      }
    }

    "withoutCommas" - {
      "takes out commas that mark thousands" in {
        List("1,000", "12,345,678", "1,234.5", "+1,250", "1,000k", "1,000.5k", "250", "1.5k", "").map(withoutCommas) shouldBe
          List("1000", "12345678", "1234.5", "+1250", "1000k", "1000.5k", "250", "1.5k", "").map(Some(_))
      }

      "refuses any others" in {
        List("17,5", "1,5k", "12,50", "0,500", "1.234,5", "1,0000", "1234,567", "1,,000", ",500", "1,000,", "1,000.5,5").foreach(text =>
          withClue(text)(withoutCommas(text) shouldBe None)
        )
      }
    }

    "ordinal" - {
      "ends 1, 2 and 3 in st, nd and rd" in {
        List(1, 2, 3, 21, 22, 23, 101, 102, 103).map(_.ordinal) shouldBe
          List("1st", "2nd", "3rd", "21st", "22nd", "23rd", "101st", "102nd", "103rd")
      }

      "ends everything else in th" in {
        List(0, 4, 9, 10, 20, 100).map(_.ordinal) shouldBe List("0th", "4th", "9th", "10th", "20th", "100th")
      }

      "ends the teens in th" in {
        List(11, 12, 13, 111, 112, 113, 1011).map(_.ordinal) shouldBe
          List("11th", "12th", "13th", "111th", "112th", "113th", "1,011th")
      }

      "separates thousands" in {
        1002.ordinal shouldBe "1,002nd"
      }
    }
  }
}
