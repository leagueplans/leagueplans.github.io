package com.leagueplans.ui.dom.planning.player.stats

import com.leagueplans.common.model.Skill
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class SkillColoursTest extends AnyFreeSpec with Matchers {
  private type Colour = Vector[Double]

  // As skillRows.module.css has them: the palest part of a bar is a stripe for what was gained
  private val stripe = 0.12
  private val smallText = 0.92

  private def parse(hex: String): Colour =
    hex.drop(1).grouped(2).map(Integer.parseInt(_, 16).toDouble).toVector

  private def whitened(colour: Colour, white: Double): Colour =
    colour.map(channel => channel * (1 - white) + 255 * white)

  /** As WCAG defines it */
  private def luminance(colour: Colour): Double =
    colour
      .map(_ / 255)
      .map(c => if (c <= 0.04045) c / 12.92 else math.pow((c + 0.055) / 1.055, 2.4))
      .zip(Vector(0.2126, 0.7152, 0.0722))
      .map(_ * _)
      .sum

  private def contrast(text: Colour, background: Colour): Double =
    (luminance(text) + 0.05) / (luminance(background) + 0.05)

  "SkillColours" - {
    "are dark enough for" - {
      Skill.values.foreach(skill =>
        s"the smallest text over $skill's bar" in {
          val background = whitened(parse(SkillColours(skill)), stripe)
          contrast(whitened(background, smallText), background) should be >= 4.5
        }
      )
    }
  }
}
