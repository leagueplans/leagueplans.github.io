package com.leagueplans.ui.dom.planning.player.league

import com.leagueplans.ui.model.player.mode.*
import com.leagueplans.uicommon.dom.Button
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.raquo.airstream.core.Observer
import com.raquo.laminar.api.{L, StringSeqValueMapper, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object LeagueOption {
  def apply(league: Mode.League, leagueObserver: Observer[Unit]): L.Button =
    Button(_.handled --> leagueObserver).amend(
      L.cls(Styles.option, PanelStyles.header),
      toLogo(league).getOrElse(league.name)
    )

  private object Logos {
    @js.native @JSImport("/images/league-logos/twisted.webp", JSImport.Default)
    val twisted: String = js.native

    @js.native @JSImport("/images/league-logos/trailblazer.webp", JSImport.Default)
    val trailblazer: String = js.native

    @js.native @JSImport("/images/league-logos/shattered-relics.webp", JSImport.Default)
    val shatteredRelics: String = js.native

    @js.native @JSImport("/images/league-logos/trailblazer-reloaded.webp", JSImport.Default)
    val trailblazerReloaded: String = js.native

    @js.native @JSImport("/images/league-logos/raging-echoes.webp", JSImport.Default)
    val ragingEchoes: String = js.native

    @js.native @JSImport("/images/league-logos/demonic-pacts.webp", JSImport.Default)
    val demonicPacts: String = js.native
  }

  @js.native @JSImport("/styles/planning/player/league/leagueOption.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val option: String = js.native
    val logo: String = js.native
  }

  @js.native @JSImport("/styles/planning/shared/player/panel.module.css", JSImport.Default)
  private object PanelStyles extends js.Object {
    val header: String = js.native
  }

  private def toLogo(league: Mode.League): Option[L.Image] = {
    (league match {
      case LeaguesI => Some(Logos.twisted)
      case LeaguesII => Some(Logos.trailblazer)
      case LeaguesIII => Some(Logos.shatteredRelics)
      case LeaguesIV => Some(Logos.trailblazerReloaded)
      case LeaguesV => Some(Logos.ragingEchoes)
      case LeaguesVI => Some(Logos.demonicPacts)
      case _ => None
    }).map(src =>
      L.img(L.cls(Styles.logo), L.src(src), L.alt(s"Logo for ${league.name}"))
    )
  }
}
