package com.leagueplans.ui.model.player.mode

import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier}
import com.leagueplans.ui.model.plan.Plan

trait Mode {
  def name: String
  def settings: Plan.Settings.Explicit
}

object Mode {
  /** Each league says where its own tasks' details are, so that one can't be added without them */
  trait League extends Mode {
    /** The task's tier, or None if it isn't in this league */
    def tierOf(task: LeagueTask): Option[LeagueTaskTier]

    /** The task's area, or None if it isn't in this league, or the league's tasks have no areas */
    def areaOf(task: LeagueTask): Option[LeagueTaskArea]
  }

  object League {
    val all: List[League] =
      List(LeaguesI, LeaguesII, LeaguesIII, LeaguesIV, LeaguesV, LeaguesVI)

    given Encoder[League] =
      Encoder[String].contramap {
        case LeaguesI => "leagues-1"
        case LeaguesII => "leagues-2"
        case LeaguesIII => "leagues-3"
        case LeaguesIV => "leagues-4"
        case LeaguesV => "leagues-5"
        case LeaguesVI => "leagues-6"
        case other => throw IllegalArgumentException(s"Could not encode unexpected league: [$other]")
      }

    given Decoder[League] =
      Decoder[String].emap {
        case "leagues-1" => Right(LeaguesI)
        case "leagues-2" => Right(LeaguesII)
        case "leagues-3" => Right(LeaguesIII)
        case "leagues-4" => Right(LeaguesIV)
        case "leagues-5" => Right(LeaguesV)
        case "leagues-6" => Right(LeaguesVI)
        case other => Left(DecodingFailure(s"Could not decode unexpected league: [$other]"))
      }
  }

  trait Deadman extends Mode

  object Deadman {
    val all: List[Deadman] =
      List(Armageddon, Annihilation)
  }

  val all: List[Mode] =
    ((MainGame +: League.all) :+ GridMaster) ++ Deadman.all
    
  given Encoder[Mode] =
    Encoder[String].contramap {
      case MainGame => "main-game"
      case LeaguesI => "leagues-1"
      case LeaguesII => "leagues-2"
      case LeaguesIII => "leagues-3"
      case LeaguesIV => "leagues-4"
      case LeaguesV => "leagues-5"
      case LeaguesVI => "leagues-6"
      case GridMaster => "grid-master"
      case Armageddon => "deadman-armageddon"
      case Annihilation => "deadman-annihilation"
      case other => throw IllegalArgumentException(s"Could not encode unexpected mode: [$other]")
    }

  given Decoder[Mode] =
    Decoder[String].emap {
      case "main-game" => Right(MainGame)
      case "leagues-1" => Right(LeaguesI)
      case "leagues-2" => Right(LeaguesII)
      case "leagues-3" => Right(LeaguesIII)
      case "leagues-4" => Right(LeaguesIV)
      case "leagues-5" => Right(LeaguesV)
      case "leagues-6" => Right(LeaguesVI)
      case "grid-master" => Right(GridMaster)
      case "deadman-armageddon" => Right(Armageddon)
      case "deadman-annihilation" => Right(Annihilation)
      case other => Left(DecodingFailure(s"Could not decode unexpected mode: [$other]"))
    }
}
