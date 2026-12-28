package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import com.leagueplans.ui.model.plan.WorldPoint
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier, textToTextNode}
import org.scalajs.dom.KeyValue

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** "Jump to a place": a search over the place names on the game's world map, and the wiki's
  * places that it has no name for, which are loaded when the box is first used. Names repeat, so
  * each result says where it is when that isn't the surface's ground floor: its floor, and which of
  * the game's maps it's on or that it's underground.
  */
object PlaceSearch {
  private val limit = 8
  private val listID = "place-search-list"

  private def optionID(index: Int): String =
    s"place-search-option-$index"

  /** How far in to zoom on a place of each kind */
  def zoomFor(kind: Place.Kind): Int =
    kind match {
      case Place.Kind.Kingdom => 0
      case Place.Kind.Town | Place.Kind.Map => 1
      case Place.Kind.Local => 2
    }

  def apply(onPick: Place => Unit): L.Div = {
    val query = Var("")
    val places = Signal.combine(GamePlaces.file.state, WikiPlaces.file.state)
    val matcher = places.map(toMatcher).distinct
    val nothingFound = places.map(whyNothing).distinct
    val highlighted = Var(0)
    val focused = Var(false)
    val results = Signal.combine(query.signal, matcher).map((query, matcher) =>
      matcher.fold(Vector.empty)(_(query, limit))
    )
    val isOpen = Signal.combine(results, focused.signal).map((results, focused) => focused && results.nonEmpty)
    val input = L.input(L.cls(Styles.input))

    /** Any that couldn't be loaded before are asked for again */
    def load(): Unit = {
      GamePlaces.file.load(): Unit
      WikiPlaces.file.load(): Unit
    }

    def pick(place: Place): Unit = {
      onPick(place)
      query.set("")
      input.ref.blur()
    }

    L.div(
      L.cls(Styles.search),
      input.amend(
        L.typ("search"),
        L.placeholder("Jump to a place…"),
        L.aria.label("Jump to a place"),
        L.role("combobox"),
        L.aria.controls(listID),
        L.aria.expanded <-- isOpen,
        // Left off, rather than empty, while there's nothing to point at
        Signal.combine(isOpen, highlighted.signal).map((open, index) => Option.when(open)(optionID(index))) -->
          (_.fold(input.ref.removeAttribute("aria-activedescendant"))(input.ref.setAttribute("aria-activedescendant", _))),
        L.controlled(L.value <-- query.signal, L.onInput.mapToValue --> { text => query.set(text); highlighted.set(0) }),
        L.onFocus --> { _ => load(); focused.set(true) },
        L.onBlur --> (_ => focused.set(false)),
        L.onKeyDown.compose(_.withCurrentValueOf(results)) --> { (event, results) =>
          event.key match {
            case KeyValue.ArrowDown if results.nonEmpty =>
              event.preventDefault()
              highlighted.update(i => (i + 1) % results.size)
            case KeyValue.ArrowUp if results.nonEmpty =>
              event.preventDefault()
              highlighted.update(i => (i - 1 + results.size) % results.size)
            case KeyValue.Enter =>
              results.lift(highlighted.now()).foreach(pick)
            case KeyValue.Escape =>
              query.set("")
              input.ref.blur()
            case _ => ()
          }
        }
      ),
      L.child.maybe <-- Signal.combine(results, nothingFound, query.signal, focused.signal, Atlas.signal).map {
        case (results, _, _, true, atlas) if results.nonEmpty =>
          Some(L.ul(
            L.cls(Styles.results),
            L.idAttr(listID),
            L.role("listbox"),
            L.aria.label("Places"),
            results.zipWithIndex.map((place, index) => result(place, index, highlighted, atlas, pick))
          ))
        case (_, why, query, true, _) if query.trim.nonEmpty =>
          Some(L.div(L.cls(Styles.nothing), why))
        case _ => None
      }
    )
  }

  /** Finds places in what has loaded, or nothing until each file has either loaded or failed to */
  private[map] def toMatcher(
    game: MapFile.State[Vector[Place]],
    wiki: MapFile.State[Vector[Place]]
  ): Option[PlaceMatcher] =
    Option.when(List(game, wiki).forall(file => file.toOption.nonEmpty || file.hasFailed))(
      PlaceMatcher(WikiPlaces.merge(game.toOption.getOrElse(Vector.empty), wiki.toOption.getOrElse(Vector.empty)))
    )

  /** What to say when no place matches */
  private[map] def whyNothing(game: MapFile.State[Vector[Place]], wiki: MapFile.State[Vector[Place]]): String = {
    val missing = List(game, wiki).filter(_.toOption.isEmpty)
    if (missing.isEmpty) "No place by that name"
    else if (missing.exists(file => file.isLoading || !file.hasFailed)) "Loading the places…"
    else if (missing.size == 1) "Some places couldn't be loaded"
    else "The places couldn't be loaded"
  }

  private def result(place: Place, index: Int, highlighted: Var[Int], atlas: Atlas, pick: Place => Unit): L.LI =
    L.li(
      L.cls(Styles.result),
      L.idAttr(optionID(index)),
      L.role("option"),
      L.cls(Styles.highlighted) <-- highlighted.signal.map(_ == index),
      L.aria.selected <-- highlighted.signal.map(_ == index),
      L.span(place.name),
      PointText.whereabouts(WorldPoint(place.x, place.y, place.plane), atlas).map(text => L.span(L.cls(Styles.note), text)).toList,
      // Before the input loses focus, which would close the list
      L.onMouseDown.preventDefault --> (_ => pick(place)),
      // Not on entering, which browsers also report when the list is drawn under a still pointer
      L.onMouseMove --> (_ => if (highlighted.now() != index) highlighted.set(index))
    )

  @js.native @JSImport("/styles/planning/map/placeSearch.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val search: String = js.native
    val input: String = js.native
    val results: String = js.native
    val result: String = js.native
    val highlighted: String = js.native
    val note: String = js.native
    val nothing: String = js.native
  }
}
