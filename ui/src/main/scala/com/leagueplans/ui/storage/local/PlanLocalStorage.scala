package com.leagueplans.ui.storage.local

import com.leagueplans.ui.storage.model.PlanID

/** What this browser remembers about one plan, in [[LocalStorage]]. Unlike the plan itself, none
  * of it is exported or shared. */
final class PlanLocalStorage(planID: PlanID) {
  import PlanLocalStorage.Key

  def get(key: Key): Option[String] =
    LocalStorage.get(key.of(planID))

  def set(key: Key, value: String): Unit =
    LocalStorage.set(key.of(planID), value)

  def remove(key: Key): Unit =
    LocalStorage.remove(key.of(planID))
}

object PlanLocalStorage {
  /** Every kind of data kept for a plan. Listing them all here means that forgetting a plan
    * forgets all of them. */
  enum Key(name: String) {
    /** The steps collapsed in the plan */
    case CollapsedSteps extends Key("collapsed-steps")
    /** The section last open beside the plan */
    case SelectedSection extends Key("selected-section")
    /** Whether the map's note about how to place steps has been dismissed */
    case MapIntroDismissed extends Key("map-intro-dismissed")

    // The plan comes first, so that each plan's keys sort together
    private[local] def of(planID: PlanID): String =
      s"$planID-$name"
  }

  /** Forgets everything kept for a plan, such as when the plan is deleted */
  def forget(planID: PlanID): Unit = {
    val storage = PlanLocalStorage(planID)
    Key.values.foreach(storage.remove)
  }

  /** Copies everything kept for a plan to another plan, such as a duplicate of it. Step IDs are
    * kept when a plan is copied, so the same steps are collapsed. */
  def copy(from: PlanID, to: PlanID): Unit = {
    val (source, target) = (PlanLocalStorage(from), PlanLocalStorage(to))
    Key.values.foreach(key => source.get(key).foreach(target.set(key, _)))
  }

  /** Moves everything kept for a plan to a new ID, such as when updating the plan to the latest
    * save format gives it a new ID */
  def move(from: PlanID, to: PlanID): Unit = {
    copy(from, to)
    forget(from)
  }
}
