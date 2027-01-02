package com.leagueplans.ui.storage.worker

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.storage.model.errors.{DeletionError, FileSystemError, SubscriptionError, UpdateError}
import com.leagueplans.ui.storage.model.{CompletionUpdate, LamportTimestamp, PlanExport, PlanID, PlanList, Rename, StepUpdates}

object StorageProtocol {
  /** [[StepUpdates]], [[Plan.Settings]], [[Rename]] and [[CompletionUpdate]] as a type that the codec can derive */
  enum WireUpdate {
    case Steps(updates: StepUpdates)
    case Settings(settings: Plan.Settings)
    case Name(rename: Rename)
    case Ticks(update: CompletionUpdate)

    def toUnion: StepUpdates | Plan.Settings | Rename | CompletionUpdate =
      this match {
        case Steps(updates) => updates
        case Settings(settings) => settings
        case Name(rename) => rename
        case Ticks(update) => update
      }
  }

  object WireUpdate {
    def apply(update: StepUpdates | Plan.Settings | Rename | CompletionUpdate): WireUpdate =
      update match {
        case updates: StepUpdates => Steps(updates)
        case settings: Plan.Settings => Settings(settings)
        case rename: Rename => Name(rename)
        case update: CompletionUpdate => Ticks(update)
      }

    given Encoder[WireUpdate] = Encoder.derived
    given Decoder[WireUpdate] = Decoder.derived
  }

  sealed trait ToCoordinator

  object ToCoordinator {
    final case class ListPlans(requestID: Long) extends ToCoordinator

    final case class Create(
      requestID: Long,
      metadata: PlanMetadata,
      plan: Plan
    ) extends ToCoordinator

    final case class Fetch(requestID: Long, planID: PlanID, includeDamaged: Boolean) extends ToCoordinator

    object Update {
      def apply(
        planID: PlanID,
        lamport: LamportTimestamp,
        update: StepUpdates | Plan.Settings | Rename | CompletionUpdate
      ): Update =
        Update(planID, lamport, WireUpdate(update))
    }

    final case class Update(
      planID: PlanID,
      lamport: LamportTimestamp,
      update: WireUpdate
    ) extends ToCoordinator

    final case class Delete(requestID: Long, planID: PlanID) extends ToCoordinator

    final case class Subscribe(requestID: Long, planID: PlanID) extends ToCoordinator

    /** Asks the coordinator to abandon a [[Subscribe]]. This is handled as soon as it arrives,
      * rather than in turn, so that a slow read doesn't delay it. The subscribe request still gets a
      * reply: [[ToClient.SubscriptionFailed]] with [[SubscriptionError.Cancelled]] if the
      * cancellation was in time, or the outcome of the read if it wasn't. */
    final case class CancelSubscribe(requestID: Long) extends ToCoordinator

    final case class Unsubscribe(requestID: Long, planID: PlanID) extends ToCoordinator

    /** Names a lock that the tab holds for as long as it's open. Nothing else tells the coordinator
      * that a tab has gone, as a tab that's closed, or that crashes, can't send a last message. */
    final case class Connect(tabLock: String) extends ToCoordinator

    /** The tab has gone. The coordinator sends this to itself on the tab's behalf, once
      * everything the tab sent has had time to arrive. */
    case object Disconnect extends ToCoordinator

    given Encoder[ToCoordinator] = Encoder.derived
    given Decoder[ToCoordinator] = Decoder.derived
  }

  sealed trait ToClient

  object ToClient {
    /** Answers [[ToCoordinator.Connect]], naming a lock that the coordinator holds for as long as it
      * runs. Nothing else tells a tab that it has stopped, as it can't send a last message. */
    final case class Connected(coordinatorLock: String) extends ToClient

    final case class Plans(requestID: Long, plans: PlanList) extends ToClient
    final case class ListPlansFailed(requestID: Long, reason: FileSystemError) extends ToClient

    final case class CreateSucceeded(requestID: Long, planID: PlanID) extends ToClient
    final case class CreateFailed(requestID: Long, reason: FileSystemError) extends ToClient

    final case class FetchSucceeded(requestID: Long, planID: PlanID, plan: PlanExport) extends ToClient
    final case class FetchFailed(requestID: Long, planID: PlanID, reason: FileSystemError) extends ToClient

    final case class Subscription(requestID: Long, planID: PlanID, lamport: LamportTimestamp, plan: Plan) extends ToClient
    /** Sent while a subscription's plan is being read, until the reply to the request is sent */
    final case class SubscribeProgress(requestID: Long, stepsRead: Int, totalSteps: Int) extends ToClient
    final case class SubscriptionFailed(requestID: Long, planID: PlanID, reason: SubscriptionError) extends ToClient
    final case class SubscriptionTerminated(planID: PlanID) extends ToClient
    /** The plan was opened by another version of the app, which now owns it */
    final case class SubscriptionTakenOver(planID: PlanID) extends ToClient

    final case class Update(
      planID: PlanID,
      lamport: LamportTimestamp,
      update: WireUpdate
    ) extends ToClient

    final case class UpdateSucceeded(
      planID: PlanID,
      lamport: LamportTimestamp
    ) extends ToClient

    final case class UpdateFailed(
      planID: PlanID,
      lamport: LamportTimestamp,
      reason: UpdateError
    ) extends ToClient

    final case class DeleteSucceeded(requestID: Long, planID: PlanID) extends ToClient
    final case class DeleteFailed(requestID: Long, planID: PlanID, reason: DeletionError) extends ToClient

    given Encoder[ToClient] = Encoder.derived
    given Decoder[ToClient] = Decoder.derived
  }
}
