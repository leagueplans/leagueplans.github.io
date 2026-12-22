package com.leagueplans.ui.projection.calculation

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Repetitions, StopCondition}
import com.leagueplans.ui.projection.calculation.loops.{LoopContext, Shortfalls, StopConditions}
import com.leagueplans.ui.projection.model.{LoopRun, StepTiming}
import com.leagueplans.uicommon.utils.scala.DurationOps.{safeAdd, safeMul}
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.collection.mutable
import scala.concurrent.Future
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

private[calculation] object ForestFolder {
  type Iteration[ID, T] = (id: ID, value: T, reps: Int)

  val loopCap: Int = Repetitions.cap

  /** What the folder needs to play steps that repeat until a condition is met, and to time them */
  trait Looping[T, Acc] {
    def repetitions(value: T): Repetitions

    /** How long a value's own part takes, or None if it takes no time */
    def duration(value: T): Option[Duration]

    def context(acc: Acc, shortfalls: Shortfalls): LoopContext

    /** The items that playing a value's own part `reps` times from `acc` would try to take but
      * not find */
    def shortfalls(acc: Acc, value: T, reps: Int): Shortfalls
  }

  /** @param loops each pass of each step that repeats until a condition is met, in the order
    *              they were played
    * @param loopPlaces where each of those passes was played: the steps it was part of, outermost
    *                   first, with the repetition each was on
    * @param timings when each step happens and how long it takes, apart from whether it's inside a
    *                loop, which isn't worked out here
    * @param elapsed how far into the plan the fold ended
    */
  final case class Result[ID, Acc](
    acc: Acc,
    loops: Map[ID, Vector[LoopRun]],
    loopPlaces: Map[ID, Vector[List[(ID, Int)]]],
    timings: Map[ID, StepTiming],
    elapsed: Option[Duration]
  )

  /** Folds over every repetition of every step, depth first.
    *
    * A step with a fixed number of repetitions plays its own part and then its substeps, that many
    * times. A step that repeats until a condition is met does the same, checking the condition
    * after each whole repetition. A repetition that would take a condition asking to stop before
    * it's passed past its threshold is played and then thrown away, along with anything found
    * while playing it.
    *
    * Steps are timed as they're played. A step that's never played, because it's inside one that
    * plays no repetitions, is timed as if it were played once.
    *
    * @param elapsed how far into the plan the fold starts
    * @param withholdLastRepOf a step whose last repetition is left out of the result, which is
    *                          then the fold as it was before that repetition. For a fixed number
    *                          of repetitions, give the step one fewer instead.
    * @param checkpoints progress kept from folds of earlier versions of the forest, to pick up from.
    *                    Everything but the forest and the signal has to be the same as for those.
    */
  def foldLeftAsync[T, ID, Acc](
    forest: Forest[ID, T],
    initialAcc: Acc,
    signal: dom.AbortSignal,
    looping: Looping[T, Acc],
    elapsed: Option[Duration] = None,
    withholdLastRepOf: Option[ID] = None,
    yieldInterval: Int = 500,
    checkpoints: Option[Checkpoints[T, ID, Acc]] = None
  )(f: (Acc, T, Int) => Acc): Future[Option[Result[ID, Acc]]] = catchingEarly {
    val recorder = checkpoints.map(_.startOn(forest))
    val runner = Runner(forest, looping, withholdLastRepOf, yieldInterval, recorder, f)
    val (from, remaining) = recorder.flatMap(runner.resumeFrom).getOrElse((
      State[ID, Acc](initialAcc, Map.empty, List.empty, elapsed, List.empty, Map.empty, Map.empty),
      forest.roots.flatMap(runner.framesFor)
    ))
    runner.run(from, remaining, signal).map(_.map(state =>
      Result(state.acc, state.loops, state.loopPlaces, state.timings, state.elapsed)
    ))
  }

  /** A fold over steps that only ever repeat a fixed number of times, and take no time */
  def foldLeftAsync[T, ID, Acc](
    forest: Forest[ID, Iteration[ID, T]],
    initialAcc: Acc,
    initialRemaining: List[Iteration[ID, T]],
    signal: dom.AbortSignal,
    yieldInterval: Int
  )(f: (Acc, T, Int) => Acc): Future[Option[Acc]] = catchingEarly {
    val looping = new Looping[Iteration[ID, T], Acc] {
      def repetitions(value: Iteration[ID, T]): Repetitions = Repetitions.Fixed(value.reps)
      def duration(value: Iteration[ID, T]): Option[Duration] = None
      def context(acc: Acc, shortfalls: Shortfalls): LoopContext =
        throw IllegalStateException("A fixed number of repetitions has no condition to check")
      def shortfalls(acc: Acc, value: Iteration[ID, T], reps: Int): Shortfalls = Shortfalls.none
    }
    val runner = Runner[Iteration[ID, T], ID, Acc](forest, looping, None, yieldInterval, None, (acc, it, n) => f(acc, it.value, n))
    val remaining = initialRemaining.flatMap(it => runner.framesFor(it.id, it, Repetitions.Fixed(it.reps)))
    val initialState = State[ID, Acc](initialAcc, Map.empty, List.empty, None, List.empty, Map.empty, Map.empty)
    runner.run(initialState, remaining, signal).map(_.map(_.acc))
  }

  /** A fold plays its first steps straight away, before there's a future to fail. Anything thrown by
    * then becomes a failed future too, so that callers only have one kind of failure to handle. */
  private def catchingEarly[A](fold: => Future[A]): Future[A] =
    try fold catch { case NonFatal(error) => Future.failed(error) }

  /** A pass of a step that has started and not yet finished
    *
    * @param start when the pass started
    * @param taken how long the pass has taken so far
    * @param firstRep how long the pass's first repetition took, once it has finished
    * @param rep the repetition the pass is on, counting from 1, for a step with substeps
    */
  private final case class Open[ID](
    id: ID,
    start: Option[Duration],
    taken: Option[Duration],
    firstRep: Option[Option[Duration]],
    rep: Int = 0
  )

  /** @param tallies the items that each repetition in progress has tried to take but not found,
    *                innermost first, alongside whether its condition needs them
    * @param elapsed how far into the plan the fold is, outside of any open pass
    * @param open the passes in progress, innermost first
    * @param loopPlaces where each pass in [[loops]] was played
    */
  private final case class State[ID, Acc](
    acc: Acc,
    loops: Map[ID, Vector[LoopRun]],
    tallies: List[(Boolean, Shortfalls)],
    elapsed: Option[Duration],
    open: List[Open[ID]],
    timings: Map[ID, StepTiming],
    loopPlaces: Map[ID, Vector[List[(ID, Int)]]]
  ) {
    /** Records a pass of the step whose pass is the innermost one open */
    def record(id: ID, run: LoopRun): State[ID, Acc] = {
      val place = open.drop(1).reverse.map(pass => (pass.id, pass.rep))
      copy(
        loops = loops.updated(id, loops.getOrElse(id, Vector.empty) :+ run),
        loopPlaces = loopPlaces.updated(id, loopPlaces.getOrElse(id, Vector.empty) :+ place)
      )
    }

    /** Moves the innermost open pass on to a repetition */
    def onRep(rep: Int): State[ID, Acc] =
      copy(open = open match {
        case pass :: outer => pass.copy(rep = rep) :: outer
        case Nil => Nil
      })

    /** How far into the plan the fold is */
    def now: Option[Duration] =
      open.headOption.fold(elapsed)(pass => add(pass.start, pass.taken))
  }

  private def add(a: Option[Duration], b: Option[Duration]): Option[Duration] =
    (a, b) match {
      case (Some(x), Some(y)) => Some(x.safeAdd(y))
      case (x, None) => x
      case (None, y) => y
    }

  private enum Frame[ID, T, Acc] {
    /** Starts a pass of a step */
    case Enter(id: ID)
    /** Plays a step a fixed number more times, having played it `played` times in this pass */
    case Visit(id: ID, value: T, reps: Int, played: Int)
    /** Starts a step that repeats until a condition is met */
    case StartLoop(id: ID, value: T, condition: StopCondition, max: Option[Int])
    /** Decides whether a step that repeats until a condition is met plays again, once the
      * repetition after `completed` repetitions has been played
      *
      * @param before the state before that repetition
      * @param beforeShortfalls what the repetition before that one tried to take but didn't find
      * @param lastBefore the state before the last repetition, if one's been kept
      */
    case CheckRep(
      id: ID,
      value: T,
      condition: StopCondition,
      max: Option[Int],
      completed: Int,
      before: State[ID, Acc],
      beforeShortfalls: Shortfalls,
      lastBefore: Option[State[ID, Acc]],
      passedOn: List[LoopRun.Passed]
    )
    /** Marks the end of the first repetition of the innermost open pass */
    case FirstRepDone()
    /** Finishes a pass of a step */
    case Exit(id: ID, value: T, repetitions: Repetitions)
  }

  object Checkpoints {
    /** The most to keep. Past this, every other one is dropped, and they're saved half as often. */
    val limit: Int = 32

    private[ForestFolder] val initialSpacing: Int = 50

    /** A fold's progress, either as it was about to start a step, or once it had finished
      *
      * Only taken outside of any repetition, so everything before the step has been played, and
      * nothing after it has.
      *
      * @param next the step the fold was about to start, or None if it had finished
      * @param started how many of the substeps of each open pass had been started, innermost first,
      *                and then how many of the top-level steps had
      * @param timed whether each open pass's step takes any time, innermost first
      * @param played how many repetitions had been played
      */
    private[ForestFolder] final case class Checkpoint[ID, Acc](
      state: State[ID, Acc],
      next: Option[ID],
      started: List[Int],
      timed: List[Boolean],
      played: Long
    )

    /** Saves the progress of one fold */
    private[ForestFolder] final class Recorder[T, ID, Acc](owner: Checkpoints[T, ID, Acc]) {
      private var played = 0L
      private var lastSaved = 0L

      /** Latest first */
      def saved: Iterator[Checkpoint[ID, Acc]] =
        owner.saved.reverseIterator

      /** Forgets the progress after a checkpoint, or all of it */
      def rewindTo(maybeCheckpoint: Option[Checkpoint[ID, Acc]]): Unit = {
        owner.saved = maybeCheckpoint.fold(Vector.empty)(checkpoint => owner.saved.takeWhile(_ ne checkpoint) :+ checkpoint)
        played = maybeCheckpoint.fold(0L)(_.played)
        lastSaved = owner.saved.reverseIterator.find(_.next.nonEmpty).fold(0L)(_.played)
      }

      def play(reps: Int): Unit =
        played += reps

      def isDue: Boolean =
        played - lastSaved >= owner.spacing

      def save(state: State[ID, Acc], next: Option[ID], started: List[Int], timed: List[Boolean]): Unit =
        // A newer fold could have started, if this one hasn't noticed yet that it's been aborted
        if (owner.current.contains(this)) {
          val checkpoint = Checkpoint(state, next, started, timed, played)
          // Where the fold finished is only worth keeping until it finishes somewhere else
          owner.saved = owner.saved.filter(_.next.nonEmpty) :+ checkpoint
          if (next.nonEmpty) lastSaved = played
          if (owner.saved.size > limit) {
            owner.saved = owner.saved.zipWithIndex.collect { case (kept, i) if i % 2 == 0 => kept }
            owner.spacing *= 2
          }
        }
    }
  }

  /** Progress through a fold, kept at points along the way, so that folding the forest again after a
    * change can start from just before the change instead of from the beginning.
    *
    * Checkpoints share most of their contents with each other, so they take much less memory than
    * their number suggests.
    *
    * @param isSame whether folding over two versions of a value comes to the same thing
    */
  final class Checkpoints[T, ID, Acc](isSame: (T, T) => Boolean) {
    import Checkpoints.{Checkpoint, Recorder}

    private var forest = Forest.empty[ID, T]
    private var saved = Vector.empty[Checkpoint[ID, Acc]]
    private var spacing = Checkpoints.initialSpacing
    private var current = Option.empty[Recorder[T, ID, Acc]]

    /** How many checkpoints there are */
    def size: Int =
      saved.size

    /** Keeps the checkpoints that hold for a new version of the forest, and records a fold over it */
    private[ForestFolder] def startOn(updated: Forest[ID, T]): Recorder[T, ID, Acc] = {
      saved = stillValid(updated)
      forest = updated
      val recorder = Recorder(this)
      current = Some(recorder)
      recorder
    }

    /** Walks through both versions of the forest until they differ. A checkpoint reached before
      * then only depends on what they share. */
    private def stillValid(updated: Forest[ID, T]): Vector[Checkpoint[ID, Acc]] = {
      val before = walk(forest)
      val after = walk(updated)
      var remaining = saved
      var valid = Vector.empty[Checkpoint[ID, Acc]]
      var same = true

      while (same && remaining.nonEmpty) {
        val maybeEvent = before.nextOption()
        val reached = maybeEvent match {
          case Some((id, entering)) => entering && remaining.head.next.contains(id)
          case None => remaining.head.next.isEmpty
        }
        if (reached) {
          valid = valid :+ remaining.head
          remaining = remaining.tail
        }
        same = maybeEvent.exists { case (id, entering) =>
          after.nextOption().contains((id, entering)) && (!entering || isSame(forest.nodes(id), updated.nodes(id)))
        }
      }
      valid
    }

    /** Every step as it's entered and left, depth first. Leaves out missing steps, as the fold does. */
    private def walk(forest: Forest[ID, T]): Iterator[(ID, Boolean)] =
      Iterator.unfold(forest.roots.filter(forest.contains).map((_, true))) {
        case Nil => None
        case (event @ (id, true)) :: rest =>
          Some((event, forest.toChildren.getOrElse(id, List.empty).filter(forest.contains).map((_, true)) ++ ((id, false) :: rest)))
        case event :: rest =>
          Some((event, rest))
      }
  }

  private final class Runner[T, ID, Acc](
    forest: Forest[ID, T],
    looping: Looping[T, Acc],
    withholdLastRepOf: Option[ID],
    yieldInterval: Int,
    recorder: Option[Checkpoints.Recorder[T, ID, Acc]],
    f: (Acc, T, Int) => Acc
  ) {
    def framesFor(id: ID): List[Frame[ID, T, Acc]] =
      forest.get(id).toList.flatMap(value => framesFor(id, value, looping.repetitions(value)))

    def framesFor(id: ID, value: T, repetitions: Repetitions): List[Frame[ID, T, Acc]] = {
      val main = repetitions match {
        case Repetitions.Fixed(count) => Frame.Visit[ID, T, Acc](id, value, count, played = 0)
        case Repetitions.Until(condition, max) => Frame.StartLoop[ID, T, Acc](id, value, condition, max)
      }
      List(Frame.Enter(id), main, Frame.Exit(id, value, repetitions))
    }

    private def childIDs(id: ID): List[ID] =
      forest.toChildren.getOrElse(id, List.empty).filter(forest.nodes.contains)

    private lazy val rootIDs: List[ID] =
      forest.roots.filter(forest.nodes.contains)

    /** Saves the fold's progress when it's due, unless the fold is part-way through a step that
      * repeats */
    private def maybeSave(state: State[ID, Acc], next: Option[ID]): Unit =
      recorder.filter(recorder => next.isEmpty || recorder.isDue).foreach { recorder =>
        if (state.tallies.isEmpty && state.open.forall(pass => forest.get(pass.id).exists(playsOnce)))
          recorder.save(state, next, startedBefore(state, next), state.open.map(pass => timed(pass.id)))
      }

    private def playsOnce(value: T): Boolean =
      looping.repetitions(value) == Repetitions.once

    private def startedBefore(state: State[ID, Acc], next: Option[ID]): List[Int] =
      next match {
        case None =>
          List(rootIDs.size)
        case Some(id) =>
          val path = state.open.map(_.id)
          val siblings = path.map(childIDs) :+ rootIDs
          // The step about to start hasn't been started, but the open passes have
          siblings.head.indexOf(id) :: siblings.tail.zip(path).map((ids, open) => ids.indexOf(open) + 1)
      }

    /** The latest progress to carry on from, along with what's left to play after it */
    def resumeFrom(recorder: Checkpoints.Recorder[T, ID, Acc]): Option[(State[ID, Acc], List[Frame[ID, T, Acc]])] = {
      val maybeCheckpoint = recorder.saved.find(checkpoint =>
        // The plan's clock starts with the first step that has anything in it that takes time, which
        // for a step that's still open can be after the checkpoint
        checkpoint.state.elapsed.nonEmpty || checkpoint.state.open.map(pass => timed(pass.id)) == checkpoint.timed
      )
      recorder.rewindTo(maybeCheckpoint)
      maybeCheckpoint.map { checkpoint =>
        val path = checkpoint.state.open.map(_.id)
        val restOfOpen = path.zip(checkpoint.started).flatMap((id, started) =>
          childIDs(id).drop(started).flatMap(framesFor) ++
            (Frame.FirstRepDone[ID, T, Acc]() :: forest.get(id).toList.map(value => Frame.Exit[ID, T, Acc](id, value, looping.repetitions(value))))
        )
        (checkpoint.state, restOfOpen ++ rootIDs.drop(checkpoint.started.last).flatMap(framesFor))
      }
    }

    // How long a step's repetition would take with every step played as many times as it says,
    // and a step that repeats until a condition is met played once
    private val perRepCache = mutable.Map.empty[ID, Option[Duration]]

    private def perRep(id: ID): Option[Duration] =
      perRepCache.getOrElseUpdate(id,
        childIDs(id).foldLeft(forest.get(id).flatMap(looping.duration))((acc, child) => add(acc, perPass(child)))
      )

    private def perPass(id: ID): Option[Duration] =
      forest.get(id).flatMap(value => perRep(id).map(_.safeMul(looping.repetitions(value).assumed)))

    /** Whether anything in the step takes time */
    private def timed(id: ID): Boolean =
      perRep(id).isDefined

    def run(
      initialState: State[ID, Acc],
      initialRemaining: List[Frame[ID, T, Acc]],
      signal: dom.AbortSignal
    ): Future[Option[State[ID, Acc]]] = {
      var state = initialState
      var remaining = initialRemaining
      var repsUntilYield = yieldInterval

      while (remaining.nonEmpty && repsUntilYield > 0 && !signal.aborted) {
        val (h, t) = (remaining.head, remaining.tail)
        val repsBefore = repsUntilYield
        h match {
          case Frame.Enter(id) =>
            maybeSave(state, next = Some(id))
            state = enter(state, id)
            remaining = t

          case Frame.Visit(_, _, reps, _) if reps <= 0 =>
            remaining = t

          case Frame.Visit(id, value, reps, played) =>
            val children = childIDs(id)
            if (children.isEmpty) {
              // At least two of several, so that `f` can always tell that a value repeats
              val batch = math.min(reps, math.max(repsUntilYield, 2))
              state = play(state, value, batch)
              if (played == 0) state = firstRepDone(state, looping.duration(value))
              remaining = if (batch < reps) Frame.Visit(id, value, reps - batch, played + batch) +: t else t
              repsUntilYield -= batch
            } else {
              state = play(state.onRep(played + 1), value, 1)
              val marker = Option.when(played == 0)(Frame.FirstRepDone[ID, T, Acc]()).toList
              remaining = children.flatMap(framesFor) ++ marker ++ (Frame.Visit(id, value, reps - 1, played + 1) +: t)
              repsUntilYield -= 1
            }

          case Frame.StartLoop(id, value, condition, max) =>
            val limit = max.fold(loopCap)(math.min(_, loopCap))
            val context = contextOf(state, Shortfalls.none)
            if (StopConditions.met(condition, context)) {
              state = state.record(id, LoopRun(0, LoopRun.Outcome.AlreadyMet(StopConditions.metLeaves(condition, context)), List.empty))
              remaining = t
            } else if (limit <= 0) {
              state = state.record(id, LoopRun(0, LoopRun.Outcome.ReachedMax(limit), List.empty))
              remaining = t
            } else {
              val check = Frame.CheckRep(id, value, condition, max, 0, state, Shortfalls.none, None, List.empty)
              val (started, body) = startRep(state.onRep(1), id, value, condition, first = true)
              state = started
              remaining = body ++ (check +: t)
              repsUntilYield -= 1
            }

          case check @ Frame.CheckRep(_, _, _, _, _, _, _, _, _) =>
            val (updated, next) = decide(state, check)
            state = updated
            remaining = next ++ t
            repsUntilYield -= 1

          case Frame.FirstRepDone() =>
            state = firstRepDone(state, state.open.head.taken)
            remaining = t

          case Frame.Exit(id, value, repetitions) =>
            state = exit(state, id, value, repetitions)
            remaining = t
        }
        recorder.foreach(_.play(repsBefore - repsUntilYield))
      }

      if (signal.aborted) Future.successful(None)
      else if (remaining.isEmpty) {
        maybeSave(state, next = None)
        Future.successful(Some(state))
      }
      else Future.unit.flatMap(_ => run(state, remaining, signal))
    }

    /** Plays a step's own part, adding anything it can't find to the repetition in progress */
    private def play(state: State[ID, Acc], value: T, reps: Int): State[ID, Acc] = {
      val tallies = state.tallies match {
        case (needed, tally) :: outer if (needed :: outer.map(_._1)).contains(true) =>
          (needed, Shortfalls.combine(tally, looping.shortfalls(state.acc, value, reps))) :: outer
        case other =>
          other
      }
      val open = state.open match {
        case pass :: outer => pass.copy(taken = add(pass.taken, looping.duration(value).map(_.safeMul(reps)))) :: outer
        case Nil => Nil
      }
      state.copy(acc = f(state.acc, value, reps), tallies = tallies, open = open)
    }

    /** Plays the step's own part for a new repetition, returning the frames for the rest of it */
    private def startRep(
      state: State[ID, Acc],
      id: ID,
      value: T,
      condition: StopCondition,
      first: Boolean
    ): (State[ID, Acc], List[Frame[ID, T, Acc]]) = {
      val needsShortfalls = StopConditions.leaves(condition).exists(_.isInstanceOf[StopCondition.ItemCount])
      val withTally = state.copy(tallies = (needsShortfalls, Shortfalls.none) :: state.tallies)
      val marker = Option.when(first)(Frame.FirstRepDone[ID, T, Acc]()).toList
      (play(withTally, value, 1), childIDs(id).flatMap(framesFor) ++ marker)
    }

    private def decide(
      state: State[ID, Acc],
      check: Frame.CheckRep[ID, T, Acc]
    ): (State[ID, Acc], List[Frame[ID, T, Acc]]) = {
      import check.*
      val (tally, outerTallies) = (state.tallies.head._2, state.tallies.tail)
      val beforeContext = contextOf(before, beforeShortfalls)
      val afterContext = contextOf(state, tally)
      val passing = StopConditions.passed(condition, beforeContext, afterContext)

      if (StopConditions.metBefore(condition, beforeContext, afterContext)) {
        // The repetition goes past a condition that asks to stop before it does, and so is thrown away
        val run = LoopRun(completed, LoopRun.Outcome.StoppedBefore(passing), passedOn)
        val kept = if (withholdLastRepOf.contains(id)) lastBefore.getOrElse(before) else before
        (kept.record(id, run), List.empty)
      } else {
        val reps = completed + 1
        val updatedPassedOn = if (passing.isEmpty) passedOn else passedOn :+ LoopRun.Passed(reps, passing)
        val accepted = state.copy(tallies = outerTallies match {
          case (needed, outer) :: rest => (needed, Shortfalls.combine(outer, tally)) :: rest
          case Nil => Nil
        })

        lazy val estimate = StopConditions.estimate(condition, beforeContext, afterContext)
        val maybeOutcome =
          if (StopConditions.met(condition, afterContext)) Some(LoopRun.Outcome.Met(StopConditions.metLeaves(condition, afterContext)))
          else if (max.exists(reps >= _)) max.map(LoopRun.Outcome.ReachedMax(_))
          else if (reps >= loopCap) Some(LoopRun.Outcome.ReachedCap(loopCap))
          else if (!StopConditions.progressed(condition, beforeContext, afterContext)) Some(LoopRun.Outcome.NoProgress)
          // A step with a lower limit of its own stops there, however slow it is
          else if (max.exists(_ < loopCap)) None
          else estimate.filter(reps + _ > loopCap).map(e => LoopRun.Outcome.TooSlow(reps + e))

        maybeOutcome match {
          case Some(outcome) =>
            val run = LoopRun(reps, outcome, updatedPassedOn)
            val kept = if (withholdLastRepOf.contains(id)) before else accepted
            (kept.record(id, run), List.empty)

          case None =>
            val nextCheck = Frame.CheckRep(id, value, condition, max, reps, accepted, tally, Some(before), updatedPassedOn)
            val (started, body) = startRep(accepted.onRep(reps + 1), id, value, condition, first = false)
            (started, body :+ nextCheck)
        }
      }
    }

    /** For the step that repeats, whose pass is the innermost one open */
    private def contextOf(state: State[ID, Acc], shortfalls: Shortfalls): LoopContext = {
      val now = state.now.getOrElse(Duration.Zero)
      val stepStart = state.open.headOption.flatMap(_.start).getOrElse(Duration.Zero)
      looping.context(state.acc, shortfalls).copy(inStep = now - stepStart, inPlan = now)
    }

    private def enter(state: State[ID, Acc], id: ID): State[ID, Acc] = {
      val start = state.now.orElse(Option.when(timed(id))(Duration.Zero))
      state.copy(open = Open(id, start, taken = None, firstRep = None) :: state.open)
    }

    private def firstRepDone(state: State[ID, Acc], taken: Option[Duration]): State[ID, Acc] =
      state.open match {
        case pass :: outer if pass.firstRep.isEmpty => state.copy(open = pass.copy(firstRep = Some(taken)) :: outer)
        case _ => state
      }

    private def exit(state: State[ID, Acc], id: ID, value: T, repetitions: Repetitions): State[ID, Acc] = {
      val (pass, outer) = (state.open.head, state.open.tail)
      val reps = repetitions match {
        case Repetitions.Fixed(count) => math.max(count, 0)
        case Repetitions.Until(_, _) => state.loops.get(id).flatMap(_.lastOption).fold(0)(_.reps)
      }
      val duration = Option.when(timed(id))(pass.taken.getOrElse(Duration.Zero))
      val finish = add(pass.start, duration)

      val timing = state.timings.get(id) match {
        case None =>
          val firstRep = pass.firstRep.filter(_ => reps > 0).map(taken =>
            Option.when(timed(id))(taken.getOrElse(Duration.Zero))
          )
          StepTiming(pass.start, firstRep.getOrElse(perRep(id)), duration, duration, reps, insideLoop = false)
        case Some(existing) =>
          existing.copy(total = add(existing.total, duration), totalReps = existing.totalReps + reps)
      }
      val timings = state.timings.updated(id, timing)

      // The substeps of a pass with no repetitions aren't played, but are still timed for one
      val withUnplayed =
        if (reps == 0) timeUnplayed(childIDs(id), add(pass.start, looping.duration(value)), timings)
        else timings

      outer match {
        case parent :: rest =>
          state.copy(open = parent.copy(taken = add(parent.taken, duration)) :: rest, timings = withUnplayed)
        case Nil =>
          state.copy(open = Nil, elapsed = finish, timings = withUnplayed)
      }
    }

    private def timeUnplayed(
      ids: List[ID],
      running: Option[Duration],
      timings: Map[ID, StepTiming]
    ): Map[ID, StepTiming] =
      ids.foldLeft((running, timings)) { case ((running, timings), id) =>
        val start = running.orElse(Option.when(timed(id))(Duration.Zero))
        val firstPass = perPass(id)
        val withStep =
          if (timings.contains(id)) timings
          else timings.updated(id, StepTiming(start, perRep(id), firstPass, firstPass.map(_ => Duration.Zero), 0, insideLoop = false))
        val childrenStart = add(start, forest.get(id).flatMap(looping.duration))
        (add(start, firstPass), timeUnplayed(childIDs(id), childrenStart, withStep))
      }._2
  }
}
