package com.leagueplans.uicommon.wrappers.opfs

import com.leagueplans.uicommon.facades.opfs.WorkerNavigator
import com.leagueplans.uicommon.wrappers.workers.WorkerScope

import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.typedarray.Int8Array

object FakeFileSystem {
  enum Outcome {
    case Succeed
    /** The operation is refused, with an exception of the given name */
    case Fail(exception: String)
    /** The app closes just before the operation, which never finishes */
    case Crash
  }

  private final class File(var name: String, var contents: Int8Array)

  private final class Directory(val name: String) {
    val directories = mutable.LinkedHashMap.empty[String, Directory]
    val files = mutable.LinkedHashMap.empty[String, File]
  }
}

/** Stands in for the browser's own objects, unlike [[MockDirectoryHandle]], so that the code that
  * uses them is tested too. Its files outlast the scopes it's opened from, as they do a browser
  * that's closed and opened again. */
final class FakeFileSystem {
  import FakeFileSystem.*

  private val root = Directory("")

  /** @param decide what happens to each operation, given its name and the file or directory it's on */
  def open(decide: (operation: String, name: String) => Outcome = (_, _) => Outcome.Succeed): WorkerScope =
    new WorkerScope {
      def navigator: WorkerNavigator = {
        val getDirectory: js.Function0[js.Promise[js.Any]] =
          () => attempt(decide, "getDirectory", "")(toHandle(root, decide))
        js.Dynamic.literal(storage = js.Dynamic.literal(getDirectory = getDirectory)).asInstanceOf[WorkerNavigator]
      }
    }

  /** Every file, by its path */
  def files: Map[String, Array[Byte]] = {
    def under(directory: Directory, path: String): Map[String, Array[Byte]] =
      directory.files.map((name, file) => s"$path/$name" -> file.contents.toArray).toMap ++
        directory.directories.flatMap((name, child) => under(child, s"$path/$name"))
    under(root, "")
  }

  /** Changes a file's contents, by its path */
  def damage(path: String)(change: Array[Byte] => Array[Byte]): Unit = {
    val (directory, name) = locate(path)
    val file = directory.files(name)
    file.contents = Int8Array.of(change(file.contents.toArray)*)
  }

  /** Adds a file to a directory that exists, by its path, as if the browser had made it */
  def add(path: String, contents: Array[Byte]): Unit = {
    val (directory, name) = locate(path)
    directory.files += name -> File(name, Int8Array.of(contents*))
  }

  /** The directory that a file is in, and the file's name */
  private def locate(path: String): (Directory, String) = {
    val parts = path.split('/').toList.filter(_.nonEmpty)
    (parts.init.foldLeft(root)((directory, name) => directory.directories(name)), parts.last)
  }

  private def attempt[T](decide: (String, String) => Outcome, operation: String, name: String)(
    f: => js.Promise[T] | T
  ): js.Promise[T] =
    decide(operation, name) match {
      case Outcome.Succeed =>
        js.Promise.resolve[Unit](()).`then`[T](_ => f.asInstanceOf[T | js.Thenable[T]])
      case Outcome.Fail(exception) => fail(exception)
      case Outcome.Crash => new js.Promise[T]((_, _) => ())
    }

  private def fail[T](exception: String): js.Promise[T] =
    js.Promise.reject(js.Dynamic.newInstance(js.Dynamic.global.DOMException)(s"Fake $exception", exception))

  /** As Safari does. Files are only ever renamed, so it doesn't matter which directory is given. */
  private def refuseNewNameAlone(): js.Promise[Unit] =
    js.Promise.reject(js.Dynamic.newInstance(js.Dynamic.global.TypeError)("Not enough arguments"))

  private def toHandle(directory: Directory, decide: (String, String) => Outcome): js.Any = {
    val values: js.Function0[js.Any] = () => {
      val entries =
        directory.directories.values.map(toHandle(_, decide)).toList ++ directory.files.values.map(toHandle(_, directory, decide))
      val iterator = entries.iterator
      val next: js.Function0[js.Promise[js.Any]] = () =>
        js.Promise.resolve[js.Any](
          if (iterator.hasNext) js.Dynamic.literal(done = false, value = iterator.next())
          else js.Dynamic.literal(done = true)
        )
      js.Dynamic.literal(next = next)
    }

    val getDirectoryHandle: js.Function2[String, js.UndefOr[js.Dynamic], js.Promise[js.Any]] = (name, options) =>
      attempt(decide, "getDirectoryHandle", name)(directory.directories.get(name) match {
        case Some(child) => toHandle(child, decide)
        case None if creates(options) =>
          val child = Directory(name)
          directory.directories += name -> child
          toHandle(child, decide)
        case None => fail[js.Any]("NotFoundError")
      })

    val getFileHandle: js.Function2[String, js.UndefOr[js.Dynamic], js.Promise[js.Any]] = (name, options) =>
      attempt(decide, "getFileHandle", name)(directory.files.get(name) match {
        case Some(file) => toHandle(file, directory, decide)
        case None if creates(options) =>
          val file = File(name, new Int8Array(0))
          directory.files += name -> file
          toHandle(file, directory, decide)
        case None => fail[js.Any]("NotFoundError")
      })

    val removeEntry: js.Function2[String, js.UndefOr[js.Dynamic], js.Promise[Unit]] = (name, _) =>
      attempt(decide, "removeEntry", name)(
        if (directory.files.remove(name).nonEmpty || directory.directories.remove(name).nonEmpty) ()
        else fail[Unit]("NotFoundError")
      )

    js.Dynamic.literal(
      kind = "directory",
      name = directory.name,
      values = values,
      getDirectoryHandle = getDirectoryHandle,
      getFileHandle = getFileHandle,
      removeEntry = removeEntry
    )
  }

  private def creates(options: js.UndefOr[js.Dynamic]): Boolean =
    options.exists(_.create.asInstanceOf[js.UndefOr[Boolean]].contains(true))

  private def toHandle(file: File, directory: Directory, decide: (String, String) => Outcome): js.Any = {
    def ifPresent[T](f: => T): js.Promise[T] | T =
      if (directory.files.get(file.name).contains(file)) f else fail[T]("NotFoundError")

    val getFile: js.Function0[js.Promise[js.Any]] = () =>
      attempt(decide, "getFile", file.name)(ifPresent[js.Any] {
        val contents = file.contents
        val arrayBuffer: js.Function0[js.Promise[js.Any]] = () => js.Promise.resolve[js.Any](contents.buffer)
        js.Dynamic.literal(arrayBuffer = arrayBuffer)
      })

    val move: js.Function2[js.Any, js.UndefOr[String], js.Promise[Unit]] = (_, maybeNewName) =>
      maybeNewName.fold(refuseNewNameAlone())(newName =>
        attempt(decide, "move", file.name)(ifPresent[Unit] {
          directory.files -= file.name
          file.name = newName
          directory.files += newName -> file
        })
      )

    val createWritable: js.Function1[js.Any, js.Promise[js.Any]] = _ =>
      attempt(decide, "createWritable", file.name)(ifPresent[js.Any] {
        var written = new Int8Array(0)
        val write: js.Function1[Int8Array, js.Promise[Unit]] = data =>
          attempt(decide, "write", file.name) { written = new Int8Array(data) }
        val close: js.Function0[js.Promise[Unit]] = () =>
          attempt(decide, "close", file.name) { file.contents = written }
        val abort: js.Function0[js.Promise[Unit]] = () => js.Promise.resolve[Unit](())
        js.Dynamic.literal(write = write, close = close, abort = abort)
      })

    js.Dynamic.literal(kind = "file", name = file.name, getFile = getFile, move = move, createWritable = createWritable)
  }
}
