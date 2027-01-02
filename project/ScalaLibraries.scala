import sbt.*
import sbt.Keys.moduleID
import sjsonnew.BasicJsonProtocol.*
import sjsonnew.support.scalajson.unsafe.{CompactPrinter, Converter}

/** The libraries that the app is linked with, for its build to publish their licences */
object ScalaLibraries {
  /** Writes each library's name, such as `com.raquo:laminar`, its version, and its licence */
  def write(classpath: Def.Classpath, resolved: UpdateReport, output: File): Unit = {
    val licences =
      resolved.configurations.flatMap(_.modules)
        .map(report => (report.module.organization, report.module.name) -> report.licenses.map(_._1).mkString(", "))
        .toMap

    val libraries =
      classpath.map(jar =>
        jar.get(moduleID.key) match {
          case Some(module) =>
            Map(
              "name" -> s"${module.organization}:${withoutPlatform(module.name)}",
              "version" -> module.revision,
              "licence" -> licences.getOrElse((module.organization, module.name), "")
            )
          // A file in a `lib` folder rather than a dependency
          case None => Map("name" -> jar.data.getName, "version" -> "", "licence" -> "")
        }
      )

    // Scala's own library is there twice, as the one for the JVM comes along with the one for Scala.js
    IO.write(output, CompactPrinter(Converter.toJsonUnsafe(libraries.distinct.toList)))
  }

  /** Drops what it was compiled for, such as `_sjs1_3` */
  private def withoutPlatform(name: String): String =
    name.replaceFirst("(_sjs1)?_(2\\.13|3)$", "")
}
