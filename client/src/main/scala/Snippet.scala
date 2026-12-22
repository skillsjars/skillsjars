/** A SkillsJar's dependency snippet for a build tool (`BuildTool.param`), as the server's `UI.snippetText` writes it. */
object Snippet:

  def text(buildTool: String, groupId: String, artifactId: String, version: String): String =
    buildTool match
      case "maven" =>
        "<dependency>\n    <groupId>" + groupId + "</groupId>\n    <artifactId>" + artifactId +
          "</artifactId>\n    <version>" + version + "</version>\n</dependency>"
      case "gradle" =>
        "runtimeOnly(\"" + groupId + ":" + artifactId + ":" + version + "\")"
      case _ =>
        "\"" + groupId + "\" % \"" + artifactId + "\" % \"" + version + "\""
