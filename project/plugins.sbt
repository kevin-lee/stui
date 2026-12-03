addSbtPlugin("org.scala-js"       % "sbt-scalajs"              % "1.22.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")

addSbtPlugin("org.scala-native"   % "sbt-scala-native"              % "0.5.12")
addSbtPlugin("org.portable-scala" % "sbt-scala-native-crossproject" % "1.4.0")

addSbtPlugin("org.scalameta"   % "sbt-scalafmt"    % "2.6.2")
addSbtPlugin("ch.epfl.scala"   % "sbt-scalafix"    % "0.14.7")
addSbtPlugin("org.wartremover" % "sbt-wartremover" % "3.6.1")

addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")

val sbtDevOopsVersion     = "3.9.0"
addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % sbtDevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % sbtDevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-github"    % sbtDevOopsVersion)

addSbtPlugin("io.kevinlee" % "sbt-devoops-starter" % sbtDevOopsVersion)

addSbtPlugin("com.eed3si9n" % "sbt-salad-days" % "0.2.0")

addSbtPlugin("org.scoverage" % "sbt-scoverage" % "2.4.4")
