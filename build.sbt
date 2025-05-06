ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.6.4"

lazy val root = (project in file("."))
  .settings(
    name := "Scala-ML"
  )
resolvers ++= Seq(
  Resolver.sonatypeRepo("releases"),
  Resolver.sonatypeRepo("snapshots")
)
javaOptions ++= Seq(
  "-Xms2048m",
  "-Xmx4096m",
  "-XX:MaxMetaspaceSize=512m"
)

scalacOptions ++= Seq("-Xmax-inlines", "32")
//libraryDependencies ++= Seq("org.typelevel" %% "shapeless3-deriving" % "3.4.0")
libraryDependencies += "org.jfree" % "jfreechart" % "1.5.5" % "compile"
libraryDependencies += "com.aparapi" % "aparapi" % "3.0.2" % "compile"
libraryDependencies += "ch.qos.logback" % "logback-classic" % "1.5.6"