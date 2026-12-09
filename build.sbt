// NOTA: este build.sbt NO fue ejecutado durante el desarrollo (el entorno no tenía acceso a Maven Central).
// La vía verificada para compilar y probar es ./run.sh (solo requiere scalac/scala 2.13).
ThisBuild / scalaVersion := "2.13.16"

lazy val root = (project in file("."))
  .settings(
    name := "datapipe-dsl",
    scalacOptions ++= Seq("-encoding", "UTF-8", "-deprecation", "-feature"),
    Compile / mainClass := Some("datapipe.Main"),
    Test / fork := true // el directorio de trabajo es la raíz del proyecto (las pruebas leen datos/clientes.csv)
  )
// Pruebas: sbt "Test/runMain datapipe.testing.RunAll"
