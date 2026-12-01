import interpreter.Interpreter

import java.io.File

object Main {
  def main(args: Array[String]): Unit = {
    val (archivo, archivoEntrada) =
      parseArgs(args).flatMap { paths =>
        pathToFiles(paths._1, paths._2)
      } match {
        case Right(files) => files
        case Left(error) =>
          System.err.println(error)
          sys.exit(1)
      }

    val conocimiento = scala.io.Source.fromFile(archivo).getLines().toList

    (
      tokenizer.tokenizeProlog(conocimiento)
        .flatMap(parser.parseProlog)
        .flatMap(Interpreter.create)
      ) match {
      case Left(error) => println(error.toString)
      case Right(interpreter) =>
        scala.io.Source.fromFile(archivoEntrada).getLines().foreach { consulta =>
          println(procesarConsulta(consulta.trim, interpreter))
        }
    }
  }

  def procesarConsulta(consulta: String, interpreter: Interpreter): String =
    tokenizer.tokenizeQuery(consulta)
      .flatMap(parser.parseQuery)
      .flatMap(interpreter.evalQuery)
      .fold(_.toString, _.toString)

  def parseArgs(args: Array[String]): Either[String, (String, String)] = {
    args match {
      case Array(conocimiento, consultas) if conocimiento.endsWith(".pl") => Right((conocimiento, consultas))
      case Array(conocimiento, consultas) => Left("Error: El archivo de conocimiento debe terminar en .pl")
      case _ => Left("Uso: sbt \"run <base_de_conocimientos.pl> <consultas.txt>\"")
    }
  }

  def pathToFiles(conocimiento: String, consultas: String): Either[String, (File, File)] = {
    (new File(conocimiento), new File(consultas)) match {
      case (conocimiento, consultas) if conocimiento.exists() && consultas.exists() => Right((conocimiento, consultas))
      case (conocimiento, _) if !conocimiento.exists() => Left(s"Error: No se encontró el archivo $conocimiento")
      case (_, consultas) if !consultas.exists() => Left(s"Error: No se encontró el archivo $consultas")
    }
  }
}