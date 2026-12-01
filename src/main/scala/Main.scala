import interpreter.Interpreter

import java.io.File

object Main {
  def main(args: Array[String]): Unit = {
    val (archivo, archivoEntrada) = (for {
      paths <- parseArgs(args)
      files <- pathToFiles(paths._1, paths._2)
    } yield files) match {
      case Right(files) => files
      case Left(error) =>
        System.err.println(error)
        sys.exit(1)
    }

    // Cargar el archivo de conocimiento
    val conocimiento = scala.io.Source.fromFile(archivo).getLines().toList

    // Para no repetir el procesado del conocimiento, se guarda en el interptreter
    // la información necesaria para evaluar las consultas.
    (
      for
        tokens <- tokenizer.tokenizeProlog(conocimiento)
        clauses <- parser.parseProlog(tokens)
        interpreter <- Interpreter.create(clauses)
      yield interpreter
    ) match {
      case Left(error) => println(error.toString)
      case Right(interpreter) =>
        // Procesar las consultas línea por línea: una respuesta por cada consulta
        scala.io.Source.fromFile(archivoEntrada).getLines().foreach { consulta =>
          println(procesarConsulta(consulta.trim, interpreter))
        }
    }
  }

  def procesarConsulta(consulta: String, interpreter: Interpreter): String = {
    // Esta función debe implementar la lógica del TP.
    // Debe devolver "false", "true" o "true [(X=valor;...),...]" según el enunciado.
    (
      for 
        tokens <- tokenizer.tokenizeQuery(consulta) 
        query  <- parser.parseQuery(tokens) 
        result <- interpreter.evalQuery(query) 
      yield result
    ).fold(_.toString, _.toString)
  }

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
