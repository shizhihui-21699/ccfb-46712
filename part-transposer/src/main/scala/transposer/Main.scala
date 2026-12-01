package transposer

import transposer.http.PartServer

/** Entry point: `sbt run` (port 8080) or `sbt "run 9090"`. */
@main def run(portArg: String*): Unit =
  val port = portArg.headOption.map(_.toInt).getOrElse(8080)
  val server = PartServer.start(port)
  val address = server.getAddress
  println(s"分谱移调服务已启动: http://localhost:${address.getPort}")
  println("  GET  /instruments  乐器目录")
  println("  POST /transpose    移调接口")
