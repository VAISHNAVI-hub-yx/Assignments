import scala.io.Source
import java.io.PrintWriter
import scala.util.Try


object CSVETL {


    case class Transaction(

    id: String,
    user: String,
    amount: Option[Double],
    status: String,
    category: String
    )

    def main(args: Array[String]): Unit = {

      val lines = Source.fromFile("transactions.csv").getLines().drop(1)

      val transactions = lines.flatMap { line =>

        val cols = line.split(",")

        if (cols.length < 5) {
          println(s"[LOG] Malformed row skipped: $line")
          None
        }

        else
        {

          val amount = Try(cols(2).toDouble).toOption

          if (amount.isEmpty)
          println(s"[LOG] Invalid amount skipped: $line")

          Some(Transaction(cols(0), cols(1), amount, cols(3), cols(4)))
        }

      }.toList

      // REMOVE DUPLICATE TRANSACTIONS
      val uniqueTransactions =
      transactions.groupBy(_.id).map(_._2.head).toList

      // SUCCESS transactions
      val success = uniqueTransactions.filter(t => t.status == "SUCCESS" && t.amount.isDefined)

      // FAILED transactions
      val failed = uniqueTransactions.filter(_.status == "FAILED")

      val totalSuccess =
      success.map(_.amount.get).sum


      val perUser = success.groupBy(_.user)
      .map { case (user, txns) =>
        user -> txns.map(_.amount.get).sum
      }

      val summary = new PrintWriter("summary.txt")

      summary.println(s"Total Success Amount: $totalSuccess")
      summary.println("Total Per User:")

      perUser.foreach { case (user, amt) =>
        summary.println(s"$user -> $amt")
      }

      summary.close()

      // WRITE FAILED TRANSACTIONS
      val failedFile = new PrintWriter("failed_transactions.txt")

      failed.foreach { t =>
        failedFile.println(s"${t.id},${t.user},${t.amount},${t.status},${t.category}")
      }
      failedFile.close()

      println("[LOG] Processing completed successfully")
    }
  }