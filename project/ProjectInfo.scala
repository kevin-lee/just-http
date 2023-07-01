import wartremover.WartRemover.autoImport.{Wart, Warts}

/** @author Kevin Lee
  * @since 2018-05-21
  */
object ProjectInfo {

  val commonWarts: Seq[wartremover.Wart] =
    Warts.allBut(
      Wart.DefaultArguments,
      Wart.Overloading,
      Wart.Any,
      Wart.Nothing,
      Wart.NonUnitStatements,
      Wart.ImplicitConversion,
      Wart.ImplicitParameter,
      Wart.TripleQuestionMark,
    )

}
