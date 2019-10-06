package just.http

import hedgehog._
import just.http.Json.Headers

/**
 * @author Kevin Lee
 * @since 2019-10-04
 */
object Results {
  def assertResponse(actual: Body, expected: Json.Response): Result =
    Json.decodeResponse(new String(actual.bytes)) match {
      case Right(Json.Response(query, params, maybeHeaders)) =>
        val querySorted = query.query.sorted
        val paramsSorted = params.params.sorted
        expected match {
          case Json.Response(expectedQuery, expectedParams, Some(expectedHeaders)) =>
            val expectedQuerySorted = expectedQuery.query.sorted
            val expectedParamsSorted = expectedParams.params.sorted
            Result.all(List(
              querySorted ==== expectedQuerySorted
            , paramsSorted ==== expectedParamsSorted
            , Result.assert(expectedHeaders.headers.forall(
                  expectedHeader =>
                    maybeHeaders.exists((_: Headers).headers.contains(expectedHeader))
                )
              )

            ))
          case Json.Response(expectedQuery, expectedParams, None) =>
            val expectedQuerySorted = expectedQuery.query.sorted
            val expectedParamsSorted = expectedParams.params.sorted
            (querySorted ==== expectedQuerySorted).log(s"query:\n${new String(actual.bytes)}") and (paramsSorted ==== expectedParamsSorted).log(s"params:\n${new String(actual.bytes)}")
        }
      case Left(error) =>
        Result.failure.log(error)
    }

  def assertHeaderNonEmpty(actual: Response): Result =
      Result.assert(actual.headers.headers.nonEmpty).log("headers are empty")

}
