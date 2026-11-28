package stui.widgets

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.testkit.Assertions
import stui.testkit.gen.GeometryGens

/** The [[Scrolling]] clamp semantics (design doc 6.6, M2a): fixture rows and the clamp laws.
  *
  * @author Kevin Lee
  * @since 2026-08-30
  */
object ScrollingSpec extends Properties {

  private val small: Gen[NonNegInt] = GeometryGens.nonNegInt(NonNegInt(40))

  private inline def nn(inline n: Int): NonNegInt = NonNegInt(n)

  override def tests: List[Test] = List(
    example("maxOffset is the overflow", Assertions.eqv(Scrolling.maxOffset(nn(10), nn(3)), nn(7))),
    example("maxOffset floors at zero when the content fits", Assertions.eqv(Scrolling.maxOffset(nn(3), nn(10)), nn(0))),
    example("clampOffset cuts at the max", Assertions.eqv(Scrolling.clampOffset(nn(9), nn(10), nn(3)), nn(7))),
    example("scrolledBy floors at zero", Assertions.eqv(Scrolling.scrolledBy(Scroll.none, -5, -5), Scroll.none)),
    property(
      "clampOffset is at most maxOffset and idempotent",
      for {
        offset   <- small.forAll
        content  <- small.forAll
        viewport <- small.forAll
      } yield {
        val clamped = Scrolling.clampOffset(offset, content, viewport)
        Result.all(
          List(
            Result.assert(clamped.value <= Scrolling.maxOffset(content, viewport).value).log("above maxOffset"),
            Assertions.eqv(Scrolling.clampOffset(clamped, content, viewport), clamped),
          )
        )
      },
    ),
    property(
      "content that fits clamps to zero",
      for {
        offset   <- small.forAll
        viewport <- small.forAll
        content  <- GeometryGens.nonNegInt(viewport).forAll
      } yield Assertions.eqv(Scrolling.clampOffset(offset, content, viewport), nn(0)),
    ),
    property(
      "clampScroll acts per axis",
      for {
        rows     <- small.forAll
        columns  <- small.forAll
        content  <- GeometryGens.size(NonNegInt(40)).forAll
        viewport <- GeometryGens.size(NonNegInt(40)).forAll
      } yield Assertions.eqv(
        Scrolling.clampScroll(Scroll(rows, columns), content, viewport),
        Scroll(
          Scrolling.clampOffset(rows, content.height, viewport.height),
          Scrolling.clampOffset(columns, content.width, viewport.width),
        ),
      ),
    ),
    property(
      "scrolledBy is the saturating per-axis sum",
      for {
        rows         <- small.forAll
        columns      <- small.forAll
        deltaRows    <- Gen.int(Range.linear(Int.MinValue, Int.MaxValue)).forAll
        deltaColumns <- Gen.int(Range.linear(Int.MinValue, Int.MaxValue)).forAll
      } yield {
        val moved                                    = Scrolling.scrolledBy(Scroll(rows, columns), deltaRows, deltaColumns)
        def expected(v: NonNegInt, delta: Int): Long = math.max(0L, math.min(Int.MaxValue.toLong, v.value.toLong + delta.toLong))
        Result.all(
          List(
            Result.assert(moved.rows.value.toLong === expected(rows, deltaRows)).log("rows"),
            Result.assert(moved.columns.value.toLong === expected(columns, deltaColumns)).log("columns"),
          )
        )
      },
    ),
    property(
      "reveal shows the target span in a non-empty viewport",
      for {
        offset   <- wide.forAll
        target   <- wide.forAll
        extent   <- wide.forAll
        viewport <- narrow.forAll
      } yield {
        val result = Scrolling.reveal(offset, target, extent, viewport)
        val e      = spanOf(extent, viewport)
        if (viewport.value === 0) {
          Result.success
        } else {
          Result.all(
            List(
              Result.assert(result.value <= target.value).log(s"result ${result.value.toString} right of the target"),
              Result
                .assert(target.value + e <= result.value + viewport.value)
                .log(s"span end ${(target.value + e).toString} past the window end ${(result.value + viewport.value).toString}"),
            )
          )
        }
      },
    ),
    property(
      "reveal keeps the offset when the target span is already shown",
      for {
        offset   <- wide.forAll
        target   <- wide.forAll
        extent   <- wide.forAll
        viewport <- narrow.forAll
      } yield {
        val e     = spanOf(extent, viewport)
        val shown = viewport.value > 0 && offset.value <= target.value && target.value + e <= offset.value + viewport.value
        if (shown) Assertions.eqv(Scrolling.reveal(offset, target, extent, viewport), offset) else Result.success
      },
    ),
    property(
      "reveal is a fixed point",
      for {
        offset   <- wide.forAll
        target   <- wide.forAll
        extent   <- wide.forAll
        viewport <- narrow.forAll
      } yield {
        val once = Scrolling.reveal(offset, target, extent, viewport)
        Assertions.eqv(Scrolling.reveal(once, target, extent, viewport), once)
      },
    ),
    property(
      "reveal keeps the offset in an empty viewport",
      for {
        offset <- wide.forAll
        target <- wide.forAll
        extent <- wide.forAll
      } yield Assertions.eqv(Scrolling.reveal(offset, target, extent, nn(0)), offset),
    ),
    example("reveal moves right to show a target past the window", Assertions.eqv(Scrolling.reveal(nn(0), nn(10), nn(1), nn(5)), nn(6))),
    example("reveal moves left to a target before the window", Assertions.eqv(Scrolling.reveal(nn(8), nn(3), nn(2), nn(5)), nn(3))),
    example("reveal keeps a window that shows the target", Assertions.eqv(Scrolling.reveal(nn(2), nn(4), nn(2), nn(5)), nn(2))),
    example("reveal shows a wide target whole", Assertions.eqv(Scrolling.reveal(nn(0), nn(4), nn(2), nn(5)), nn(1))),
  )

  /** Offsets, targets, and extents for the reveal laws. */
  private def wide: Gen[NonNegInt] = GeometryGens.nonNegInt(NonNegInt(60))

  /** Viewports for the reveal laws, 0 included. */
  private def narrow: Gen[NonNegInt] = GeometryGens.nonNegInt(NonNegInt(30))

  /** The span `reveal` shows: the extent raised to 1 and lowered to the viewport. */
  private def spanOf(extent: NonNegInt, viewport: NonNegInt): Int = math.min(math.max(extent.value, 1), viewport.value)

}
