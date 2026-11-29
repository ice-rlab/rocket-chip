// See LICENSE.SiFive for license details.

package freechips.rocketchip.rocket

import org.chipsalliance.cde.config.{Config, Field, Parameters}
import freechips.rocketchip.tile.BuildRoCC

/** Filter tag for the PrefetchProf events that come from a tile's prefetcher (prefetch issue, prefetch fills, the
  * prefetched-line lifetime events). Empty (the default) means untagged: the events are always recorded.
  *
  * With a tag, the events are only recorded while the tag is selected at run time with the driver plusarg
  * `+prefetchprof-filter=<tag>[,<tag>...]` (every tag in the build is selected by default). Tag the prefetchers of
  * different configurations differently to evaluate several in one build.
  */
case object PrefetchProfTagKey extends Field[String]("")

/** Sets the PrefetchProf filter tag of the prefetcher events, e.g. `new WithPrefetchProfTag("strided") ++ ...`. */
class WithPrefetchProfTag(tag: String) extends Config((site, here, up) => { case PrefetchProfTagKey => tag })

/** Tile ids whose L1D has an external prefetch port (see typeawareprefetcher.WithExternalPrefetchPort). Empty (the
  * default) leaves PrefetchProf counts unchanged.
  */
case object ExternalPrefetchPortKey extends Field[Seq[Int]](Seq())

/** RocketTile orders D-cache requestors as PTW, RoCCs, core, then optional extra ports. The external prefetcher is
  * appended last to BuildRoCC and leaves its ordinary RoCC memory port idle when the external port is enabled, so the
  * wrapper and PrefetchProf must use that RoCC slot rather than the final arbiter slot (which belongs to the core).
  */
object ExternalPrefetchPortRequestorIndex {
  def apply(p: Parameters, hasPTWPort: Boolean): Int = {
    val roccIndex = p(BuildRoCC).size - 1
    require(roccIndex >= 0, "External prefetch port requires a prefetcher RoCC")
    (if (hasPTWPort) 1 else 0) + roccIndex
  }
}
