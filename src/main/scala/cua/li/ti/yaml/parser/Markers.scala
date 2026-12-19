package cua.li.ti.yaml.parser

/** §8.1.1.1: chomping indicator of a block scalar (`t` in the spec). */
enum Chomp:
  case Clip, Keep, Strip

/** Parsing context style, mirroring `c` in the spec's `(n,c)` parameters: block vs flow and key vs content (§6.1-§6.7,
  * §7, §8).
  */
enum Style:
  case BlockKey, BlockIn, BlockOut, FlowKey, FlowIn, FlowOut

object Style:
  extension (style: Style)
    /** True in key context, where scalars are limited to one line (§7.3.3). */
    def isKey: Boolean = style match
      case Style.BlockKey | Style.FlowKey => true
      case _                              => false

    /** The style of flow content nested in this context (§7.4). */
    def inFlow: Style = style match
      case Style.FlowOut                  => Style.FlowIn
      case Style.FlowIn                   => Style.FlowIn
      case Style.BlockKey                 => Style.FlowKey
      case Style.FlowKey                  => Style.FlowKey
      case Style.BlockIn | Style.BlockOut => Style.FlowIn
