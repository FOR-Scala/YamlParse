package cua.li.ti.yaml.graph

/** §7.3: scalar presentation style of a node. */
enum ScalarStyle:
  case Plain, SingleQuoted, DoubleQuoted, Literal, Folded

/** §7.4/§8.2: collection presentation style of a node. */
enum CollectionStyle:
  case Block, Flow
