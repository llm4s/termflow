package termflow.tui

import java.util.UUID

/**
 * Escape sequences for terminal-attention requests and desktop notifications.
 *
 * Returns `None` for [[NotificationKind.Disabled]] so callers can write
 * conditionally without branching themselves.
 *
 * Two output forms:
 *
 *   - [[attentionFor]] — minimum signal for "this session needs attention".
 *     Emits BEL on every kind except `Disabled`; iTerm2 additionally emits
 *     `OSC 1337 RequestAttention=yes` so the dock icon bounces.
 *   - [[notifyFor]] — desktop notification with title / body for the kinds
 *     that support it; falls back to BEL on [[NotificationKind.BellOnly]].
 */
private[tui] object NotificationEscapes:

  private val BEL: String = ""
  private val ESC: String = ""
  private val ST: String  = ESC + "\\"

  def attentionFor(kind: NotificationKind): Option[String] = kind match
    case NotificationKind.Disabled => None
    case NotificationKind.BellOnly => Some(BEL)
    case NotificationKind.ITerm2   => Some(s"${ESC}]1337;RequestAttention=yes${BEL}${BEL}")
    case NotificationKind.Kitty    => Some(BEL)
    case NotificationKind.Vte      => Some(BEL)

  /** `id` is used by kitty only: reusing one replaces the notification still on screen, so the default is unique. */
  def notifyFor(
    kind: NotificationKind,
    title: String,
    body: String,
    id: String = UUID.randomUUID().toString
  ): Option[String] =
    // Control characters would terminate or confuse the OSC envelope. Semicolons and pipes inside
    // content are kept: terminals tolerate them inside the trailing payload field.
    val t = WCWidth.stripControls(title)
    val b = WCWidth.stripControls(body)
    kind match
      case NotificationKind.Disabled => None
      case NotificationKind.BellOnly => Some(BEL)
      case NotificationKind.ITerm2   =>
        // OSC 9 takes a single message; combine title+body when both are set.
        val msg = if t.isEmpty then b else if b.isEmpty then t else s"$t: $b"
        Some(s"${ESC}]9;$msg${BEL}")
      case NotificationKind.Kitty =>
        // OSC 99 ; metadata ; payload ST. Messages sharing an id build one notification, shown at d=1.
        // With neither title nor body, one empty message is sent, which kitty ignores.
        val chunks = kittyChunks(t).map("title" -> _) ++ kittyChunks(b).map("body" -> _)
        val parts  = if chunks.isEmpty then List("title" -> "") else chunks
        val last   = parts.size - 1
        Some(parts.zipWithIndex.map { case ((part, payload), i) =>
          s"${ESC}]99;i=$id:d=${if i == last then 1 else 0}:p=$part;$payload$ST"
        }.mkString)
      case NotificationKind.Vte =>
        // OSC 777 ; notify ; <title> ; <body> BEL
        Some(s"${ESC}]777;notify;$t;$b${BEL}")

  /** Kitty allows 2048 bytes per payload; a code point is at most 4 bytes of UTF-8. */
  private def kittyChunks(s: String): List[String] =
    s.codePoints.toArray.grouped(512).map(cps => new String(cps, 0, cps.length)).toList
