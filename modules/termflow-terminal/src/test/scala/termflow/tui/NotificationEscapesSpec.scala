package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

class NotificationEscapesSpec extends AnyFunSuite:

  private val BEL = "\u0007"
  private val ESC = "\u001b"
  private val ST  = ESC + "\\"

  test("attentionFor Disabled returns None") {
    assert(NotificationEscapes.attentionFor(NotificationKind.Disabled).isEmpty)
  }

  test("attentionFor BellOnly emits BEL") {
    assert(NotificationEscapes.attentionFor(NotificationKind.BellOnly).contains(BEL))
  }

  test("attentionFor ITerm2 emits OSC 1337 RequestAttention plus BEL") {
    val seq = NotificationEscapes.attentionFor(NotificationKind.ITerm2).get
    assert(seq.contains("1337;RequestAttention=yes"))
    assert(seq.endsWith(BEL))
  }

  test("notifyFor Disabled returns None") {
    assert(NotificationEscapes.notifyFor(NotificationKind.Disabled, "t", "b").isEmpty)
  }

  test("notifyFor BellOnly returns BEL regardless of title/body") {
    assert(NotificationEscapes.notifyFor(NotificationKind.BellOnly, "t", "b").contains(BEL))
  }

  test("notifyFor ITerm2 wraps in OSC 9 with 'title: body'") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.ITerm2, "Build", "done").get
    assert(seq == s"${ESC}]9;Build: done${BEL}")
  }

  test("notifyFor ITerm2 omits the colon when title is empty") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.ITerm2, "", "ping").get
    assert(seq == s"${ESC}]9;ping${BEL}")
  }

  test("notifyFor Kitty sends the title, then the body to complete the notification") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Kitty, "Build", "done", "n1").get
    assert(seq == s"${ESC}]99;i=n1:d=0:p=title;Build${ST}${ESC}]99;i=n1:d=1:p=body;done${ST}")
  }

  test("notifyFor Vte uses OSC 777;notify;title;body BEL") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Vte, "Build", "done").get
    assert(seq == s"${ESC}]777;notify;Build;done${BEL}")
  }

  test("sanitize strips embedded ESC and BEL so the envelope stays valid") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Vte, s"a${ESC}b", s"c${BEL}d").get
    assert(seq == s"${ESC}]777;notify;ab;cd${BEL}")
  }

  test("attentionFor Kitty emits BEL") {
    assert(NotificationEscapes.attentionFor(NotificationKind.Kitty).contains(BEL))
  }

  test("attentionFor Vte emits BEL") {
    assert(NotificationEscapes.attentionFor(NotificationKind.Vte).contains(BEL))
  }

  test("notifyFor ITerm2 omits the colon when body is empty") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.ITerm2, "Build", "").get
    assert(seq == s"${ESC}]9;Build${BEL}")
  }

  test("notifyFor Kitty sends one complete body message when title is empty") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Kitty, "", "ping", "n1").get
    assert(seq == s"${ESC}]99;i=n1:d=1:p=body;ping${ST}")
  }

  test("notifyFor Kitty sends one complete title message when body is empty") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Kitty, "Build", "", "n1").get
    assert(seq == s"${ESC}]99;i=n1:d=1:p=title;Build${ST}")
  }

  test("notifyFor Kitty sends one complete empty message when title and body are empty") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Kitty, "", "", "n1").get
    assert(seq == s"${ESC}]99;i=n1:d=1:p=title;${ST}")
  }

  test("notifyFor Kitty splits payloads over 2048 bytes without breaking a character") {
    val emoji = "\ud83d\ude00"
    val seq   = NotificationEscapes.notifyFor(NotificationKind.Kitty, "Build", emoji * 513, "n1").get
    assert(
      seq == s"${ESC}]99;i=n1:d=0:p=title;Build${ST}" +
        s"${ESC}]99;i=n1:d=0:p=body;${emoji * 512}${ST}" +
        s"${ESC}]99;i=n1:d=1:p=body;$emoji${ST}"
    )
  }

  test("notifyFor Kitty uses a new id per call so notifications do not replace each other") {
    def send() = NotificationEscapes.notifyFor(NotificationKind.Kitty, "Build", "done").get
    assert(send() != send())
  }

  test("sanitize strips C1 controls, including the one-byte string terminator") {
    val seq = NotificationEscapes.notifyFor(NotificationKind.Vte, "a\u009cb", "c\u009b\u0085d").get
    assert(seq == s"${ESC}]777;notify;ab;cd${BEL}")
  }
