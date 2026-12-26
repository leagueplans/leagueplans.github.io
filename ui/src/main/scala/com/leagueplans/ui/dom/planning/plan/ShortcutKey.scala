package com.leagueplans.ui.dom.planning.plan

import org.scalajs.dom.KeyboardEvent

import scala.scalajs.js

/** Which key was pressed, for matching against shortcuts */
private[plan] object ShortcutKey {
  def apply(event: KeyboardEvent): String =
    apply(event.key, event.code)

  /** Letters are in lower case, and other keys keep their name.
    *
    * On a keyboard for another alphabet, such as Cyrillic, this is the letter that the same key has
    * on a QWERTY keyboard, since there's no Latin letter to go by. Any Latin letter is taken as it is,
    * so that layouts that move them around, such as AZERTY and Dvorak, use the letters on their keys.
    *
    * @param key what the key types, or its name if it doesn't type anything
    * @param code where the key is on the keyboard, such as "KeyC"
    */
  def apply(key: String, code: String): String =
    code match {
      case letterCode(letter) if otherAlphabet.test(key) => letter.toLowerCase
      case _ if key.length == 1 => key.toLowerCase
      case _ => key
    }

  private val letterCode = "Key([A-Z])".r

  // Some keys on Thai and Indian keyboards type a mark that joins the letter before it
  private val otherAlphabet = new js.RegExp("^(?!\\p{Script=Latin})[\\p{L}\\p{M}]$", "u")
}
