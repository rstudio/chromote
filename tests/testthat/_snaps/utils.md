# chromote_timeout() validates option values

    Code
      chromote_timeout("command")
    Condition
      Error:
      ! `chromote.timeout.command` must be a whole number, not the string "fast".

---

    Code
      chromote_timeout("command")
    Condition
      Error:
      ! `chromote.timeout.command` must be a whole number larger than or equal to 0, not the number -1.

---

    Code
      chromote_timeout("command")
    Condition
      Error:
      ! `chromote.timeout.command` must be a whole number, not the number 1.5.

---

    Code
      chromote_timeout("connect")
    Condition
      Error:
      ! `chromote.timeout.connect` must be a whole number, not the string "fast".

