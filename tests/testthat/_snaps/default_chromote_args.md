# invalid sandbox policies fail with a configuration error

    Code
      normalize_chrome_disable_sandbox("sometimes")
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be one of "auto", "never", or "always", not "sometimes".

---

    Code
      normalize_chrome_disable_sandbox("")
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be one of "auto", "never", or "always", not "".

---

    Code
      normalize_chrome_disable_sandbox(NA_character_)
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be a single string, not a character `NA`.

---

    Code
      normalize_chrome_disable_sandbox(NA)
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be a character vector, not `NA`.

---

    Code
      normalize_chrome_disable_sandbox(0)
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be a character vector, not the number 0.

---

    Code
      normalize_chrome_disable_sandbox(1)
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be a character vector, not the number 1.

---

    Code
      normalize_chrome_disable_sandbox(c("auto", "never"))
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `chromote.disable_sandbox` must be one of "auto", "never", or "always", not "auto".

---

    Code
      chrome_disable_sandbox()
    Condition
      Error in `normalize_chrome_disable_sandbox()`:
      ! `CHROMOTE_DISABLE_SANDBOX` must be one of "auto", "never", or "always", not "sometimes".

