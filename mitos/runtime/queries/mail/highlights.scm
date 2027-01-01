[
  (header_field_email)
  (header_field_subject)
  (header_field)
] @type

(header_separator) @punctuation.delimiter
(email_delimiter) @punctuation.delimiter

(subject) @markup.bold
(header_unstructured) @string

[
  (atom)
  (quoted_string)
] @variable
(email_address) @string

; The signature, and the message that this one quotes or forwards
[
  (body_signature_separator)
  (body_signature)
  (quoted_message)
] @comment

(quote_marker) @punctuation.special
(quote_contents) @markup.quote
