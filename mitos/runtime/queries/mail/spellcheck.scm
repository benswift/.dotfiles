; What you write: only a message of your own has a Format: line. For Markdown,
; mail-body and markdown.inline have the queries.
((source_file
  (header_other
    (header_field) @_name
    (header_unstructured) @_format)
  (body
    (body_text) @spell))
 (#match? @_name "^(?i)format$")
 (#match? @_format "^(?i)plain\\s*$"))

((source_file
  (header_subject
    (subject) @spell)
  (header_other
    (header_field) @_name))
 (#match? @_name "^(?i)format$"))

; What somebody else wrote
(quote_group) @nospell

((subject) @nospell
 (#match? @nospell "^(?i)(re|fwd?):"))
