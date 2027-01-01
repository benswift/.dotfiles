; What you write is Markdown if the Format: line says so
((source_file
  (header_other
    (header_field) @_name
    (header_unstructured) @_format)
  (body
    (body_text) @injection.content))
 (#match? @_name "^(?i)format$")
 (#match? @_format "^(?i)markdown\\s*$")
 (#set! injection.language "mail-body")
 (#set! injection.include-children))
