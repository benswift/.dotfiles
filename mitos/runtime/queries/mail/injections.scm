; What you write is Markdown, up to the signature
((body_block)+ @injection.content
 (#set! injection.language "markdown")
 (#set! injection.combined)
 (#set! injection.include-children))
