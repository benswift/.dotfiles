; A person, with the comma after them: maa selects one in To: or Cc:
(header_email
  ((mailbox) @parameter.inside . (mailbox_sep)? @parameter.around) @parameter.around)

; The rest is as mitos has it
(atom_block
  (atom) @entry.inside) @entry.around

(email_address) @entry.around
(header_other
  (header_unstructured) @entry.around)

(quoted_block)+ @comment.around

(body_block)+ @function.around

(header_subject
  (subject) @function.around)
