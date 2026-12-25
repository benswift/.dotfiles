(equation (equals) (_) @function.inside) @function.around
(lambda (arrow) (_) @function.inside) @function.around

[
  (signature_declaration)
  (data_declaration)
  (codata_declaration)
  (open_data_declaration)
  (type_alias_declaration)
  (instance_declaration)
  (effect_declaration)
  (machine_declaration)
] @class.around

(comment) @comment.inside
(comment)+ @comment.around
