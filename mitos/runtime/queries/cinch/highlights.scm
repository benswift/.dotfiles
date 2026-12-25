; Later patterns win. Node names come from tree-sitter-cinch's grammar.js.

(identifier) @variable
(constructor) @constructor
(wildcard) @variable.builtin
(type_variable) @type.parameter
(type_name_literal) @type

; Names in type position
(constructor_path (constructor) @constructor)
(value_signature (constructor_path (constructor) @type))
(method_signature (constructor_path (constructor) @type))
(field_declaration (constructor_path (constructor) @type))
(typed_binder (constructor_path (constructor) @type))
(constructor_branch (constructor_path (constructor) @type))
(parenthesized_type (constructor_path (constructor) @type))
(tuple_type (constructor_path (constructor) @type))
(effect_row (constructor_path (constructor) @type))
(forall_type (constructor_path (constructor) @type))

; Declarations
(value_signature . (identifier) @function)
(method_signature . (identifier) @function)
(equation (identifier) @variable.parameter)
(equation . (identifier) @function)
(prim_declaration (identifier) @function)
(lambda (identifier) @variable.parameter)
(typed_binder (identifier) @variable.parameter)
(data_declaration (constructor) @type)
(codata_declaration (constructor) @type)
(open_data_declaration (constructor) @type)
(type_alias_declaration (constructor) @type)
(signature_declaration (constructor) @type)
(effect_declaration (constructor) @type)
(machine_declaration (constructor) @type)
(field_declaration (identifier) @variable.other.member)
(record_field (identifier) @variable.other.member)
(projection (identifier) @variable.other.member)

; The function that an application calls
(application . (variable (identifier) @function) . (_))
(qualified_variable (identifier) @function .)
(module_path) @namespace

(int_literal) @constant.numeric.integer
(float_literal) @constant.numeric.float
(string_literal) @string
(char_literal) @constant.character
(symbol_literal) @string.special.symbol
(prim_fragment) @string
(token_tree) @string
(attr_name) @attribute
(attr_args) @string

[
  (kw_attr) (kw_catch) (kw_codata) (kw_component) (kw_corec) (kw_data)
  (kw_deriving) (kw_do) (kw_effect) (kw_effects) (kw_erased) (kw_extend)
  (kw_extending) (kw_fact) (kw_family) (kw_forall) (kw_foreign) (kw_handle)
  (kw_handler) (kw_in) (kw_infix) (kw_infixl) (kw_infixr) (kw_instance)
  (kw_justify) (kw_lattice) (kw_law) (kw_let) (kw_letrec) (kw_lint)
  (kw_machine) (kw_meta) (kw_named) (kw_on) (kw_opaque) (kw_open) (kw_own)
  (kw_prim) (kw_proof) (kw_quote_decls) (kw_quote_instance) (kw_quote_type)
  (kw_quote_value) (kw_resolve) (kw_resume) (kw_rule) (kw_scoped) (kw_shape)
  (kw_sigma) (kw_signature) (kw_snapshot) (kw_spec) (kw_syntax) (kw_table)
  (kw_test) (kw_try) (kw_type) (kw_unsafe) (kw_use) (kw_uses) (kw_using)
  (kw_via) (kw_where) (kw_with)
  (kw_asm) (kw_ccall) (kw_clr) (kw_immarg) (kw_into) (kw_jvm) (kw_llvm)
  (kw_wasm)
  (mult_zero) (mult_one) (mult_aff) (mult_many)
] @keyword

[(kw_if) (kw_then) (kw_else) (kw_case) (kw_of) (kw_when)] @keyword.control.conditional
[(kw_import) (kw_export) (kw_module) (kw_as) (kw_hiding)] @keyword.control.import
(kw_return) @keyword.control.return

[
  (arrow) (at) (backslash) (bang) (colon) (darrow) (dollar) (dot) (dotdot)
  (equals) (larrow) (larrow_opt) (op_amp) (op_andand) (op_barbar) (op_bind)
  (op_caret) (op_cons) (op_eqeq) (op_ge) (op_gt) (op_gtgt) (op_le) (op_lt)
  (op_ltbar) (op_ltgt) (op_ltlt) (op_ltstar) (op_minus) (op_percent) (op_plus)
  (op_slash) (op_slasheq) (op_star) (op_stargt) (operator) (optic_dot) (pipe)
  (proj_dot) (qual_slash) (tilde)
] @operator

[(lparen) (rparen) (lbracket) (rbracket) (lbrace) (rbrace)] @punctuation.bracket
[(comma) (semicolon)] @punctuation.delimiter
[(attr_open) (lquote) (rquote) (splice_open)] @punctuation.special

(comment) @comment
