(block (let_declaration pattern: (_) @pattern) @after) @scope

(function_item parameters: (parameters (parameter pattern: (_) @pattern))) @scope
(closure_expression parameters: (closure_parameters (_) @pattern)) @scope

(for_expression pattern: (_) @pattern value: (_) @after) @scope

(match_arm pattern: (match_pattern . (_) @pattern)) @scope

(if_expression condition: (let_condition pattern: (_) @pattern value: (_) @after)) @scope
(if_expression condition: (let_chain (let_condition pattern: (_) @pattern value: (_) @after))) @scope
(while_expression condition: (let_condition pattern: (_) @pattern value: (_) @after)) @scope
(while_expression condition: (let_chain (let_condition pattern: (_) @pattern value: (_) @after))) @scope

(_ type_parameters: (type_parameters (type_parameter name: (type_identifier) @local))) @scope
(_ type_parameters: (type_parameters (const_parameter name: (identifier) @local))) @scope

(attribute (identifier) @silent)
(attribute (scoped_identifier) @silent)
(attribute (identifier) @_attribute arguments: (token_tree) @silent (#not-eq? @_attribute "derive"))
((identifier) @silent (#eq? @silent "_"))
