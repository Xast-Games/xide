(impl_item
    type: [(type_identifier) (primitive_type) (array_type)] @container
    body: (declaration_list
        (function_item name: (identifier) @name return_type: (_)? @type) @definition.method))

(impl_item
    type: (generic_type type: (type_identifier) @container)
    body: (declaration_list
        (function_item name: (identifier) @name return_type: (_)? @type) @definition.method))

(impl_item
    type: [(type_identifier) (primitive_type) (array_type)] @container
    body: (declaration_list
        (const_item name: (identifier) @name type: (_) @type) @definition.constant))

(impl_item
    type: (generic_type type: (type_identifier) @container)
    body: (declaration_list
        (const_item name: (identifier) @name type: (_) @type) @definition.constant))

(impl_item
    type: [(type_identifier) (primitive_type) (array_type)] @container
    body: (declaration_list
        (type_item name: (type_identifier) @name type: (_) @type) @definition.type))

(impl_item
    type: (generic_type type: (type_identifier) @container)
    body: (declaration_list
        (type_item name: (type_identifier) @name type: (_) @type) @definition.type))

(trait_item
    name: (type_identifier) @container
    body: (declaration_list
        (function_item name: (identifier) @name return_type: (_)? @type) @definition.method))

(trait_item
    name: (type_identifier) @container
    body: (declaration_list
        (function_signature_item name: (identifier) @name return_type: (_)? @type) @definition.method))

(trait_item
    name: (type_identifier) @container
    body: (declaration_list
        (associated_type name: (type_identifier) @name) @definition.type))

(enum_item
    name: (type_identifier) @container
    body: (enum_variant_list
        (enum_variant name: (identifier) @name) @definition.variant))

(struct_item
    name: (type_identifier) @container
    body: (field_declaration_list
        (field_declaration name: (field_identifier) @name type: (_) @type) @definition.field))

(const_item name: (identifier) @name type: (_) @type) @definition.constant

(static_item name: (identifier) @name type: (_) @type) @definition.constant

(struct_item name: (type_identifier) @name) @definition.class

(enum_item name: (type_identifier) @name) @definition.class

(union_item name: (type_identifier) @name) @definition.class

(type_item name: (type_identifier) @name type: (_) @type) @definition.class

(trait_item name: (type_identifier) @name) @definition.interface

(function_item name: (identifier) @name return_type: (_)? @type) @definition.function

(mod_item name: (identifier) @name body: (_)) @definition.module

(macro_definition name: (identifier) @name) @definition.macro

((attribute_item (attribute (identifier) @_attribute arguments: (token_tree . (identifier) @name)))
    . (function_item name: (identifier) @range) @definition.macro
    (#eq? @_attribute "proc_macro_derive"))

((attribute_item (attribute (identifier) @_attribute arguments: (token_tree (identifier) @_helpers . (token_tree (identifier) @name))))
    . (function_item name: (identifier) @range) @definition.macro
    (#eq? @_attribute "proc_macro_derive")
    (#eq? @_helpers "attributes"))

((attribute_item (attribute (identifier) @_attribute))
    . (function_item name: (identifier) @name) @definition.macro
    (#any-of? @_attribute "proc_macro" "proc_macro_attribute"))
