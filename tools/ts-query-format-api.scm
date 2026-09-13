; Find Format struct/class method assignments (the read/write/init/deinit vtable pattern)
; e.g.: .rd_init = my_init,
(initializer_pair
  designator: (field_designator (field_identifier) @field)
  value: (_) @value)

; Find function pointer fields in structs
(field_declaration
  declarator: (function_declarator
    declarator: (pointer_declarator
      declarator: (field_identifier) @fnptr.name)))
