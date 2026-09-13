; Find all class definitions and their names
(class_specifier
  name: (type_identifier) @class.name) @class.def

; Find all struct definitions (GPSBabel uses some C-style structs)
(struct_specifier
  name: (type_identifier) @struct.name
  body: (_)) @struct.def

; Find function definitions (not declarations)
(function_definition
  declarator: (function_declarator
    declarator: (identifier) @func.name)) @func.def

; Find method definitions  
(function_definition
  declarator: (function_declarator
    declarator: (qualified_identifier
      name: (identifier) @method.name))) @method.def
