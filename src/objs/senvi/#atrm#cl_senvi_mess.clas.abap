CLASS /atrm/cl_senvi_mess DEFINITION
  PUBLIC
  INHERITING FROM /atrm/cl_senvi_map
  CREATE PUBLIC.

  PUBLIC SECTION.

  PROTECTED SECTION.
    METHODS determine REDEFINITION.

  PRIVATE SECTION.
ENDCLASS.


CLASS /atrm/cl_senvi_mess IMPLEMENTATION.
  METHOD determine.
    DATA ls_dependency TYPE /atrm/object_dependency.
    DATA lv_obj_name   TYPE string.

    lv_obj_name = sanitize_object_name( raw_name   = senvi-encl_obj
                                        max_length = 20 ).
    ls_dependency = /atrm/cl_object=>get_tadir_dependency( object   = 'MSAG'
                                                           obj_name = lv_obj_name ).
    APPEND ls_dependency TO dependencies.
  ENDMETHOD.
ENDCLASS.
