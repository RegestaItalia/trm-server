CLASS /atrm/cl_object_cfdg DEFINITION
  PUBLIC
  INHERITING FROM /atrm/cl_object
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS /atrm/if_object~get_dependencies REDEFINITION.

  PROTECTED SECTION.

  PRIVATE SECTION.
ENDCLASS.


CLASS /atrm/cl_object_cfdg IMPLEMENTATION.
  METHOD /atrm/if_object~get_dependencies.
    DATA:
      lv_name  TYPE sobj_name,
      lv_where TYPE string.

    lv_name = me->key-obj_name.
    REPLACE ALL OCCURRENCES OF '''' IN lv_name WITH ''''''.

    CONCATENATE 'GUI_CONTEXT = ''' lv_name '''' INTO lv_where.
    CALL METHOD append_table_dependencies
      EXPORTING table_name   = 'CFD_W_GUI_CTXT'
                where_clause = lv_where
                object_field = 'BUSINESS_CONTEXT'
                object_type  = 'CFDB'
      CHANGING  dependencies = dependencies.
  ENDMETHOD.
ENDCLASS.
