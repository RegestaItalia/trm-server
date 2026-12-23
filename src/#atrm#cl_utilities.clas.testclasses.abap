CLASS ltc_utilities DEFINITION FOR TESTING
  "#AU Risk_Level Harmless
  "#AU Duration Short
.

  PRIVATE SECTION.
    METHODS http_base_url_unknown_service FOR TESTING.
    METHODS read_empty_binary_file        FOR TESTING.
    METHODS read_missing_binary_file      FOR TESTING.
ENDCLASS.


CLASS ltc_utilities IMPLEMENTATION.
  METHOD http_base_url_unknown_service.
    " Replaces the string template |ICF service { lv_url } not found or inactive|;
    " the service path is normalized (leading slash, lower case) first
    DATA lo_exception TYPE REF TO /atrm/cx_exception.

    TRY.
        /atrm/cl_utilities=>get_http_base_url( service = 'ZZ_TRM_NONE' ).
      CATCH /atrm/cx_exception INTO lo_exception.
    ENDTRY.
    cl_aunit_assert=>assert_bound( act = lo_exception
                                   msg = 'Exception expected' ).
    cl_aunit_assert=>assert_equals( act = lo_exception->message-msgv1
                                    exp = 'ICF service /zz_trm_none not found or inactive' ).
  ENDMETHOD.

  METHOD read_empty_binary_file.
    " An empty file is initial content, not a read error: the cg3z rollback
    " empties the files it wrote, and the next upload reads them again
    DATA: lv_path      TYPE string,
          lv_file      TYPE xstring,
          lo_exception TYPE REF TO /atrm/cx_exception.

    lv_path = 'trm_unit_empty_file.tmp'.
    TRY.
        /atrm/cl_utilities=>write_binary_file( file_path = lv_path
                                               file      = lv_file ).
        lv_file = 'AB'.
        /atrm/cl_utilities=>get_binary_file( EXPORTING file_path = lv_path
                                             IMPORTING file      = lv_file ).
      CATCH /atrm/cx_exception INTO lo_exception.
    ENDTRY.
    DELETE DATASET lv_path.
    cl_aunit_assert=>assert_not_bound( act = lo_exception
                                       msg = 'No exception expected' ).
    cl_aunit_assert=>assert_initial( act = lv_file
                                     msg = 'Empty content expected' ).
  ENDMETHOD.

  METHOD read_missing_binary_file.
    DATA: lv_file      TYPE xstring,
          lv_reason    TYPE string,
          lo_exception TYPE REF TO /atrm/cx_exception.

    TRY.
        /atrm/cl_utilities=>get_binary_file( EXPORTING file_path = 'trm_unit_missing_file.tmp'
                                             IMPORTING file      = lv_file ).
      CATCH /atrm/cx_exception INTO lo_exception.
    ENDTRY.
    cl_aunit_assert=>assert_bound( act = lo_exception
                                   msg = 'Exception expected' ).
    lv_reason = lo_exception->reason( ).
    cl_aunit_assert=>assert_equals( act = lv_reason
                                    exp = /atrm/cx_exception=>c_reason-not_found ).
  ENDMETHOD.
ENDCLASS.
