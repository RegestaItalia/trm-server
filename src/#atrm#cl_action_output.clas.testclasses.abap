CLASS ltcl_action_output DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS split_short_text FOR TESTING.
    METHODS split_keeps_spaces FOR TESTING.
    METHODS split_without_spaces FOR TESTING.
    METHODS split_full_text FOR TESTING.
    METHODS retention_default FOR TESTING.
    METHODS retention_value FOR TESTING.
    METHODS retention_capped FOR TESTING.
    METHODS msg_from_error_line FOR TESTING.
    METHODS msg_from_debug_continuation FOR TESTING.
ENDCLASS.


CLASS ltcl_action_output IMPLEMENTATION.

  METHOD split_short_text.
    DATA ls_parts TYPE /atrm/cl_action_output=>ty_parts.
    ls_parts = /atrm/cl_action_output=>split_text( 'Installing package' ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv1 exp = 'Installing package' ).
    cl_abap_unit_assert=>assert_initial( ls_parts-msgv2 ).
  ENDMETHOD.

  METHOD split_keeps_spaces.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE string.
    " 45 + space + 20 characters: cut after 50, not at the space, so the display shows no gap.
    CONCATENATE 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' 'bbbbbbbbbbbbbbbbbbbb'
      INTO lv_text SEPARATED BY space.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv1 exp = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa bbbb' ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv2 exp = 'bbbbbbbbbbbbbbbb' ).
  ENDMETHOD.

  METHOD split_without_spaces.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE string.
    lv_text = '0123456789012345678901234567890123456789012345678901234567890123456789'.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv1 exp = '01234567890123456789012345678901234567890123456789' ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv2 exp = '01234567890123456789' ).
  ENDMETHOD.

  METHOD split_full_text.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE /atrm/log_out_text,
          lv_word  TYPE string.
    " 200 characters fill the 4 variables.
    lv_word = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'.
    CONCATENATE lv_word lv_word lv_word lv_word lv_word INTO lv_text SEPARATED BY space.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv1 exp = lv_text(50) ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv2 exp = lv_text+50(50) ).
    cl_abap_unit_assert=>assert_equals( act = ls_parts-msgv4 exp = lv_text+150(50) ).
  ENDMETHOD.

  METHOD retention_default.
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( '' ) exp = 7 ).
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( 'abc' ) exp = 7 ).
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( '0' ) exp = 7 ).
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( '-3' ) exp = 7 ).
  ENDMETHOD.

  METHOD retention_value.
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( ' 30 ' ) exp = 30 ).
  ENDMETHOD.

  METHOD retention_capped.
    cl_abap_unit_assert=>assert_equals( act = /atrm/cl_action_output=>parse_retention_days( '99999' ) exp = 3650 ).
  ENDMETHOD.

  METHOD msg_from_error_line.
    DATA: ls_line TYPE /atrm/log_out,
          ls_msg  TYPE bal_s_msg.
    ls_line-line_type = 'ERR '.
    ls_line-logged_at = '20261210105605.1234567'.
    ls_line-text = 'Import failed'.
    ls_msg = /atrm/cl_action_output=>to_msg( ls_line ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-msgty exp = 'E' ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-probclass exp = '1' ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-detlevel exp = '1' ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-time_stmp exp = ls_line-logged_at ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-msgv1 exp = 'Import failed' ).
  ENDMETHOD.

  METHOD msg_from_debug_continuation.
    DATA: ls_line TYPE /atrm/log_out,
          ls_msg  TYPE bal_s_msg.
    ls_line-line_type = 'WARN'.
    ls_line-debug = abap_true.
    ls_line-cont = abap_true.
    ls_line-text = 'more'.
    ls_msg = /atrm/cl_action_output=>to_msg( ls_line ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-msgty exp = 'W' ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-probclass exp = '4' ).
    cl_abap_unit_assert=>assert_equals( act = ls_msg-detlevel exp = '2' ).
  ENDMETHOD.

ENDCLASS.
