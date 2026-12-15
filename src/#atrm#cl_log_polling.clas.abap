CLASS /atrm/cl_log_polling DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    DATA: id           TYPE /atrm/polling_id       READ-ONLY,
          last_message TYPE /atrm/polling_last_msg READ-ONLY.

    METHODS constructor
      IMPORTING id TYPE /atrm/polling_id OPTIONAL.

    CLASS-METHODS create
      IMPORTING event      TYPE /atrm/polling_event
      RETURNING VALUE(log) TYPE REF TO /atrm/cl_log_polling
      RAISING   /atrm/cx_exception.

    METHODS delete.

    METHODS update_message
      IMPORTING message TYPE /atrm/polling_last_msg.

  PROTECTED SECTION.

  PRIVATE SECTION.
    CLASS-METHODS new_id
      RETURNING VALUE(id) TYPE /atrm/polling_id.
ENDCLASS.


CLASS /atrm/cl_log_polling IMPLEMENTATION.
  METHOD constructor.
    CHECK id IS NOT INITIAL.
    DATA polling TYPE /atrm/polling.
    SELECT SINGLE polling_id last_message FROM /atrm/polling INTO CORRESPONDING FIELDS OF polling WHERE polling_id = id.
    me->id           = polling-polling_id.
    me->last_message = polling-last_message.
  ENDMETHOD.

  METHOD create.
    DATA polling TYPE /atrm/polling.

    polling-mandt      = sy-mandt.
    polling-polling_id = new_id( ).
    IF polling-polling_id IS INITIAL.
      /atrm/cx_exception=>raise( iv_message = 'Could not create polling ID' ).
    ENDIF.
    polling-polling_event    = event.
    polling-last_update_user = sy-uname.
    polling-last_update_time = sy-uzeit.
    polling-last_update_date = sy-datum.
    INSERT /atrm/polling FROM polling.
    COMMIT WORK AND WAIT.
    CREATE OBJECT log
      EXPORTING id = polling-polling_id.
  ENDMETHOD.

  METHOD update_message.
    CHECK me->id IS NOT INITIAL.
    UPDATE /atrm/polling SET last_message = message WHERE polling_id = id.
    UPDATE /atrm/polling SET last_update_user = sy-uname WHERE polling_id = id.
    UPDATE /atrm/polling SET last_update_time = sy-uzeit WHERE polling_id = id.
    UPDATE /atrm/polling SET last_update_date = sy-datum WHERE polling_id = id.
    COMMIT WORK AND WAIT.
    last_message = message.
  ENDMETHOD.

  METHOD delete.
    DELETE FROM /atrm/polling WHERE polling_id = id.
    COMMIT WORK AND WAIT.
  ENDMETHOD.

  METHOD new_id.
    " GUID_CREATE instead of CL_SYSTEM_UUID=>CREATE_UUID_X16_STATIC,
    " which does not exist on SAP_BASIS 700
    CALL FUNCTION 'GUID_CREATE'
      IMPORTING ev_guid_16 = id.
  ENDMETHOD.
ENDCLASS.
