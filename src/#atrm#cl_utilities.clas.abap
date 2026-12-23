CLASS /atrm/cl_utilities DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPE-POOLS abap.

    TYPES: tyt_ko100       TYPE STANDARD TABLE OF ko100 WITH DEFAULT KEY,
           tyt_tadir       TYPE STANDARD TABLE OF tadir WITH DEFAULT KEY,
           tyt_installdevc TYPE STANDARD TABLE OF /atrm/instdevc WITH DEFAULT KEY,
           tyt_installtr   TYPE STANDARD TABLE OF /atrm/installtr WITH DEFAULT KEY,
           tyt_trnspacett  TYPE STANDARD TABLE OF trnspacett WITH DEFAULT KEY.

    "! Check if current user is authorized to execute TRM functions
    "! @parameter authorized | 'X' if authorized
    CLASS-METHODS check_functions_authorization
      RETURNING VALUE(authorized) TYPE flag.

    "! Get a binary file from the application server
    "! @parameter file_path | Absolute path to the binary file
    "! @parameter file      | File content as xstring (initial when the file is empty)
    CLASS-METHODS get_binary_file
      IMPORTING file_path TYPE string
      EXPORTING file      TYPE xstring
      RAISING   /atrm/cx_exception.

    "! Write a binary file to the application server
    "! @parameter file_path | Absolute path to the binary file
    "! @parameter file      | File content as xstring
    CLASS-METHODS write_binary_file
      IMPORTING file_path TYPE string
                file      TYPE xstring
      RAISING   /atrm/cx_exception.

    "! Get the DIR_TRANS path from system profile
    "! @parameter dir_trans | DIR_TRANS path
    CLASS-METHODS get_dir_trans
      EXPORTING dir_trans TYPE pfevalue
      RAISING   /atrm/cx_exception.

    "! Get the current operating system's file system
    "! @parameter file_sys | OS
    CLASS-METHODS get_file_sys
      EXPORTING file_sys TYPE filesys
      RAISING   /atrm/cx_exception.

    "! Get the default transport layer
    "! @parameter layer | Transport layer
    CLASS-METHODS get_default_transport_layer
      EXPORTING layer TYPE devlayer
      RAISING   /atrm/cx_exception.

    "! Get supported object types from transport configuration
    "! @parameter object_text | Supported object types
    CLASS-METHODS get_supported_object_types
      EXPORTING object_text TYPE tyt_ko100
      RAISING   /atrm/cx_exception.

    "! Add install devclasses into TRM install devclass list
    "! @parameter installdevc | Devclasses to add
    CLASS-METHODS add_install_devclass
      IMPORTING installdevc TYPE tyt_installdevc
      RAISING   /atrm/cx_exception.

    "! Replace the transports recorded for an installed TRM package
    "! @parameter package_name     | Package name
    "! @parameter package_registry | Package registry
    "! @parameter installtr        | Transports imported by the installation
    CLASS-METHODS set_install_transports
      IMPORTING package_name     TYPE /atrm/package_name
                package_registry TYPE /atrm/package_registry
                installtr        TYPE tyt_installtr
      RAISING   /atrm/cx_exception.

    "! Wrapper for TR_TADIR_INTERFACE to register objects in the TADIR table
    "! @parameter pgmid     | Program ID
    "! @parameter object    | Object type
    "! @parameter objname   | Name of the object
    "! @parameter devclass  | (Optional) Development class the object belongs to
    "! @parameter srcsystem | (Optional) Logical system the object originates from
    "! @parameter author    | (Optional) Author of the object
    "! @parameter genflag   | (Optional) Generation flag (X = generated object)
    CLASS-METHODS tadir_interface
      IMPORTING pgmid     TYPE pgmid
                object    TYPE trobjtype
                objname   TYPE sobj_name
                devclass  TYPE devclass   OPTIONAL
                srcsystem TYPE srcsystem  OPTIONAL
                author    TYPE responsibl OPTIONAL
                genflag   TYPE genflag    OPTIONAL
      RAISING   /atrm/cx_exception.

    "! Add and activate a custom namespace entry in the system
    "! @parameter namespace  | Namespace key to be added
    "! @parameter replicense | Repair license key for the namespace
    "! @parameter texts      | Text descriptions for the namespace (multilingual)
    CLASS-METHODS add_namespace
      IMPORTING namespace  TYPE namespace
                replicense TYPE trnlicense
                texts      TYPE tyt_trnspacett
      RAISING   /atrm/cx_exception.

    "! Reads messages from memory (e.g., after SUBMIT) and appends them to the provided message table
    "! @parameter messages | Message table to append entries from memory
    CLASS-METHODS append_messages_from_memory
      CHANGING messages TYPE /atrm/symsg_tab.

    "! Returns for all objects the transport request that locks them, if any
    "! @parameter objects | TADIR key table to check for locks
    "! @parameter locks   | Table with object keys and corresponding lock
    CLASS-METHODS get_objs_locks
      IMPORTING objects      TYPE tyt_tadir
      RETURNING VALUE(locks) TYPE /atrm/object_lock_t.

    "! Update a TRM package
    "! @parameter package               | Package data
    CLASS-METHODS update_package
      IMPORTING package TYPE /atrm/packages
      RAISING   /atrm/cx_exception.

    "! Restore (or remove) a package record with its install devclasses and transports, in one LUW
    "! @parameter package        | Package data
    "! @parameter package_exists | 'X' to write the package record, ' ' to delete it
    "! @parameter installdevc    | Install devclasses replacing the current ones
    "! @parameter installtr      | Install transports replacing the current ones
    METHODS restore_install_metadata
      IMPORTING package        TYPE /atrm/packages
                package_exists TYPE flag
                installdevc    TYPE tyt_installdevc
                installtr      TYPE tyt_installtr OPTIONAL
      RAISING   /atrm/cx_exception.

    "! Delete install devclasses from TRM install devclass list
    "! @parameter installdevc | Devclasses to delete (key fields are used)
    CLASS-METHODS delete_install_devclass
      IMPORTING installdevc TYPE tyt_installdevc
      RAISING   /atrm/cx_exception.

    "! Get the system ID of the system reached through an RFC destination
    "! @parameter rfcdest | RFC destination (NONE = current system)
    "! @parameter dest    | System ID
    CLASS-METHODS get_dest
      IMPORTING rfcdest     TYPE rfcdest DEFAULT 'NONE'
      RETURNING VALUE(dest) TYPE sysysid
      RAISING   /atrm/cx_exception.

    "! Get the HTTP(S) URL of this system's ICF server (protocol://host:port[/service]),
    "! determined the same way as SICF "Test Service"
    "! @parameter service  | (Optional) ICF service path (e.g. /ztrmserver): appended to the URL,
    "!                       its logon settings decide HTTP or HTTPS
    "! @parameter base_url | URL, e.g. https://myhost.domain.com:44300/ztrmserver (no service: https://myhost.domain.com:44300)
    CLASS-METHODS get_http_base_url
      IMPORTING service         TYPE string OPTIONAL
      RETURNING VALUE(base_url) TYPE string
      RAISING   /atrm/cx_exception.

    "! Invalidate the table buffer of a table on every application server: the next reads go to the
    "! database. tp writes the imported rows outside the application server, so buffered reads
    "! (e.g. the package API and the transport checks reading TDEVC and TADIR) can still return
    "! the state before an import until the next buffer synchronization
    "! @parameter tabname | Buffered table
    CLASS-METHODS reset_table_buffer
      IMPORTING tabname TYPE tabname
      RAISING   /atrm/cx_exception.

    "! Client the backend runs in, with its change and transport setting (SCC4)
    "! @parameter client     | Logon client
    "! @parameter cccoractiv | T000-CCCORACTIV: 3 means no transports allowed
    CLASS-METHODS get_client
      EXPORTING client     TYPE mandt
                cccoractiv TYPE cccoractiv.

  PROTECTED SECTION.

  PRIVATE SECTION.
    CLASS-METHODS enqueue
      IMPORTING mode_rstable TYPE enqmode DEFAULT 'E'
                tabname      TYPE tabname
      RAISING   /atrm/cx_exception.

    CLASS-METHODS dequeue
      IMPORTING mode_rstable TYPE enqmode DEFAULT 'E'
                tabname      TYPE tabname
      RAISING   /atrm/cx_exception.
ENDCLASS.


CLASS /atrm/cl_utilities IMPLEMENTATION.
  METHOD check_functions_authorization.
    AUTHORITY-CHECK OBJECT 'ZTRM_AUTH' ID 'ACTVT' FIELD '16'.
    IF sy-subrc <> 0.
      CLEAR authorized.
    ELSE.
      authorized = 'X'.
    ENDIF.
  ENDMETHOD.

  METHOD enqueue.
    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING  mode_rstable   = mode_rstable
                 tabname        = tabname
      EXCEPTIONS foreign_lock   = 1
                 system_failure = 2
                 OTHERS         = 3.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_reason = /atrm/cx_exception=>c_reason-enqueue_error ).
    ENDIF.
  ENDMETHOD.

  METHOD dequeue.
    CALL FUNCTION 'DEQUEUE_E_TABLE'
      EXPORTING mode_rstable = mode_rstable
                tabname      = tabname.
  ENDMETHOD.

  METHOD get_binary_file.
    DATA: lv_subrc   TYPE sysubrc,
          lv_os_msg  TYPE c LENGTH 255,
          lv_message TYPE string,
          lo_file    TYPE REF TO cx_sy_file_access_error.

    TRY.
        OPEN DATASET file_path FOR INPUT IN BINARY MODE MESSAGE lv_os_msg.
        lv_subrc = sy-subrc.
      CATCH cx_sy_file_access_error INTO lo_file.
        /atrm/cx_exception=>raise( io_root = lo_file ).
    ENDTRY.
    IF lv_subrc <> 0.
      " file does not exist or cannot be opened at OS level
      CONCATENATE 'File' file_path 'not found' INTO lv_message SEPARATED BY space. "#EC NOTEXT
      IF lv_os_msg IS NOT INITIAL.
        CONCATENATE lv_message ' (' lv_os_msg ')' INTO lv_message.
      ENDIF.
      /atrm/cx_exception=>raise( iv_message = lv_message
                                 iv_reason  = /atrm/cx_exception=>c_reason-not_found ).
    ENDIF.
    TRY.
        READ DATASET file_path INTO file.
        lv_subrc = sy-subrc.
      CATCH cx_sy_file_access_error INTO lo_file.
        CLOSE DATASET file_path.
        /atrm/cx_exception=>raise( io_root = lo_file ).
    ENDTRY.
    CLOSE DATASET file_path.
    " 4 = end of file: the file is empty, not unreadable
    IF lv_subrc <> 0 AND lv_subrc <> 4.
      CONCATENATE 'Couldn''t read file' file_path INTO lv_message SEPARATED BY space. "#EC NOTEXT
      /atrm/cx_exception=>raise( iv_message = lv_message ).
    ENDIF.
  ENDMETHOD.

  METHOD write_binary_file.
    DATA lv_subrc TYPE sysubrc.

    OPEN DATASET file_path FOR OUTPUT IN BINARY MODE.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
    TRANSFER file TO file_path.
    lv_subrc = sy-subrc.
    CLOSE DATASET file_path.
    IF lv_subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
  ENDMETHOD.

  METHOD get_dir_trans.
    DATA lv_param_name TYPE pfeparname.

    lv_param_name = 'DIR_TRANS'.
    CALL FUNCTION 'SXPG_PROFILE_PARAMETER_GET'
      EXPORTING  parameter_name  = lv_param_name
      IMPORTING  parameter_value = dir_trans
      EXCEPTIONS OTHERS          = 1.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
  ENDMETHOD.

  METHOD get_file_sys.
    SELECT SINGLE filesys INTO file_sys FROM opsystem WHERE opsys = sy-opsys.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_message = 'File system not found' "#EC NOTEXT
                                 iv_reason  = /atrm/cx_exception=>c_reason-not_found ).
    ENDIF.
  ENDMETHOD.

  METHOD get_default_transport_layer.
    CALL FUNCTION 'TR_GET_TRANSPORT_TARGET'
      EXPORTING  iv_use_default    = 'X'
                 iv_get_layer_only = 'X'
      IMPORTING  ev_layer          = layer
      EXCEPTIONS OTHERS            = 1.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
  ENDMETHOD.

  METHOD get_supported_object_types.
    DATA: lt_lang_objects LIKE object_text,
          ls_lang_objects LIKE LINE OF lt_lang_objects.

    CALL FUNCTION 'TR_OBJECT_TABLE'
      TABLES     wt_object_text = object_text
      EXCEPTIONS OTHERS         = 1.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.

    " add LANG supported objects
    MOVE object_text[] TO lt_lang_objects[].
    DELETE lt_lang_objects WHERE pgmid <> 'R3TR' AND pgmid <> 'LIMU' OR object = 'ADIR'.
    LOOP AT lt_lang_objects INTO ls_lang_objects.
      ls_lang_objects-pgmid = 'LANG'.
      READ TABLE object_text TRANSPORTING NO FIELDS WITH KEY pgmid  = ls_lang_objects-pgmid
                                                             object = ls_lang_objects-object.
      CHECK sy-subrc <> 0.
      APPEND ls_lang_objects TO object_text.
    ENDLOOP.
  ENDMETHOD.

  METHOD add_install_devclass.
    DATA ls_installdevc LIKE LINE OF installdevc.

    enqueue( tabname = '/ATRM/INSTDEVC' ).
    LOOP AT installdevc INTO ls_installdevc.
      MODIFY /atrm/instdevc FROM ls_installdevc.
    ENDLOOP.
    COMMIT WORK AND WAIT.
    dequeue( tabname = '/ATRM/INSTDEVC' ).
  ENDMETHOD.

  METHOD tadir_interface.
    CALL FUNCTION 'TR_TADIR_INTERFACE'
      EXPORTING  wi_test_modus      = ' '
                 wi_tadir_pgmid     = pgmid
                 wi_tadir_object    = object
                 wi_tadir_obj_name  = objname
                 wi_tadir_devclass  = devclass
                 wi_tadir_srcsystem = srcsystem
                 wi_tadir_author    = author
                 wi_set_genflag     = genflag
*                 iv_no_pak_check    = 'X'
      EXCEPTIONS OTHERS             = 1.
    IF sy-subrc <> 0.
      IF sy-msgid EQ 'TO' AND ( sy-msgno EQ '123' OR sy-msgno EQ '140' OR sy-msgno EQ '131' OR sy-msgno EQ '124' ).
        " 123: changes to an object that has a namespace not in system
        " 140: changes to an object without the right namespace
        " 131: test objects cannot be created in foreign namespaces
        " 124: object cannot be assigned to package (e.g. namespaced object in a customer package)
        DATA: trint_devclass  LIKE devclass,
              trint_srcsystem LIKE srcsystem,
              trint_author    LIKE author.
        IF devclass IS NOT INITIAL.
          trint_devclass = devclass.
        ELSE.
          trint_devclass = '~'.
        ENDIF.
        IF srcsystem IS NOT INITIAL.
          trint_srcsystem = srcsystem.
        ELSE.
          trint_srcsystem = '~'.
        ENDIF.
        IF author IS NOT INITIAL.
          trint_author = author.
        ELSE.
          trint_author = '~'.
        ENDIF.
        CALL FUNCTION 'TRINT_TADIR_MODIFY'
          EXPORTING  pgmid                = pgmid
                     object               = object
                     obj_name             = objname
                     devclass             = trint_devclass
                     srcsystem            = trint_srcsystem
                     author               = trint_author
          EXCEPTIONS object_exists_global = 1
                     object_exists_local  = 2
                     object_has_no_tadir  = 3
                     OTHERS               = 4.
        IF sy-subrc <> 0.
          /atrm/cx_exception=>raise( ).
        ENDIF.
      ELSE.
        /atrm/cx_exception=>raise( ).
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD add_namespace.
    DATA: ls_trnspacet  TYPE trnspacet,
          ls_trnspacett TYPE trnspacett.

    ls_trnspacet-namespace  = namespace.
    ls_trnspacet-role       = 'C'.
    ls_trnspacet-changeuser = sy-uname.
    ls_trnspacet-changedate = sy-datum.
    ls_trnspacet-replicense = replicense.
    INSERT trnspacet FROM ls_trnspacet.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_reason = /atrm/cx_exception=>c_reason-insert_error ).
    ENDIF.

    LOOP AT texts INTO ls_trnspacett.
      CHECK ls_trnspacett-spras IS NOT INITIAL.
      ls_trnspacett-namespace = namespace.
      INSERT trnspacett FROM ls_trnspacett.
      IF sy-subrc <> 0.
        /atrm/cx_exception=>raise( iv_reason = /atrm/cx_exception=>c_reason-insert_error ).
      ENDIF.
    ENDLOOP.

    CALL FUNCTION 'TR_ACTIVATE_NAMESPACE'
      EXPORTING  iv_namespace         = namespace
      EXCEPTIONS deletion_not_allowed = 1
                 OTHERS               = 2.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.

    UPDATE trnspace SET editflag = 'X' WHERE namespace = namespace.

    COMMIT WORK AND WAIT.
  ENDMETHOD.

  METHOD append_messages_from_memory.
    DATA: lt_list_tab  TYPE TABLE OF abaplist,
          lt_ascii_tab TYPE soli_tab,
          ls_ascii     LIKE LINE OF lt_ascii_tab,
          lv_lines     TYPE i,
          ls_message   LIKE LINE OF messages.

    CALL FUNCTION 'LIST_FROM_MEMORY'
      TABLES     listobject = lt_list_tab
      EXCEPTIONS not_found  = 1
                 OTHERS     = 2.
    IF sy-subrc <> 0.
      CALL FUNCTION 'LIST_FREE_MEMORY'
        EXCEPTIONS error_message = 0
                   OTHERS        = 0.
      RETURN.
    ENDIF.
    CALL FUNCTION 'LIST_TO_ASCI'
      TABLES     listasci           = lt_ascii_tab
                 listobject         = lt_list_tab
      EXCEPTIONS empty_list         = 1
                 list_index_invalid = 2
                 error_message      = 3
                 OTHERS             = 4.
    IF sy-subrc <> 0.
      CLEAR lt_ascii_tab.
    ENDIF.
    CALL FUNCTION 'LIST_FREE_MEMORY'
      EXCEPTIONS error_message = 0
                 OTHERS        = 0.
    DESCRIBE TABLE lt_ascii_tab LINES lv_lines.
    IF lv_lines GE 3.
      READ TABLE lt_ascii_tab INTO ls_ascii INDEX 2.
      IF '-' CO ls_ascii-line.
        DELETE lt_ascii_tab FROM 1 TO 3.
      ENDIF.
    ENDIF.
    CLEAR ls_ascii.
    LOOP AT lt_ascii_tab INTO ls_ascii.
      CHECK ls_ascii-line IS NOT INITIAL.
      CLEAR ls_message.
      CONDENSE ls_ascii-line.
      cl_message_helper=>set_msg_vars_for_clike( ls_ascii-line ).
      MOVE-CORRESPONDING sy TO ls_message.
      ls_message-msgty = 'I'.
      READ TABLE messages TRANSPORTING NO FIELDS WITH KEY table_line = ls_message.
      CHECK sy-subrc <> 0.
      APPEND ls_message TO messages.
    ENDLOOP.
  ENDMETHOD.

  METHOD get_objs_locks.
    " Read the CTS lock table (TLOCK) through TR_CHECK_OBJECT_LOCK: an object changed inside
    " a request is recorded with its sub-object (e.g. LIMU REPS for R3TR PROG), so looking
    " for the R3TR key in E071 would miss it
    DATA: ls_object     LIKE LINE OF objects,
          lv_pgmid      TYPE e071-pgmid,
          lv_object     TYPE e071-object,
          lv_obj_name   TYPE e071-obj_name,
          lv_locked     TYPE trpari-s_checked,
          lv_lock_order TYPE e070-trkorr,
          lv_lock_task  TYPE e070-trkorr.
    FIELD-SYMBOLS: <fs_obj_lock> TYPE /atrm/object_lock.

    LOOP AT objects INTO ls_object.
      READ TABLE locks TRANSPORTING NO FIELDS WITH KEY pgmid    = ls_object-pgmid
                                                       object   = ls_object-object
                                                       obj_name = ls_object-obj_name.
      CHECK sy-subrc <> 0.
      CLEAR: lv_locked,
             lv_lock_order,
             lv_lock_task.
      lv_pgmid = ls_object-pgmid.
      lv_object = ls_object-object.
      lv_obj_name = ls_object-obj_name.
      CALL FUNCTION 'TR_CHECK_OBJECT_LOCK'
        EXPORTING  wi_pgmid             = lv_pgmid
                   wi_object            = lv_object
                   wi_objname           = lv_obj_name
        IMPORTING  we_locked            = lv_locked
                   we_lock_order        = lv_lock_order
                   we_lock_task         = lv_lock_task
        EXCEPTIONS empty_key            = 1
                   no_systemname        = 2
                   no_systemtype        = 3
                   unallowed_lock_order = 4
                   OTHERS               = 5.
      IF sy-subrc <> 0 OR lv_locked IS INITIAL.
        CONTINUE.
      ENDIF.
      UNASSIGN <fs_obj_lock>.
      APPEND INITIAL LINE TO locks ASSIGNING <fs_obj_lock>.
      <fs_obj_lock>-pgmid    = ls_object-pgmid.
      <fs_obj_lock>-object   = ls_object-object.
      <fs_obj_lock>-obj_name = ls_object-obj_name.
      IF lv_lock_order IS NOT INITIAL.
        <fs_obj_lock>-trkorr = lv_lock_order.
      ELSE.
        <fs_obj_lock>-trkorr = lv_lock_task.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD update_package.
    DATA: subrc   TYPE i,
          lo_badi TYPE REF TO /atrm/trm_package_data.

    enqueue( tabname = '/ATRM/PACKAGES' ).
    MODIFY /atrm/packages FROM package.
    subrc = sy-subrc.
    IF subrc EQ 0.
      COMMIT WORK AND WAIT.
    ENDIF.
    dequeue( tabname = '/ATRM/PACKAGES' ).
    IF subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
    TRY.
        GET BADI lo_badi.
        CALL BADI lo_badi->trm_packages_change
          EXPORTING data = package.
      CATCH cx_badi_not_implemented
            cx_badi_initial_reference.
    ENDTRY.
  ENDMETHOD.

  METHOD restore_install_metadata.
    DATA: ls_installdevc LIKE LINE OF installdevc,
          ls_installtr   LIKE LINE OF installtr,
          lo_badi        TYPE REF TO /atrm/trm_package_data.

    enqueue( tabname = '/ATRM/PACKAGES' ).
    enqueue( tabname = '/ATRM/INSTDEVC' ).
    enqueue( tabname = '/ATRM/INSTALLTR' ).

    IF package_exists EQ 'X'.
      MODIFY /atrm/packages FROM package.
      IF sy-subrc <> 0.
        ROLLBACK WORK.
        dequeue( tabname = '/ATRM/INSTALLTR' ).
        dequeue( tabname = '/ATRM/INSTDEVC' ).
        dequeue( tabname = '/ATRM/PACKAGES' ).
        /atrm/cx_exception=>raise( ).
      ENDIF.
    ELSE.
      DELETE FROM /atrm/packages
        WHERE package_name     = package-package_name
          AND package_registry = package-package_registry.
    ENDIF.

    DELETE FROM /atrm/instdevc
      WHERE package_name     = package-package_name
        AND package_registry = package-package_registry.

    LOOP AT installdevc INTO ls_installdevc.
      MODIFY /atrm/instdevc FROM ls_installdevc.
      IF sy-subrc <> 0.
        ROLLBACK WORK.
        dequeue( tabname = '/ATRM/INSTALLTR' ).
        dequeue( tabname = '/ATRM/INSTDEVC' ).
        dequeue( tabname = '/ATRM/PACKAGES' ).
        /atrm/cx_exception=>raise( ).
      ENDIF.
    ENDLOOP.

    DELETE FROM /atrm/installtr
      WHERE package_name     = package-package_name
        AND package_registry = package-package_registry.

    LOOP AT installtr INTO ls_installtr.
      ls_installtr-package_name     = package-package_name.
      ls_installtr-package_registry = package-package_registry.
      MODIFY /atrm/installtr FROM ls_installtr.
      IF sy-subrc <> 0.
        ROLLBACK WORK.
        dequeue( tabname = '/ATRM/INSTALLTR' ).
        dequeue( tabname = '/ATRM/INSTDEVC' ).
        dequeue( tabname = '/ATRM/PACKAGES' ).
        /atrm/cx_exception=>raise( ).
      ENDIF.
    ENDLOOP.

    COMMIT WORK AND WAIT.
    dequeue( tabname = '/ATRM/INSTALLTR' ).
    dequeue( tabname = '/ATRM/INSTDEVC' ).
    dequeue( tabname = '/ATRM/PACKAGES' ).

    IF package_exists = 'X'.
      TRY.
          GET BADI lo_badi.
          CALL BADI lo_badi->trm_packages_change
            EXPORTING data = package.
        CATCH cx_badi_not_implemented
              cx_badi_initial_reference.
      ENDTRY.
    ENDIF.
  ENDMETHOD.

  METHOD set_install_transports.
    DATA ls_installtr LIKE LINE OF installtr.

    enqueue( tabname = '/ATRM/INSTALLTR' ).
    DELETE FROM /atrm/installtr
      WHERE package_name     = package_name
        AND package_registry = package_registry.
    LOOP AT installtr INTO ls_installtr.
      ls_installtr-package_name     = package_name.
      ls_installtr-package_registry = package_registry.
      MODIFY /atrm/installtr FROM ls_installtr.
      IF sy-subrc <> 0.
        ROLLBACK WORK.
        dequeue( tabname = '/ATRM/INSTALLTR' ).
        /atrm/cx_exception=>raise( ).
      ENDIF.
    ENDLOOP.
    COMMIT WORK AND WAIT.
    dequeue( tabname = '/ATRM/INSTALLTR' ).
  ENDMETHOD.

  METHOD delete_install_devclass.
    IF installdevc IS INITIAL.
      RETURN.
    ENDIF.
    enqueue( tabname = '/ATRM/INSTDEVC' ).
    DELETE /atrm/instdevc FROM TABLE installdevc.
    COMMIT WORK AND WAIT.
    dequeue( tabname = '/ATRM/INSTDEVC' ).
  ENDMETHOD.

  METHOD get_dest.
    DATA ls_rfcsi TYPE rfcsi.

    CALL FUNCTION 'RFC_SYSTEM_INFO' DESTINATION rfcdest
      IMPORTING  rfcsi_export = ls_rfcsi
      EXCEPTIONS OTHERS       = 1.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
    dest = ls_rfcsi-rfcsysid.
  ENDMETHOD.

  METHOD get_http_base_url.
    " same logic as SICF -> Test Service (RSICFTREE, form TEST_SERVICE)
    DATA: lv_hostnumber TYPE icfhostnum,
          lv_hostnr     TYPE i,
          lv_url        TYPE string,
          ls_actlogin   TYPE icflogin,
          lv_protocol   TYPE sy-index,
          lv_virt_idx   TYPE sy-index,
          lv_scheme     TYPE string,
          lv_host       TYPE string,
          lv_port       TYPE string,
          lv_message    TYPE string.

    SELECT SINGLE hostnumber FROM icfvirhost
      INTO lv_hostnumber
      WHERE icf_name = 'DEFAULT_HOST'
        AND protocol = 'HTTP'.
    IF sy-subrc <> 0.
      CLEAR lv_hostnumber.
    ENDIF.
    lv_hostnr = lv_hostnumber.
    lv_virt_idx = lv_hostnumber.

    " protocol: HTTPS if the service logon settings require SSL
    lv_scheme = 'http'.
    IF service IS NOT INITIAL.
      lv_url = service.
      IF lv_url(1) <> '/'.
        CONCATENATE '/' lv_url INTO lv_url.
      ENDIF.
      TRANSLATE lv_url TO LOWER CASE.
      CALL FUNCTION 'HTTP_GET_HANDLER_LIST'
        EXPORTING  url                 = lv_url
                   hostnumber          = lv_hostnr
                   enable_statistic    = 0
        IMPORTING  actlogin            = ls_actlogin
        EXCEPTIONS no_virtual_host     = 1
                   host_inactive       = 2
                   empty_url           = 3
                   empty_url_component = 4
                   wrong_url           = 5
                   url_no_handler      = 6
                   service_inactive    = 7
                   cyclic_alias_error  = 8
                   broken_alias_error  = 9
                   OTHERS              = 10.
      IF sy-subrc <> 0.
        CONCATENATE 'ICF service' lv_url 'not found or inactive' INTO lv_message SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_message ).
      ENDIF.
      IF ls_actlogin-protsec = 'S' OR ls_actlogin-protsec = 'X'.
        lv_scheme = 'https'.
      ENDIF.
    ENDIF.

    IF lv_scheme = 'https'.
      lv_protocol = 2.
    ELSE.
      lv_protocol = 1.
    ENDIF.

    CALL FUNCTION 'TH_GET_VIRT_HOST_DATA'
      EXPORTING  protocol       = lv_protocol
                 virt_idx       = lv_virt_idx
      IMPORTING  hostname       = lv_host
                 port           = lv_port
      EXCEPTIONS not_found      = 1
                 internal_error = 2
                 OTHERS         = 3.
    IF sy-subrc <> 0 AND lv_protocol = 1.
      " HTTP port not active: try HTTPS
      lv_protocol = 2.
      CALL FUNCTION 'TH_GET_VIRT_HOST_DATA'
        EXPORTING  protocol       = lv_protocol
                   virt_idx       = lv_virt_idx
        IMPORTING  hostname       = lv_host
                   port           = lv_port
        EXCEPTIONS not_found      = 1
                   internal_error = 2
                   OTHERS         = 3.
      IF sy-subrc = 0.
        lv_scheme = 'https'.
      ENDIF.
    ENDIF.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_message = 'No active HTTP/HTTPS port found in ICM' ).
    ENDIF.

    " lv_url is the normalized service path (empty if no service was passed)
    CONCATENATE lv_scheme '://' lv_host ':' lv_port lv_url INTO base_url.
    TRANSLATE base_url TO LOWER CASE.
  ENDMETHOD.

  METHOD reset_table_buffer.
    DATA: lv_subrc      TYPE sy-subrc,
          lv_tbx_reset  TYPE abap_bool,
          lv_message    TYPE string,
          lv_pufferung  TYPE dd09l-pufferung,
          lv_buff_id    TYPE i,
          lv_sbuf_reset TYPE rs38l_fnam VALUE 'SBUF_RESET_BUFFERED_TABLE'. "#EC NOTEXT

    IF tabname IS INITIAL.
      /atrm/cx_exception=>raise( iv_message = 'No table name' ).
    ENDIF.

    " this server first, then the other application servers (REST calls can reach any of them).
    " When the other servers can't be reset (or REMOTE isn't known on this release),
    " this server is reset alone: the RFC session that called runs here.
    " Called through a variable: a static call would make it a required SAP entry of the package,
    " and the install on releases without it (e.g. SAP_BASIS 700) would abort
    TRY.
        CALL FUNCTION lv_sbuf_reset
          EXPORTING  remote  = 'X'
                     tabname = tabname
          EXCEPTIONS OTHERS  = 1.
        lv_subrc = sy-subrc.
      CATCH cx_sy_dyn_call_illegal_func.
        " SBUF_RESET_BUFFERED_TABLE doesn't exist on old releases (e.g. SAP_BASIS 700)
        lv_tbx_reset = abap_true.
      CATCH cx_sy_dyn_call_error.
        lv_subrc = 1.
    ENDTRY.

    IF lv_tbx_reset = abap_false.
      IF lv_subrc = 0.
        RETURN.
      ENDIF.
      CALL FUNCTION lv_sbuf_reset
        EXPORTING  tabname = tabname
        EXCEPTIONS OTHERS  = 1.
      lv_subrc = sy-subrc.
      " SAP_BASIS 702 (kernel 722): the local invalidation (DB_TBX INVAL_HERE) of a single record
      " buffered table such as TDEVC fails (RESET_ERROR, DB_TBX return code 9404), while
      " SBUF_TBX_RESET with SYNC works: it is used as on old releases
      IF lv_subrc <> 0.
        lv_tbx_reset = abap_true.
      ENDIF.
    ENDIF.

    IF lv_tbx_reset = abap_true.
      " Old releases, or the newer API failed: SBUF_TBX_RESET with SYNC invalidates the table on this server and writes a
      " synchronization record, so the other application servers invalidate it at their next
      " buffer synchronization. Single record buffered tables (e.g. TDEVC, TADIR) live in their
      " own buffer (1), generic and fully buffered tables in the generic buffer (0)
      SELECT SINGLE pufferung FROM dd09l
        INTO lv_pufferung
        WHERE tabname  = tabname
          AND as4local = 'A'
          AND as4vers  = '0000'.
      IF sy-subrc <> 0 OR lv_pufferung IS INITIAL.
        " not buffered: nothing to reset
        RETURN.
      ENDIF.
      IF lv_pufferung = 'P'.
        lv_buff_id = 1.
      ELSE.
        lv_buff_id = 0.
      ENDIF.
      TRY.
          CALL FUNCTION 'SBUF_TBX_RESET'
            EXPORTING  buff_id = lv_buff_id
                       sync    = 'X'
                       tabname = tabname
            EXCEPTIONS OTHERS  = 1.
          lv_subrc = sy-subrc.
        CATCH cx_sy_dyn_call_error.
          lv_subrc = 1.
      ENDTRY.
    ENDIF.

    IF lv_subrc <> 0.
      CONCATENATE 'Table buffer of' tabname 'could not be reset' INTO lv_message SEPARATED BY space.
      /atrm/cx_exception=>raise( iv_message = lv_message ).
    ENDIF.
  ENDMETHOD.

  METHOD get_client.
    client = sy-mandt.
    SELECT SINGLE cccoractiv FROM t000
      INTO cccoractiv
      WHERE mandt = sy-mandt.
  ENDMETHOD.
ENDCLASS.
