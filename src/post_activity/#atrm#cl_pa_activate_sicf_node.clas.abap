"! <p>
"! Post activity: activates a SICF service node, so that the service it
"! publishes (UI5 application, OData service, HTTP handler) can be called.
"! SICF nodes delivered in a package can arrive inactive after the import.
"! </p>
"! <p>
"! Parameters: URL (mandatory) is the path of the node below its host,
"! starting with /sap/, for example /sap/bc/ui5_ui5/sap/zmy_app; it must not
"! include the host. HOSTNAME (mandatory) is the virtual host of the node,
"! usually DEFAULT_HOST.
"! </p>
"! <p>
"! PRE: asks for execution only when the node is not active.
"! </p>
"! <p>
"! EXECUTE: activates the node with CL_ICF_TREE=&gt;ACTIVATE_NODE.
"! </p>
"! <p>
"! Notes: CL_ICF_TREE is called dynamically. The activation is not recorded
"! in a transport: it applies only to the system of the install.
"! </p>
CLASS /atrm/cl_pa_activate_sicf_node DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    CONSTANTS trm_pa TYPE flag VALUE 'X'. "#EC NOTEXT

    TYPES: ty_icfname   TYPE c LENGTH 15,
           ty_icfurlbuf TYPE c LENGTH 116.

    "! Asks for execution when the node is not active.
    "! @parameter url                | SICF path below the host, starting with /sap/
    "! @parameter hostname           | Virtual host of the node, e.g. DEFAULT_HOST
    "! @parameter messages           | Messages for the install log
    "! @parameter execute            | X when EXECUTE must run
    "! @raising   /atrm/cx_exception | Raised when the node cannot be checked
    CLASS-METHODS pre
      IMPORTING !url      TYPE string
                !hostname TYPE ty_icfname
      EXPORTING !messages TYPE /atrm/symsg_tab
                !execute  TYPE flag
      RAISING   /atrm/cx_exception.

    "! Activates the node.
    "! @parameter url                | SICF path below the host, starting with /sap/
    "! @parameter hostname           | Virtual host of the node, e.g. DEFAULT_HOST
    "! @parameter messages           | Messages for the install log
    "! @raising   /atrm/cx_exception | Raised when the activation fails
    CLASS-METHODS execute
      IMPORTING !url      TYPE string
                !hostname TYPE ty_icfname
      EXPORTING !messages TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.

  PROTECTED SECTION.

  PRIVATE SECTION.
    "! Reason for a URL that does not resolve to a SICF node
    "! @parameter url      | Url
    "! @parameter hostname | Hostname
    "! @parameter reason   | Reason text
    CLASS-METHODS not_found_reason
      IMPORTING !url          TYPE string
                !hostname     TYPE ty_icfname
      RETURNING VALUE(reason) TYPE string.

    "! Error message naming the action, the node and the reason
    "! @parameter action   | What failed (check, activate)
    "! @parameter url      | Url
    "! @parameter hostname | Hostname
    "! @parameter reason   | Reason text
    "! @parameter message  | Message text
    CLASS-METHODS error_message
      IMPORTING !action        TYPE string
                !url           TYPE string
                !hostname      TYPE ty_icfname
                !reason        TYPE string
      RETURNING VALUE(message) TYPE string.

ENDCLASS.


CLASS /atrm/cl_pa_activate_sicf_node IMPLEMENTATION.
  METHOD error_message.
    CONCATENATE 'Cannot' action 'SICF node' url 'on host' hostname INTO message SEPARATED BY space.
    CONCATENATE message ':' INTO message.
    CONCATENATE message reason INTO message SEPARATED BY space.
  ENDMETHOD.

  METHOD execute.
    DATA: icfurlbuf  TYPE ty_icfurlbuf,
          icfname    TYPE ty_icfname,
          root       TYPE REF TO cx_dynamic_check,
          lv_subrc   TYPE sy-subrc,
          lv_reason  TYPE string,
          lv_message TYPE string,
          ls_message LIKE LINE OF messages.

    icfurlbuf = url.
    icfname = hostname.
    TRY.
        CALL METHOD ('CL_ICF_TREE')=>activate_node
          EXPORTING  url                      = icfurlbuf
                     hostname                 = icfname
          EXCEPTIONS node_not_existing        = 1
                     enqueue_error            = 2
                     no_authority             = 3
                     url_and_nodeguid_space   = 4
                     url_and_nodeguid_fill_in = 5
                     OTHERS                   = 6.
        lv_subrc = sy-subrc.
        IF lv_subrc EQ 0.
          CONCATENATE 'Activated SICF node' url 'host' hostname INTO lv_message SEPARATED BY space.
          CONDENSE lv_message.
          cl_message_helper=>set_msg_vars_for_clike( lv_message ).
          MOVE-CORRESPONDING sy TO ls_message.
          ls_message-msgty = 'S'.
          APPEND ls_message TO messages.
        ELSE.
          " sy-msg* is not set by these exceptions: build the message here
          CASE lv_subrc.
            WHEN 1.
              lv_reason = not_found_reason( url      = url
                                            hostname = hostname ).
            WHEN 2.
              lv_reason = 'the node is locked by another user'.
            WHEN 3.
              lv_reason = 'no authorization to activate SICF nodes'.
            WHEN 4.
              lv_reason = 'the URL is empty'.
            WHEN OTHERS.
              lv_reason = 'unexpected error'.
          ENDCASE.
          lv_message = error_message( action   = `activate`
                                      url      = url
                                      hostname = hostname
                                      reason   = lv_reason ).
          /atrm/cx_exception=>raise( iv_message = lv_message
                                     iv_reason  = /atrm/cx_exception=>c_reason-generic ).
        ENDIF.
      CATCH cx_sy_dyn_call_error INTO root.
        /atrm/cx_exception=>raise( io_root   = root
                                   iv_reason = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.
  ENDMETHOD.

  METHOD not_found_reason.
    DATA lv_pattern TYPE string.

    " the URL is resolved below the host node: /default_host/sap/bc/x is not found
    CONCATENATE '/' hostname '/*' INTO lv_pattern.
    IF hostname IS NOT INITIAL AND url CP lv_pattern.
      reason = 'the URL must not include the host, start it with /sap/'.
    ELSE.
      reason = 'node not found'.
    ENDIF.
  ENDMETHOD.

  METHOD pre.
    DATA: icfname    TYPE ty_icfname,
          root       TYPE REF TO cx_dynamic_check,
          active     TYPE c,
          lv_subrc   TYPE sy-subrc,
          lv_reason  TYPE string,
          lv_message TYPE string.

    CLEAR execute.
    icfname = hostname.
    TRY.
        CALL METHOD ('CL_ICF_TREE')=>is_service_active
          EXPORTING  url                    = url
                     hostname               = icfname
          RECEIVING  active                 = active
          EXCEPTIONS invalid_url            = 1
                     empty_url_and_nodeguid = 2
                     internal_error         = 3
                     OTHERS                 = 4.
        lv_subrc = sy-subrc.
        IF lv_subrc EQ 0.
          IF active <> 'X'.
            execute = 'X'.
          ENDIF.
        ELSE.
          " sy-msg* is not set by these exceptions: build the message here
          CASE lv_subrc.
            WHEN 1.
              lv_reason = not_found_reason( url      = url
                                            hostname = hostname ).
            WHEN 2.
              lv_reason = 'the URL is empty'.
            WHEN 3.
              lv_reason = 'the URL could not be resolved (it must start with /, or no SICF authorization)'.
            WHEN OTHERS.
              lv_reason = 'unexpected error'.
          ENDCASE.
          lv_message = error_message( action   = `check`
                                      url      = url
                                      hostname = hostname
                                      reason   = lv_reason ).
          /atrm/cx_exception=>raise( iv_message = lv_message
                                     iv_reason  = /atrm/cx_exception=>c_reason-generic ).
        ENDIF.
      CATCH cx_sy_dyn_call_error INTO root.
        /atrm/cx_exception=>raise( io_root   = root
                                   iv_reason = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
