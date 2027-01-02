CLASS ycl_aai_rest_async_task DEFINITION
  PUBLIC
  INHERITING FROM ycl_aai_rest_base
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    TYPES: BEGIN OF ty_async_s,
             id         TYPE string,
             chat_id    TYPE string,
             name       TYPE yde_aai_async_task_name,
             status     TYPE yde_aai_async_task_status,
             username   TYPE usnam,
             start_date TYPE yde_aai_async_task_start_date,
             start_time TYPE yde_aai_async_task_start_time,
             end_date   TYPE yde_aai_async_task_end_date,
             end_time   TYPE yde_aai_async_task_end_time,
             response   TYPE yde_aai_response,
             cancelled  TYPE abap_bool,
           END OF ty_async_s,

           ty_async_t TYPE STANDARD TABLE OF ty_async_s WITH EMPTY KEY,

           BEGIN OF ty_response_query_s,
             tasks TYPE ty_async_t,
           END OF ty_response_query_s,

           BEGIN OF ty_response_read_s,
             task TYPE ty_async_s,
           END OF ty_response_read_s,

           BEGIN OF ty_async_task_update_s,
             id      TYPE string,
             updated TYPE abap_bool,
             error   TYPE string,
           END OF ty_async_task_update_s.

    METHODS yif_aai_rest_resource~read REDEFINITION.

    METHODS yif_aai_rest_resource~update REDEFINITION.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS ycl_aai_rest_async_task IMPLEMENTATION.

  METHOD yif_aai_rest_resource~read.

    DATA: lt_rng_username TYPE RANGE OF yaai_async-username,
          lt_rng_date     TYPE RANGE OF yaai_log-log_date.

    DATA: ls_response_read  TYPE ty_response_read_s,
          ls_response_query TYPE ty_response_query_s.

    DATA: l_json     TYPE string,
          l_username TYPE syst-uname,
          l_object   TYPE ust12-objct,
          l_field1   TYPE ust12-field VALUE 'USER' ##NO_TEXT,
          l_field2   TYPE ust12-field VALUE 'ACTVT' ##NO_TEXT.

    DATA(l_id) = to_upper( i_o_request->get_form_field( name = 'id' ) ).
    DATA(l_datefrom) = i_o_request->get_form_field( name = 'datefrom' ).
    DATA(l_dateto) = i_o_request->get_form_field( name = 'dateto' ).

    l_username = to_upper( condense( i_o_request->get_form_field( name = 'username' ) ) ).

    SELECT SINGLE low
      FROM tvarvc
      WHERE name = @yif_aai_const=>c_chat_auth_obj_param
        AND type = 'P'
        AND numb = '0000'
       INTO @l_object.

    IF l_id IS NOT INITIAL.

      SELECT SINGLE id, chat_id, name, status, username,
                    startdate AS start_date, starttime AS start_time,
                    enddate AS end_date, endtime AS end_time, response, cancelled
        FROM yaai_async
       WHERE id = @l_id
        INTO @DATA(ls_async).

      DATA(l_allowed) = xsdbool( sy-subrc = 0 ).

      IF l_allowed = abap_true AND ls_async-username <> sy-uname AND l_object IS NOT INITIAL.

        AUTHORITY-CHECK OBJECT l_object
          ID l_field1  FIELD ls_async-username
          ID l_field2  FIELD '03'.

        l_allowed = xsdbool( sy-subrc = 0 ).

      ENDIF.

      IF l_allowed = abap_false.

        "Task not found or no authorization for the tasks of its owner
        i_o_response->set_status(
          EXPORTING
            code = 401
            reason = 'Unauthorized'
        ).

        RETURN.

      ENDIF.

      ls_response_read-task = CORRESPONDING #( ls_async ).

      l_json = /ui2/cl_json=>serialize(
        EXPORTING
          data = ls_response_read
          compress = abap_false
          pretty_name = /ui2/cl_json=>pretty_mode-camel_case
      ).

    ELSE.

      lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = sy-uname ) ).

      IF l_username IS NOT INITIAL.

        IF l_object IS NOT INITIAL.

          AUTHORITY-CHECK OBJECT l_object
            ID l_field1  FIELD l_username
            ID l_field2  FIELD '03'.

          IF sy-subrc = 0.
            lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = l_username ) ).
          ENDIF.

        ELSE.
          lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = l_username ) ).
        ENDIF.

      ENDIF.

      IF l_datefrom IS NOT INITIAL AND l_dateto IS NOT INITIAL.
        lt_rng_date = VALUE #( ( sign = 'I' option = 'BT' low = l_datefrom high = l_dateto ) ).
      ELSEIF l_datefrom IS NOT INITIAL AND l_dateto IS INITIAL.
        lt_rng_date = VALUE #( ( sign = 'I' option = 'EQ' low = l_datefrom ) ).
      ENDIF.

      SELECT id, chat_id, name, status, username,
             startdate AS start_date, starttime AS start_time, enddate AS end_date,
             endtime AS end_time, response, cancelled
      FROM yaai_async
        WHERE startdate IN @lt_rng_date
          AND username IN @lt_rng_username
          INTO TABLE @DATA(lt_async)
          UP TO 100 ROWS.                               "#EC CI_NOFIELD

      IF l_username IS NOT INITIAL.
        DELETE lt_async WHERE username <> l_username.
      ENDIF.

      ls_response_query-tasks = CORRESPONDING #( lt_async ).

      l_json = /ui2/cl_json=>serialize(
       EXPORTING
         data = ls_response_query
         compress = abap_false
         pretty_name = /ui2/cl_json=>pretty_mode-camel_case
      ).

    ENDIF.

    i_o_response->set_content_type( content_type = 'application/json' ).

    i_o_response->set_cdata(
      EXPORTING
        data = l_json
    ).

  ENDMETHOD.

  METHOD yif_aai_rest_resource~update.

    DATA ls_response_update TYPE ty_async_task_update_s.

    DATA l_json TYPE string.

    ls_response_update-id = to_upper( i_o_request->get_form_field( name = 'async_task_id' ) ).

    ls_response_update-updated = abap_false.

    DATA(l_action) = to_upper( i_o_request->get_form_field( name = 'action' ) ).

    IF ls_response_update-id IS INITIAL.

      "Not Found
      i_o_response->set_status(
        EXPORTING
          code = 404
          reason = 'Not Found'
      ).

      RETURN.

    ENDIF.

    IF l_action = 'CANCEL'.

      SELECT SINGLE chat_id, status
        FROM yaai_async
        WHERE id = @ls_response_update-id
        INTO @DATA(ls_async).

      IF sy-subrc <> 0.

        ls_response_update-error = |Async Task { ls_response_update-id } does not exist.|.

      ELSEIF ls_async-status <> yif_aai_async=>mc_task_created AND
             ls_async-status <> yif_aai_async=>mc_task_running.

        ls_response_update-error = |Async Task { ls_response_update-id } is not running.|.

      ELSE.

        "Stops the chat. It can be released in the chat list
        NEW ycl_aai_db(
          i_api = space
          i_id = ls_async-chat_id
        )->block_chat(
          IMPORTING
            e_blocked = ls_response_update-updated
        ).

        IF ls_response_update-updated = abap_true.

          UPDATE yaai_async
            SET cancelled = @abap_true
            WHERE id = @ls_response_update-id.

          NEW ycl_aai_async( )->update_status(
            EXPORTING
              i_task_id = CONV #( ls_response_update-id )
              i_status  = yif_aai_async=>mc_task_cancelled
          ).

        ELSE.
          ls_response_update-error = 'Error while trying to block the chat.'.
        ENDIF.

      ENDIF.

    ENDIF.

    l_json = /ui2/cl_json=>serialize(
      EXPORTING
        data = ls_response_update
        compress = abap_false
        pretty_name = /ui2/cl_json=>pretty_mode-camel_case
    ).

    i_o_response->set_content_type( content_type = 'application/json' ).

    i_o_response->set_cdata(
      EXPORTING
        data = l_json
    ).

  ENDMETHOD.

ENDCLASS.
