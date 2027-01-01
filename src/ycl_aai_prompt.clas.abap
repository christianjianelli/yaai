CLASS ycl_aai_prompt DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    INTERFACES yif_aai_prompt.

    ALIASES mo_prompt_template FOR yif_aai_prompt~mo_prompt_template.
    ALIASES mr_params FOR yif_aai_prompt~mr_params.
    ALIASES generate_prompt_from_template FOR yif_aai_prompt~generate_prompt_from_template.
    ALIASES get_prompt FOR yif_aai_prompt~get_prompt.

    ALIASES m_placeholder_begin FOR yif_aai_prompt~m_placeholder_begin.
    ALIASES m_placeholder_end FOR yif_aai_prompt~m_placeholder_end.

    METHODS constructor
      IMPORTING
        i_o_prompt_template TYPE REF TO yif_aai_prompt_template OPTIONAL
        i_s_params          TYPE data OPTIONAL.

  PROTECTED SECTION.

  PRIVATE SECTION.

ENDCLASS.



CLASS YCL_aai_PROMPT IMPLEMENTATION.


  METHOD constructor.

    me->m_placeholder_begin = yif_aai_const=>c_placeholder_pattern. "% (percentage sign)
    me->m_placeholder_end = me->m_placeholder_begin.

    IF i_o_prompt_template IS SUPPLIED.
      me->mo_prompt_template = i_o_prompt_template.
    ENDIF.

    IF i_s_params IS SUPPLIED.

      TRY.

          CREATE DATA me->mr_params LIKE i_s_params.

          ASSIGN me->mr_params->* TO FIELD-SYMBOL(<ls_params>).

          IF sy-subrc = 0.
            <ls_params> = CORRESPONDING #( i_s_params ).
          ENDIF.

        CATCH cx_sy_create_data_error ##NO_HANDLER.
      ENDTRY.

    ENDIF.

  ENDMETHOD.


  METHOD yif_aai_prompt~get_prompt.

    r_prompt = space.

    IF me->mr_params IS NOT BOUND OR me->mo_prompt_template IS NOT BOUND.
      RETURN.
    ENDIF.

    ASSIGN me->mr_params->* TO FIELD-SYMBOL(<ls_params>).

    me->generate_prompt_from_template(
      EXPORTING
        i_o_template = me->mo_prompt_template
        i_s_params   = <ls_params>
      RECEIVING
        r_prompt     = r_prompt
    ).

  ENDMETHOD.


  METHOD yif_aai_prompt~generate_prompt_from_template.

    DATA lo_structdescr TYPE REF TO cl_abap_structdescr.

    FREE r_prompt.

    DATA(lo_descr) = cl_abap_typedescr=>describe_by_data( i_s_params ).

    IF lo_descr->type_kind <> cl_abap_typedescr=>typekind_struct1 AND lo_descr->type_kind <> cl_abap_typedescr=>typekind_struct2.
      "i_s_params must be a structure
      RETURN.
    ENDIF.

    TRY.

        lo_structdescr ?= lo_descr.

      CATCH cx_sy_move_cast_error ##NO_HANDLER.
        RETURN.
    ENDTRY.

    TYPES: BEGIN OF ty_value_s,
             placeholder TYPE string,
             value       TYPE string,
           END OF ty_value_s.

    DATA lt_values TYPE STANDARD TABLE OF ty_value_s WITH EMPTY KEY.

    LOOP AT lo_structdescr->components ASSIGNING FIELD-SYMBOL(<ls_component>).

      "Tables, structures and references cannot be inserted into a text
      CASE <ls_component>-type_kind.
        WHEN cl_abap_typedescr=>typekind_table
          OR cl_abap_typedescr=>typekind_struct1
          OR cl_abap_typedescr=>typekind_struct2
          OR cl_abap_typedescr=>typekind_oref
          OR cl_abap_typedescr=>typekind_dref.
          CONTINUE.
      ENDCASE.

      ASSIGN COMPONENT <ls_component>-name OF STRUCTURE i_s_params TO FIELD-SYMBOL(<l_component>).

      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      APPEND VALUE #( placeholder = condense( me->m_placeholder_begin && <ls_component>-name && me->m_placeholder_end )
                      value       = |{ <l_component> }| ) TO lt_values.

    ENDLOOP.

    DATA(l_rest) = i_o_template->get_template_text( ).

    "The inserted values are not searched for placeholders
    DO.

      DATA(l_next_offset) = -1.

      LOOP AT lt_values ASSIGNING FIELD-SYMBOL(<ls_value>).

        FIND FIRST OCCURRENCE OF <ls_value>-placeholder IN l_rest MATCH OFFSET DATA(l_offset).

        IF sy-subrc = 0 AND ( l_next_offset < 0 OR l_offset < l_next_offset ).
          l_next_offset = l_offset.
          ASSIGN <ls_value> TO FIELD-SYMBOL(<ls_next>).
        ENDIF.

      ENDLOOP.

      IF l_next_offset < 0.
        EXIT.
      ENDIF.

      r_prompt = r_prompt && substring( val = l_rest len = l_next_offset ) && <ls_next>-value.

      l_rest = substring( val = l_rest off = l_next_offset + strlen( <ls_next>-placeholder ) ).

    ENDDO.

    r_prompt = r_prompt && l_rest.

  ENDMETHOD.


  METHOD yif_aai_prompt~set_placeholder_pattern.

    me->m_placeholder_begin = i_placeholder_begin.
    me->m_placeholder_end = i_placeholder_end.

  ENDMETHOD.


  METHOD yif_aai_prompt~get_user_message.

    r_user_message = space.

    IF me->mr_params IS NOT BOUND.
      RETURN.
    ENDIF.

    ASSIGN me->mr_params->* TO FIELD-SYMBOL(<ls_params>).

    IF sy-subrc = 0.

      ASSIGN COMPONENT 'USER_MESSAGE' OF STRUCTURE <ls_params> TO FIELD-SYMBOL(<l_user_message>).

      IF sy-subrc = 0.

        r_user_message = <l_user_message>.

      ENDIF.

    ENDIF.

  ENDMETHOD.


  METHOD yif_aai_prompt~get_context.

    r_context = space.

    IF me->mr_params IS NOT BOUND.
      RETURN.
    ENDIF.

    ASSIGN me->mr_params->* TO FIELD-SYMBOL(<ls_params>).

    IF sy-subrc = 0.

      ASSIGN COMPONENT 'CONTEXT' OF STRUCTURE <ls_params> TO FIELD-SYMBOL(<l_context>).

      IF sy-subrc = 0.

        r_context = <l_context>.

      ENDIF.

    ENDIF.

  ENDMETHOD.
ENDCLASS.
