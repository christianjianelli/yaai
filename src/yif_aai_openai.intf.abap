INTERFACE yif_aai_openai
  PUBLIC.

  TYPES: ty_response_t TYPE STANDARD TABLE OF string.

  TYPES: BEGIN OF ty_generate_message_s,
           role              TYPE string,
           content           TYPE string,
           type              TYPE string,
           call_id           TYPE string,
           arguments         TYPE string,
           name              TYPE string,
           output            TYPE string,
           phase             TYPE string,
           reasoning_content TYPE string,
           content_chunks    TYPE string, " Original content if the API returned a list
         END OF ty_generate_message_s.

  TYPES: ty_generate_messages_t TYPE STANDARD TABLE OF ty_generate_message_s WITH EMPTY KEY.

  TYPES: BEGIN OF ty_type_message_s,
           role    TYPE string,
           content TYPE string,
           type    TYPE string,
         END OF ty_type_message_s,

         BEGIN OF ty_message_content_json_s,
           role    TYPE string,
           content TYPE /ui2/cl_json=>json,
           type    TYPE string,
         END OF ty_message_content_json_s,

         BEGIN OF ty_message_content_json_ph_s, " Assistant message with phase
           role    TYPE string,
           content TYPE /ui2/cl_json=>json,
           type    TYPE string,
           phase   TYPE string,
         END OF ty_message_content_json_ph_s,

         BEGIN OF ty_type_text_s,
           verbosity TYPE string,
         END OF ty_type_text_s,

         BEGIN OF ty_type_reasoning_s,
           effort TYPE string,
         END OF ty_type_reasoning_s,

         BEGIN OF ty_error_s,
           code    TYPE string,
           message TYPE string,
         END OF ty_error_s,

         BEGIN OF ty_function_call_s,
           type      TYPE string,
           arguments TYPE string,
           call_id   TYPE string,
           name      TYPE string,
         END OF ty_function_call_s,

         BEGIN OF ty_function_call_output_s,
           type    TYPE string,
           call_id TYPE string,
           output  TYPE string,
         END OF ty_function_call_output_s,

         BEGIN OF ty_reasoning_item_s,
           id                TYPE string,
           type              TYPE string,
           summary           TYPE /ui2/cl_json=>json,
           encrypted_content TYPE string,
         END OF ty_reasoning_item_s,

         BEGIN OF ty_function_call_output_f_s,
           type    TYPE string,
           call_id TYPE string,
           output  TYPE /ui2/cl_json=>json,
         END OF ty_function_call_output_f_s,

         BEGIN OF ty_function_s,
           name      TYPE string,
           arguments TYPE string,
         END OF ty_function_s,

         BEGIN OF ty_function_call_chat_comp_s,
           id       TYPE string,
           type     TYPE string,
           function TYPE ty_function_s,
         END OF ty_function_call_chat_comp_s,

         ty_function_call_chat_comp_t TYPE STANDARD TABLE OF ty_function_call_chat_comp_s WITH EMPTY KEY,

         BEGIN OF ty_type_message_chat_comp_nt_s, " Message
           role    TYPE string,
           content TYPE string,
         END OF ty_type_message_chat_comp_nt_s,

         BEGIN OF ty_type_msg_chat_comp_ntr_s, " Message with reasoning
           role              TYPE string,
           content           TYPE string,
           reasoning_content TYPE string,
         END OF ty_type_msg_chat_comp_ntr_s,

         BEGIN OF ty_type_message_chat_comp_cj_s, " Message content json
           role    TYPE string,
           content TYPE /ui2/cl_json=>json,
         END OF ty_type_message_chat_comp_cj_s,

         BEGIN OF ty_type_message_chat_comp_tc_s, " Function/Tool Calling Message
           role       TYPE string,
           content    TYPE string,
           tool_calls TYPE ty_function_call_chat_comp_t,
         END OF ty_type_message_chat_comp_tc_s,

         BEGIN OF ty_type_msg_chat_comp_tcr_s, " Function/Tool Calling Message with reasoning
           role              TYPE string,
           content           TYPE string,
           reasoning_content TYPE string,
           tool_calls        TYPE ty_function_call_chat_comp_t,
         END OF ty_type_msg_chat_comp_tcr_s,

         BEGIN OF ty_type_msg_chat_comp_tcj_s, " Function/Tool Calling Message content json
           role       TYPE string,
           content    TYPE /ui2/cl_json=>json,
           tool_calls TYPE ty_function_call_chat_comp_t,
         END OF ty_type_msg_chat_comp_tcj_s,

         BEGIN OF ty_type_message_chat_comp_tr_s, " Function/Tool Response Message
           role         TYPE string,
           content      TYPE string,
           tool_call_id TYPE string,
         END OF ty_type_message_chat_comp_tr_s,

         BEGIN OF ty_type_msg_chat_comp_trj_s, " Function/Tool Response Message (files)
           role         TYPE string,
           content      TYPE /ui2/cl_json=>json,
           tool_call_id TYPE string,
         END OF ty_type_msg_chat_comp_trj_s,

         BEGIN OF ty_type_message_chat_comp_s,
           role              TYPE string,
           content           TYPE string,
           refusal           TYPE string,
           tool_calls        TYPE ty_function_call_chat_comp_t,
           reasoning_content TYPE string,
           content_chunks    TYPE string,
         END OF ty_type_message_chat_comp_s,

         BEGIN OF ty_input_text_s,
           type TYPE string,
           text TYPE string,
         END OF ty_input_text_s,

         BEGIN OF ty_input_image_s,
           type      TYPE string,
           image_url TYPE string,
           detail    TYPE string,
         END OF ty_input_image_s,

         BEGIN OF ty_input_file_s,
           type      TYPE string,
           filename  TYPE string,
           file_data TYPE string,
         END OF ty_input_file_s,

         BEGIN OF ty_image_s,
           image_url TYPE string,
         END OF ty_image_s,

         BEGIN OF ty_file_s,
           filename  TYPE string,
           file_data TYPE string,
         END OF ty_file_s,

         ty_images_t TYPE STANDARD TABLE OF ty_image_s WITH EMPTY KEY,
         ty_files_t  TYPE STANDARD TABLE OF ty_file_s WITH EMPTY KEY,

         BEGIN OF ty_message_images_s,
           seqno  TYPE yde_aai_seqno,
           images TYPE ty_images_t,
         END OF ty_message_images_s,

         BEGIN OF ty_message_files_s,
           seqno TYPE yde_aai_seqno,
           files TYPE ty_files_t,
         END OF ty_message_files_s,

         ty_message_images_t TYPE SORTED TABLE OF ty_message_images_s WITH UNIQUE KEY seqno,
         ty_message_files_t  TYPE SORTED TABLE OF ty_message_files_s  WITH UNIQUE KEY seqno,

         BEGIN OF ty_image_url_chat_compl_s,
           url    TYPE string,
           detail TYPE string,
         END OF ty_image_url_chat_compl_s,

         BEGIN OF ty_content_image_chat_compl_s,
           type      TYPE string,
           image_url TYPE ty_image_url_chat_compl_s,
         END OF ty_content_image_chat_compl_s,

         BEGIN OF ty_content_file_chat_compl_s,
           type TYPE string,
           file TYPE ty_file_s,
         END OF ty_content_file_chat_compl_s.

  TYPES: BEGIN OF ty_openai_generate_request_s,
           model               TYPE string,
           stream              TYPE abap_bool,
           store               TYPE abap_bool,
           text                TYPE ty_type_text_s,
           reasoning           TYPE ty_type_reasoning_s,
           parallel_tool_calls TYPE abap_bool,
           safety_identifier   TYPE string,
           input               TYPE /ui2/cl_json=>json,
           tools               TYPE /ui2/cl_json=>json,
         END OF ty_openai_generate_request_s.

  " Generate request with temperature parameter (non gpt5 models only)
  TYPES: BEGIN OF ty_openai_generate_req_wt_s,
           model               TYPE string,
           stream              TYPE abap_bool,
           temperature         TYPE p LENGTH 2 DECIMALS 1,
           parallel_tool_calls TYPE abap_bool,
           safety_identifier   TYPE string,
           input               TYPE /ui2/cl_json=>json,
           tools               TYPE /ui2/cl_json=>json,
         END OF ty_openai_generate_req_wt_s.

  TYPES: BEGIN OF ty_openai_completions_req_s,
           model            TYPE string,
           stream           TYPE abap_bool,
           temperature      TYPE p LENGTH 2 DECIMALS 1,
           reasoning_effort TYPE string,
           messages         TYPE /ui2/cl_json=>json,
         END OF ty_openai_completions_req_s.

  TYPES: BEGIN OF ty_openai_comp_tools_req_s,
           model            TYPE string,
           stream           TYPE abap_bool,
           temperature      TYPE p LENGTH 2 DECIMALS 1,
           reasoning_effort TYPE string,
           messages         TYPE /ui2/cl_json=>json,
           tools            TYPE /ui2/cl_json=>json,
         END OF ty_openai_comp_tools_req_s.

  TYPES: BEGIN OF ty_content_s,
           type    TYPE string,
           text    TYPE string,
           refusal TYPE string,
         END OF ty_content_s.

  TYPES content_t TYPE STANDARD TABLE OF ty_content_s WITH NON-UNIQUE KEY text.

  TYPES: BEGIN OF ty_output_s,
           id                TYPE string,
           type              TYPE string,
           role              TYPE string,
           content           TYPE content_t,
           call_id           TYPE string,
           status            TYPE string,
           name              TYPE string,
           arguments         TYPE /ui2/cl_json=>json,
           output            TYPE string,
           encrypted_content TYPE string,
           phase             TYPE string,
         END OF ty_output_s.

  TYPES: ty_output_t TYPE STANDARD TABLE OF ty_output_s WITH NON-UNIQUE KEY id.

  TYPES: BEGIN OF ty_choices_s,
           index         TYPE i,
           message       TYPE ty_type_message_chat_comp_s,
           finish_reason TYPE string,
         END OF ty_choices_s,

         BEGIN OF ty_usage_s,
           total_tokens TYPE i,
         END OF ty_usage_s.

  TYPES: ty_choices_t TYPE STANDARD TABLE OF ty_choices_s WITH NON-UNIQUE KEY index.

  TYPES: BEGIN OF ty_incomplete_details_s,
           reason TYPE string,
         END OF ty_incomplete_details_s.

  TYPES: BEGIN OF ty_openai_generate_response_s,
           id                 TYPE string,
           status             TYPE string,
           model              TYPE string,
           temperature        TYPE string,
           error              TYPE ty_error_s,
           incomplete_details TYPE ty_incomplete_details_s,
           output             TYPE ty_output_t,
           usage              TYPE ty_usage_s,
         END OF ty_openai_generate_response_s.

  TYPES: BEGIN OF ty_openai_chat_comp_resp_s,
           id      TYPE string,
           object  TYPE string,
           model   TYPE string,
           error   TYPE ty_error_s,
           message TYPE string,
           type    TYPE string,
           code    TYPE string,
           detail  TYPE string,
           choices TYPE ty_choices_t,
           usage   TYPE ty_usage_s,
         END OF ty_openai_chat_comp_resp_s.

  " Chat completions response with a list of chunks as content, e.g. Mistral reasoning models
  TYPES: BEGIN OF ty_content_chunk_s,
           type TYPE string,
           text TYPE string,
         END OF ty_content_chunk_s.

  TYPES: ty_content_chunk_t TYPE STANDARD TABLE OF ty_content_chunk_s WITH EMPTY KEY.

  TYPES: BEGIN OF ty_message_chunks_s,
           content TYPE /ui2/cl_json=>json,
         END OF ty_message_chunks_s.

  TYPES: BEGIN OF ty_choices_chunks_s,
           message TYPE ty_message_chunks_s,
         END OF ty_choices_chunks_s.

  TYPES: ty_choices_chunks_t TYPE STANDARD TABLE OF ty_choices_chunks_s WITH EMPTY KEY.

  TYPES: BEGIN OF ty_openai_chat_comp_chunks_s,
           choices TYPE ty_choices_chunks_t,
         END OF ty_openai_chat_comp_chunks_s.

  TYPES: BEGIN OF ty_openai_transcription_resp_s,
           text  TYPE string,
           usage TYPE ty_usage_s,
         END OF ty_openai_transcription_resp_s.

  TYPES: BEGIN OF ty_openai_embed_request_s,
           model TYPE string,
           input TYPE string,
         END OF ty_openai_embed_request_s.

  TYPES: ty_embedding_t TYPE STANDARD TABLE OF f WITH DEFAULT KEY.

  TYPES: BEGIN OF ty_openai_embed_data_s,
           object    TYPE string,
           embedding TYPE ty_embedding_t,
           index     TYPE i,
         END OF ty_openai_embed_data_s.

  TYPES: ty_openai_embed_data_t TYPE STANDARD TABLE OF ty_openai_embed_data_s WITH DEFAULT KEY.

  TYPES: BEGIN OF ty_openai_embed_response_s,
           object TYPE string,
           data   TYPE ty_openai_embed_data_t,
           model  TYPE string,
         END OF ty_openai_embed_response_s.

  CONSTANTS: mc_verbosity_low            TYPE string VALUE 'low' ##NO_TEXT,
             mc_verbosity_medium         TYPE string VALUE 'medium' ##NO_TEXT,
             mc_verbosity_high           TYPE string VALUE 'high' ##NO_TEXT,
             mc_reasoning_effort_none    TYPE string VALUE 'none' ##NO_TEXT,
             mc_reasoning_effort_minimal TYPE string VALUE 'minimal' ##NO_TEXT,
             mc_reasoning_effort_low     TYPE string VALUE 'low' ##NO_TEXT,
             mc_reasoning_effort_medium  TYPE string VALUE 'medium' ##NO_TEXT,
             mc_reasoning_effort_high    TYPE string VALUE 'high' ##NO_TEXT,
             mc_reasoning_effort_xhigh   TYPE string VALUE 'xhigh' ##NO_TEXT,
             mc_reasoning_effort_max     TYPE string VALUE 'max' ##NO_TEXT,
             mc_developer                TYPE string VALUE 'developer' ##NO_TEXT,
             mc_user                     TYPE string VALUE 'user' ##NO_TEXT,
             mc_assistant                TYPE string VALUE 'assistant' ##NO_TEXT,
             mc_input_text               TYPE string VALUE 'input_text' ##NO_TEXT,
             mc_output_text              TYPE string VALUE 'output_text' ##NO_TEXT,
             mc_input_image              TYPE string VALUE 'input_image' ##NO_TEXT,
             mc_input_file               TYPE string VALUE 'input_file' ##NO_TEXT.

  DATA: mo_function_calling TYPE REF TO yif_aai_func_call_openai READ-ONLY,
        mo_agent            TYPE REF TO yif_aai_agent READ-ONLY.

  DATA: m_endpoint TYPE string READ-ONLY.

  METHODS use_completions
    IMPORTING
      i_use_completions TYPE abap_bool DEFAULT abap_true.

  METHODS set_model
    IMPORTING
      i_model TYPE csequence.

  METHODS set_temperature
    IMPORTING
      i_temperature TYPE numeric.

  METHODS set_verbosity
    IMPORTING
      i_verbosity TYPE csequence.

  METHODS set_reasoning_effort
    IMPORTING
      i_reasoning_effort TYPE csequence.

  METHODS set_system_instructions
    IMPORTING
      i_system_instructions      TYPE string
      i_system_instructions_role TYPE string DEFAULT 'developer'.

  METHODS set_connection
    IMPORTING
      i_o_connection TYPE REF TO yif_aai_conn.

  METHODS set_endpoint
    IMPORTING
      i_endpoint TYPE csequence.

  METHODS set_persistence
    IMPORTING
      i_o_persistence TYPE REF TO yif_aai_db.

  METHODS bind_tools
    IMPORTING
      i_o_function_calling TYPE REF TO yif_aai_func_call_openai
      i_max_tools_calls    TYPE i DEFAULT 5.

  METHODS set_history
    IMPORTING
      i_t_history TYPE ty_generate_messages_t.

  METHODS get_history
    EXPORTING
      e_t_history TYPE ty_generate_messages_t.

  METHODS get_conversation
    RETURNING
      VALUE(r_conversation) TYPE /ui2/cl_json=>json.

  METHODS get_conversation_chat_comp
    RETURNING
      VALUE(r_conversation) TYPE /ui2/cl_json=>json.

  METHODS generate
    IMPORTING
      i_message       TYPE csequence OPTIONAL
      i_new           TYPE abap_bool DEFAULT abap_false
      i_greeting      TYPE csequence OPTIONAL
      i_async_task_id TYPE csequence OPTIONAL
      i_t_files       TYPE ytt_aai_files OPTIONAL
      i_o_prompt      TYPE REF TO yif_aai_prompt OPTIONAL
      i_o_agent       TYPE REF TO yif_aai_agent OPTIONAL
        PREFERRED PARAMETER i_message
    EXPORTING
      e_response      TYPE string
      e_failed        TYPE abap_bool
      e_t_response    TYPE ty_response_t.

  METHODS chat_completions
    IMPORTING
      i_message       TYPE csequence OPTIONAL
      i_new           TYPE abap_bool DEFAULT abap_false
      i_greeting      TYPE csequence OPTIONAL
      i_async_task_id TYPE csequence OPTIONAL
      i_t_files       TYPE ytt_aai_files OPTIONAL
      i_o_prompt      TYPE REF TO yif_aai_prompt OPTIONAL
      i_o_agent       TYPE REF TO yif_aai_agent OPTIONAL
        PREFERRED PARAMETER i_message
    EXPORTING
      e_response      TYPE string
      e_failed        TYPE abap_bool
      e_t_response    TYPE ty_response_t.

  METHODS embed
    IMPORTING
      i_input      TYPE csequence
    EXPORTING
      e_s_response TYPE ty_openai_embed_response_s.

  METHODS audio_transcription
    IMPORTING
      i_filename  TYPE string
      i_input     TYPE xstring
      i_model     TYPE string
      i_mime_type TYPE string
    EXPORTING
      e_response  TYPE string
      e_failed    TYPE abap_bool.

ENDINTERFACE.
