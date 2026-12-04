"! What the folding of a formula needs from the tree it folds: the nodes,
"! who reads whom, and how a name is written on the page. Implemented twice
"! - over the recorded derivation of ZCL_SMD_REC_FORMULA, and over the
"! static one of ZCL_SMD_VALUE_ORIGIN - so that both panes fold by the same
"! rules instead of each spelling the arithmetic out again.
INTERFACE zif_smd_formula_src
  PUBLIC.

  "! One node, as the folding reads it. PIECES is the right-hand side of the
  "! statement that made it: a name it reads stays whole in CHAIN.
  TYPES: BEGIN OF ts_node,
           id      TYPE i,
           var     TYPE string,
           value   TYPE string,
           text    TYPE string,
           outside TYPE abap_bool,  " not derived further
           pieces  TYPE zcl_smd_stmt=>tt_piece,
         END OF ts_node.

  "! The node the whole formula is about.
  METHODS root
    RETURNING VALUE(rv_id) TYPE i.

  METHODS node
    IMPORTING i_id          TYPE i
    RETURNING VALUE(rs_node) TYPE ts_node.

  "! The node of the statement that made I_ID.
  METHODS made
    IMPORTING i_id         TYPE i
    RETURNING VALUE(rv_id) TYPE i.

  "! The node I_ID reads under the name I_CHAIN, 0 when it reads none.
  METHODS read_in
    IMPORTING i_id         TYPE i
              i_chain      TYPE string
    RETURNING VALUE(rv_id) TYPE i.

  "! What makes two nodes the same value.
  METHODS key_of
    IMPORTING i_id          TYPE i
    RETURNING VALUE(rv_key) TYPE string.

  "! Its step is a sum or a product, not one name: it is worth opening.
  METHODS is_compound
    IMPORTING i_id          TYPE i
    RETURNING VALUE(rv_yes) TYPE abap_bool.

  "! A name as the page writes it, with its value and its link.
  METHODS named
    IMPORTING i_name         TYPE string
              i_value        TYPE string
              i_id           TYPE i
              i_mark         TYPE string OPTIONAL
              i_known        TYPE abap_bool DEFAULT abap_true
    RETURNING VALUE(rv_html) TYPE string.

  "! The marking a name carries on the page, if any.
  METHODS mark
    IMPORTING i_name         TYPE string
              i_id           TYPE i
              i_reader       TYPE i DEFAULT 0
    RETURNING VALUE(rv_html) TYPE string.

  "! The sign between the name and its formula - "=" or what the statement
  "! itself used.
  METHODS equals
    IMPORTING i_id           TYPE i
    RETURNING VALUE(rv_html) TYPE string.

  "! A piece of source text, as the page shows it.
  METHODS source_text
    IMPORTING i_text         TYPE string
    RETURNING VALUE(rv_html) TYPE string.

  "! Told about a name the folded line left standing, so the host can list
  "! it under the formula.
  METHODS collect
    IMPORTING i_name TYPE string
              i_id   TYPE i.

ENDINTERFACE.
