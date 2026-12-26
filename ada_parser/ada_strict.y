------------------------------------------------------------------------------
--                          S T R I C T   A D A                             --
--                                                                          --
--                     Copyright (C) 2012-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

---------------------------------------------------------------------------
-- YACC grammar for strict Ada, following the Ada 202Y Reference Manual.
--
-- It builds the same trees as ada202x.y, but layout has no meaning, and
-- there are no extensions.  All of the syntax is accepted, but a construct
-- that cannot be turned into trees yet is reported, once, with the message
-- "Not yet supported: ...".  See design/ada_rts_plan.md.
---------------------------------------------------------------------------

-- Single-character delimiters --
%token ',' ';' ':' '.'
%token '+' '-' '*' '/'
%token '(' ')' '[' ']' '<' '>'
%token '|' '&'
%token '='
%token '@'
%token PRIME -- '''

-- Compound delimiters --
%token NEQ  -- "/="
%token GEQ  -- ">="
%token LEQ  -- "<="
%token LLABEL -- "<<"
%token RLABEL -- ">>"
%token POWER  -- "**"
%token ASSIGN -- ":="
%token BOX    -- "<>"
%token DOT_DOT -- ".."
%token REFERS_TO  -- "=>"

-- Literals --
%token Char_Literal
%token Integer_Literal
%token Real_Literal
%token String_Literal

-- Identifier --
%token Identifier

-- Reserved words --
%token ABORT_kw ABS_kw ABSTRACT_kw ACCEPT_kw ACCESS_kw ALIASED_kw ALL_kw
%token AND_kw ARRAY_kw AT_kw BEGIN_kw BODY_kw CASE_kw CONSTANT_kw
%token DECLARE_kw DELAY_kw DELTA_kw DIGITS_kw DO_kw ELSE_kw ELSIF_kw
%token END_kw ENTRY_kw EXCEPTION_kw EXIT_kw FOR_kw FUNCTION_kw
%token GENERIC_kw GOTO_kw IF_kw IN_kw INTERFACE_kw IS_kw LIMITED_kw
%token LOOP_kw MOD_kw NEW_kw NOT_kw NULL_kw OF_kw OR_kw OTHERS_kw
%token OUT_kw OVERRIDING_kw PACKAGE_kw PARALLEL_kw PRAGMA_kw PRIVATE_kw
%token PROCEDURE_kw PROTECTED_kw RAISE_kw RANGE_kw RECORD_kw REM_kw
%token RENAMES_kw REQUEUE_kw RETURN_kw REVERSE_kw SELECT_kw SEPARATE_kw
%token SOME_kw SUBTYPE_kw SYNCHRONIZED_kw TAGGED_kw TASK_kw
%token TERMINATE_kw THEN_kw TYPE_kw UNTIL_kw USE_kw WHEN_kw WHILE_kw
%token WITH_kw XOR_kw

%start compilation

%with PSC.Messages;
%with PSC.Trees;
%with PSC.Strings;
%with PSC.Source_Positions;
%with PSC.Trees.Lists;
%with PSC.Trees.Param_Decl;
%with PSC.Trees.Unary;
%with PSC.Trees.Binary;
%use PSC;
%use PSC.Trees;

{
    type yystype_enum is (
      One_Token, One_Tree, One_List, Optional, Param_Mode,
      One_Unary_Op, One_Binary_Op, Flags, Type_Def);

    type Type_Def_Enum is (
      Direct_Def,      --  Def_Tree is the type
      Derived_Def,     --  Def_Tree is the parent subtype
      Extension_Def,   --  Def_Tree is the parent, Def_List the components
      Private_Ext_Def, --  Def_Tree is the parent
      Enum_Def,        --  Def_List is the literals
      Record_Def,      --  Def_List is the components
      Private_Def,
      Interface_Def,
      Array_Def,       --  Def_List is the indices, Def_Tree the component
      Unsupported_Def);

    type Flag_Set is record
      Is_Abstract : Boolean := False;
      Is_Tagged : Boolean := False;
      Is_Limited : Boolean := False;
      Is_Synchronized : Boolean := False;
      Is_Aliased : Boolean := False;
      Is_Constant : Boolean := False;
      Is_Not_Null : Boolean := False;
    end record;

    type yystype(Kind : yystype_enum := One_Tree) is record
      case Kind is
	when One_Tree =>
	  Tree : Optional_Tree;
	when One_List =>
	  List : Lists.List;
	when Optional =>
	  Is_Present : Boolean := False;
	when Param_Mode =>
	  Param_Kind : Param_Decl.Param_Kind;
	when Flags =>
	  Flag : Flag_Set;
	when Type_Def =>
	  Def_Kind : Type_Def_Enum := Direct_Def;
	  Def_Flags : Flag_Set;
	  Def_Tree : Optional_Tree;
	  Def_List : Lists.List;
	  Def_Aspects : Lists.List;
	  Def_Pos : Source_Positions.Source_Position;
	when One_Token | One_Unary_Op | One_Binary_Op =>
	  Source_Pos : Source_Positions.Source_Position;
	  case Kind is
	    when One_Token =>
	      Str : PSC.Strings.U_String;
	    when One_Unary_Op =>
	      Unary_Op : Unary.Unary_Operator_Enum;
	    when One_Binary_Op =>
	      Binary_Op : Binary.Binary_Operator_Enum;
	    when others => null;
	  end case;
      end case;
    end record;
}


%%

------------------ Compilation units (RM 10.1) ------------------

compilation : unit_list context_clause ;

unit_list : { null; }
  | unit_list context_clause library_item {
        Add_Units ($3.List, Imports => $2.List);
    }
  | unit_list context_clause error ';' {
        Start_New_Unit;
    }
  ;

context_clause : {
        $$ := (One_List, Lists.Empty_List);
    }
  | context_clause context_item {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

context_item :
    WITH_kw with_name_list ';' { $$ := $2; }
  | LIMITED_kw WITH_kw with_name_list ';' { $$ := $3; }
  | PRIVATE_kw WITH_kw with_name_list ';' { $$ := $3; }
  | LIMITED_kw PRIVATE_kw WITH_kw with_name_list ';' { $$ := $4; }
  | use_clause { $$ := $1; }
  | pragma { $$ := (One_List, Lists.Empty_List); }
  ;

with_name_list :
    name {
	$$ := (One_List, Lists.Make ((1 => $1.Tree)));
    }
  | with_name_list ',' name {
	$$ := $1;
	Lists.Append ($$.List, $3.Tree);
    }
  ;

--  Returns the list of names, each with ".*" added
use_clause :
    USE_kw with_name_list ';' {
        $$ := (One_List, Lists.Empty_List);
        for I in 1 .. Lists.Length ($2.List) loop
           Lists.Append ($$.List, Qualified_Name.Make
             (Prefix => Lists.Nth_Element ($2.List, I),
              Id => Identifier.Make
                      ("*", Find_Source_Pos
                              (Lists.Nth_Element ($2.List, I)))));
        end loop;
    }
  | USE_kw TYPE_kw with_name_list ';' {
        --  Operators are always found through the types of their operands
        $$ := (One_List, Lists.Empty_List);
    }
  | USE_kw ALL_kw TYPE_kw with_name_list ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  ;

library_item :
    library_unit { $$ := $1; }
  | PRIVATE_kw library_unit { $$ := $2; }
  | SEPARATE_kw '(' name ')' proper_body {
        Not_Yet ("subunit", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

library_unit :
    subprogram_item { $$ := $1; }
  | package_item { $$ := $1; }
  | generic_item { $$ := $1; }
  ;

proper_body :
    subprogram_item
  | package_item
  | task_item
  | protected_item
  ;

------------------ Pragmas (RM 2.8) ------------------

--  Returns a list with at most one item
pragma :
    PRAGMA_kw pragma_id ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  | PRAGMA_kw pragma_id '(' assoc_list ')' ';' {
        $$ := (One_List, Make_Pragma ($2, $4.List));
    }
  | PRAGMA_kw error ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  ;

pragma_id :
    id { $$ := $1; }
  | INTERFACE_kw { $$ := (One_Tree, Id_Tree ("Interface", $1.Source_Pos)); }
  ;

------------------ Declarative parts (RM 3.11) ------------------

decl_part : {
        $$ := (One_List, Lists.Empty_List);
    }
  | decl_part decl_item {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

--  This covers all kinds of declarative part, and the items of tasks and
--  protected units.  It always returns a list.
decl_item :
    object_declaration { $$ := $1; }
  | type_declaration { $$ := $1; }
  | subtype_declaration { $$ := $1; }
  | subprogram_item { $$ := $1; }
  | package_item { $$ := $1; }
  | generic_item { $$ := $1; }
  | task_item { $$ := $1; }
  | protected_item { $$ := $1; }
  | entry_item { $$ := $1; }
  | representation_clause { $$ := $1; }
  | use_clause {
        Note_Local_Use ($1.List);
        $$ := (One_List, Lists.Empty_List);
    }
  | pragma { $$ := $1; }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

------------------ Objects (RM 3.3) ------------------

id : Identifier {
	$$ := (One_Tree, Identifier.Make ($1.Str, $1.Source_Pos));
    }
  ;

id_list :
    id {
	$$ := (One_List, Lists.Make ((1 => $1.Tree)));
    }
  | id_list ',' id {
	$$ := $1;
	Lists.Append ($$.List, $3.Tree);
    }
  ;

object_declaration :
    id_list ':' object_qualifier object_type opt_init opt_aspects ';' {
        $$ := (One_List, Make_Objects
                 ($1.List, $3.Flag, Null_Optional_Tree, $5.Tree, $6.List));
        $$.List := With_Object_Type ($1.List, $4, $$.List);
    }
  | id_list ':' object_qualifier object_type RENAMES_kw name opt_aspects ';' {
        $$ := (One_List, Make_Renamings
                 ($1.List,
                  (if $4.Kind = One_Tree then Mark_Of ($4.Tree)
                   else Null_Optional_Tree),
                  Expand_Attribute ($6.Tree)));
    }
  | id_list ':' CONSTANT_kw ASSIGN expression ';' {
        $$ := (One_List, Make_Objects
                 ($1.List, (Is_Constant => True, others => False),
                  Null_Optional_Tree, $5.Tree, Lists.Empty_List));
    }
  | id_list RENAMES_kw name opt_aspects ';' {
        $$ := (One_List, Make_Renamings
                 ($1.List, Null_Optional_Tree, Expand_Attribute ($3.Tree)));
    }
  | id_list ':' EXCEPTION_kw opt_aspects ';' {
        $$ := (One_List, Make_Exceptions ($1.List));
    }
  | id_list ':' EXCEPTION_kw RENAMES_kw name opt_aspects ';' {
        --  An exception is represented by a type
        $$ := (One_List, Lists.Make ((1 => Type_Decl.Make
                 (Name => Lists.Nth_Element ($1.List, 1),
                  Is_New_Type => False,
                  Type_Definition => $5.Tree))));
    }
  ;

object_qualifier : {
        $$ := (Flags, (others => False));
    }
  | ALIASED_kw {
        $$ := (Flags, (Is_Aliased => True, others => False));
    }
  | CONSTANT_kw {
        $$ := (Flags, (Is_Constant => True, others => False));
    }
  | ALIASED_kw CONSTANT_kw {
        $$ := (Flags, (Is_Aliased | Is_Constant => True, others => False));
    }
  ;

object_type :
    component_type { $$ := $1; }
  | array_definition { $$ := $1; }
  ;

component_type :
    subtype_indication { $$ := $1; }
  | access_definition { $$ := $1; }
  | NOT_kw NULL_kw access_definition { $$ := (One_Tree, Not_Null_Type ($3)); }
  ;

opt_init : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | ASSIGN expression { $$ := $2; }
  ;

------------------ Types and subtypes (RM 3.2) ------------------

type_declaration :
    TYPE_kw id opt_discriminants IS_kw type_definition opt_aspects ';' {
        $$ := (One_List, Make_Type ($2.Tree, $3, $5, $6.List));
        Take_Pending ($$.List);
    }
  | TYPE_kw id opt_discriminants IS_kw derived_head type_tail ';' {
        $$ := (One_List, Make_Derived ($2.Tree, $3, $5, $6));
        Append_List ($$.List, Aspect_Entities ($2.Tree, $6.Def_Aspects));
        Take_Pending ($$.List);
    }
  | TYPE_kw id opt_discriminants opt_aspects ';' {
        --  The full type is all that matters
        $$ := (One_List, Aspect_Entities ($2.Tree, $4.List));
    }
  | TYPE_kw id opt_discriminants IS_kw TAGGED_kw ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  ;

subtype_declaration :
    SUBTYPE_kw id IS_kw subtype_indication opt_aspects ';' {
        $$ := (One_List, Lists.Empty_List);
        Declare_Subtype ($2.Tree, $4.Tree, $$.List, $5.List);
        Take_Pending ($$.List);
    }
  ;

--  Is_Present says whether there is a discriminant part.  With (<>) the
--  list is empty.
opt_discriminants : {
        $$ := (Optional, Is_Present => False);
    }
  | '(' BOX ')' {
        $$ := (One_List, Lists.Empty_List);
    }
  | '(' parameter_list ')' { $$ := $2; }
  ;

type_definition :
    '(' enum_literal_list ')' {
        $$ := (Type_Def, Enum_Def, Def_List => $2.List,
               Def_Pos => $1.Source_Pos, others => <>);
    }
  | RANGE_kw range_spec {
        $$ := Direct (Numeric_Type ("Integers", "Integer", $2.Tree, $1));
    }
  | MOD_kw expression {
        $$ := Direct (Numeric_Type ("Modulars", "Modular", $2.Tree, $1));
    }
  | DIGITS_kw simple_expression opt_range {
        $$ := Direct (Numeric_Type ("Floats", "Float", $2.Tree, $1));
        $$.Def_List := As_List ($3.Tree);
    }
  | DELTA_kw simple_expression opt_range {
        $$ := Direct (Numeric_Type ("Fixeds", "Fixed", $2.Tree, $1));
        $$.Def_List := As_List ($3.Tree);
    }
  | DELTA_kw simple_expression DIGITS_kw simple_expression opt_range {
        Not_Yet ("decimal fixed-point type", $1);
        $$ := (Type_Def, Unsupported_Def, others => <>);
    }
  | array_definition { $$ := $1; }
  | access_definition { $$ := Direct ($1.Tree); }
  | NOT_kw NULL_kw access_definition {
        $$ := Direct (Not_Null_Type ($3));
    }
  | record_qualifier record_definition {
        $$ := (Type_Def, Record_Def, Def_Flags => $1.Flag,
               Def_List => $2.List, others => <>);
    }
  | record_qualifier PRIVATE_kw {
        $$ := (Type_Def, Private_Def, Def_Flags => $1.Flag, others => <>);
    }
  | interface_qualifier INTERFACE_kw opt_interface_list {
        --  Def_List is the list of parents
        $$ := (Type_Def, Interface_Def, Def_List => $3.List,
               Def_Flags => (Is_Abstract => True,
                             Is_Limited => False,
                             --  See Make_Module for types
                             Is_Synchronized => $1.Flag.Is_Synchronized,
                             others => False),
               others => <>);
    }
  ;

record_qualifier : {
        $$ := (Flags, (others => False));
    }
  | TAGGED_kw {
        $$ := (Flags, (Is_Tagged => True, others => False));
    }
  | ABSTRACT_kw TAGGED_kw {
        $$ := (Flags, (Is_Tagged | Is_Abstract => True, others => False));
    }
  | LIMITED_kw {
        $$ := (Flags, (Is_Limited => True, others => False));
    }
  | TAGGED_kw LIMITED_kw {
        $$ := (Flags, (Is_Tagged | Is_Limited => True, others => False));
    }
  | ABSTRACT_kw TAGGED_kw LIMITED_kw {
        $$ := (Flags, (Is_Tagged | Is_Abstract | Is_Limited => True,
                       others => False));
    }
  ;

interface_qualifier : {
        $$ := (Flags, (others => False));
    }
  | LIMITED_kw {
        $$ := (Flags, (Is_Limited => True, others => False));
    }
  | TASK_kw {
        $$ := (Flags, (Is_Synchronized => True, others => False));
    }
  | PROTECTED_kw {
        $$ := (Flags, (Is_Synchronized => True, others => False));
    }
  | SYNCHRONIZED_kw {
        $$ := (Flags, (Is_Synchronized => True, others => False));
    }
  ;

opt_interface_list : {
        $$ := (One_List, Lists.Empty_List);
    }
  | opt_interface_list AND_kw name {
        $$ := $1;
        Lists.Append ($$.List, Subtype_Mark ($3));
    }
  ;

--  Def_List is the list of interfaces
derived_head :
    NEW_kw subtype_indication opt_interface_list {
        $$ := (Type_Def, Derived_Def, Def_Tree => $2.Tree,
               Def_List => $3.List, Def_Pos => $1.Source_Pos, others => <>);
    }
  | derived_qualifier NEW_kw subtype_indication opt_interface_list {
        $$ := (Type_Def, Derived_Def, Def_Flags => $1.Flag,
               Def_Tree => $3.Tree, Def_List => $4.List,
               Def_Pos => $2.Source_Pos, others => <>);
    }
  ;

derived_qualifier :
    ABSTRACT_kw {
        $$ := (Flags, (Is_Abstract => True, others => False));
    }
  | LIMITED_kw {
        $$ := (Flags, (Is_Limited => True, others => False));
    }
  | SYNCHRONIZED_kw {
        $$ := (Flags, (Is_Synchronized => True, others => False));
    }
  | ABSTRACT_kw LIMITED_kw {
        $$ := (Flags, (Is_Abstract | Is_Limited => True, others => False));
    }
  | ABSTRACT_kw SYNCHRONIZED_kw {
        $$ := (Flags, (Is_Abstract | Is_Synchronized => True,
                       others => False));
    }
  ;

--  What can follow the parent subtype.  An extension and an aspect
--  specification both start with "with", so they are handled together.
--  Def_List is the components of an extension.
type_tail : {
        $$ := (Type_Def, Derived_Def, others => <>);
    }
  | aspect_spec {
        $$ := (Type_Def, Derived_Def, Def_Aspects => $1.List, others => <>);
    }
  | WITH_kw PRIVATE_kw opt_aspects {
        $$ := (Type_Def, Private_Ext_Def, Def_Aspects => $3.List,
               others => <>);
    }
  | WITH_kw record_definition opt_aspects {
        $$ := (Type_Def, Extension_Def, Def_List => $2.List,
               Def_Aspects => $3.List, others => <>);
    }
  ;

enum_literal_list :
    enum_literal {
	$$ := (One_List, Lists.Make ((1 => $1.Tree)));
    }
  | enum_literal_list ',' enum_literal {
	$$ := $1;
	Lists.Append ($$.List, $3.Tree);
    }
  ;

enum_literal :
    id { $$ := $1; }
  | Char_Literal { $$ := Token_Id ($1); }
  ;

--  A name with parentheses covers an index or discriminant constraint
--
--  A scalar constraint is returned as "Mark => Range".  Use Mark_Of where
--  there cannot be a constraint, and otherwise Declare_Subtype or
--  Named_Subtype.
subtype_indication :
    name { $$ := (One_Tree, Subtype_Mark ($1)); }
  | name RANGE_kw range_spec {
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), $3.Tree));
    }
  | name DIGITS_kw simple_expression opt_range {
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), $4.Tree));
    }
  | name DELTA_kw simple_expression opt_range {
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), $4.Tree));
    }
  | NOT_kw NULL_kw name {
        $$ := (One_Tree, Not_Null_Type ((One_Tree, Subtype_Mark ($3))));
    }
  ;

opt_range : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | RANGE_kw range_spec { $$ := $2; }
  ;

range :
    simple_expression DOT_DOT simple_expression {
        --  See Typed_Range for "False .. True"
        $$ := (One_Tree, Binary.Make
          (Operator => Binary.Closed_Interval_Op,
           Left_Operand => $1.Tree,
           Right_Operand => $3.Tree,
           Source_Pos => $2.Source_Pos));
    }
  ;

--  A range, or a range attribute
range_spec :
    range { $$ := $1; }
  | simple_expression { $$ := $1; }
  ;

access_definition :
    ACCESS_kw subtype_indication {
        $$ := (One_Tree, Access_To ("Access_Values", Mark_Of ($2.Tree), $1));
    }
  | ACCESS_kw ALL_kw subtype_indication {
        $$ := (One_Tree, Access_To ("Access_Values", Mark_Of ($3.Tree), $1));
    }
  | ACCESS_kw CONSTANT_kw subtype_indication {
        $$ := (One_Tree, Access_To
          ("Access_Constant_Values", Mark_Of ($3.Tree), $1));
    }
  | ACCESS_kw opt_PROTECTED_kw PROCEDURE_kw opt_parameters {
        $$ := (One_Tree, Make_Operation
          (Null_Optional_Tree,
           (if $2.Is_Present then Operation.Protected_Proc_Type
            else Operation.Proc_Type_Specifier),
           $4.List, Null_Optional_Tree));
    }
  | ACCESS_kw opt_PROTECTED_kw FUNCTION_kw opt_parameters
      RETURN_kw result_type {
        $$ := (One_Tree, Make_Operation
          (Null_Optional_Tree,
           (if $2.Is_Present then Operation.Protected_Func_Type
            else Operation.Func_Type_Specifier),
           $4.List, $6.Tree));
    }
  ;

opt_PROTECTED_kw : {
        $$ := (Optional, Is_Present => False);
    }
  | PROTECTED_kw {
        $$ := (Optional, Is_Present => True);
    }
  ;

array_definition :
    ARRAY_kw '(' index_list ')' OF_kw opt_ALIASED_kw component_type {
        $$ := (Type_Def, Array_Def, Def_List => $3.List,
               Def_Tree => Component_Subtype ($6.Is_Present, $7.Tree),
               Def_Pos => $1.Source_Pos, others => <>);
    }
  ;

opt_ALIASED_kw : {
        $$ := (Optional, Is_Present => False);
    }
  | ALIASED_kw {
        $$ := (Optional, Is_Present => True);
    }
  ;

index_list :
    index_subtype {
	$$ := (One_List, Lists.Make ((1 => $1.Tree)));
    }
  | index_list ',' index_subtype {
	$$ := $1;
	Lists.Append ($$.List, $3.Tree);
    }
  ;

--  Returns a range, a subtype mark, or "Mark => Range".  The range has no
--  bounds for "<>".
index_subtype :
    simple_expression { $$ := (One_Tree, Subtype_Mark ($1)); }
  | range { $$ := (One_Tree, Typed_Range ($1.Tree)); }
  | name RANGE_kw BOX {
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), Full_Range ($3)));
    }
  | name RANGE_kw range_spec {
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), $3.Tree));
    }
  ;

------------------ Records (RM 3.8) ------------------

record_definition :
    NULL_kw RECORD_kw { $$ := (One_List, Lists.Empty_List); }
  | RECORD_kw component_list END_kw RECORD_kw opt_id { $$ := $2; }
  ;

component_list :
    component_item { $$ := $1; }
  | component_list component_item {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

component_item :
    id_list ':' opt_ALIASED_kw component_type opt_init opt_aspects ';' {
        $$ := (One_List, Make_Components
                 ($1.List, Named_Subtype ($4.Tree), $5.Tree, $6.List));
    }
  | NULL_kw ';' { $$ := (One_List, Lists.Empty_List); }
  | CASE_kw name IS_kw variant_list END_kw CASE_kw ';' {
        Not_Yet ("variant part", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | representation_clause { $$ := $1; }
  | pragma { $$ := (One_List, Lists.Empty_List); }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

variant_list :
    variant
  | variant_list variant
  | variant_list pragma
  | pragma
  ;

variant : WHEN_kw choice_list REFERS_TO component_list ;

opt_id : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | id { $$ := $1; }
  ;

------------------ Subprograms (RM 6) ------------------

subprogram_spec :
    PROCEDURE_kw designator opt_parameters {
        $$ := (One_Tree, Make_Operation
          ($2.Tree, Operation.Procedure_Operation, $3.List,
           Null_Optional_Tree));
    }
  | FUNCTION_kw designator opt_parameters RETURN_kw result_type {
        $$ := (One_Tree, Make_Operation
          ($2.Tree, Operation.Function_Operation, $3.List, $5.Tree));
    }
  ;

overriding_indicator :
    OVERRIDING_kw
  | NOT_kw OVERRIDING_kw
  ;

designator :
    id { $$ := $1; }
  | String_Literal {
        $$ := Operator_Id ($1);
        Operator_Names.Include (Id_Str ($$.Tree));
    }
  | designator '.' id { $$ := Select_From ($1, $3); }
  | designator '.' String_Literal {
        $$ := Select_From ($1, Operator_Id ($3));
    }
  ;

opt_designator : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | designator { $$ := $1; }
  ;

result_type : component_type { $$ := (One_Tree, Mark_Of ($1.Tree)); } ;

opt_parameters : {
        $$ := (One_List, Lists.Empty_List);
    }
  | '(' parameter_list ')' { $$ := $2; }
  ;

--  Also used for discriminants
parameter_list :
    parameter { $$ := $1; }
  | parameter_list ';' parameter {
        $$ := $1;
        Append_List ($$.List, $3.List);
    }
  ;

parameter :
    id_list ':' parameter_mode component_type opt_init opt_aspects {
        $$ := (One_List, Make_Parameters
                 ($1.List, $3.Param_Kind, Mark_Of ($4.Tree), $5.Tree));
    }
  ;

parameter_mode : {
        $$ := (Param_Mode, Param_Decl.Default_Param);
    }
  | IN_kw { $$ := (Param_Mode, Param_Decl.Default_Param); }
  | OUT_kw { $$ := (Param_Mode, Param_Decl.Out_Param); }
  | IN_kw OUT_kw { $$ := (Param_Mode, Param_Decl.Var_Param); }
  | ALIASED_kw { $$ := (Param_Mode, Param_Decl.Ref_Const_Param); }
  | ALIASED_kw IN_kw { $$ := (Param_Mode, Param_Decl.Ref_Const_Param); }
  | ALIASED_kw OUT_kw { $$ := (Param_Mode, Param_Decl.Ref_Out_Param); }
  | ALIASED_kw IN_kw OUT_kw {
        $$ := (Param_Mode, Param_Decl.Ref_Var_Param);
    }
  ;

subprogram_item :
    plain_subprogram_item { $$ := $1; }
  | overriding_indicator plain_subprogram_item { $$ := $2; }
  ;

--  Aspects are allowed both before and after "is"
plain_subprogram_item :
    subprogram_spec opt_aspects ';' {
        $$ := Declare_Operation ($1, $2.List);
    }
  | subprogram_spec opt_aspects IS_kw ABSTRACT_kw opt_aspects ';' {
        Operation.Tree (Tree_Ptr_Of ($1.Tree).all).Is_Abstract := True;
        $$ := Declare_Operation ($1, $5.List);
    }
  | subprogram_spec opt_aspects IS_kw NULL_kw opt_aspects ';' {
        $$ := Define_Operation ($1, Null_Statement ($4), $5.List);
    }
  | subprogram_spec opt_aspects IS_kw SEPARATE_kw opt_aspects ';' {
        Not_Yet ("body stub", $4);
        $$ := (One_List, Lists.Empty_List);
    }
  | subprogram_spec opt_aspects IS_kw parenthesized opt_aspects ';' {
        $$ := Define_Operation ($1, As_Class_Aggregate ($4), $5.List,
                                Is_Expression => True);
    }
  | subprogram_spec opt_aspects RENAMES_kw name opt_aspects ';' {
        $$ := (One_List, Lists.Make ((1 => Semantics.Instances.Operator_Renaming
          ($1.Tree, As_Operator ($4).Tree))));
    }
  | subprogram_spec opt_aspects IS_kw decl_part body_part
      opt_designator ';' {
        Check_End ($1, $6);
        $$ := Define_Operation
          ($1, Then_Statement
             (With_Param_Checks ($1.Tree, $4.List), $5.Tree, $3), $2.List);
    }
  | subprogram_spec opt_aspects IS_kw NEW_kw name opt_aspects ';' {
        --  This is for procedures.  For a function there is no "return".
        $$ := Instantiate_Subprogram
          (Operation.Tree (Tree_Ptr_Of ($1.Tree).all).Name, $5);
    }
  | FUNCTION_kw designator IS_kw NEW_kw name opt_aspects ';' {
        $$ := Instantiate_Subprogram ($2.Tree, $5);
    }
  ;

--  The statements of a body or block, from "begin" to "end"
body_part :
    BEGIN_kw handled_statements END_kw { $$ := $2; }
  ;

------------------ Packages (RM 7) ------------------

package_item :
    PACKAGE_kw designator opt_aspects IS_kw decl_part opt_private_part
      END_kw opt_designator ';' {
        Check_End ($2, $8);
        $$ := Declare_Package ($2.Tree, $5.List, $6.List);
    }
  | PACKAGE_kw designator opt_aspects IS_kw NEW_kw name opt_aspects ';' {
        $$ := Instantiate_Package ($2.Tree, $6);
    }
  | PACKAGE_kw designator opt_aspects RENAMES_kw name opt_aspects ';' {
        $$ := Rename_Unit ($2.Tree, $5.Tree);
    }
  | PACKAGE_kw BODY_kw designator opt_aspects IS_kw decl_part
      opt_package_statements opt_designator ';' {
        Check_End ($3, $8);
        $$ := Define_Package ($3.Tree, $6.List, $7.Tree);
    }
  | PACKAGE_kw BODY_kw designator opt_aspects IS_kw SEPARATE_kw
      opt_aspects ';' {
        Not_Yet ("body stub", $6);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

opt_private_part : {
        $$ := (One_List, Lists.Empty_List);
    }
  | PRIVATE_kw decl_part { $$ := $2; }
  ;

opt_package_statements :
    END_kw { $$ := (One_Tree, Null_Optional_Tree); }
  | body_part { $$ := $1; }
  ;

------------------ Generic units (RM 12) ------------------

generic_item :
    GENERIC_kw formal_part subprogram_spec opt_aspects ';' {
        declare
           Op : Operation.Tree renames
             Operation.Tree (Tree_Ptr_Of ($3.Tree).all);
           Name : constant Optional_Tree := Op.Name;
        begin
           --  The package that is made for a child unit has the full name
           Op.Name := Id_Tree
             (PSC.Strings.Simple_Name (Subtree_Image (Name)),
              Find_Source_Pos (Name));
           $$ := Declare_Package
             (Name, Declare_Operation ($3, $4.List).List, Lists.Empty_List);
        end;
        Add_Formals ($$, $2.List);
    }
  | GENERIC_kw formal_part package_item {
        $$ := $3;
        Add_Formals ($$, $2.List);
    }
  | GENERIC_kw formal_part PROCEDURE_kw designator RENAMES_kw name
      opt_aspects ';' {
        $$ := Rename_Unit ($4.Tree, $6.Tree);
    }
  | GENERIC_kw formal_part FUNCTION_kw designator RENAMES_kw name
      opt_aspects ';' {
        $$ := Rename_Unit ($4.Tree, $6.Tree);
    }
  ;

formal_part : {
        $$ := (One_List, Lists.Empty_List);
    }
  | formal_part formal_item {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

formal_item :
    parameter ';' { $$ := $1; }
  | TYPE_kw id opt_discriminants IS_kw formal_type opt_aspects ';' {
        $$ := (One_List, Lists.Make ((1 => Formal_Type ($2.Tree))));
    }
  | TYPE_kw id opt_discriminants IS_kw derived_head type_tail ';' {
        $$ := (One_List, Lists.Make ((1 => Formal_Type ($2.Tree))));
    }
  | TYPE_kw id opt_discriminants opt_aspects ';' {
        $$ := (One_List, Lists.Make ((1 => Formal_Type ($2.Tree))));
    }
  | TYPE_kw id opt_discriminants IS_kw TAGGED_kw ';' {
        $$ := (One_List, Lists.Make ((1 => Formal_Type ($2.Tree))));
    }
  | WITH_kw subprogram_spec formal_default opt_aspects ';' {
        $$ := (One_List, Lists.Make ((1 => Make_Formal_Operation ($2.Tree, $3.Tree))));
    }
  | WITH_kw PACKAGE_kw id IS_kw NEW_kw name opt_aspects ';' {
        --  TBD: The actual is not compared with the parameters given here
        $$ := Rename_Unit ($3.Tree, $6.Tree);
    }
  | use_clause {
        Note_Local_Use ($1.List);
        $$ := (One_List, Lists.Empty_List);
    }
  | pragma { $$ := (One_List, Lists.Empty_List); }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

formal_default : { $$ := (One_Tree, Null_Optional_Tree); }
  | IS_kw ABSTRACT_kw { $$ := (One_Tree, Null_Optional_Tree); }
  | IS_kw ABSTRACT_kw formal_default_name { $$ := $3; }
  | IS_kw formal_default_name { $$ := $2; }
  ;

formal_default_name :
    name { $$ := As_Operator ($1); }
  | BOX { $$ := (One_Tree, Id_Tree ("<>", $1.Source_Pos)); }
  | NULL_kw { $$ := (One_Tree, Null_Statement ($1)); }
  ;

--  The definition does not matter, since an instance uses the actual type.
--  TBD: The actual is not checked against it.
formal_type :
    '(' BOX ')'
  | RANGE_kw BOX
  | MOD_kw BOX
  | DIGITS_kw BOX
  | DELTA_kw BOX
  | DELTA_kw BOX DIGITS_kw BOX
  | array_definition
  | access_definition
  | NOT_kw NULL_kw access_definition
  | record_qualifier PRIVATE_kw
  | interface_qualifier INTERFACE_kw opt_interface_list
  ;

------------------ Tasks and protected units (RM 9) ------------------

task_item :
    TASK_kw opt_TYPE_kw id opt_discriminants opt_aspects
      concurrent_definition ';' {
        Not_Yet ("task", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | TASK_kw opt_TYPE_kw id opt_discriminants opt_aspects ';' {
        Not_Yet ("task", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | TASK_kw BODY_kw designator opt_aspects IS_kw decl_part body_part
      opt_designator ';' {
        Check_End ($3, $8);
        Not_Yet ("task body", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | TASK_kw BODY_kw designator opt_aspects IS_kw SEPARATE_kw
      opt_aspects ';' {
        Not_Yet ("body stub", $6);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

protected_item :
    PROTECTED_kw opt_TYPE_kw id opt_discriminants opt_aspects
      concurrent_definition ';' {
        Not_Yet ("protected unit", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | PROTECTED_kw BODY_kw designator opt_aspects IS_kw decl_part
      END_kw opt_designator ';' {
        Check_End ($3, $8);
        Not_Yet ("protected body", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | PROTECTED_kw BODY_kw designator opt_aspects IS_kw SEPARATE_kw
      opt_aspects ';' {
        Not_Yet ("body stub", $6);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

opt_TYPE_kw : { null; }
  | TYPE_kw
  ;

concurrent_definition :
    IS_kw decl_part opt_private_part END_kw opt_id
  | IS_kw NEW_kw interface_names WITH_kw decl_part opt_private_part
      END_kw opt_id
  ;

interface_names :
    name
  | interface_names AND_kw name
  ;

--  These appear only in tasks and protected units, which are reported
entry_item :
    entry_heading opt_aspects ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  | overriding_indicator entry_heading opt_aspects ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  | entry_heading opt_aspects WHEN_kw expression IS_kw decl_part
      body_part opt_designator ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  ;

entry_heading :
    ENTRY_kw id opt_parameters
  | ENTRY_kw id '(' discrete_range ')' opt_parameters
  | ENTRY_kw id '(' FOR_kw id IN_kw discrete_range opt_aspects ')'
      opt_parameters
  ;

------------------ Representation (RM 13) ------------------

representation_clause :
    FOR_kw name USE_kw expression ';' {
        Not_Yet ("representation clause", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | FOR_kw name USE_kw AT_kw expression ';' {
        Not_Yet ("representation clause", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  | FOR_kw name USE_kw RECORD_kw opt_mod_clause component_clause_list
      END_kw RECORD_kw opt_id ';' {
        Not_Yet ("representation clause", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

opt_mod_clause : { null; }
  | AT_kw MOD_kw expression ';'
  ;

component_clause_list : { null; }
  | component_clause_list name AT_kw expression RANGE_kw range ';'
  | component_clause_list pragma
  ;

opt_aspects : {
        $$ := (One_List, Lists.Empty_List);
    }
  | aspect_spec { $$ := $1; }
  ;

aspect_spec :
    WITH_kw aspect { $$ := (One_List, Lists.Make ((1 => $2.Tree))); }
  | aspect_spec ',' aspect {
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

aspect :
    aspect_mark {
	$$ := (One_Tree, Reference.Make
	  (Key => $1.Tree,
	   Referent => Id_Tree ("#True", Find_Source_Pos ($1.Tree))));
    }
  | aspect_mark REFERS_TO expression {
	$$ := (One_Tree, Reference.Make
	  (Key => $1.Tree, Referent => $3.Tree));
    }
  ;

aspect_mark :
    id { $$ := $1; }
  | id PRIME id { $$ := $1; }
  ;

------------------ Statements (RM 5) ------------------

handled_statements :
    statement_list { $$ := (One_Tree, Sequence ($1.List)); }
  | statement_list EXCEPTION_kw handler_list {
	$$ := (One_Tree, Binary.Make
	  (Operator => Binary.Handled_Stmt_Op,
	   Left_Operand => Sequence ($1.List),
	   Right_Operand => Case_Construct.Make
             (Source_Pos => $2.Source_Pos,
              Case_Selector => Null_Optional_Tree,
              Case_Alt_List => Add_Default_Handler
                ($3.List, $2.Source_Pos)),
           Source_Pos => $2.Source_Pos));
    }
  ;

handler_list :
    handler { $$ := $1; }
  | handler_list handler {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  | pragma { $$ := (One_List, Lists.Empty_List); }
  | handler_list pragma { $$ := $1; }
  ;

--  Returns a list, since a handler may be repeated for each choice
handler :
    handler_head statement_list {
        $$ := (One_List, Make_Handlers ($1.List, Sequence ($2.List)));
    }
  ;

--  Returns the list of choices
handler_head :
    WHEN_kw choice_list REFERS_TO {
        Start_Handler (Null_Optional_Tree, $1.Source_Pos);
        $$ := $2;
    }
  | WHEN_kw id ':' choice_list REFERS_TO {
        Start_Handler ($2.Tree, $1.Source_Pos);
        $$ := $4;
    }
  ;

statement_list :
    statement { $$ := $1; }
  | statement_list statement {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

--  Returns a list, which is empty for a label or pragma
statement :
    simple_statement ';' { $$ := (One_List, As_List ($1.Tree)); }
  | compound_statement ';' {
        $$ := (One_List, As_List ($1.Tree));
    }
  | LLABEL id RLABEL { $$ := (One_List, Lists.Empty_List); }
  | pragma { $$ := $1; }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

simple_statement :
    NULL_kw { $$ := (One_Tree, Null_Statement ($1)); }
  | name ASSIGN expression {
	$$ := (One_Tree, Make_Assignment ($1.Tree, $3.Tree));
    }
  | name { $$ := (One_Tree, Make_Call ($1)); }
  | EXIT_kw opt_id {
        $$ := (One_Tree, Make_Control (Control_Stmt.Exit_Stmt,
                 Control_Stmt.Loop_Stmt, $2.Tree, Null_Optional_Tree, $1));
    }
  | EXIT_kw opt_id WHEN_kw expression {
	$$ := (One_Tree, Conditional.Make
          (Kind => Conditional.If_Stmt,
           Source_Pos => $1.Source_Pos,
	   Cond => Condition ($4.Tree),
	   Then_Part => Make_Control (Control_Stmt.Exit_Stmt,
             Control_Stmt.Loop_Stmt, $2.Tree, Null_Optional_Tree, $1),
	   Else_Part => Null_Optional_Tree,
	   End_With_Values => Null_Optional_Tree,
	   Check_Label => False,
           Label => Null_Optional_Tree));
    }
  | GOTO_kw name {
        Not_Yet ("goto statement", $1);
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | RETURN_kw {
        $$ := (One_Tree, Make_Control (Control_Stmt.Return_Stmt,
                 Control_Stmt.Operation_Body, Null_Optional_Tree,
                 Null_Optional_Tree, $1));
    }
  | RETURN_kw expression {
        $$ := (One_Tree, Make_Control (Control_Stmt.Return_Stmt,
                 Control_Stmt.Operation_Body, Null_Optional_Tree,
                 $2.Tree, $1));
    }
  | RETURN_kw id ':' object_qualifier component_type opt_init opt_aspects {
        $$ := (One_Tree, Make_Extended_Return
                 ($2.Tree, $4.Flag, Mark_Of ($5.Tree), $6.Tree, Null_Optional_Tree,
                  $1));
    }
  | RETURN_kw id ':' object_qualifier component_type opt_init opt_aspects
      DO_kw handled_statements END_kw RETURN_kw {
        $$ := (One_Tree, Make_Extended_Return
                 ($2.Tree, $4.Flag, Mark_Of ($5.Tree), $6.Tree, $9.Tree, $1));
    }
  | RAISE_kw {
        $$ := (One_Tree, Make_Reraise ($1));
    }
  | RAISE_kw name {
        $$ := (One_Tree, Make_Raise ($2.Tree, Null_Optional_Tree, $1));
    }
  | RAISE_kw name WITH_kw expression {
        $$ := (One_Tree, Make_Raise ($2.Tree, $4.Tree, $1));
    }
  | DELAY_kw expression {
        Not_Yet ("delay statement", $1);
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | DELAY_kw UNTIL_kw expression {
        Not_Yet ("delay statement", $1);
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | ABORT_kw with_name_list {
        Not_Yet ("abort statement", $1);
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | REQUEUE_kw name {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | REQUEUE_kw name WITH_kw ABORT_kw {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | TERMINATE_kw {
        --  Appears only in a select statement
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | accept_heading {
        --  Appears only in a task body, which is reported
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | accept_heading DO_kw handled_statements END_kw opt_id {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  ;

accept_heading :
    ACCEPT_kw id opt_parameters
  | ACCEPT_kw id '(' expression ')' opt_parameters
  ;

compound_statement :
    if_statement { $$ := $1; }
  | case_statement { $$ := $1; }
  | select_statement { $$ := $1; }
  | parallel_block { $$ := $1; }
  | loop_statement opt_id {
        $$ := (One_Tree, Label_Statement
                 ($1.Tree, Null_Optional_Tree, $2.Tree));
    }
  | id ':' loop_statement opt_id {
        $$ := (One_Tree, Label_Statement ($3.Tree, $1.Tree, $4.Tree));
    }
  | block_statement opt_id {
        $$ := (One_Tree, Label_Statement
                 ($1.Tree, Null_Optional_Tree, $2.Tree));
    }
  | id ':' block_statement opt_id {
        $$ := (One_Tree, Label_Statement ($3.Tree, $1.Tree, $4.Tree));
    }
  ;

if_statement :
    IF_kw expression THEN_kw statement_list else_part END_kw IF_kw {
        $$ := (One_Tree, Conditional.Make
          (Kind => Conditional.If_Stmt,
           Source_Pos => $1.Source_Pos,
           Cond => Condition ($2.Tree),
           Then_Part => Sequence ($4.List),
           Else_Part => $5.Tree,
           End_With_Values => Null_Optional_Tree,
           Check_Label => False,
           Label => Null_Optional_Tree));
    }
  ;

else_part : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | ELSE_kw statement_list { $$ := (One_Tree, Sequence ($2.List)); }
  | ELSIF_kw expression THEN_kw statement_list else_part {
        $$ := (One_Tree, Conditional.Make
          (Kind => Conditional.Elsif_Stmt,
           Source_Pos => $1.Source_Pos,
           Cond => Condition ($2.Tree),
           Then_Part => Sequence ($4.List),
           Else_Part => $5.Tree));
    }
  ;

case_statement :
    CASE_kw expression IS_kw case_alternatives END_kw CASE_kw {
	$$ := (One_Tree, Case_Construct.Make
          (Source_Pos => $1.Source_Pos,
	   Case_Selector => $2.Tree,
	   Case_Alt_List => $4.List,
	   End_With_Values => Null_Optional_Tree,
	   Check_Label => False,
           Label => Null_Optional_Tree));
    }
  ;

case_alternatives :
    case_alternative { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | pragma { $$ := (One_List, Lists.Empty_List); }
  | case_alternatives case_alternative {
        $$ := $1;
        Lists.Append ($$.List, $2.Tree);
    }
  ;

case_alternative :
    WHEN_kw choice_list REFERS_TO statement_list {
        $$ := (One_Tree, Make_Alternative ($2.List, Sequence ($4.List)));
    }
  ;

loop_statement :
    LOOP_kw statement_list END_kw LOOP_kw {
        $$ := (One_Tree, While_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           While_Cond => Null_Optional_Tree,
           Loop_Body => Sequence ($2.List),
           End_With_Values => Null_Optional_Tree,
           Check_Label => True,
           Label => Null_Optional_Tree));
    }
  | WHILE_kw expression LOOP_kw statement_list END_kw LOOP_kw {
        $$ := (One_Tree, While_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           While_Cond => Condition ($2.Tree),
           Loop_Body => Sequence ($4.List),
           End_With_Values => Null_Optional_Tree,
           Check_Label => True,
           Label => Null_Optional_Tree));
    }
  | FOR_kw iterator opt_filter LOOP_kw statement_list END_kw LOOP_kw {
        $$ := (One_Tree, Make_For_Loop
                 ($2.Tree, $3.List, Sequence ($5.List), $1));
    }
  | PARALLEL_kw opt_chunks opt_aspects FOR_kw iterator opt_filter LOOP_kw
      statement_list END_kw LOOP_kw {
        $$ := (One_Tree, Make_For_Loop
                 ($5.Tree, $6.List, Sequence ($8.List), $4,
                  Is_Parallel => True));
    }
  ;

--  TBD: The number of chunks is only advice, and is ignored
opt_chunks : { null; }
  | '(' expression ')'
  | '(' id IN_kw discrete_range ')'
  ;

iterator :
    id IN_kw opt_REVERSE_kw name RANGE_kw range_spec {
        Qualify_Low_Bound (Subtype_Mark ($4), $6.Tree);
        $$ := (One_Tree, Make_Iterator
                 ($1.Tree, $3.Is_Present, Subtype_Mark ($4), $6.Tree));
    }
  | id IN_kw opt_REVERSE_kw range_spec {
        $$ := (One_Tree, Make_Iterator
                 ($1.Tree, $3.Is_Present, Null_Optional_Tree,
                  Typed_Range ($4.Tree)));
    }
  | id OF_kw opt_REVERSE_kw name {
        $$ := (One_Tree, Make_Iterator
                 ($1.Tree, $3.Is_Present, Null_Optional_Tree, $4.Tree,
                  Iterator.Each_Value));
    }
  | id ':' component_type OF_kw opt_REVERSE_kw name {
        $$ := (One_Tree, Make_Iterator
                 ($1.Tree, $5.Is_Present, Mark_Of ($3.Tree), $6.Tree,
                  Iterator.Each_Value));
    }
  | id ':' component_type IN_kw opt_REVERSE_kw range_spec {
        $$ := (One_Tree, Make_Iterator
                 ($1.Tree, $5.Is_Present, $3.Tree, $6.Tree));
    }
  ;

opt_REVERSE_kw : {
        $$ := (Optional, Is_Present => False);
    }
  | REVERSE_kw {
        $$ := (Optional, Is_Present => True);
    }
  ;

opt_filter : {
        $$ := (One_List, Lists.Empty_List);
    }
  | WHEN_kw expression { $$ := (One_List, Lists.Make ((1 => $2.Tree))); }
  ;

block_statement :
    body_part {
        $$ := (One_Tree, Block_Stmt.Make
          (Source_Pos => Find_Source_Pos ($1.Tree),
           Block_Body => $1.Tree,
           Check_Label => True));
    }
  | DECLARE_kw decl_part body_part {
        $$ := (One_Tree, Block_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           Block_Body => Then_Statement ($2.List, $3.Tree, $1),
           Check_Label => True));
    }
  ;

parallel_block :
    PARALLEL_kw opt_chunks DO_kw parallel_arms END_kw DO_kw {
        $$ := (One_Tree, Block_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           Block_Body => $4.Tree,
           Check_Label => False));
    }
  ;

parallel_arms :
    statement_list { $$ := (One_Tree, Sequence ($1.List)); }
  | parallel_arms AND_kw statement_list {
	$$ := (One_Tree, Binary.Make
          (Operator => Binary.Parallel_Stmt_Op,
           Left_Operand => $1.Tree,
           Right_Operand => Sequence ($3.List),
           Source_Pos => $2.Source_Pos));
    }
  ;

select_statement :
    SELECT_kw select_alternatives select_ending END_kw SELECT_kw {
        Not_Yet ("select statement", $1);
        $$ := (One_Tree, Null_Optional_Tree);
    }
  ;

select_alternatives :
    select_alternative
  | select_alternatives OR_kw select_alternative
  ;

select_alternative :
    statement_list
  | WHEN_kw expression REFERS_TO statement_list
  ;

select_ending : { null; }
  | ELSE_kw statement_list
  | THEN_kw ABORT_kw statement_list
  ;

------------------ Names (RM 4.1) ------------------

name :
    id { $$ := $1; }
  | Char_Literal { $$ := Token_Id ($1); }
  | String_Literal { $$ := Token_Id ($1); }
  | '@' { $$ := Token_Id ($1); }
  | name '.' id { $$ := Select_From ($1, $3); }
  | name '.' Char_Literal { $$ := Select_From ($1, Token_Id ($3)); }
  | name '.' String_Literal { $$ := Select_From ($1, Operator_Id ($3)); }
  | name '.' ALL_kw {
        $$ := (One_Tree, Internal_Call
          ("deref", Expand_Call ($1.Tree), $3.Source_Pos));
    }
  | name PRIME attribute_id {
	$$ := (One_Tree, Property.Make
	  (Operand => Expand_Call ($1.Tree),
	   Property_Id => $3.Tree,
           Source_Pos => $2.Source_Pos));
    }
  | container_aggregate PRIME attribute_id {
        --  A reduction expression
	$$ := (One_Tree, Property.Make
	  (Operand => $1.Tree,
	   Property_Id => $3.Tree,
           Source_Pos => $2.Source_Pos));
    }
  | name PRIME parenthesized {
        $$ := (One_Tree, Qualify ($1, As_Class_Aggregate ($3)));
    }
  | name PRIME container_aggregate {
        $$ := (One_Tree, Qualify ($1, $3.Tree));
    }
  | name '(' assoc_list ')' {
        $$ := (One_Tree, Operator_Call ($1, $3.List));
        if Is_Null ($$.Tree) then
           $$ := (One_Tree, Invocation.Make
             (Kind => Invocation.General_Invocation,
              Prefix => Expand_Call (As_Operator ($1).Tree),
              Operands => $3.List));
        end if;
    }
  | name '(' conditional ')' {
	$$ := (One_Tree, Invocation.Make
	  (Kind => Invocation.General_Invocation,
	   Prefix => As_Operator ($1).Tree,
	   Operands => Lists.Make ((1 => $3.Tree))));
    }
  ;

attribute_id :
    Identifier { $$ := Attribute ($1); }
  | RANGE_kw { $$ := Attribute ($1); }
  | ACCESS_kw { $$ := Attribute ($1); }
  | DIGITS_kw { $$ := Attribute ($1); }
  | DELTA_kw { $$ := Attribute ($1); }
  | MOD_kw { $$ := Attribute ($1); }
  ;

------------------ Expressions (RM 4.4) ------------------

expression :
    relation { $$ := $1; }
  | expression logical_operator relation {
        Check_Logical ($1, $2);
        $$ := Bin ($2.Binary_Op, $1, $3, $2.Source_Pos);
    }
  ;

logical_operator :
    AND_kw { $$ := (One_Binary_Op, $1.Source_Pos, Binary.And_Op); }
  | OR_kw { $$ := (One_Binary_Op, $1.Source_Pos, Binary.Or_Op); }
  | XOR_kw { $$ := (One_Binary_Op, $1.Source_Pos, Binary.Xor_Op); }
  | AND_kw THEN_kw {
        $$ := (One_Binary_Op, $1.Source_Pos, Binary.And_Then_Op);
    }
  | OR_kw ELSE_kw {
        $$ := (One_Binary_Op, $1.Source_Pos, Binary.Or_Else_Op);
    }
  ;

relation :
    simple_expression { $$ := $1; }
  | simple_expression relational_operator simple_expression {
        $$ := (One_Tree, Make_Comparison ($1, $2, $3));
    }
  | simple_expression IN_kw membership_list {
        $$ := Bin (Binary.In_Op, $1, $3, $2.Source_Pos);
    }
  | simple_expression NOT_kw IN_kw membership_list {
        $$ := (One_Tree, Unary.Make
                 (Operator => Unary.Not_Op,
                  Operand =>
                    Bin (Binary.In_Op, $1, $4, $3.Source_Pos).Tree));
    }
  | RAISE_kw name {
        Not_Yet ("raise expression", $1);
        $$ := $2;
    }
  | RAISE_kw name WITH_kw simple_expression {
        Not_Yet ("raise expression", $1);
        $$ := $2;
    }
  ;

relational_operator :
    '=' { $$ := (One_Binary_Op, $1.Source_Pos, Binary.Equal_Op); }
  | NEQ { $$ := (One_Binary_Op, $1.Source_Pos, Binary.NEQ_Op); }
  | '<' { $$ := (One_Binary_Op, $1.Source_Pos, Binary.Less_Op); }
  | LEQ { $$ := (One_Binary_Op, $1.Source_Pos, Binary.LEQ_Op); }
  | '>' { $$ := (One_Binary_Op, $1.Source_Pos, Binary.Greater_Op); }
  | GEQ { $$ := (One_Binary_Op, $1.Source_Pos, Binary.GEQ_Op); }
  ;

membership_list :
    discrete_range { $$ := $1; }
  | membership_list '|' discrete_range {
        $$ := Bin (Binary.Combine_Op, $1, $3, $2.Source_Pos);
    }
  ;

--  A subtype, a range or a value
discrete_range :
    simple_expression { $$ := $1; }
  | range { $$ := (One_Tree, Typed_Range ($1.Tree)); }
  | ranged_name { $$ := $1; }
  ;

--  TBD: The subtype in "T range A .. B" is dropped, unless the bounds are
--  names, which might be overloaded enumeration literals
ranged_name :
    name RANGE_kw range_spec {
        Qualify_Low_Bound ($1.Tree, $3.Tree);
        $$ := $3;
    }
  ;

--  Unlike in ada202x.y, a sign applies to the whole first term
simple_expression :
    term { $$ := $1; }
  | '+' term { $$ := (One_Tree, Unary.Make (Unary.Plus_Op, $2.Tree)); }
  | '-' term { $$ := (One_Tree, Unary.Make (Unary.Minus_Op, $2.Tree)); }
  | simple_expression '+' term {
        $$ := Bin (Binary.Plus_Op, $1, $3, $2.Source_Pos);
    }
  | simple_expression '-' term {
        $$ := Bin (Binary.Minus_Op, $1, $3, $2.Source_Pos);
    }
  | simple_expression '&' term {
        $$ := Bin (Binary.Ampersand_Op, $1, $3, $2.Source_Pos);
    }
  ;

term :
    factor { $$ := $1; }
  | term '*' factor { $$ := Bin (Binary.Times_Op, $1, $3, $2.Source_Pos); }
  | term '/' factor { $$ := Bin (Binary.Divide_Op, $1, $3, $2.Source_Pos); }
  | term MOD_kw factor { $$ := Bin (Binary.Mod_Op, $1, $3, $2.Source_Pos); }
  | term REM_kw factor { $$ := Bin (Binary.Rem_Op, $1, $3, $2.Source_Pos); }
  ;

factor :
    primary { $$ := $1; }
  | primary POWER primary {
        $$ := Bin (Binary.Power_Op, $1, (One_Tree, Exponent ($3.Tree)),
                   $2.Source_Pos);
    }
  | ABS_kw primary { $$ := (One_Tree, Unary.Make (Unary.Abs_Op, $2.Tree)); }
  | NOT_kw primary { $$ := (One_Tree, Unary.Make (Unary.Not_Op, $2.Tree)); }
  ;

primary :
    name { $$ := (One_Tree, Expand_Attribute ($1.Tree)); }
  | Integer_Literal { $$ := Token_Id ($1); }
  | Real_Literal { $$ := Token_Id ($1); }
  | NULL_kw { $$ := (One_Tree, Id_Tree ("null", $1.Source_Pos)); }
  | parenthesized { $$ := $1; }
  | container_aggregate { $$ := $1; }
  | NEW_kw name {
        $$ := (One_Tree, Internal_Call
          ("new_object",
           (if Tree_Ptr_Of ($2.Tree).all in Invocation.Tree
              and then Invocation."="
                (Invocation.Tree (Tree_Ptr_Of ($2.Tree).all).Kind,
                 Invocation.Class_Aggregate)
            then $2.Tree
            else Make_Attribute ($2.Tree, "Default")),
           $1.Source_Pos));
    }
  | NEW_kw parenthesized name {
        Not_Yet ("allocator", $1);
        $$ := $3;
    }
  ;

--  A parenthesized expression or aggregate
parenthesized :
    '(' assoc_list ')' {
        $$ := (One_Tree, Class_Aggregate ($2.List, $1));
    }
  | '(' NULL_kw RECORD_kw ')' {
        $$ := (One_Tree, Class_Aggregate (Lists.Empty_List, $1));
    }
  | '(' expression WITH_kw extension ')' {
        $$ := (One_Tree, Class_Aggregate
          (Extension_Items ("@Extend", $2.Tree, $4.List), $1));
    }
  | '(' conditional ')' { $$ := $2; }
  ;

extension :
    assoc_list { $$ := $1; }
  | NULL_kw RECORD_kw { $$ := (One_List, Lists.Empty_List); }
  | DELTA_kw assoc_list {
        Not_Yet ("delta aggregate", $1);
        $$ := $2;
    }
  ;

container_aggregate :
    '[' ']' {
        $$ := (One_Tree, Invocation.Make
          (Kind => Invocation.Container_Aggregate,
           Prefix => Null_Optional_Tree,
           Operands => Lists.Empty_List,
           Source_Pos => $1.Source_Pos));
    }
  | '[' assoc_list ']' {
        $$ := (One_Tree, Invocation.Make
          (Kind => Invocation.Container_Aggregate,
           Prefix => Null_Optional_Tree,
           Operands => $2.List,
           Source_Pos => $1.Source_Pos));
    }
  ;

--  The items of a call, conversion, slice, instantiation or aggregate,
--  which cannot be told apart here
assoc_list :
    assoc { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | assoc_list ',' assoc {
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

assoc :
    expression { $$ := $1; }
  | range { $$ := $1; }
  | ranged_name { $$ := $1; }
  | BOX { $$ := (One_Tree, Full_Range ($1)); }
  | choice_list REFERS_TO assoc_value {
        $$ := (One_Tree, Reference.Make
          (Key => As_Operator ((One_Tree, Join ($1.List))).Tree,
           Referent => $3.Tree));
    }
  | FOR_kw iterator opt_filter REFERS_TO assoc_value {
        $$ := (One_Tree, For_Loop_Construct.Make
          (Source_Pos => $1.Source_Pos,
           Kind => For_Loop_Construct.Container_Comprehension,
           Iterators => Lists.Make ((1 => $2.Tree)),
           Filter => $3.List,
           Loop_Body => $5.Tree));
    }
  ;

assoc_value :
    expression { $$ := $1; }
  | BOX { $$ := (One_Tree, Full_Range ($1)); }
  ;

choice_list :
    choice { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | choice_list '|' choice {
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

choice :
    simple_expression { $$ := $1; }
  | range { $$ := $1; }
  | ranged_name { $$ := $1; }
  | OTHERS_kw { $$ := (One_Tree, Full_Range ($1)); }
  ;

------------------ Conditional and other expressions ------------------

conditional :
    if_expression { $$ := $1; }
  | case_expression { $$ := $1; }
  | quantified_expression { $$ := $1; }
  | DECLARE_kw decl_part BEGIN_kw any_expression {
        Not_Yet ("declare expression", $1);
        $$ := $4;
    }
  ;

--  The parts of a conditional expression need no parentheses
any_expression :
    expression { $$ := $1; }
  | conditional { $$ := $1; }
  ;

if_expression :
    IF_kw expression THEN_kw any_expression else_expression {
	$$ := (One_Tree, Conditional.Make
          (Kind => Conditional.If_Expr,
           Source_Pos => $1.Source_Pos,
	   Cond => Condition ($2.Tree),
	   Then_Part => $4.Tree,
	   Else_Part => $5.Tree));
    }
  ;

else_expression : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | ELSE_kw any_expression { $$ := $2; }
  | ELSIF_kw expression THEN_kw any_expression else_expression {
	$$ := (One_Tree, Conditional.Make
          (Kind => Conditional.Elsif_Expr,
           Source_Pos => $1.Source_Pos,
	   Cond => Condition ($2.Tree),
	   Then_Part => $4.Tree,
	   Else_Part => $5.Tree));
    }
  ;

case_expression :
    CASE_kw expression IS_kw case_expression_list {
	$$ := (One_Tree, Case_Construct.Make
          (Source_Pos => $1.Source_Pos,
	   Case_Selector => $2.Tree,
	   Case_Alt_List => $4.List,
           Is_Case_Expr => True));
    }
  ;

case_expression_list :
    case_expression_alternative {
        $$ := (One_List, Lists.Make ((1 => $1.Tree)));
    }
  | case_expression_list ',' case_expression_alternative {
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

case_expression_alternative :
    WHEN_kw choice_list REFERS_TO any_expression {
	$$ := (One_Tree, Make_Handler (Join ($2.List), $4.Tree));
    }
  ;

quantified_expression :
    FOR_kw ALL_kw iterator opt_filter REFERS_TO any_expression {
        $$ := (One_Tree, Make_Quantified
          (For_Loop_Construct.Univ_Quantified_Expr, $3.Tree, $4.List,
           $6.Tree, $1));
    }
  | FOR_kw SOME_kw iterator opt_filter REFERS_TO any_expression {
        $$ := (One_Tree, Make_Quantified
          (For_Loop_Construct.Existential_Quantified_Expr, $3.Tree, $4.List,
           $6.Tree, $1));
    }
  ;

%%


with Ada_Strict_Tokens, Ada_Strict_Lex_IO, Ada_Strict_Goto;
with Ada_Strict_Shift_Reduce, Ada_Strict_Lex, Text_IO;

use  Ada_Strict_Tokens, Ada_Strict_Lex_IO, Ada_Strict_Goto;
use  Ada_Strict_Shift_Reduce, Ada_Strict_Lex, Text_IO;

with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Vectors;

with PSC.Trees; use PSC.Trees;

with PSC.Messages;
with PSC.Symbols;
with PSC.Syntax;
with PSC.Strings;
with PSC.Source_Positions;
with PSC.Trees.Module;
with PSC.Trees.Binary;
with PSC.Trees.Unary;
with PSC.Trees.Identifier;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Lists;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Param_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Reference;
with PSC.Trees.Assign_Stmt;
with PSC.Trees.Conditional;
with PSC.Trees.Invocation;
with PSC.Trees.Control_Stmt;
with PSC.Trees.Type_Decl;
with PSC.Trees.Selection;
with PSC.Trees.Case_Construct;
with PSC.Trees.Iterator;
with PSC.Trees.While_Stmt;
with PSC.Trees.Block_Stmt;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Qualifier;
with PSC.Trees.Annotation;
with PSC.Trees.Property;
with PSC.Trees.Compound_Stmt;
with PSC.Trees.Semantics;
with PSC.Trees.Semantics.Instances;

package body Ada_Strict_Parser is

   --  "Identifier" is also the name of a token
   package Identifier renames PSC.Trees.Identifier;

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   Local_Packages : Name_Sets.Set;

   Operator_Names : Name_Sets.Set;
   --  The operators declared so far in this file

   Has_Boolean_Literals : Boolean := False;
   --  Whether an enumeration type in this file has a literal True or False
   --  Names (in lower case) of the packages declared so far in this file

   Local_Uses : Lists.List;

   Pending : Lists.List;
   --  Hidden subtypes to be declared before the current declaration

   type Handler_Info is record
      Occurrence : Optional_Tree;
      --  Name of the exception occurrence
      Name_Used  : Boolean;
      --  True if the name was given by the user or is needed by "raise;"
   end record;

   package Handler_Stacks is new Ada.Containers.Vectors
     (Positive, Handler_Info);
   Handlers : Handler_Stacks.Vector;
   --  The exception handlers being parsed, innermost last

   Num_Named : Natural := 0;
   --  Number of hidden subtypes named by Named_Subtype
   --  The packages named in use clauses within the current library unit

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   -------------- Messages --------------

   function Token_Src_Pos (Token : YYSType)
     return PSC.Source_Positions.Source_Position is
   --  Return the source position of Token if it has one, and otherwise
   --  the current position
      use PSC.Source_Positions;
      Result : Source_Position := Null_Source_Position;
   begin
      case Token.Kind is
         when One_Token | One_Unary_Op | One_Binary_Op =>
            Result := Token.Source_Pos;
         when One_Tree =>
            if Not_Null (Token.Tree) then
               Result := Find_Source_Pos (Token.Tree);
            end if;
         when others =>
            null;
      end case;
      if Result /= Null_Source_Position then
         return Result;
      else
         return PSC.Syntax.Cur_Source_Pos;
      end if;
   end Token_Src_Pos;

   procedure Yyerror (S : String := "syntax error";
     At_Token : Ada_Strict_Tokens.YYSType :=
       (Ada_Strict_Tokens.Optional, Is_Present => False)) is
   begin
      PSC.Messages.Parser_Error (S, Src_Pos => Token_Src_Pos (At_Token));
   end Yyerror;

   procedure Not_Yet (What : String; At_Token : YYSType) is
   --  Report a construct that is legal, but that we cannot handle.
   --  The ACATS runner looks for this wording.
   begin
      Yyerror ("Not yet supported: " & What, At_Token => At_Token);
   end Not_Yet;

   -------------- Lists and simple trees --------------

   procedure Append_List (To : in out Lists.List; From : Lists.List) is
   begin
      for I in 1 .. Lists.Length (From) loop
         Lists.Append (To, Lists.Nth_Element (From, I));
      end loop;
   end Append_List;

   function As_List (T : Optional_Tree) return Lists.List is
     (if Is_Null (T) then Lists.Empty_List else Lists.Make ((1 => T)));

   function Copy_If_Not_First (OT : Optional_Tree; Index : Positive)
     return Optional_Tree is
     (if Index = 1 or else Is_Null (OT) then OT else Copy_Tree (OT));
   --  Used so that the identifiers of a list do not share trees

   function Id_Tree (Name : String;
     Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
     (Identifier.Make (Name, Pos));

   function Token_Id (Token : YYSType) return YYSType is
     (One_Tree, Identifier.Make (Token.Str, Token.Source_Pos));
   --  Represent a token as an identifier with the same spelling

   function Is_Id (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Identifier.Tree);

   function Id_Str (OT : Optional_Tree) return String is
     (if Is_Id (OT)
      then PSC.Strings.To_String
        (Identifier.Tree (Tree_Ptr_Of (OT).all).Str)
      else "");

   function Operator_Id (Token : YYSType) return YYSType is
   --  The name of an operator, for which case does not matter
     (One_Tree, Id_Tree (Lower (PSC.Strings.To_String (Token.Str)),
                         Token.Source_Pos));

   function As_Operator (Name : YYSType) return YYSType is
   --  Name is used as the name of a subprogram.  If it is a string
   --  literal then it is an operator, so its case does not matter.
      Str : constant String := Id_Str (Name.Tree);
   begin
      if Str'Length > 2 and then Str (Str'First) = '"'
        and then Lower (Str) /= Str
      then
         return (One_Tree, Id_Tree (Lower (Str),
                                    Find_Source_Pos (Name.Tree)));
      else
         return Name;
      end if;
   end As_Operator;

   function Attribute (Token : YYSType) return YYSType is
   --  Add an '@' on the front of the attribute name
     (One_Tree, Id_Tree
        ("@" & PSC.Strings.To_String (PSC.Syntax.Canonical_Spelling
           (PSC.Strings.To_String (Token.Str))),
         Token.Source_Pos));

   function Expand_Call (Name : Optional_Tree) return Optional_Tree;
   --  Apply Expand_Attribute to the prefix of another name, if it is a call

   function Select_From (Prefix, Selector : YYSType) return YYSType is
     (One_Tree, Selection.Make
        (Prefix => Expand_Call (Prefix.Tree), Selector => Selector.Tree));

   function Is_Boolean_Literal (OT : Optional_Tree) return Boolean is
   --  Return True for a literal of type Boolean, perhaps after "not"
      use type Unary.Unary_Operator_Enum;
   begin
      if Is_Null (OT) or else Has_Boolean_Literals then
         return False;
      elsif Tree_Ptr_Of (OT).all in Unary.Tree then
         return
           Unary.Tree (Tree_Ptr_Of (OT).all).Operator = Unary.Not_Op
           and then Is_Boolean_Literal
             (Unary.Tree (Tree_Ptr_Of (OT).all).Operand);
      else
         return Is_Id (OT) and then Lower (Id_Str (OT)) in "true" | "false";
      end if;
   end Is_Boolean_Literal;

   function Standard_Boolean (Value : Optional_Tree) return Optional_Tree is
   --  Return Standard.Boolean'(Value).  True and False are functions, which
   --  are found only if something else determines their type.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Value);
   begin
      if Tree_Ptr_Of (Value).all in Unary.Tree then
         return Unary.Make
           (Unary.Not_Op,
            Standard_Boolean (Unary.Tree (Tree_Ptr_Of (Value).all).Operand));
      end if;
      return Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Selection.Make
           (Prefix => Id_Tree ("Standard", Pos),
            Selector => Id_Tree ("Boolean", Pos)),
         Operands => Lists.Make ((1 => Value)),
         Source_Pos => Pos);
   end Standard_Boolean;

   function Exponent (Value : Optional_Tree) return Optional_Tree is
   --  Return the right operand of "**", which is of type Integer in Ada, but
   --  is universal in the library
   begin
      if Operator_Names.Contains ("""**""")
        or else (Is_Id (Value) and then Id_Str (Value)'Length > 0
                 and then Id_Str (Value) (Id_Str (Value)'First) in '0' .. '9')
      then
         return Value;
      end if;
      return Invocation.Make
        (Kind => Invocation.General_Invocation,
         Prefix => Property.Make
           (Operand => Selection.Make
              (Prefix => Id_Tree ("Standard", Find_Source_Pos (Value)),
               Selector => Id_Tree ("Integer", Find_Source_Pos (Value))),
            Property_Id => Id_Tree ("@Pos", Find_Source_Pos (Value)),
            Source_Pos => Find_Source_Pos (Value)),
         Operands => Lists.Make ((1 => Value)),
         Source_Pos => Find_Source_Pos (Value));
   end Exponent;

   function Condition (Value : Optional_Tree) return Optional_Tree is
     (if Is_Boolean_Literal (Value) then Standard_Boolean (Value) else Value);
   --  Return a tree for the condition of an "if", etc.

   function Bin
     (Op : Binary.Binary_Operator_Enum; Left, Right : YYSType;
      Pos : PSC.Source_Positions.Source_Position) return YYSType is
      Both : constant Boolean := Is_Boolean_Literal (Left.Tree)
        and then Is_Boolean_Literal (Right.Tree);
   begin
      return
        (One_Tree, Binary.Make
           (Operator => Op,
            Left_Operand =>
              (if Both then Standard_Boolean (Left.Tree) else Left.Tree),
            Right_Operand =>
              (if Both then Standard_Boolean (Right.Tree) else Right.Tree),
            Source_Pos => Pos));
   end Bin;

   function Typed_Range (Bounds : Optional_Tree) return Optional_Tree is
   --  Make a range like False .. True a range of Standard.Boolean, when it
   --  is not the constraint of a type, which would determine its type.
   --  Bounds might also be something else, like the name of a subtype.
      use type Binary.Binary_Operator_Enum;
   begin
      if Tree_Ptr_Of (Bounds).all in Binary.Tree then
         declare
            T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Bounds).all);
         begin
            if T.Operator = Binary.Closed_Interval_Op
              and then Is_Boolean_Literal (T.Left_Operand)
              and then Is_Boolean_Literal (T.Right_Operand)
            then
               T.Left_Operand := Standard_Boolean (T.Left_Operand);
               T.Right_Operand := Standard_Boolean (T.Right_Operand);
            end if;
         end;
      end if;
      return Bounds;
   end Typed_Range;

   function Operator_Call (Name : YYSType; Args : Lists.List)
     return Optional_Tree is
   --  Return a tree for a call like "<" (X, Y) or P."<" (X, Y) of an
   --  operator that is predefined.  Return a null tree if Name is something
   --  else.
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name.Tree).all;
      Is_Selected : constant Boolean := T in Selection.Tree
        and then Is_Id (Selection.Tree (T).Selector);
      Str : constant String := Lower
        (if Is_Selected then Id_Str (Selection.Tree (T).Selector)
         else Id_Str (Name.Tree));

      function Arg (N : Positive) return YYSType is
      --  Return the Nth argument, which might be "Left => X"
         Item : Optional_Tree := Lists.Nth_Element (Args, N);
      begin
         for I in 1 .. Lists.Length (Args) loop
            declare
               A : PSC.Trees.Tree'Class renames
                 Tree_Ptr_Of (Lists.Nth_Element (Args, I)).all;
            begin
               if A in Reference.Tree
                 and then Is_Id (Reference.Tree (A).Key)
                 and then Lower (Id_Str (Reference.Tree (A).Key)) =
                   (if N = 1 and then Lists.Length (Args) = 2 then "left"
                    else "right")
               then
                  Item := Reference.Tree (A).Referent;
               end if;
            end;
         end loop;
         return (One_Tree, Item);
      end Arg;

      Op : Binary.Binary_Operator_Enum_With_Null := Binary.Not_An_Op;
      use type Binary.Binary_Operator_Enum_With_Null;
   begin
      if Str'Length < 3 or else Str (Str'First) /= '"'
        or else Lists.Length (Args) not in 1 .. 2
        or else Operator_Names.Contains (Str)
      then
         return Null_Optional_Tree;
      end if;
      if Lists.Length (Args) = 1 then
         return
           (if not Is_Selected then Null_Optional_Tree
            elsif Str = """+""" then Unary.Make (Unary.Plus_Op, Arg (1).Tree)
            elsif Str = """-""" then Unary.Make (Unary.Minus_Op, Arg (1).Tree)
            elsif Str = """abs""" then Unary.Make (Unary.Abs_Op, Arg (1).Tree)
            elsif Str = """not""" then Unary.Make (Unary.Not_Op, Arg (1).Tree)
            else Null_Optional_Tree);
      end if;
      Op :=
        (if Str = """=""" then Binary.Equal_Op
         elsif Str = """/=""" then Binary.NEQ_Op
         elsif Str = """<""" then Binary.Less_Op
         elsif Str = """<=""" then Binary.LEQ_Op
         elsif Str = """>""" then Binary.Greater_Op
         elsif Str = """>=""" then Binary.GEQ_Op
         elsif not Is_Selected then Binary.Not_An_Op
         elsif Str = """+""" then Binary.Plus_Op
         elsif Str = """-""" then Binary.Minus_Op
         elsif Str = """*""" then Binary.Times_Op
         elsif Str = """/""" then Binary.Divide_Op
         elsif Str = """mod""" then Binary.Mod_Op
         elsif Str = """rem""" then Binary.Rem_Op
         elsif Str = """**""" then Binary.Power_Op
         elsif Str = """and""" then Binary.And_Op
         elsif Str = """or""" then Binary.Or_Op
         elsif Str = """xor""" then Binary.Xor_Op
         elsif Str = """&""" then Binary.Ampersand_Op
         else Binary.Not_An_Op);
      return
        (if Op = Binary.Not_An_Op then Null_Optional_Tree
         else Bin (Op, Arg (1), Arg (2), Find_Source_Pos (Name.Tree)).Tree);
   end Operator_Call;

   function Full_Range (Token : YYSType) return Optional_Tree is
   --  Return a range without bounds, used for "others" and "<>"
     (Binary.Make
        (Binary.Closed_Interval_Op,
         Left_Operand => Null_Optional_Tree,
         Right_Operand => Null_Optional_Tree,
         Source_Pos => Token.Source_Pos));

   function Join (Choices : Lists.List) return Optional_Tree is
   --  Combine a list of choices, as in "A | B | C"
      Result : Optional_Tree := Lists.Nth_Element (Choices, 1);
   begin
      for I in 2 .. Lists.Length (Choices) loop
         Result := Binary.Make
           (Operator => Binary.Combine_Op,
            Left_Operand => Result,
            Right_Operand => Lists.Nth_Element (Choices, I),
            Source_Pos => Find_Source_Pos (Lists.Nth_Element (Choices, I)));
      end loop;
      return Result;
   end Join;

   -------------- Compilation units --------------

   procedure Start_New_Unit is
   begin
      Local_Uses := Lists.Empty_List;
   end Start_New_Unit;

   procedure Add_Units (Items : Lists.List; Imports : Lists.List) is
   --  Add a library unit.  There are two items for an instance: its spec
   --  and body.  There is none if the unit could not be represented.
      All_Imports : Lists.List := Lists.Make ((1 => Qualified_Name.Make
        (Prefix => Identifier.Make
           ("Standard", PSC.Source_Positions.Null_Source_Position),
         Id => Identifier.Make
           ("*", PSC.Source_Positions.Null_Source_Position))));
      --  This also marks the unit as strict Ada; see
      --  Symbols.Is_Strict_Ada_Region.
   begin
      Append_List (All_Imports, Imports);
      Append_List (All_Imports, Local_Uses);
      for I in 1 .. Lists.Length (Items) loop
         Semantics.Add_Top_Level_Tree
           (Lists.Nth_Element (Items, I), Imports => All_Imports);
         if PSC.Syntax.Echo_Input then
            New_Line;
            Dump_Subtree (Lists.Nth_Element (Items, I));
         end if;
      end loop;
      Start_New_Unit;
   end Add_Units;

   function With_Use_Marker (Name : Optional_Tree) return Optional_Tree is
   --  Return the given name with "use@" added in front
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Result : Optional_Tree := Id_Tree ("use@", Pos);
   begin
      for Str of PSC.Symbols.Name_Strings (Name) loop
         Result := Qualified_Name.Make
           (Prefix => Result, Id => Identifier.Make (Str, Pos));
      end loop;
      return Result;
   end With_Use_Marker;

   procedure Note_Local_Use (Names : Lists.List) is
   --  Handle a use clause in a declarative part.
   --  TBD: It is treated as though it were in the context clause, so it
   --  takes effect for the whole library unit, or for a package declared in
   --  the unit, wherever the name of the package is directly visible.
   begin
      for I in 1 .. Lists.Length (Names) loop
         declare
            Name : constant Optional_Tree := Lists.Nth_Element (Names, I);
            Strs : constant PSC.Symbols.Str_Array :=
              PSC.Symbols.Name_Strings (Name);
         begin
            if Local_Packages.Contains
              (Lower (PSC.Strings.To_String (Strs (Strs'First))))
            then
               --  Make it "use@".P.*, which Symbols.Lookup_In_Import_Clauses
               --  looks up from the place where a name is used
               Lists.Append (Local_Uses, With_Use_Marker (Name));
            else
               Lists.Append (Local_Uses, Name);
            end if;
         end;
      end loop;
   end Note_Local_Use;

   function Is_Reached (Pragma_Name : String) return Boolean is
     (Pragma_Name in "import" | "interface" | "export");
   --  Whether ignoring the pragma would change the meaning of the program

   function Make_Pragma (Name : YYSType; Args : Lists.List)
     return Lists.List is
   --  Return an annotation for pragma Assert, and ignore the others
      Str : constant String := Lower (Id_Str (Name.Tree));

      function Arg (N : Positive) return Optional_Tree is
         OT : constant Optional_Tree := Lists.Nth_Element (Args, N);
      begin
         if Tree_Ptr_Of (OT).all in Reference.Tree then
            --  Check => ..., Message => ...
            return Reference.Tree (Tree_Ptr_Of (OT).all).Referent;
         else
            return OT;
         end if;
      end Arg;
   begin
      if Str = "assert" and then Lists.Length (Args) in 1 .. 2 then
         return Lists.Make ((1 => Annotation.Make
           (Annotations => Lists.Make ((1 => Arg (1))),
            Label =>
              (if Lists.Length (Args) = 1 then Name.Tree
               else Identifier.Make
                 (Subtree_Image (Arg (2)),
                  Source_Pos => Find_Source_Pos (Arg (2)))))));
      elsif Is_Reached (Str) then
         Not_Yet ("pragma " & Id_Str (Name.Tree), Name);
      end if;
      return Lists.Empty_List;
   end Make_Pragma;

   procedure Check_End (Start, Ending : YYSType) is
   --  Check that the name after "end", if there is one, is the right one.
   --  Start can be a name or an operation.
      use type PSC.Symbols.Str_Array;
      Start_Name : constant Optional_Tree :=
        (if Tree_Ptr_Of (Start.Tree).all in Operation.Tree
         then Operation.Tree (Tree_Ptr_Of (Start.Tree).all).Name
         else Start.Tree);
   begin
      if Not_Null (Ending.Tree)
        and then PSC.Symbols.Name_Strings (Start_Name) /=
          PSC.Symbols.Name_Strings (Ending.Tree)
      then
         Yyerror ("Name after ""end"" should be " &
             Subtree_Image (Start_Name),
           At_Token => Ending);
      end if;
   end Check_End;

   -------------- Types --------------

   function Core_Name
     (Name : String; Pos : PSC.Source_Positions.Source_Position)
      return Optional_Tree is
   --  Return A2X.Core.Name.  The full name is needed because the library's
   --  own packages are not directly visible in strict Ada.
     (Qualified_Name.Make
        (Prefix => Qualified_Name.Make
           (Prefix => Id_Tree ("A2X", Pos), Id => Id_Tree ("Core", Pos)),
         Id => Id_Tree (Name, Pos)));

   function Module_Instance
     (Name : String; Operands : Lists.List;
      Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Module_Instantiation,
         Prefix => Core_Name (Name, Pos),
         Operands => Operands,
         Source_Pos => Pos));

   function Direct (Def : Optional_Tree) return YYSType is
     (Type_Def, Direct_Def, Def_Tree => Def, others => <>);

   function Numeric_Type
     (Module_Name, Type_Name : String; Param : Optional_Tree;
      Token : YYSType) return Optional_Tree is
   --  Return, for example, Integers(Param).Integer
     (Qualified_Name.Make
        (Prefix => Module_Instance
           (Module_Name, As_List (Param), Token.Source_Pos),
         Id => Id_Tree (Type_Name, Token.Source_Pos)));

   function Integers_Module (Bounds : Optional_Tree) return Optional_Tree is
   --  Used for the index type of "array (A .. B) of ..."
     (Module_Instance
        ("Integers", Lists.Make ((1 => Bounds)), Find_Source_Pos (Bounds)));

   function Access_To
     (Module_Name : String; Designated : Optional_Tree; Token : YYSType)
      return Optional_Tree is
     (Numeric_Type (Module_Name, "Access_Type", Designated, Token));

   function Internal_Call
     (Op_Name : String; Operand : Optional_Tree;
      Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
   --  Return a call on the library operation with the given name in quotes
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Id_Tree ('"' & Op_Name & '"', Pos),
         Operands => Lists.Make ((1 => Operand)),
         Source_Pos => Pos));

   function Not_Null_Type (Item : YYSType) return Optional_Tree is
     (Qualifier.Qualify
        (Qualifiers => (Qualifier.Is_Not_Null => True, others => False),
         Operand => Item.Tree));

   function New_Type (Name, Definition : Optional_Tree)
     return Optional_Tree is
     (Type_Decl.Make
        (Name => Name,
         Is_New_Type => Tree_Ptr_Of (Definition).all not in Operation.Tree,
         --  Access-to-subprogram types are matched by their profile
         Type_Definition => Definition));

   function Constrain (Type_Mark, Bounds : Optional_Tree)
     return Optional_Tree is
   --  Return "Mark => Range", or just the mark if there is no range
     (if Is_Null (Bounds) then Type_Mark
      else Reference.Make (Key => Type_Mark, Referent => Bounds));

   function Mark_Of (Indication : Optional_Tree) return Optional_Tree is
   --  Return the subtype mark of a subtype indication, without constraint
     (if Not_Null (Indication)
        and then Tree_Ptr_Of (Indication).all in Reference.Tree
      then Reference.Tree (Tree_Ptr_Of (Indication).all).Key
      else Indication);

   function Subtype_Mark (Name : YYSType) return Optional_Tree is
   --  Return the tree for a name used as a subtype mark.
   --  Handle T'Class and T'Base.
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name.Tree).all;
   begin
      if T in Property.Tree then
         declare
            Prop : Property.Tree renames Property.Tree (T);
            Attr : constant String := Lower (Id_Str (Prop.Property_Id));
         begin
            if Attr = "@class" then
               return Qualifier.Qualify
                 (Qualifiers =>
                    (Qualifier.Is_Polymorphic => True, others => False),
                  Operand => Prop.Operand);
            elsif Attr = "@base" then
               --  TBD: create unconstrained subtype
               return Prop.Operand;
            else
               Yyerror ("Only T'Class and T'Base are permitted as " &
                   "subtype marks",
                 At_Token => Name);
            end if;
         end;
      end if;
      return Name.Tree;
   end Subtype_Mark;

   function Hidden (Name : Optional_Tree; Suffix : String)
     return Optional_Tree is
   --  Return the name of an entity that belongs to the type Name.
   --  See psc-trees-semantics-strict_ada.ads for these.
     (Id_Tree (Id_Str (Name) & "@" & Suffix, Find_Source_Pos (Name)));

   function Is_Range (OT : Optional_Tree) return Boolean is
   --  Return True for "Low .. High"
      use type Binary.Binary_Operator_Enum;
   begin
      return Not_Null (OT) and then Tree_Ptr_Of (OT).all in Binary.Tree
        and then Binary.Tree (Tree_Ptr_Of (OT).all).Operator =
          Binary.Closed_Interval_Op
        and then Not_Null
          (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand);
   end Is_Range;

   function Low_Bound (Rng : Optional_Tree) return Optional_Tree is
     (Copy_Tree (Binary.Tree (Tree_Ptr_Of (Rng).all).Left_Operand));

   function High_Bound (Rng : Optional_Tree) return Optional_Tree is
     (Copy_Tree (Binary.Tree (Tree_Ptr_Of (Rng).all).Right_Operand));

   function Make_Attribute (Prefix : Optional_Tree; Name : String)
     return Optional_Tree is
     (Property.Make
        (Operand => Copy_Tree (Prefix),
         Property_Id => Id_Tree ("@" & Name, Find_Source_Pos (Prefix)),
         Source_Pos => Find_Source_Pos (Prefix)));

   function Expand_Attribute (Name : Optional_Tree) return Optional_Tree;

   function Expand_Call (Name : Optional_Tree) return Optional_Tree is
   --  Apply Expand_Attribute to the prefix of another name, if it is a call
     (if Tree_Ptr_Of (Name).all in Invocation.Tree
      then Expand_Attribute (Name) else Name);

   function Expand_Attribute (Name : Optional_Tree) return Optional_Tree is
   --  Replace X'Range by X'First .. X'Last and X'Range (N) by
   --  X'First (N) .. X'Last (N).  Make 'Image follow the rules of Ada.
      use type Invocation.Invocation_Kind_Enum;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Args : Lists.List;
      Prop : Optional_Tree := Name;

      function Bound (Which : String) return Optional_Tree is
         Attr : constant Optional_Tree := Make_Attribute
           (Property.Tree (Tree_Ptr_Of (Prop).all).Operand, Which);
      begin
         return
           (if Lists.Is_Empty (Args) then Attr
            else Invocation.Make
              (Kind => Invocation.General_Invocation,
               Prefix => Attr,
               Operands => Lists.Make
                 ((1 => Copy_Tree (Lists.Nth_Element (Args, 1)))),
               Source_Pos => Pos));
      end Bound;
   begin
      if T in Invocation.Tree
        and then Invocation.Tree (T).Kind = Invocation.General_Invocation
        and then Not_Null (Invocation.Tree (T).Prefix)
      then
         Prop := Invocation.Tree (T).Prefix;
         Args := Invocation.Tree (T).Operands;
      end if;
      if Tree_Ptr_Of (Prop).all not in Property.Tree then
         return Name;
      end if;
      if T in Invocation.Tree
        and then Lower (Id_Str (Property.Tree
          (Tree_Ptr_Of (Prop).all).Property_Id)) = "@base"
      then
         --  A conversion T'Base (X).  TBD: Do not check the range of T
         Invocation.Tree (T).Prefix :=
           Property.Tree (Tree_Ptr_Of (Prop).all).Operand;
         return Name;
      end if;
      if T in Invocation.Tree
        and then Lower (Id_Str (Property.Tree
          (Tree_Ptr_Of (Prop).all).Property_Id)) = "@class"
      then
         --  A conversion T'Class (X)
         Invocation.Tree (T).Prefix :=
           Qualifier.Qualify
             (Qualifiers => (Qualifier.Is_Polymorphic => True, others => False),
              Operand => Property.Tree (Tree_Ptr_Of (Prop).all).Operand);
         return Name;
      end if;
      declare
         Outer : Property.Tree renames
           Property.Tree (Tree_Ptr_Of (Prop).all);
         Attr : constant String := Lower (Id_Str (Outer.Property_Id));
      begin
         if Tree_Ptr_Of (Outer.Operand).all in Property.Tree
           and then Lower (Id_Str (Property.Tree
             (Tree_Ptr_Of (Outer.Operand).all).Property_Id)) = "@base"
         then
            --  T'Base'First is T'Base_First, and all other attributes that
            --  are defined for T'Base are the same as for T
            Outer.Operand :=
              Property.Tree (Tree_Ptr_Of (Outer.Operand).all).Operand;
            if Attr = "@first" then
               Outer.Property_Id := Id_Tree ("@Base_First", Pos);
            elsif Attr = "@last" then
               Outer.Property_Id := Id_Tree ("@Base_Last", Pos);
            end if;
         end if;
      end;
      declare
         Attr : constant String := Lower
           (Id_Str (Property.Tree (Tree_Ptr_Of (Prop).all).Property_Id));
      begin
         if Attr = "@range" then
            return Binary.Make
              (Operator => Binary.Closed_Interval_Op,
               Left_Operand => Bound ("First"),
               Right_Operand => Bound ("Last"),
               Source_Pos => Pos);
         elsif Attr = "@identity" then
            --  E."create" (); see lib/ada_rts/ada-exceptions.ads
            --  TBD: T'Identity where T is a task
            return Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Qualified_Name.Make
                 (Prefix => Copy_Tree
                    (Property.Tree (Tree_Ptr_Of (Prop).all).Operand),
                  Id => Id_Tree ("""create""", Pos)),
               Operands => Lists.Empty_List,
               Source_Pos => Pos);
         elsif Attr in "@access" | "@unchecked_access"
           | "@unrestricted_access"
         then
            --  TBD: the name of a subprogram; accessibility checks
            return Internal_Call
              ("access_to", Property.Tree (Tree_Ptr_Of (Prop).all).Operand,
               Pos);
         elsif Attr = "@image" and then Lists.Length (Args) = 1 then
            return Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Qualified_Name.Make
                 (Prefix => Id_Tree ("Standard", Pos),
                  Id => Id_Tree ("""string_image""", Pos)),
               Operands => Lists.Make ((1 => Name)),
               Source_Pos => Pos);
         elsif Attr = "@value" and then Lists.Length (Args) = 1 then
            return Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Prop,
               Operands => Lists.Make ((1 => Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Qualified_Name.Make
                    (Prefix => Id_Tree ("Standard", Pos),
                     Id => Id_Tree ("""value_arg""", Pos)),
                  Operands => Args,
                  Source_Pos => Pos))),
               Source_Pos => Pos);
         end if;
      end;
      return Name;
   end Expand_Attribute;

   function Is_Index_Constraint (Indication : Optional_Tree)
     return Boolean is
   --  Return True for T (L .. H, ...).
   --  TBD: T (S), where S is a subtype, looks like a discriminant
      use type Invocation.Invocation_Kind_Enum;
   begin
      if Is_Null (Indication)
        or else Tree_Ptr_Of (Indication).all not in Invocation.Tree
        or else Invocation.Tree (Tree_Ptr_Of (Indication).all).Kind /=
          Invocation.General_Invocation
      then
         return False;
      end if;
      declare
         Args : constant Lists.List :=
           Invocation.Tree (Tree_Ptr_Of (Indication).all).Operands;
      begin
         return (for all I in 1 .. Lists.Length (Args) =>
                   Is_Range (Lists.Nth_Element (Args, I)));
      end;
   end Is_Index_Constraint;

   function Constraint_Of (Indication : Optional_Tree)
     return Optional_Tree is
   --  Return the constraint, or a null tree if there is none
     (if Is_Index_Constraint (Indication) then Indication
      elsif Not_Null (Indication)
        and then Tree_Ptr_Of (Indication).all in Reference.Tree
      then Reference.Tree (Tree_Ptr_Of (Indication).all).Referent
      else Null_Optional_Tree);

   function Component_Subtype
     (Is_Aliased : Boolean; Indication : Optional_Tree)
      return Optional_Tree is
   --  Any variable can be the prefix of 'Access, so "aliased" is ignored.
   --  TBD: Complain about 'Access if Is_Aliased is False
     (Indication);

   function Suffixed (Name : String; N : Positive) return String is
      Img : constant String := Positive'Image (N);
   begin
      return Name & "_" & Img (Img'First + 1 .. Img'Last);
   end Suffixed;

   procedure Declare_Constant
     (Name, Its_Type, Value : Optional_Tree; To : in out Lists.List) is
   begin
      Lists.Append (To, Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Of (Name)),
         Is_Var => False,
         Is_Const => True,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Copy_Tree (Its_Type),
         Obj_Value => Value));
   end Declare_Constant;

   procedure Declare_Bounds
     (Name, Its_Type, Rng : Optional_Tree; Suffix : String;
      To : in out Lists.List; To_New_Type : Boolean := False) is
   --  Declare constants for the bounds of Rng.  If To_New_Type is True, then
   --  the bounds have to be converted to Its_Type.
      First : constant String := "First" & Suffix;
      Last : constant String := "Last" & Suffix;

      function Convert (Bound : Optional_Tree) return Optional_Tree is
        (if not To_New_Type then Bound
         else Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Copy_Tree (Its_Type),
            Operands => Lists.Make ((1 => Bound)),
            Source_Pos => Find_Source_Pos (Bound)));
   begin
      if Is_Range (Rng) then
         Declare_Constant
           (Hidden (Name, First), Its_Type, Convert (Low_Bound (Rng)), To);
         Declare_Constant
           (Hidden (Name, Last), Its_Type, Convert (High_Bound (Rng)), To);
      end if;
   end Declare_Bounds;

   procedure Declare_Alias
     (Name, Definition : Optional_Tree; To : in out Lists.List) is
   begin
      Lists.Append (To, Type_Decl.Make
        (Name => Name, Is_New_Type => False, Type_Definition => Definition));
   end Declare_Alias;

   procedure Declare_Index_Bounds
     (Name, Indication : Optional_Tree; To : in out Lists.List) is
   --  Declare the bounds given by the index constraint in Indication
      T : Invocation.Tree renames
        Invocation.Tree (Tree_Ptr_Of (Indication).all);
      Mark : Optional_Tree := Copy_Tree (T.Prefix);
   begin
      for I in 1 .. Lists.Length (T.Operands) loop
         declare
            Index : constant Optional_Tree :=
              Hidden (Name, Suffixed ("Bound", I));
            Suffix : constant String := Suffixed ("", I);
         begin
            --  Name@Bound_I is the index subtype of dimension I
            Declare_Alias
              (Index,
               Make_Attribute (Mark, Suffixed ("Index", I)), To);
            Declare_Bounds
              (Name, Index, Lists.Nth_Element (T.Operands, I), Suffix, To);
         end;
      end loop;
   end Declare_Index_Bounds;

   procedure Declare_Subtype
     (Name, Indication : Optional_Tree; To : in out Lists.List;
      Aspects : Lists.List := Lists.Empty_List) is
   --  Declare a subtype, and its bounds if it has a constraint
      Mark : constant Optional_Tree :=
        (if Is_Index_Constraint (Indication)
         then Invocation.Tree (Tree_Ptr_Of (Indication).all).Prefix
         else Mark_Of (Indication));
   begin
      if Is_Index_Constraint (Indication) then
         Declare_Index_Bounds (Name, Indication, To);
      else
         Declare_Bounds
           (Name, Mark, Constraint_Of (Indication), "", To);
      end if;
      Declare_Alias (Name, Mark, To);
      Annotation.Add_Annotation
        (Lists.Nth_Element (To, Lists.Length (To)), Aspects);
   end Declare_Subtype;

   function Named_Subtype (Indication : Optional_Tree)
     return Optional_Tree is
   --  If Indication has a constraint, then declare a subtype in Pending and
   --  return its name.  Otherwise return Indication.
      Name : Optional_Tree;
   begin
      if Is_Null (Constraint_Of (Indication)) then
         return Indication;
      end if;
      Num_Named := Num_Named + 1;
      Name := Id_Tree
        (Suffixed ("anonymous@subtype", Num_Named),
         Find_Source_Pos (Indication));
      Declare_Subtype (Name, Indication, Pending);
      return Copy_Tree (Name);
   end Named_Subtype;

   procedure Take_Pending (List : in out Lists.List) is
   --  Put the pending declarations in front of List
      Result : Lists.List := Pending;
   begin
      Pending := Lists.Empty_List;
      Append_List (Result, List);
      List := Result;
   end Take_Pending;

   procedure Declare_Array
     (Name : Optional_Tree; Def : YYSType; To : in out Lists.List;
      Dimension : Positive := 1) is
   --  Declare an array type, starting with the given dimension.  A
   --  multidimensional array is an array of rows.
      Index : constant Optional_Tree :=
        Lists.Nth_Element (Def.Def_List, Dimension);
      Index_Name : constant Optional_Tree := Hidden (Name, "Index_1");
      Mark : constant Optional_Tree := Mark_Of (Index);
      Rng : constant Optional_Tree :=
        (if Is_Range (Index) then Index
         elsif Tree_Ptr_Of (Index).all in Reference.Tree
         then Constraint_Of (Index)
         else Binary.Make
           (Operator => Binary.Closed_Interval_Op,
            Left_Operand => Make_Attribute (Index, "First"),
            Right_Operand => Make_Attribute (Index, "Last"),
            Source_Pos => Find_Source_Pos (Index)));
      Comp : Optional_Tree;
   begin
      if Dimension < Lists.Length (Def.Def_List) then
         Comp := Hidden (Name, "Row");
         Declare_Array (Comp, Def, To, Dimension + 1);
         Declare_Alias (Hidden (Name, "Comp"), Copy_Tree (Comp), To);
      else
         Comp := Hidden (Name, "Comp");
         Declare_Subtype (Comp, Def.Def_Tree, To);
      end if;
      Declare_Alias (Index_Name, Copy_Tree (Mark), To);
      Declare_Bounds (Name, Index_Name, Rng, "_1", To);
      Lists.Append (To, New_Type (Name, Qualified_Name.Make
        (Prefix => Module_Instance
           ("Array_Types",
            Lists.Make ((Copy_Tree (Comp), Copy_Tree (Index_Name))),
            Def.Def_Pos),
         Id => Id_Tree ("Array_Type", Def.Def_Pos))));
   end Declare_Array;


   function With_Object_Type
     (Names : Lists.List; Obj_Type : YYSType; Objects : Lists.List)
      return Lists.List is
   --  Set the type of each of Objects.  Declare the type first if it is
   --  anonymous or has a constraint.
      Result : Lists.List;
      Mark : Optional_Tree;
      Name : constant Optional_Tree := Lists.Nth_Element (Names, 1);
   begin
      if Obj_Type.Kind = Type_Def then
         Mark := Hidden (Name, "Type");
         Declare_Array (Mark, Obj_Type, Result);
      elsif Not_Null (Constraint_Of (Obj_Type.Tree)) then
         Mark := Hidden (Name, "Type");
         Declare_Subtype (Mark, Obj_Type.Tree, Result);
      else
         Mark := Obj_Type.Tree;
      end if;
      for I in 1 .. Lists.Length (Objects) loop
         Obj_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Objects, I)).all).Obj_Type :=
             Copy_Tree (Mark);
         Lists.Append (Result, Lists.Nth_Element (Objects, I));
      end loop;
      return Result;
   end With_Object_Type;

   function Make_Assignment (LHS, RHS : Optional_Tree)
     return Optional_Tree is
   --  An assignment to a slice is a call of Set_Slice
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (LHS).all;

      function Is_Slice (Name : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (Name).all in Invocation.Tree
         and then Lists.Length
           (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands) = 1
         and then Is_Range
           (Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1)));
   begin
      --  A slice has the indices of the array it comes from, so replace
      --  A (1 .. 5) (2 .. 3) by A (2 .. 3), and A (1 .. 5) (2) by A (2).
      --  TBD: Check the bounds of the inner slice
      if T in Invocation.Tree then
         while Not_Null (Invocation.Tree (T).Prefix)
           and then Is_Slice (Invocation.Tree (T).Prefix)
         loop
            Invocation.Tree (T).Prefix := Invocation.Tree
              (Tree_Ptr_Of (Invocation.Tree (T).Prefix).all).Prefix;
         end loop;
      end if;

      if T in Invocation.Tree
        and then Lists.Length (Invocation.Tree (T).Operands) = 1
        and then Is_Range
          (Lists.Nth_Element (Invocation.Tree (T).Operands, 1))
      then
         return Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Id_Tree ("Set_Slice", Find_Source_Pos (LHS)),
            Operands => Lists.Make
              ((Invocation.Tree (T).Prefix,
                Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                RHS)),
            Source_Pos => Find_Source_Pos (LHS));
      end if;
      return Assign_Stmt.Make
        (Assign_Operator => Assign_Stmt.Assign_Op,
         LHS => LHS,
         RHS => RHS);
   end Make_Assignment;

   function Make_Parameter
     (Name : Optional_Tree; Kind : Param_Decl.Param_Kind;
      Param_Type, Default : Optional_Tree) return Optional_Tree is
     (Param_Decl.Make
        (Name => Name,
         Kind => Kind,
         Locking => Param_Decl.Not_Locked,
         Is_Optional => False,
         Param_Type => Param_Type,
         Param_Default => Default));

   function Make_Parameters
     (Names : Lists.List; Kind : Param_Decl.Param_Kind;
      Param_Type, Default : Optional_Tree) return Lists.List is
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Names) loop
         Lists.Append (Result, Make_Parameter
           (Lists.Nth_Element (Names, I), Kind,
            Copy_If_Not_First (Param_Type, I),
            Copy_If_Not_First (Default, I)));
      end loop;
      return Result;
   end Make_Parameters;

   function Make_Operation
     (Name : Optional_Tree; Kind : Operation.Operation_Kind_Enum;
      Inputs : Lists.List; Result_Type : Optional_Tree)
      return Optional_Tree;

   function Extension_Items
     (Marker : String; Ancestor : Optional_Tree; Items : Lists.List)
      return Lists.List;

   function Predefined_Equality
     (Type_Name : Optional_Tree; Is_Class_Wide : Boolean)
      return Optional_Tree is
   --  Return the declaration of a "=?" that compares two records, or of a
   --  "class_compare" that compares two class-wide values
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Type_Name);
      Result : constant Optional_Tree := Make_Operation
        (Id_Tree
           ((if Is_Class_Wide then """class_compare""" else """=?"""), Pos),
         Operation.Function_Operation,
         Make_Parameters
           (Lists.Make ((Id_Tree ("Left", Pos), Id_Tree ("Right", Pos))),
            Param_Decl.Default_Param,
            (if Is_Class_Wide
             then Qualifier.Qualify
               (Qualifiers =>
                  (Qualifier.Is_Polymorphic => True, others => False),
                Operand => Copy_Tree (Type_Name))
             else Copy_Tree (Type_Name)),
            Null_Optional_Tree),
         Core_Name ("Ordering", Pos));
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      Op.Is_Import := True;
      Op.Is_Def := True;
      Op.Import_Info := Lists.Make
        ((1 => Id_Tree
            ((if Is_Class_Wide then "#class_compare"
              else "#structural_compare"), Pos)));
      return Result;
   end Predefined_Equality;

   function Module_Type
     (Name : Optional_Tree; Discriminants : YYSType; Flags : Flag_Set;
      Is_Private : Boolean; Parent : Optional_Tree; Components : Lists.List;
      Interfaces : Lists.List := Lists.Empty_List)
      return Optional_Tree is
   --  Return the declaration of a record or private type or an extension.
   --  The type is represented as an instance of a module of its own.
      Has_Formals : constant Boolean :=
        Discriminants.Kind = One_List and then not Is_Private;
      Exports : Lists.List := Components;
   begin
      if not Flags.Is_Limited and then not Flags.Is_Synchronized then
         if not Flags.Is_Abstract then
            Lists.Append
              (Exports, Predefined_Equality (Name, Is_Class_Wide => False));
         end if;
         if (Flags.Is_Tagged or else Flags.Is_Abstract)
           and then Is_Null (Parent)
         then
            Lists.Append
              (Exports, Predefined_Equality (Name, Is_Class_Wide => True));
         end if;
      end if;
      return New_Type (Name, Invocation.Make
        (Kind => Invocation.Module_Instantiation,
         Prefix => Module.Make
           (Name => Name,
            Add_On_Label => Lists.Empty_List,
            Is_Interface => True,
            Is_Abstract => Flags.Is_Abstract,
            Is_Private => Is_Private,
            Is_Concurrent => Flags.Is_Synchronized,
            Is_Limited => False,
            --  The engine passes unassignable objects by value, even when
            --  they are small, and within its package a limited private
            --  type might well be assignable.
            Has_Formals => Has_Formals,
            Treat_As_Type => True,
            Module_Formals =>
              (if Has_Formals then Discriminants.List
               else Lists.Empty_List),
            Extends_Interface =>
              (if Is_Null (Parent) then Null_Optional_Tree
               else Make_Parameter
                 (Null_Optional_Tree, Param_Decl.Default_Param, Parent,
                  Null_Optional_Tree)),
            Implements_Interfaces => Interfaces,
            Class_Locals => Lists.Empty_List,
            Module_Exports => Exports,
            Module_New_Exports => Lists.Empty_List,
            Module_Implements => Lists.Empty_List,
            Is_Tagged =>
              Flags.Is_Tagged or Flags.Is_Abstract or Not_Null (Parent)),
         Operands => Lists.Empty_List));
   end Module_Type;

   function Make_Operation
     (Name : Optional_Tree; Kind : Operation.Operation_Kind_Enum;
      Inputs : Lists.List; Result_Type : Optional_Tree)
      return Optional_Tree is
   --  Result_Type is null for a procedure
     (Operation.Make
        (Name => Name,
         Operation_Kind => Kind,
         Operation_Inputs => Inputs,
         Operation_Outputs =>
           (if Is_Null (Result_Type) then Lists.Empty_List
            else Lists.Make ((1 => Make_Parameter
              (Null_Optional_Tree, Param_Decl.Default_Param, Result_Type,
               Null_Optional_Tree)))),
         Preconditions => Null_Optional_Tree,
         Postconditions => Null_Optional_Tree));

   function Make_Enumeration (Name : Optional_Tree; Def : YYSType)
     return Lists.List is
   --  Return the declaration of the type, and of a function without
   --  parameters for each literal
      Literals, Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Def.Def_List) loop
         declare
            Literal : constant Optional_Tree :=
              Lists.Nth_Element (Def.Def_List, I);
         begin
            if Lower (Id_Str (Literal)) in "true" | "false" then
               Has_Boolean_Literals := True;
            end if;
            Lists.Append (Literals, Id_Tree
              ('#' & Id_Str (Literal), Find_Source_Pos (Literal)));
         end;
      end loop;

      Lists.Append (Result, New_Type (Name, Qualified_Name.Make
        (Prefix => Module_Instance
           ("Enums",
            Lists.Make ((1 => Invocation.Make
              (Invocation.Container_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Literals,
               Source_Pos => Def.Def_Pos))),
            Def.Def_Pos),
         Id => Id_Tree ("Enum", Def.Def_Pos))));

      for I in 1 .. Lists.Length (Literals) loop
         declare
            Literal : constant Optional_Tree :=
              Lists.Nth_Element (Def.Def_List, I);
            Func : constant Optional_Tree := Make_Operation
              (Literal, Operation.Function_Operation, Lists.Empty_List,
               Copy_Tree (Name));
            Func_Tree : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Func).all);
         begin
            Func_Tree.Is_Def := True;
            Func_Tree.Is_Expression_Function := True;
            Func_Tree.Statements := Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make
                 ((1 => Copy_Tree (Lists.Nth_Element (Literals, I)))),
               Source_Pos => Find_Source_Pos (Literal));
            Lists.Append (Result, Func);
         end;
      end loop;
      return Result;
   end Make_Enumeration;

   function Default_Function (Name : Optional_Tree; Components : Lists.List)
     return Optional_Tree is
   --  Return the declaration of Name@Init, which returns the value of an
   --  uninitialized record
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Values : Lists.List;
      Result : constant Optional_Tree := Make_Operation
        (Hidden (Name, "Init"), Operation.Function_Operation,
         Lists.Empty_List, Copy_Tree (Name));
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      for I in 1 .. Lists.Length (Components) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Components, I)).all
           in Obj_Decl.Tree
         then
            declare
               Comp : Obj_Decl.Tree renames Obj_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Components, I)).all);
            begin
               Lists.Append (Values, Reference.Make
                 (Key => Identifier.Make (Comp.Name.Str, Comp.Name.Source_Pos),
                  Referent =>
                    (if Not_Null (Comp.Obj_Value)
                     then Copy_Tree (Comp.Obj_Value)
                     else Make_Attribute
                       (Qualifier.Unqualified_Tree (Comp.Obj_Type),
                        "Default"))));
            end;
         end if;
      end loop;
      Op.Is_Def := True;
      Op.Is_Expression_Function := True;
      Op.Statements := Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Null_Optional_Tree,
         Operands => Values,
         Source_Pos => Pos);
      return Result;
   end Default_Function;

   procedure Extension_Functions
     (Name, Parent : Optional_Tree; Components : Lists.List;
      Result : in out Lists.List) is
   --  Append two functions to Result.  Name@Extend returns the value of an
   --  extension aggregate, given the ancestor part and the values of the
   --  components.  Name@Init is like the one of Default_Function.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Params : Lists.List := Lists.Make ((1 => Make_Parameter
        (Id_Tree ("@Ancestor", Pos), Param_Decl.Default_Param,
         Copy_Tree (Parent), Null_Optional_Tree)));
      Values : Lists.List;

      procedure Define (Func, Value : Optional_Tree) is
         Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Func).all);
      begin
         Op.Is_Def := True;
         Op.Is_Expression_Function := True;
         Op.Statements := Value;
         Lists.Append (Result, Func);
      end Define;

      function Aggregate (Items : Lists.List) return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Items,
            Source_Pos => Pos));
   begin
      for I in 1 .. Lists.Length (Components) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Components, I)).all
           in Obj_Decl.Tree
         then
            declare
               Comp : Obj_Decl.Tree renames Obj_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Components, I)).all);
               function Comp_Name return Optional_Tree is
                 (Identifier.Make (Comp.Name.Str, Comp.Name.Source_Pos));
            begin
               Lists.Append (Params, Make_Parameter
                 (Comp_Name, Param_Decl.Default_Param,
                  Copy_Tree (Qualifier.Unqualified_Tree (Comp.Obj_Type)),
                  (if Not_Null (Comp.Obj_Value)
                   then Copy_Tree (Comp.Obj_Value)
                   else Make_Attribute
                     (Qualifier.Unqualified_Tree (Comp.Obj_Type),
                      "Default"))));
               Lists.Append (Values, Reference.Make
                 (Key => Comp_Name, Referent => Comp_Name));
            end;
         end if;
      end loop;

      Define
        (Make_Operation
           (Hidden (Name, "Extend"), Operation.Function_Operation, Params,
            Copy_Tree (Name)),
         Aggregate (Extension_Items
           ("@Copy", Id_Tree ("@Ancestor", Pos), Values)));
      Define
        (Make_Operation
           (Hidden (Name, "Init"), Operation.Function_Operation,
            Lists.Empty_List, Copy_Tree (Name)),
         Aggregate (Extension_Items
           ("@Extend", Copy_Tree (Parent), Lists.Empty_List)));
   end Extension_Functions;

   function Aspect_Entities (Name : Optional_Tree; Aspects : Lists.List)
     return Lists.List is
   --  Return hidden declarations for the aspects that concern user-defined
   --  indexing and iteration.  Most of them name a subprogram or component
   --  that might be declared later, so the entity is a string with the name.
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames
              Reference.Tree (Tree_Of (Lists.Nth_Element (Aspects, I)));
            Mark : constant String := Lower (Id_Str (Aspect.Key));
            Pos : constant PSC.Source_Positions.Source_Position :=
              Find_Source_Pos (Aspect.Key);
         begin
            if Mark = "iterator_element" then
               Lists.Append (Result, Type_Decl.Make
                 (Name => Hidden (Name, "Iterator_Element"),
                  Is_New_Type => False,
                  Type_Definition => Aspect.Referent));
            elsif Mark in "constant_indexing" | "variable_indexing"
              | "default_iterator" | "implicit_dereference"
            then
               Lists.Append (Result, Obj_Decl.Make
                 (Name => Identifier.Tree (Tree_Of (Hidden (Name,
                    (if Mark = "constant_indexing" then "Constant_Indexing"
                     elsif Mark = "variable_indexing"
                     then "Variable_Indexing"
                     elsif Mark = "default_iterator" then "Default_Iterator"
                     else "Implicit_Dereference")))),
                  Is_Var => False,
                  Is_Const => True,
                  Is_Ref => False,
                  Is_Optional => False,
                  Obj_Type => Selection.Make
                    (Prefix => Id_Tree ("Standard", Pos),
                     Selector => Id_Tree ("String", Pos)),
                  Obj_Value => Id_Tree
                    ('"' & Id_Str (Aspect.Referent) & '"', Pos)));
            end if;
         end;
      end loop;
      return Result;
   end Aspect_Entities;

   function Make_Type
     (Name : Optional_Tree; Discriminants, Def : YYSType;
      Aspects : Lists.List) return Lists.List is
      Result : Lists.List;
   begin
      case Def.Def_Kind is
         when Unsupported_Def =>
            return Lists.Empty_List;
         when Enum_Def =>
            Result := Make_Enumeration (Name, Def);
         when Record_Def | Private_Def =>
            Result := Lists.Make ((1 => Module_Type
              (Name, Discriminants, Def.Def_Flags,
               Is_Private => Def.Def_Kind = Private_Def,
               Parent => Null_Optional_Tree,
               Components => Def.Def_List)));
            if Def.Def_Kind = Record_Def
              and then Discriminants.Kind /= One_List
              and then not Def.Def_Flags.Is_Synchronized
            then
               Lists.Append (Result, Default_Function (Name, Def.Def_List));
            end if;
         when Interface_Def =>
            --  The first parent is extended and the others are implemented
            declare
               Others_List : Lists.List;
            begin
               for I in 2 .. Lists.Length (Def.Def_List) loop
                  Lists.Append
                    (Others_List, Lists.Nth_Element (Def.Def_List, I));
               end loop;
               Result := Lists.Make ((1 => Module_Type
                 (Name, Discriminants, Def.Def_Flags,
                  Is_Private => False,
                  Parent =>
                    (if Lists.Is_Empty (Def.Def_List)
                     then Null_Optional_Tree
                     else Lists.Nth_Element (Def.Def_List, 1)),
                  Components => Lists.Empty_List,
                  Interfaces => Others_List)));
               if not Def.Def_Flags.Is_Synchronized then
                  Lists.Append
                    (Result, Default_Function (Name, Lists.Empty_List));
               end if;
            end;
         when Array_Def =>
            Declare_Array (Name, Def, Result);
         when others =>
            Result := Lists.Make ((1 => New_Type (Name, Def.Def_Tree)));
            if Lists.Length (Def.Def_List) = 1 then
               --  The range of a real type
               Declare_Bounds
                 (Name, Name, Lists.Nth_Element (Def.Def_List, 1), "",
                  Result, To_New_Type => True);
            end if;
      end case;
      Annotation.Add_Annotation
        (Lists.Nth_Element
           (Result,
            (if Def.Def_Kind = Array_Def then Lists.Length (Result) else 1)),
         Aspects);
      Append_List (Result, Aspect_Entities (Name, Aspects));
      return Result;
   end Make_Type;

   function Derived_Type (Name, Indication : Optional_Tree)
     return Lists.List is
      Result : Lists.List;
   begin
      if Is_Index_Constraint (Indication) then
         Declare_Index_Bounds (Name, Indication, Result);
         Lists.Append (Result, New_Type
           (Name, Invocation.Tree (Tree_Ptr_Of (Indication).all).Prefix));
      else
         Lists.Append (Result, New_Type (Name, Mark_Of (Indication)));
         Declare_Bounds
           (Name, Name, Constraint_Of (Indication), "", Result,
            To_New_Type => True);
      end if;
      return Result;
   end Derived_Type;

   function Make_Derived
     (Name : Optional_Tree; Discriminants, Head, Tail : YYSType)
      return Lists.List is
   begin
      if Tail.Def_Kind = Derived_Def then
         if Head.Def_Flags.Is_Abstract then
            Yyerror ("Only tagged types can be declared abstract",
              At_Token => (One_Tree, Name));
         end if;
         --  TBD: Attach the discriminants
         return Derived_Type (Name, Head.Def_Tree);
      else
         return Result : Lists.List := Lists.Make ((1 => Module_Type
           (Name, Discriminants, Head.Def_Flags,
            Is_Private => Tail.Def_Kind = Private_Ext_Def,
            Parent => Mark_Of (Head.Def_Tree),
            Components => Tail.Def_List,
            Interfaces => Head.Def_List)))
         do
            if Tail.Def_Kind = Extension_Def
              and then Discriminants.Kind /= One_List
              and then not Head.Def_Flags.Is_Synchronized
            then
               Extension_Functions
                 (Name, Mark_Of (Head.Def_Tree), Tail.Def_List, Result);
            end if;
         end return;
      end if;
   end Make_Derived;

   -------------- Objects --------------

   function Make_Objects
     (Names : Lists.List; Flags : Flag_Set; Obj_Type, Value : Optional_Tree;
      Aspects : Lists.List) return Lists.List is
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Names) loop
         declare
            Decl : constant Optional_Tree := Obj_Decl.Make
              (Name => Identifier.Tree
                 (Tree_Of (Lists.Nth_Element (Names, I))),
               Is_Var => not Flags.Is_Constant,
               Is_Const => Flags.Is_Constant,
               Is_Ref => False,  --  See Component_Subtype
               Is_Optional => False,
               Obj_Type => Copy_If_Not_First (Obj_Type, I),
               Obj_Value => Copy_If_Not_First (Value, I));
         begin
            --  TBD: The aspects are shared
            Annotation.Add_Annotation (Decl, Aspects);
            Lists.Append (Result, Decl);
         end;
      end loop;
      return Result;
   end Make_Objects;

   function Make_Components
     (Names : Lists.List; Comp_Type, Value : Optional_Tree;
      Aspects : Lists.List) return Lists.List is
     (Make_Objects
        (Names, (others => False),
         Qualifier.Qualify
           (Qualifiers => (others => False), Operand => Comp_Type),
         Value, Aspects));

   function Make_Renamings
     (Names : Lists.List; Obj_Type, Value : Optional_Tree)
      return Lists.List is
   begin
      if Lists.Length (Names) > 1 then
         Yyerror ("Only one name can be declared by a renaming",
           At_Token => (One_Tree, Lists.Nth_Element (Names, 2)));
      end if;
      return Lists.Make ((1 => Obj_Decl.Make
        (Name => Identifier.Tree
           (Tree_Of (Lists.Nth_Element (Names, 1))),
         Is_Var => False,
         Is_Const => False,
         Is_Ref => True,
         Is_Optional => False,
         Obj_Type => Obj_Type,
         Obj_Value => Value)));
   end Make_Renamings;

   function Make_Exceptions (Names : Lists.List) return Lists.List is
   --  An exception is represented by "type E is new Exception_Type<>",
   --  and an occurrence by an object of the type
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Names) loop
         Lists.Append (Result, New_Type
           (Lists.Nth_Element (Names, I),
            Module_Instance
              ("Exception_Type", Lists.Empty_List,
               Find_Source_Pos (Lists.Nth_Element (Names, I)))));
      end loop;
      return Result;
   end Make_Exceptions;

   -------------- Subprograms and packages --------------

   function Declare_Operation (Spec : YYSType; Aspects : Lists.List)
     return YYSType is
   begin
      Annotation.Add_Annotation (Spec.Tree, Aspects);
      return (One_List, Lists.Make ((1 => Spec.Tree)));
   end Declare_Operation;

   function Define_Operation
     (Spec : YYSType; Statements : Optional_Tree; Aspects : Lists.List;
      Is_Expression : Boolean := False) return YYSType is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Spec.Tree).all);
   begin
      Op.Is_Def := True;
      Op.Is_Expression_Function := Is_Expression;
      Op.Statements := Statements;
      return Declare_Operation (Spec, Aspects);
   end Define_Operation;

   procedure Set_Globals (Decls : Lists.List) is
   --  Mark the variables declared immediately within a package as global,
   --  which means that they exist without creating an instance of it
   begin
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
         begin
            if Not_Null (Decl) and then Tree_Ptr_Of (Decl).all in Obj_Decl.Tree
            then
               declare
                  Obj : Obj_Decl.Tree renames
                    Obj_Decl.Tree (Tree_Ptr_Of (Decl).all);
               begin
                  Obj.Is_Global := Obj.Is_Var;
               end;
            end if;
         end;
      end loop;
   end Set_Globals;

   function Make_Package
     (Name : Optional_Tree; Is_Interface : Boolean; Parent : Optional_Tree;
      Locals, Exports, Implements : Lists.List) return YYSType is
   begin
      if Is_Id (Name) then
         Local_Packages.Include (Lower (Id_Str (Name)));
      end if;
      return (One_List, Lists.Make ((1 => Module.Make
        (Name => Name,
         Add_On_Label => Lists.Empty_List,
         Is_Interface => Is_Interface,
         Is_Abstract => False,
         Is_Private => False,
         Is_Concurrent => False,
         Is_Limited => True,  --  Packages are never assignable
         Has_Formals => Not_Null (Parent),
         Module_Formals => Lists.Empty_List,
         Extends_Interface => Parent,
         Implements_Interfaces => Lists.Empty_List,
         Class_Locals => Locals,
         Module_Exports => Exports,
         Module_New_Exports => Lists.Empty_List,
         Module_Implements => Implements))));
   end Make_Package;

   procedure Complete_Private_Types
     (Visible_Part, Private_Part : in out Lists.List) is
   --  Remove the private types and the deferred constants from Visible_Part
   --  and put their full declarations at its end instead, together with
   --  everything that precedes these in Private_Part.
   --  This means that a private type is not really private, but it can be
   --  completed by any kind of type, and it can have discriminants.

      function Is_Private_Type (Decl : Optional_Tree) return Boolean;

      function Is_Partial (Decl : Optional_Tree) return Boolean is
        (Not_Null (Decl)
         and then
           ((Tree_Ptr_Of (Decl).all in Obj_Decl.Tree
             and then Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Is_Const
             and then Is_Null
               (Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Obj_Value))
            or else Is_Private_Type (Decl)));

      function Is_Private_Type (Decl : Optional_Tree) return Boolean is
         Def : Optional_Tree;
      begin
         if Tree_Ptr_Of (Decl).all not in Type_Decl.Tree then
            return False;
         end if;
         Def := Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Type_Definition;
         if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Invocation.Tree
         then
            return False;
         end if;
         Def := Invocation.Tree (Tree_Ptr_Of (Def).all).Prefix;
         return Not_Null (Def) and then Tree_Ptr_Of (Def).all in Module.Tree
           and then Module.Tree (Tree_Ptr_Of (Def).all).Is_Private;
      end Is_Private_Type;

      function Name_Of (Decl : Optional_Tree) return String is
        (if Is_Null (Decl) then ""
         elsif Tree_Ptr_Of (Decl).all in Obj_Decl.Tree
         then Lower (PSC.Strings.To_String
           (Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Name.Str))
         elsif Tree_Ptr_Of (Decl).all in Type_Decl.Tree
         then Lower (Subtree_Image
           (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name))
         elsif Tree_Ptr_Of (Decl).all in Operation.Tree
         then Lower (Subtree_Image
           (Operation.Tree (Tree_Ptr_Of (Decl).all).Name))
         else "");

      Last : Natural := 0;
      --  The last item to move
      New_Visible, New_Private : Lists.List;
   begin
      for I in 1 .. Lists.Length (Visible_Part) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Visible_Part, I);
            Completion : Natural := 0;
         begin
            if Is_Partial (Decl) then
               for J in 1 .. Lists.Length (Private_Part) loop
                  if Name_Of (Lists.Nth_Element (Private_Part, J)) =
                    Name_Of (Decl)
                  then
                     Completion := J;
                     exit;
                  end if;
               end loop;
            end if;
            if Completion = 0 then
               Lists.Append (New_Visible, Decl);
            elsif Completion > Last then
               Last := Completion;
            end if;
         end;
      end loop;

      if Last = 0 then
         return;
      end if;

      --  Include hidden declarations that belong to the last one
      while Last < Lists.Length (Private_Part)
        and then (for some C of
          Name_Of (Lists.Nth_Element (Private_Part, Last + 1)) => C = '@')
      loop
         Last := Last + 1;
      end loop;

      for I in 1 .. Lists.Length (Private_Part) loop
         if I <= Last then
            Lists.Append (New_Visible, Lists.Nth_Element (Private_Part, I));
         else
            Lists.Append (New_Private, Lists.Nth_Element (Private_Part, I));
         end if;
      end loop;
      Visible_Part := New_Visible;
      Private_Part := New_Private;
   end Complete_Private_Types;

   function Declare_Package
     (Name : Optional_Tree; Visible_Part, Private_Part : Lists.List)
      return YYSType is
      Exports : Lists.List := Visible_Part;
      Implements : Lists.List := Private_Part;
   begin
      Complete_Private_Types (Exports, Implements);
      Set_Globals (Exports);
      Set_Globals (Implements);
      --  Module_Implements is used for the private part of a spec
      return Make_Package
        (Name, True, Null_Optional_Tree, Locals => Lists.Empty_List,
         Exports => Exports, Implements => Implements);
   end Declare_Package;

   function Define_Package
     (Name : Optional_Tree; Decls : Lists.List; Statements : Optional_Tree)
      return YYSType is
   begin
      Set_Globals (Decls);
      --  Module_Implements is used for the statements of a body
      return Make_Package
        (Name, False, Null_Optional_Tree, Locals => Decls,
         Exports => Lists.Empty_List, Implements => As_List (Statements));
   end Define_Package;

   function Instantiate (Name, Unit, Subprogram : Optional_Tree)
     return YYSType is
   --  Return the spec and body of an instance, which are filled in later by
   --  PSC.Trees.Semantics.Instances.  Unit is the name of the generic, with
   --  any actuals.
      Result : YYSType := Make_Package
        (Name, True, Null_Optional_Tree, Lists.Empty_List, Lists.Empty_List,
         Lists.Empty_List);
   begin
      Append_List
        (Result.List,
         Make_Package
           (Copy_Tree (Name), False, Null_Optional_Tree, Lists.Empty_List,
            Lists.Empty_List, Lists.Empty_List).List);
      for I in 1 .. 2 loop
         declare
            Item : Module.Tree renames Module.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Result.List, I)).all);
         begin
            Item.Instance_Of := Unit;
            Item.Subprogram := Subprogram;
         end;
      end loop;
      return Result;
   end Instantiate;

   function Instantiate_Package (Name : Optional_Tree; Unit : YYSType)
     return YYSType is
     (Instantiate (Name, Unit.Tree, Null_Optional_Tree));

   function Line_Suffix (Pos : PSC.Source_Positions.Source_Position)
     return String is
      Img : constant String := PSC.Source_Positions.Line_Number'Image
        (Pos.Line);
   begin
      return '_' & Img (Img'First + 1 .. Img'Last);
   end Line_Suffix;

   function Instantiate_Subprogram (Name : Optional_Tree; Unit : YYSType)
     return YYSType is
     (Instantiate
        (Hidden (Name, "Instance" & Line_Suffix (Find_Source_Pos (Name))),
         Unit.Tree, Name));
   --  The subprogram is declared in a package of its own, whose name includes
   --  the line number, since the subprogram can be overloaded

   function Rename_Unit (Name, Unit : Optional_Tree) return YYSType is
      Result : constant YYSType := Make_Package
        (Name, True, Null_Optional_Tree, Lists.Empty_List, Lists.Empty_List,
         Lists.Empty_List);
   begin
      Module.Tree
        (Tree_Ptr_Of (Lists.Nth_Element (Result.List, 1)).all).Renamed :=
           Unit;
      return Result;
   end Rename_Unit;

   procedure Add_Formals (Items : YYSType; Formals : Lists.List) is
   --  Make a package into a generic one
   begin
      if not Lists.Is_Empty (Items.List)
        and then Tree_Ptr_Of (Lists.Nth_Element (Items.List, 1)).all
          in Module.Tree
      then
         declare
            Mod_Tree : Module.Tree renames Module.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Items.List, 1)).all);
         begin
            Mod_Tree.Has_Formals := True;
            Mod_Tree.Module_Formals := Formals;
         end;
      end if;
   end Add_Formals;

   function Formal_Type (Name : Optional_Tree) return Optional_Tree is
     (Type_Decl.Make
        (Name => Name,
         Is_New_Type => False,
         Type_Definition => Null_Optional_Tree));

   function Make_Formal_Operation (Spec, Default : Optional_Tree)
     return Optional_Tree is
   begin
      Operation.Tree (Tree_Ptr_Of (Spec).all).Op_Equiv := Default;
      return Spec;
   end Make_Formal_Operation;

   -------------- Expressions --------------

   function Extension_Items
     (Marker : String; Ancestor : Optional_Tree; Items : Lists.List)
      return Lists.List is
   --  Return the items of an extension aggregate, for the semantic phase
   --  (see Create_Extension_Agg_Interp).  Marker is "@Extend", or "@Copy" to
   --  copy the components of Ancestor, which is the name of an object.
   begin
      return Result : Lists.List := Lists.Make ((1 => Reference.Make
        (Key => Id_Tree (Marker, Find_Source_Pos (Ancestor)),
         Referent => Ancestor)))
      do
         for I in 1 .. Lists.Length (Items) loop
            Lists.Append (Result, Lists.Nth_Element (Items, I));
         end loop;
      end return;
   end Extension_Items;

   function Class_Aggregate (Items : Lists.List; Token : YYSType)
     return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Null_Optional_Tree,
         Operands => Items,
         Source_Pos => Token.Source_Pos));

   function As_Class_Aggregate (Item : YYSType) return Optional_Tree is
   --  Item is a "parenthesized".  Put a conditional expression into an
   --  aggregate; the others are already in one.
      use type Invocation.Invocation_Kind_Enum;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Item.Tree).all;
   begin
      if T in Invocation.Tree
        and then Invocation.Tree (T).Kind = Invocation.Class_Aggregate
      then
         return Item.Tree;
      else
         return Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make ((1 => Item.Tree)),
            Source_Pos => Find_Source_Pos (Item.Tree));
      end if;
   end As_Class_Aggregate;

   function Qualify (Type_Name : YYSType; Aggregate : Optional_Tree)
     return Optional_Tree is
   --  Return a qualified expression
   begin
      Invocation.Tree (Tree_Ptr_Of (Aggregate).all).Prefix := Type_Name.Tree;
      return Aggregate;
   end Qualify;

   function Is_Literal_Name (OT : Optional_Tree) return Boolean is
     (Is_Id (OT) and then Id_Str (OT)'Length > 0
      and then Id_Str (OT) (Id_Str (OT)'First) not in '0' .. '9' | '#');
   --  Return True if OT might be the name of an enumeration literal

   procedure Qualify_Low_Bound (Type_Name, Bounds : Optional_Tree) is
   --  Bounds is the range in "Type_Name range Bounds"
   begin
      if Tree_Ptr_Of (Bounds).all in Binary.Tree then
         declare
            T : Binary.Tree renames
              Binary.Tree (Tree_Ptr_Of (Bounds).all);
         begin
            if Not_Null (T.Left_Operand) and then Not_Null (T.Right_Operand)
              and then Is_Literal_Name (T.Left_Operand)
              and then Is_Literal_Name (T.Right_Operand)
            then
               T.Left_Operand := Invocation.Make
                 (Kind => Invocation.Class_Aggregate,
                  Prefix => Copy_Tree (Type_Name),
                  Operands => Lists.Make ((1 => T.Left_Operand)),
                  Source_Pos => Find_Source_Pos (T.Left_Operand));
            end if;
         end;
      end if;
   end Qualify_Low_Bound;

   procedure Check_Logical (Left, Op : YYSType) is
   --  Logical operators can be mixed only with parentheses
      use type Binary.Binary_Operator_Enum;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Left.Tree).all;
   begin
      if T in Binary.Tree
        and then Binary.Tree (T).Operator in Binary.Logical_Ops
        and then Binary.Tree (T).Operator /= Op.Binary_Op
      then
         Yyerror ("must use parentheses in sequence of " &
             "distinct logical operators",
           At_Token => Op);
      end if;
   end Check_Logical;

   function Make_Comparison (Left, Op, Right : YYSType)
     return Optional_Tree is
   --  "X = null" and "X /= null" become tests for null
      use type Binary.Binary_Operator_Enum;
      Left_Null : constant Boolean := Id_Str (Left.Tree) = "null";
      Right_Null : constant Boolean := Id_Str (Right.Tree) = "null";
   begin
      if Op.Binary_Op in Binary.Equal_Op | Binary.NEQ_Op
        and then (Left_Null or else Right_Null)
      then
         return Unary.Make
           (Operator => (if Op.Binary_Op = Binary.Equal_Op
                         then Unary.Is_Null_Op else Unary.Not_Null_Op),
            Operand => (if Left_Null then Right.Tree else Left.Tree));
      else
         return Bin (Op.Binary_Op, Left, Right, Op.Source_Pos).Tree;
      end if;
   end Make_Comparison;

   function Make_Iterator
     (Name : Optional_Tree; Is_Reverse : Boolean;
      Obj_Type, Value : Optional_Tree;
      Kind : Iterator.Iterator_Kind_Enum := Iterator.Set_Iterator)
      return Optional_Tree is
      use type Iterator.Iterator_Kind_Enum;
      Result : constant Optional_Tree := Iterator.Make
        (Kind => Kind,
         Name => Name,
         Is_Ref => Kind = Iterator.Each_Value,
         Obj_Type => Obj_Type,
         Obj_Value => Value);
   begin
      Iterator.Add_Direction
        (Result, (if Is_Reverse then For_Loop_Construct.Reverse_Str
                  else For_Loop_Construct.Forward_Str));
      return Result;
   end Make_Iterator;

   function Make_Quantified
     (Kind : For_Loop_Construct.For_Loop_Kind_Enum; Iter : Optional_Tree;
      Filter : Lists.List; Predicate : Optional_Tree; Token : YYSType)
      return Optional_Tree is
     (For_Loop_Construct.Make
        (Source_Pos => Token.Source_Pos,
         Kind => Kind,
         Iterators => Lists.Make ((1 => Iter)),
         Filter => Filter,
         Loop_Body => Predicate));

   -------------- Statements --------------

   function Sequence (Items : Lists.List) return Optional_Tree
     renames Semantics.Instances.Sequence;

   function Then_Statement
     (Decls : Lists.List; Statements : Optional_Tree; Token : YYSType)
      return Optional_Tree is
   --  The "then" operator separates declarations from statements
     (Binary.Make
        (Operator => Binary.Then_Stmt_Op,
         Left_Operand => Sequence (Decls),
         Right_Operand => Statements,
         Source_Pos => Token.Source_Pos));

   function With_Param_Checks (Op_Decl : Optional_Tree; Decls : Lists.List)
     return Lists.List is
   --  Put the declaration "P@Check : constant Standard.Boolean := P" in
   --  front of Decls for each parameter P.  Its value is replaced later with
   --  a check that P is in its subtype (see Param_Check in
   --  psc-trees-semantics-static.adb).  A handler of the subprogram does not
   --  cover its declarations, so the exception is raised in the caller.
      Result : Lists.List;

      function Has_No_Constraint (Mark : Optional_Tree) return Boolean is
        (Is_Null (Mark)
         or else Tree_Ptr_Of (Mark).all not in Identifier.Tree
           | Selection.Tree
         or else (Tree_Ptr_Of (Mark).all in Identifier.Tree
           and then Lower (Id_Str (Mark)) in "integer" | "boolean" | "float"
             | "character" | "string"));
   begin
      if Is_Null (Op_Decl)
        or else Tree_Ptr_Of (Op_Decl).all not in Operation.Tree
      then
         return Decls;
      end if;
      declare
         Inputs : Lists.List renames
           Operation.Tree (Tree_Ptr_Of (Op_Decl).all).Operation_Inputs;
         use type Param_Decl.Param_Kind;
      begin
         for I in 1 .. Lists.Length (Inputs) loop
            if Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all in
              Param_Decl.Tree
            then
               declare
                  Param : Param_Decl.Tree renames Param_Decl.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all);
               begin
                  if Param.Kind /= Param_Decl.Out_Param
                    and then not Has_No_Constraint (Param.Param_Type)
                  then
                     Declare_Constant
                       (Hidden (Param.Name, "Check"),
                        Selection.Make
                          (Prefix => Id_Tree
                             ("Standard", Find_Source_Pos (Param.Name)),
                           Selector => Id_Tree
                             ("Boolean", Find_Source_Pos (Param.Name))),
                        Copy_Tree (Param.Name), Result);
                  end if;
               end;
            end if;
         end loop;
      end;
      Append_List (Result, Decls);
      return Result;
   end With_Param_Checks;

   function Make_Control
     (Kind : Control_Stmt.Control_Stmt_Enum;
      Applies_To : Control_Stmt.Exitable_Construct_Enum;
      Id, Values : Optional_Tree; Token : YYSType) return Optional_Tree is
     (Control_Stmt.Make
        (Kind => Kind,
         Applies_To => Applies_To,
         Id => Id,
         Values => Values,
         Source_Pos => Token.Source_Pos));

   function Null_Statement (Token : YYSType) return Optional_Tree is
     (Make_Control
        (Control_Stmt.Null_Stmt, Control_Stmt.Operation_Body,
         Null_Optional_Tree, Null_Optional_Tree, Token));

   function Make_Call (Name : YYSType) return Optional_Tree is
      use type Invocation.Invocation_Kind_Enum;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name.Tree).all;
   begin
      if T not in Invocation.Tree then
         return Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Name.Tree,
            Operands => Lists.Empty_List);
      elsif Invocation.Tree (T).Kind = Invocation.Class_Aggregate then
         Not_Yet ("code statement", Name);
      end if;
      return Name.Tree;
   end Make_Call;

   function Make_Extended_Return
     (Name : Optional_Tree; Flags : Flag_Set;
      Obj_Type, Value, Statements : Optional_Tree; Token : YYSType)
      return Optional_Tree is
   --  The value is a "then" statement, with the declaration of the return
   --  object on the left
     (Make_Control
        (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
         Null_Optional_Tree,
         Then_Statement
           (Make_Objects
              (Lists.Make ((1 => Name)), Flags, Obj_Type, Value,
               Lists.Empty_List),
            Statements, Token),
         Token));

   function Make_Raise (Excep, Message : Optional_Tree; Token : YYSType)
     return Optional_Tree is
   --  Exception_Type.Raise_Occurrence (Excep.Create ([Message]))
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Qualified_Name.Make
           (Prefix => Core_Name ("Exception_Type", Token.Source_Pos),
            Id => Id_Tree ("Raise_Occurrence", Token.Source_Pos)),
         Operands => Lists.Make ((1 => Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Qualified_Name.Make
              (Prefix => Excep,
               Id => Id_Tree ("""create""", Token.Source_Pos)),
            Operands => As_List (Message))))));

   function Make_Handler (Choice, Statements : Optional_Tree)
     return Optional_Tree is
   --  Return an alternative of an exception handler or case expression
     (Reference.Make
        (Key => Invocation.Make
           (Invocation.Container_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make ((1 => Choice))),
         Referent => Statements));

   procedure Start_Handler
     (Name : Optional_Tree; Pos : PSC.Source_Positions.Source_Position) is
   --  Start parsing the statements of an exception handler, where Name is
   --  the name of the occurrence, if one was given
   begin
      if Not_Null (Name) then
         Handlers.Append ((Name, Name_Used => True));
      else
         declare
            Depth : constant String :=
              Natural'Image (Natural (Handlers.Length) + 1);
         begin
            Handlers.Append
              ((Id_Tree ("Excep@" & Depth (2 .. Depth'Last), Pos),
                Name_Used => False));
         end;
      end if;
   end Start_Handler;

   function Name_Occurrence (Name, Choice : Optional_Tree)
     return Optional_Tree is
   --  Return "Name : Choice"
     (Make_Parameter
        (Copy_Tree (Name), Param_Decl.Default_Param, Choice,
         Null_Optional_Tree));

   function Raise_Again (Occurrence : Optional_Tree) return Optional_Tree is
   --  Exception_Type.Raise_Occurrence (Occurrence)
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Qualified_Name.Make
           (Prefix => Core_Name
              ("Exception_Type", Find_Source_Pos (Occurrence)),
            Id => Id_Tree
              ("Raise_Occurrence", Find_Source_Pos (Occurrence))),
         Operands => Lists.Make ((1 => Copy_Tree (Occurrence)))));

   function Make_Reraise (Token : YYSType) return Optional_Tree is
   --  Return the tree for "raise;"
   begin
      if Handlers.Is_Empty then
         Yyerror
           ("Reraise statement must be directly in an exception handler",
            At_Token => Token);
         return Null_Optional_Tree;
      end if;
      Handlers (Handlers.Last_Index).Name_Used := True;
      return Raise_Again (Handlers.Last_Element.Occurrence);
   end Make_Reraise;

   function Make_Handlers
     (Choices : Lists.List; Statements : Optional_Tree) return Lists.List is
   --  Return the alternatives for one exception handler.  The type of a named
   --  occurrence is the exception, so we need a copy for each choice.
      Info   : constant Handler_Info := Handlers.Last_Element;
      Result : Lists.List;
   begin
      Handlers.Delete_Last;
      if not Info.Name_Used then
         return Lists.Make ((1 => Make_Handler (Join (Choices), Statements)));
      end if;
      for I in 1 .. Lists.Length (Choices) loop
         Lists.Append (Result, Make_Handler
           (Name_Occurrence (Info.Occurrence, Lists.Nth_Element (Choices, I)),
            (if I = 1 then Statements else Copy_Tree (Statements))));
      end loop;
      return Result;
   end Make_Handlers;

   function Is_Others (Choice : Optional_Tree) return Boolean is
   --  Return True for the choice "others", which is an interval
   --  without bounds
      use type Binary.Binary_Operator_Enum;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Choice).all;
   begin
      return T in Binary.Tree
        and then Binary.Tree (T).Operator = Binary.Closed_Interval_Op
        and then Is_Null (Binary.Tree (T).Left_Operand);
   end Is_Others;

   function Add_Default_Handler
     (Alternatives : Lists.List;
      Pos          : PSC.Source_Positions.Source_Position) return Lists.List is
   --  If there is no handler for "others", add one that raises the exception
   --  again
      Result : Lists.List := Alternatives;
      Name   : constant Optional_Tree := Id_Tree ("Excep@", Pos);
   begin
      if Lists.Length (Result) > 0 then
         declare
            Last   : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element
                 (Result, Lists.Length (Result))).all);
            Choice : constant Optional_Tree := Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Last.Key).all).Operands, 1);
         begin
            if Is_Others
              (if Tree_Ptr_Of (Choice).all in Param_Decl.Tree
               then Param_Decl.Tree (Tree_Ptr_Of (Choice).all).Param_Type
               else Choice)
            then
               return Result;
            end if;
         end;
      end if;
      Lists.Append (Result, Make_Handler
        (Name_Occurrence (Name, Full_Range ((One_Token, Pos, PSC.Strings.Null_U_String))), Raise_Again (Name)));
      return Result;
   end Add_Default_Handler;

   function Make_Alternative
     (Choices : Lists.List; Statements : Optional_Tree)
      return Optional_Tree is
   --  Return an alternative of a case statement
      Choice : constant Optional_Tree := Join (Choices);
   begin
      if Is_Others (Choice) then
         --  "others"
         return Make_Handler (Choice, Statements);
      else
         return Reference.Make
           (Key => Invocation.Make
              (Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Choice))),
            Referent => Statements);
      end if;
   end Make_Alternative;

   function Make_For_Loop
     (Iter : Optional_Tree; Filter : Lists.List; Statements : Optional_Tree;
      Token : YYSType; Is_Parallel : Boolean := False)
      return Optional_Tree is
     (For_Loop_Construct.Make
        (Source_Pos => Token.Source_Pos,
         Kind => For_Loop_Construct.For_Loop_Statement,
         Iterators => Lists.Make ((1 => Iter)),
         Filter => Filter,
         Loop_Body => Statements,
         Direction =>
           (if Is_Parallel then For_Loop_Construct.Concurrent_Str
            else PSC.Strings.Null_U_String),
         End_With_Values => Null_Optional_Tree,
         Check_Label => True,
         Label => Null_Optional_Tree));

   function Label_Statement
     (Statement, Start_Label, End_Label : Optional_Tree)
      return Optional_Tree is
   --  Check the labels of a loop or block, and add the label to it
      Stmt : Compound_Stmt.Tree'Class renames
        Compound_Stmt.Tree'Class (Tree_Ptr_Of (Statement).all);
   begin
      if Not_Null (End_Label) and then Is_Null (Start_Label) then
         Yyerror ("Missing start label", At_Token => (One_Tree, End_Label));
      elsif Not_Null (Start_Label) and then Is_Null (End_Label) then
         Yyerror ("Missing end label " & Id_Str (Start_Label),
           At_Token => (One_Tree, Statement));
      elsif Id_Str (Start_Label) /= Id_Str (End_Label) then
         Yyerror ("Start label " & Id_Str (Start_Label) &
             " does not match end label " & Id_Str (End_Label),
           At_Token => (One_Tree, End_Label));
      end if;
      Stmt.Label := Start_Label;
      return Statement;
   end Label_Statement;

   procedure Init is
   begin
      Local_Packages.Clear;
      Operator_Names.Clear;
      Has_Boolean_Literals := False;
      Start_New_Unit;
   end Init;

##%procedure_parse

end Ada_Strict_Parser;
