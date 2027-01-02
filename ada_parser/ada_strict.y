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
--
-- Ada_Strict_Recovery repairs syntax errors before the parser sees them.
-- The "error" token below is one that it puts in place of a declaration or
-- statement that it could not repair.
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
%with PSC.Symbols;
%with PSC.Source_Positions;
%with PSC.Trees.Lists;
%with PSC.Trees.Param_Decl;
%with PSC.Trees.Type_Decl;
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
      Is_Task : Boolean := False;       --  a task interface
      Is_Protected : Boolean := False;  --  a protected interface
      Is_Limited_Interface : Boolean := False;
      --  For an interface; Is_Limited is not set, see Make_Module for types
      Is_Aliased : Boolean := False;
      Is_Constant : Boolean := False;
      Is_Not_Null : Boolean := False;
      Is_Overriding : Boolean := False;
      Is_Not_Overriding : Boolean := False;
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
	  Def_Class : Type_Decl.Formal_Class := Type_Decl.Not_Formal;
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
        Complain_About_Packages;
        Complain_About_Class_Contracts;
        Check_All_Gotos;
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
  | LIMITED_kw WITH_kw with_name_list ';' {
        $$ := $3;
        Note_Limited ($3.List);
    }
  | PRIVATE_kw WITH_kw with_name_list ';' { $$ := $3; }
  | LIMITED_kw PRIVATE_kw WITH_kw with_name_list ';' {
        $$ := $4;
        Note_Limited ($4.List);
    }
  | use_clause { $$ := $1; }
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Claim_Late_Category;
        Last_Conflict_Policy := PSC.Source_Positions.Null_Source_Position;
    }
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
  | PRIVATE_kw library_unit {
        $$ := $2;
        Set_Private ($$.List);
    }
  | SEPARATE_kw '(' name ')' proper_body {
        Not_Yet ("subunit", $1);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

library_unit :
    subprogram_item {
        Check_Library_Subprogram ($1.List);
        $$ := $1;
        Claim_Categories ($$.List);
        Check_Claims ($$.List);
    }
  | package_item {
        $$ := $1;
        Allow_Global ($$.List);
        Claim_Categories ($$.List);
        Check_Claims ($$.List);
    }
  | generic_item {
        $$ := $1;
        Allow_Global ($$.List);
        Claim_Categories ($$.List);
        Check_Claims ($$.List);
    }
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
        Mark_Category (Id_Str ($2.Tree), $1.Source_Pos);
        if Lower (Id_Str ($2.Tree)) = "pure" then
           Mark (Pure_Mark, $1.Source_Pos);
        elsif Lower (Id_Str ($2.Tree)) = "conflict_check_policy" then
           Complain ("The name of a policy is missing", $1.Source_Pos);
        end if;
        $$ := (One_List, Lists.Empty_List);
    }
  | PRAGMA_kw pragma_id '(' assoc_list ')' ';' {
        $$ := (One_List, Make_Pragma ($2, $4.List));
        Mark_Category (Id_Str ($2.Tree), $1.Source_Pos, $4.List);
        if Lower (Id_Str ($2.Tree)) = "conflict_check_policy" then
           Mark (Policy_Mark, Find_Source_Pos ($2.Tree));
        end if;
    }
  | PRAGMA_kw pragma_id '(' conditional ')' ';' {
        $$ := (One_List, Make_Pragma ($2, Lists.Make ((1 => $4.Tree))));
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
        if Not_Null (Small_Clause.Name) then
           Set_Small (Small_Clause.Name, Small_Clause.Value, $1.List);
        end if;
        if not Lists.Is_Empty (No_Return_Names) then
           Set_No_Return ($1.List);
        end if;
        Append_List ($$.List, $2.List);
        Move_Class_Image ($$.List, First => Lists.Length ($1.List) + 1);
        Defer_Constraints ($$.List, First => Lists.Length ($1.List) + 1);
        if Incomplete_Seen then
           Defer_Access_Types ($$.List);
        end if;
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
        Not_In_Declare ("a use clause", $1.List);
        $$ := (One_List, Local_Use ($1.List));
    }
  | pragma {
        $$ := $1;
        Last_Conflict_Policy := PSC.Source_Positions.Null_Source_Position;
    }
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
        Check_Aspects ($6.List, An_Object);
        Check_Object_Type
          ($4, Has_Value => Not_Null ($5.Tree) or else not $3.Flag.Is_Constant);
        No_Global ($6.List);
        No_Predicate ($6.List);
        $$ := (One_List, Make_Objects
                 ($1.List, $3.Flag, Null_Optional_Tree, $5.Tree, $6.List));
        $$.List := With_Object_Type ($1.List, $4, $$.List);
    }
  | id_list ':' object_qualifier object_type RENAMES_kw name opt_aspects ';' {
        Check_Aspects ($7.List, A_Renaming);
        if $4.Kind = One_Tree then
           Check_No_Constraint ($4.Tree);
        end if;
        $$ := (One_List, Make_Renamings
                 ($1.List,
                  (if $4.Kind = One_Tree then Mark_Of ($4.Tree)
                   else Null_Optional_Tree),
                  Expand_Attribute ($6.Tree)));
    }
  | id_list ':' CONSTANT_kw ASSIGN expression ';' {
        Not_In_Declare ("a named number", $1.List);
        $$ := (One_List, Make_Objects
                 ($1.List, (Is_Constant => True, others => False),
                  Null_Optional_Tree, $5.Tree, Lists.Empty_List));
    }
  | id_list RENAMES_kw name opt_aspects ';' {
        Check_Aspects ($4.List, A_Renaming);
        No_Global ($4.List);
        $$ := (One_List, Make_Renamings
                 ($1.List, Null_Optional_Tree, Expand_Attribute ($3.Tree)));
    }
  | id_list ':' EXCEPTION_kw opt_aspects ';' {
        Check_Aspects ($4.List, An_Exception);
        No_Global ($4.List);
        No_Predicate ($4.List);
        $$ := (One_List, Make_Exceptions ($1.List));
    }
  | id_list ':' EXCEPTION_kw RENAMES_kw name opt_aspects ';' {
        Check_Aspects ($6.List, A_Renaming);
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
        Not_In_Declare ("""aliased""", $1);
        $$ := (Flags, (Is_Aliased => True, others => False));
    }
  | CONSTANT_kw {
        $$ := (Flags, (Is_Constant => True, others => False));
    }
  | ALIASED_kw CONSTANT_kw {
        Not_In_Declare ("""aliased""", $1);
        $$ := (Flags, (Is_Aliased | Is_Constant => True, others => False));
    }
  ;

object_type :
    component_type { $$ := $1; }
  | array_definition { $$ := $1; }
  ;

component_type :
    subtype_indication { $$ := $1; }
  | access_definition {
        Not_In_Declare ("an anonymous access type", $1);
        $$ := $1;
    }
  | NOT_kw NULL_kw access_definition {
        Not_In_Declare ("an anonymous access type", $1);
        $$ := (One_Tree, Not_Null_Type ($3));
    }
  ;

opt_init : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | ASSIGN expression { $$ := $2; }
  ;

------------------ Types and subtypes (RM 3.2) ------------------

type_declaration :
    TYPE_kw id opt_discriminants IS_kw type_definition opt_aspects ';' {
        Note_Type
          ($2.Tree, $5,
           (if Is_Null (Last_Delta) then No_Small
            elsif Is_Decimal then Decimal else Ordinary), $6.List);
        Check_Aspects
          ($6.List,
           (if $5.Def_Kind = Direct_Def and then Is_Operation ($5.Def_Tree)
            then A_Subprogram_Access_Type else A_Type));
        Check_Variadic
          ($6.List, (if $5.Def_Kind = Direct_Def then $5.Def_Tree
                     else Null_Optional_Tree));
        Last_Delta := Null_Optional_Tree;
        if $5.Def_Kind /= Direct_Def or else not Is_Operation ($5.Def_Tree)
        then
           No_Global ($6.List);
        end if;
        if $5.Def_Kind in Record_Def | Private_Def then
           Bind_Components ($2.Tree, $3, $5.Def_List, $6.List);
        end if;
        $$ := (One_List, Make_Type ($2.Tree, $3, $5, $6.List));
        Declare_Invariants
          ($2.Tree, $6.List,
           (if $5.Def_Kind = Private_Def then Partial_View
            elsif $5.Def_Kind = Interface_Def then Interface_View
            else Full_View),
           Is_Tagged => $5.Def_Flags.Is_Tagged,
           Is_Extension => False,
           Is_Abstract => $5.Def_Flags.Is_Abstract,
           Has_Unknown => $3.Kind = One_List and then Lists.Is_Empty ($3.List),
           To => $$.List);
        Take_Pending ($$.List);
    }
  | TYPE_kw id opt_discriminants IS_kw derived_head type_tail ';' {
        Note_Type ($2.Tree, $6, Derived, $6.Def_Aspects);
        Check_Aspects ($6.Def_Aspects, A_Type);
        No_Global ($6.Def_Aspects);
        Bind_Components
          ($2.Tree, $3,
           (if $6.Def_Kind = Extension_Def then $6.Def_List
            else Lists.Empty_List), $6.Def_Aspects);
        $$ := (One_List, Make_Derived ($2.Tree, $3, $5, $6));
        Append_List ($$.List, Aspect_Entities ($2.Tree, $6.Def_Aspects));
        if $6.Def_Kind = Extension_Def and then not $5.Def_Flags.Is_Synchronized
        then
           Declare_Class_Image ($2.Tree, True, $$.List);
        end if;
        Declare_Invariants
          ($2.Tree, $6.Def_Aspects,
           (if $6.Def_Kind = Private_Ext_Def then Partial_View
            else Full_View),
           Is_Tagged => $6.Def_Kind /= Derived_Def,
           Is_Extension => $6.Def_Kind = Private_Ext_Def,
           Is_Abstract => $5.Def_Flags.Is_Abstract,
           Has_Unknown => $3.Kind = One_List and then Lists.Is_Empty ($3.List),
           To => $$.List);
        Take_Pending ($$.List);
    }
  | TYPE_kw id opt_discriminants opt_aspects ';' {
        --  The full type is all that matters
        Incomplete_Seen := True;
        Check_Aspects ($4.List, A_Type);
        No_Global ($4.List);
        $$ := (One_List, Aspect_Entities ($2.Tree, $4.List));
    }
  | TYPE_kw id opt_discriminants IS_kw TAGGED_kw ';' {
        $$ := (One_List, Lists.Empty_List);
    }
  ;

subtype_declaration :
    SUBTYPE_kw id IS_kw subtype_indication opt_aspects ';' {
        Check_Aspects ($5.List, A_Subtype);
        Note_Type ($2.Tree, $4, A_Subtype, Lists.Empty_List);
        $$ := (One_List, Lists.Empty_List);
        Declare_Subtype ($2.Tree, $4.Tree, $$.List, $5.List);
        No_Global ($5.List);
        if Has_Nonblocking ($5.List) then
           Append_List ($$.List, Aspect_Entities
             ($2.Tree, Unit_Aspects ($5.List, Global => False)));
        end if;
        Take_Pending ($$.List);
    }
  ;

--  Is_Present says whether there is a discriminant part.  With (<>) the
--  list is empty.
opt_discriminants : {
        $$ := (Optional, Is_Present => False);
        Note_Discriminants (Lists.Empty_List);
    }
  | '(' BOX ')' {
        $$ := (One_List, Lists.Empty_List);
        Note_Discriminants (Lists.Empty_List);
    }
  | '(' parameter_list ')' {
        $$ := $2;
        Note_Discriminants ($2.List);
    }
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
        if Is_Null ($3.Tree) then
           Complain ("the range of a fixed point type is missing",
                     $1.Source_Pos);
        end if;
        Last_Delta := $2.Tree;
        Is_Decimal := False;
        $$ := Direct (Ordinary_Type ($2.Tree, $1));
        $$.Def_List := As_List ($3.Tree);
    }
  | DELTA_kw simple_expression DIGITS_kw simple_expression opt_range {
        Last_Delta := $2.Tree;
        Is_Decimal := True;
        $$ := Direct (Decimal_Type ($2.Tree, $4.Tree, $1));
        $$.Def_List := Lists.Make ((1 =>
          (if Not_Null ($5.Tree) then $5.Tree
           else Decimal_Range ($2.Tree, $4.Tree, $1))));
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
                             Is_Task => $1.Flag.Is_Task,
                             Is_Protected => $1.Flag.Is_Protected,
                             Is_Limited_Interface => $1.Flag.Is_Limited
                               or else $1.Flag.Is_Synchronized,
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
        $$ := (Flags, (Is_Synchronized | Is_Task => True, others => False));
    }
  | PROTECTED_kw {
        $$ := (Flags, (Is_Synchronized | Is_Protected => True,
                       others => False));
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
        Mark (Accuracy_Mark, $2.Source_Pos);
        $$ := (One_Tree, Constrain (Subtype_Mark ($1), $4.Tree));
    }
  | name DELTA_kw simple_expression opt_range {
        Mark (Accuracy_Mark, $2.Source_Pos);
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
        Note_Constraint ($$.Tree, $2.Tree);
    }
  | ACCESS_kw ALL_kw subtype_indication {
        $$ := (One_Tree, Access_To ("Access_Values", Mark_Of ($3.Tree), $1));
        Note_Constraint ($$.Tree, $3.Tree);
        Qualified_Name.Tree (Tree_Ptr_Of ($$.Tree).all).Is_Aliased := True;
    }
  | ACCESS_kw CONSTANT_kw subtype_indication {
        $$ := (One_Tree, Access_To
          ("Access_Constant_Values", Mark_Of ($3.Tree), $1));
        Note_Constraint ($$.Tree, $3.Tree);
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
        Check_Indexes ($3.List);
        $$ := (Type_Def, Array_Def, Def_List => $3.List,
               Def_Tree => $7.Tree,
               Def_Flags => (Is_Aliased => $6.Is_Present, others => False),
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
  | RECORD_kw component_list END_kw RECORD_kw opt_id {
        if not Found_After (Component_Mark, $1.Source_Pos) then
           Complain ("a record needs a component or ""null""",
                     $3.Source_Pos);
        end if;
        Remove_After (Component_Mark, $1.Source_Pos);
        $$ := $2;
    }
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
        Check_Aspects ($6.List, A_Component);
        No_Global ($6.List);
        No_Predicate ($6.List);
        Mark (Component_Mark, $2.Source_Pos);
        $$ := (One_List, Declare_Components
                 ($1.List, $4.Tree, $5.Tree, $6.List));
        if $3.Is_Present then
           Mark_Aliased ($$.List);
        end if;
    }
  | NULL_kw ';' {
        Mark (Component_Mark, $1.Source_Pos);
        $$ := (One_List, Lists.Empty_List);
    }
  | variant_heading variant_list END_kw CASE_kw ';' {
        Mark (Component_Mark, $3.Source_Pos);
        if Is_Null (Variant_Parts.Last_Element.Discriminant)
          or else not Found_After
            (Variant_Mark, Find_Source_Pos (Variant_Parts.Last_Element
                                              .Discriminant))
        then
           Complain ("a variant part needs a variant", $3.Source_Pos);
        end if;
        $$ := $2;
        Variant_Parts.Delete_Last;
    }
  | representation_clause { $$ := $1; }
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Not_Here_Policy;
    }
  | error ';' {
        Mark (Component_Mark, $2.Source_Pos);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

variant_heading :
    CASE_kw name IS_kw {
        Variant_Parts.Append
          (Variant_Part_Info'($2.Tree, Lists.Empty_List));
    }
  ;

--  Returns the components of all of the variants.  Each belongs to the
--  record whatever the discriminant, but is null if it should not exist.
variant_list :
    variant { $$ := $1; }
  | variant_list variant {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  | variant_list pragma { $$ := $1; }
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Not_Here_Policy;
    }
  ;

variant :
    WHEN_kw choice_list REFERS_TO component_list {
        $$ := $4;
        Mark (Variant_Mark, $1.Source_Pos);
        Note_Variant ($2.List, $4.List);
    }
  ;

opt_id : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | id { $$ := $1; }
  ;

------------------ Subprograms (RM 6) ------------------

subprogram_spec :
    PROCEDURE_kw designator opt_parameters {
        Check_Designator ($2.Tree, Is_Function => False);
        $$ := (One_Tree, Make_Operation
          ($2.Tree, Operation.Procedure_Operation, $3.List,
           Null_Optional_Tree));
    }
  | FUNCTION_kw designator opt_parameters RETURN_kw result_type {
        Check_Designator ($2.Tree, Is_Function => True);
        $$ := (One_Tree, Make_Operation
          ($2.Tree, Operation.Function_Operation, $3.List, $5.Tree));
    }
  ;

overriding_indicator :
    OVERRIDING_kw {
        $$ := (Flags, (Is_Overriding => True, others => False));
    }
  | NOT_kw OVERRIDING_kw {
        $$ := (Flags, (Is_Not_Overriding => True, others => False));
    }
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

result_type : component_type {
        Check_No_Constraint ($1.Tree);
        $$ := (One_Tree, Mark_Of ($1.Tree));
    }
  ;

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
        Check_Aspects ($6.List, A_Parameter);
        No_Global ($6.List);
        No_Predicate ($6.List);
        Check_No_Constraint ($4.Tree);
        if Not_Null ($5.Tree)
          and then $3.Param_Kind in
            Param_Decl.Var_Param | Param_Decl.Out_Param
        then
           Complain ("an ""out"" parameter cannot have a default",
                     $2.Source_Pos);
           $5.Tree := Null_Optional_Tree;
        end if;
        $$ := (One_List, Make_Parameters
                 ($1.List, $3.Param_Kind, Mark_Of ($4.Tree), $5.Tree,
                  $6.List));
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
  | overriding_indicator plain_subprogram_item {
        $$ := $2;
        Set_Indicator ($$.List, $1.Flag);
    }
  ;

--  Aspects are allowed both before and after "is"
plain_subprogram_item :
    subprogram_spec opt_aspects ';' {
        Check_Aspects ($2.List, Subprogram_Kind);
        $$ := Declare_Operation ($1, $2.List);
    }
  | subprogram_spec opt_aspects IS_kw ABSTRACT_kw opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, Subprogram_Kind);
        No_Specific_Contract ($5.List, "an abstract subprogram");
        Operation.Tree (Tree_Ptr_Of ($1.Tree).all).Is_Abstract := True;
        $$ := Declare_Operation ($1, $5.List);
    }
  | subprogram_spec opt_aspects IS_kw NULL_kw opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, Subprogram_Kind);
        No_Specific_Contract ($5.List, "a null procedure");
        declare
           Checks : constant Lists.List :=
             With_Param_Checks ($1.Tree, Lists.Empty_List);
        begin
           $$ := Define_Operation
             ($1, (if Lists.Is_Empty (Checks) then Null_Statement ($4)
                   else Then_Statement (Checks, Null_Statement ($4), $4)),
              $5.List);
           if PSC.Ada_Aspects.Has_No_Return then
              --  See Nonreturning.Null_Mark
              Lists.Append
                (Operation.Tree (Tree_Ptr_Of ($1.Tree).all).Aspects,
                 Reference.Make
                   (Key => Id_Tree ("Is@Null", $4.Source_Pos),
                    Referent => Id_Tree ("#true", $4.Source_Pos)));
           end if;
        end;
    }
  | subprogram_spec opt_aspects IS_kw SEPARATE_kw opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, Subprogram_Kind);
        Mark (Body_Mark, $4.Source_Pos);
        No_Subunit ($4);
        $$ := (One_List, Lists.Empty_List);
    }
  | subprogram_spec opt_aspects IS_kw parenthesized opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, Subprogram_Kind);
        $$ := Define_Operation ($1, As_Class_Aggregate ($4), $5.List,
                                Is_Expression => True);
    }
  | subprogram_spec opt_aspects IS_kw container_aggregate opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, Subprogram_Kind);
        $$ := Define_Operation ($1, As_Class_Aggregate ($4), $5.List,
                                Is_Expression => True);
    }
  | subprogram_spec opt_aspects RENAMES_kw name opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($5.List, A_Renaming);
        if Semantics.Instances.Is_Dereference ($4.Tree) then
           $$ := (One_List, Semantics.Instances.Renaming_Of_Dereference
             ($1.Tree, $4.Tree));
        else
           $$ := (One_List, Lists.Make
             ((1 => Semantics.Instances.Operator_Renaming
                 ($1.Tree, As_Operator ($4).Tree))));
        end if;
    }
  | subprogram_spec opt_aspects IS_kw decl_part body_part
      opt_designator ';' {
        Check_Aspects ($2.List, Subprogram_Kind);
        Check_End ($1, $6);
        if Is_Function ($1.Tree)
          and then PSC.Strings."="
            (Find_Source_Pos ($5.Tree).File, $3.Source_Pos.File)
          --  Otherwise the body is a subunit, whose marks come from its file
          and then not Found_After (Return_Mark, $3.Source_Pos)
        then
           Complain ("a function needs a return statement", $7.Source_Pos);
        end if;
        End_Of_Body ($3.Source_Pos);
        Add_Subunit_Uses ($4.List, $3.Source_Pos);
        Add_Activation ($4.List, $5.Tree, $3);
        $$ := Define_Operation
          ($1, Then_Statement
             (With_Param_Checks ($1.Tree, $4.List),
              (if Is_Function ($1.Tree)
               then Or_Program_Error ($5.Tree, $7) else $5.Tree),
              $3), $2.List);
    }
  | subprogram_spec opt_aspects IS_kw NEW_kw name opt_aspects ';' {
        No_Aspects_Here ($2.List);
        Check_Aspects ($6.List, An_Instance);
        --  This is for procedures.  For a function there is no "return".
        $$ := Instantiate_Subprogram
          (Operation.Tree (Tree_Ptr_Of ($1.Tree).all).Name, $5,
           No_Return_Of ($6.List));
    }
  | FUNCTION_kw designator IS_kw NEW_kw name opt_aspects ';' {
        Check_Aspects ($6.List, An_Instance);
        $$ := Instantiate_Subprogram
          ($2.Tree, $5, No_Return_Of ($6.List));
    }
  ;

--  The statements of a body or block, from "begin" to "end"
body_part :
    BEGIN_kw handled_statements END_kw {
        Check_Labels ($1.Source_Pos);
        $$ := $2;
    }
  ;

------------------ Packages (RM 7) ------------------

package_item :
    PACKAGE_kw designator opt_aspects IS_kw decl_part opt_private_part
      END_kw opt_designator ';' {
        Check_Aspects ($3.List, A_Package);
        Check_End ($2, $8);
        Check_Pragma_Place ($5.List, $1.Source_Pos);
        Check_No_Bodies ($1.Source_Pos);
        End_Policies ($1.Source_Pos);
        Remove_After (Policy_Mark, $1.Source_Pos);
        Remove_After (Partial_Mark, $1.Source_Pos);
        Remove_After (Invariant_Mark, $1.Source_Pos);
        if Has_Global ($3.List) then
           Mark (Package_Mark, $1.Source_Pos);
        end if;
        $$ := Declare_Package
          ($2.Tree, Stream_Ops_Last ($5.List), Stream_Ops_Last ($6.List));
        Set_Aspects ($$.List, $3.List,
                     Is_Pure => Found_After (Pure_Mark, $1.Source_Pos));
        Remove_After (Pure_Mark, $1.Source_Pos);
        Claim_Categories ($2.Tree, $1.Source_Pos);
    }
  | PACKAGE_kw designator opt_aspects IS_kw NEW_kw name opt_aspects ';' {
        No_Aspects_Here ($3.List);
        Check_Aspects ($7.List, An_Instance);
        $$ := Instantiate_Package ($2.Tree, $6);
        Claim_Categories ($2.Tree, $1.Source_Pos);
    }
  | PACKAGE_kw designator opt_aspects RENAMES_kw name opt_aspects ';' {
        No_Aspects_Here ($3.List);
        Check_Aspects ($6.List, A_Renaming);
        $$ := Rename_Unit ($2.Tree, $5.Tree);
    }
  | PACKAGE_kw BODY_kw designator opt_aspects IS_kw decl_part
      opt_package_statements opt_designator ';' {
        Check_Aspects ($4.List, A_Body);
        Check_End ($3, $8);
        End_Of_Body ($1.Source_Pos);
        if Not_Null ($7.Tree) then
           Add_First
             ($7.Tree, Tasking_Call
                ("Activate", Lists.Make ((1 => Id_Tree ("0", $1.Source_Pos))),
                 $1.Source_Pos));
        end if;
        Add_Subunit_Uses ($6.List, $5.Source_Pos);
        $$ := Define_Package ($3.Tree, $6.List, $7.Tree);
    }
  | PACKAGE_kw BODY_kw designator opt_aspects IS_kw SEPARATE_kw
      opt_aspects ';' {
        No_Aspects_Here ($4.List);
        Check_Aspects ($7.List, A_Body);
        Mark (Body_Mark, $1.Source_Pos);
        No_Subunit ($6);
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
        Check_Aspects ($4.List, Subprogram_Kind);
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
        Check_Aspects ($7.List, A_Renaming);
        $$ := Rename_Unit ($4.Tree, $6.Tree);
    }
  | GENERIC_kw formal_part FUNCTION_kw designator RENAMES_kw name
      opt_aspects ';' {
        Check_Aspects ($7.List, A_Renaming);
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
    id_list ':' parameter_mode component_type opt_init opt_aspects ';' {
        Check_Aspects ($6.List, A_Formal_Object);
        Check_Formal_Object ($2.Source_Pos, $3.Param_Kind, $4.Tree, $5.Tree);
        $$ := (One_List, Make_Parameters
                 ($1.List, $3.Param_Kind, Mark_Of ($4.Tree), $5.Tree,
                  $6.List));
    }
  | TYPE_kw id opt_discriminants IS_kw formal_type opt_type_default
      opt_aspects ';' {
        Check_Aspects ($7.List, A_Formal_Type);
        $$ := (One_List, Lists.Make ((1 => Formal_Type
                 ($2.Tree, Make_Type
                    (Copy_Tree ($2.Tree), Known ($3), $5, Lists.Empty_List),
                  Is_Private => $5.Def_Kind = Record_Def
                    and then $5.Def_Flags = (others => False)
                    and then $3.Kind = Optional
                    and then not $3.Is_Present,
                  Aspects => Formal_Aspects ($7.List),
                  Default => $6.Tree,
                  Info =>
                    (Class => $5.Def_Class,
                     Is_Limited => $5.Def_Flags.Is_Limited,
                     Is_Tagged => $5.Def_Flags.Is_Tagged,
                     Has_Unknown => Is_Box_Part ($3), others => <>)))));
        Declare_Formal_Condition
          ($2.Tree, $7.List, Is_Allowed => $5.Def_Kind = Record_Def,
           Has_Unknown => $3.Kind = One_List and then Lists.Is_Empty ($3.List),
           To => Lists.Nth_Element ($$.List, 1));
    }
  | TYPE_kw id opt_discriminants IS_kw derived_head formal_tail ';' {
        Check_Aspects ($6.Def_Aspects, A_Formal_Type);
        $$ := (One_List, Lists.Make ((1 => Formal_Type
                 ($2.Tree, Make_Derived
                    (Copy_Tree ($2.Tree), Known ($3), $5,
                     (if $6.Def_Kind = Private_Ext_Def
                      then (Type_Def, Extension_Def, others => <>)
                      else $6),
                     Is_Formal => $6.Def_Kind = Private_Ext_Def),
                  Aspects => Preelab_Aspects ($6.Def_Aspects),
                  Default => $6.Def_Tree,
                  Info =>
                    (Class => Type_Decl.Formal_Derived,
                     Is_Limited => $5.Def_Flags.Is_Limited
                       or else $5.Def_Flags.Is_Synchronized,
                     Is_Tagged => $6.Def_Kind = Private_Ext_Def,
                     Has_Unknown => Is_Box_Part ($3),
                     Ancestor => Copy_Tree ($5.Def_Tree), others => <>)))));
        Declare_Formal_Condition
          ($2.Tree, $6.Def_Aspects, Is_Allowed => True,
           Has_Unknown => $3.Kind = One_List and then Lists.Is_Empty ($3.List),
           To => Lists.Nth_Element ($$.List, 1));
    }
  | TYPE_kw id opt_discriminants opt_type_default opt_aspects ';' {
        Check_Aspects ($5.List, A_Formal_Type);
        $$ := (One_List, Lists.Make ((1 => Formal_Type
                 ($2.Tree, Make_Type
                    (Copy_Tree ($2.Tree), Known ($3),
                     (Type_Def, Record_Def, others => <>),
                     Lists.Empty_List), Is_Incomplete => True,
                  Default => $4.Tree,
                  Info =>
                    (Class => Type_Decl.Formal_Incomplete,
                     Has_Unknown => Is_Box_Part ($3), others => <>)))));
        Declare_Formal_Condition
          ($2.Tree, $5.List, Is_Allowed => False, Has_Unknown => False,
           To => Lists.Nth_Element ($$.List, 1));
    }
  | TYPE_kw id opt_discriminants IS_kw TAGGED_kw opt_type_default ';' {
        $$ := (One_List, Lists.Make ((1 => Formal_Type
                 ($2.Tree, Make_Type
                    (Copy_Tree ($2.Tree), Known ($3),
                     (Type_Def, Record_Def,
                      Def_Flags => (Is_Tagged => True, others => False),
                      others => <>),
                     Lists.Empty_List), Is_Incomplete => True,
                  Default => $6.Tree,
                  Info =>
                    (Class => Type_Decl.Formal_Incomplete, Is_Tagged => True,
                     Has_Unknown => Is_Box_Part ($3), others => <>)))));
    }
  | WITH_kw subprogram_spec formal_default opt_aspects ';' {
        Check_Aspects ($4.List, A_Formal_Subprogram);
        if Formal_Is_Abstract then
           No_Specific_Contract
             ($4.List, "a formal abstract subprogram", Hint => False);
           Formal_Is_Abstract := False;
        end if;
        Append_List
          (Operation.Tree (Tree_Ptr_Of ($2.Tree).all).Aspects,
           Unit_Aspects ($4.List, Global => False));
        Check_Contracts
          ($4.List, Operation.Tree (Tree_Ptr_Of ($2.Tree).all).Name,
           Is_Function => not Lists.Is_Empty
             (Operation.Tree (Tree_Ptr_Of ($2.Tree).all).Operation_Outputs));
        Add_Contracts ($2.Tree, $4.List);
        $$ := (One_List, Lists.Make ((1 => Make_Formal_Operation ($2.Tree, $3.Tree))));
    }
  | WITH_kw PACKAGE_kw id IS_kw NEW_kw name opt_aspects ';' {
        Check_Aspects ($7.List, A_Formal_Package);
        --  TBD: The actual is not compared with the parameters given here
        $$ := Rename_Unit ($3.Tree, $6.Tree);
    }
  | use_clause {
        $$ := (One_List, Local_Use ($1.List));
    }
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Not_Here_Policy;
    }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

opt_type_default : { $$ := (One_Tree, Null_Optional_Tree); }
  | OR_kw USE_kw name { $$ := (One_Tree, Subtype_Mark ($3)); }
  ;

--  The default is in Def_Tree
formal_tail : {
        $$ := (Type_Def, Derived_Def, others => <>);
    }
  | aspect_spec {
        $$ := (Type_Def, Derived_Def, Def_Aspects => $1.List, others => <>);
    }
  | OR_kw USE_kw name opt_aspects {
        $$ := (Type_Def, Derived_Def, Def_Tree => Subtype_Mark ($3),
               Def_Aspects => $4.List, others => <>);
    }
  | WITH_kw PRIVATE_kw opt_type_default opt_aspects {
        $$ := (Type_Def, Private_Ext_Def, Def_Tree => $3.Tree,
               Def_Aspects => $4.List, others => <>);
    }
  ;

formal_default : { $$ := (One_Tree, Null_Optional_Tree); }
  | IS_kw ABSTRACT_kw {
        $$ := (One_Tree, Null_Optional_Tree);
        Formal_Is_Abstract := True;
    }
  | IS_kw ABSTRACT_kw formal_default_name {
        $$ := $3;
        Formal_Is_Abstract := True;
    }
  | IS_kw formal_default_name { $$ := $2; }
  ;

formal_default_name :
    name { $$ := As_Operator ($1); }
  | BOX { $$ := (One_Tree, Id_Tree ("<>", $1.Source_Pos)); }
  | NULL_kw { $$ := (One_Tree, Null_Statement ($1)); }
  ;

--  An instance uses the actual type.  What is returned here is the definition
--  of a type that takes its place when the generic unit itself is analyzed.
--  See Sample_Of in PSC.Trees.Semantics.Instances.
--  Def_Class is what the actual type has to be; see Actual_Types.
formal_type :
    '(' BOX ')' {
        $$ := (Type_Def, Enum_Def,
               Def_List => Lists.Make
                 ((Id_Tree ("@Low", $1.Source_Pos),
                   Id_Tree ("@High", $1.Source_Pos))),
               Def_Class => Type_Decl.Formal_Discrete,
               Def_Pos => $1.Source_Pos, others => <>);
    }
  | RANGE_kw BOX {
        $$ := Direct (Numeric_Type
          ("Integers", "Integer", Sample_Range ("2_000_000_000", $1), $1));
        $$.Def_Class := Type_Decl.Formal_Signed;
    }
  | MOD_kw BOX {
        $$ := Direct (Numeric_Type
          ("Modulars", "Modular",
           Id_Tree ("4_294_967_296", $1.Source_Pos), $1));
        $$.Def_Class := Type_Decl.Formal_Modular;
    }
  | DIGITS_kw BOX {
        $$ := Direct (Numeric_Type
          ("Floats", "Float", Id_Tree ("6", $1.Source_Pos), $1));
        $$.Def_Class := Type_Decl.Formal_Float;
    }
  | DELTA_kw BOX {
        $$ := Direct
          (Ordinary_Type (Id_Tree ("0.125", $1.Source_Pos), $1));
        $$.Def_Class := Type_Decl.Formal_Fixed;
        $$.Def_List := As_List (Sample_Range ("1_000_000.0", $1));
    }
  | DELTA_kw BOX DIGITS_kw BOX {
        $$ := Direct (Decimal_Type
          (Id_Tree ("0.01", $1.Source_Pos), Id_Tree ("9", $1.Source_Pos),
           $1));
        $$.Def_Class := Type_Decl.Formal_Decimal;
        $$.Def_List := As_List (Sample_Range ("1_000_000.0", $1));
    }
  | array_definition {
        $$ := $1;
        $$.Def_Class := Type_Decl.Formal_Array;
    }
  | access_definition {
        $$ := Direct ($1.Tree);
        $$.Def_Class := Type_Decl.Formal_Access;
    }
  | NOT_kw NULL_kw access_definition {
        $$ := Direct (Not_Null_Type ($3));
        $$.Def_Class := Type_Decl.Formal_Access;
    }
  | record_qualifier PRIVATE_kw {
        $$ := (Type_Def, Record_Def, Def_Flags => $1.Flag,
               Def_Class => Type_Decl.Formal_Private, others => <>);
    }
  | interface_qualifier INTERFACE_kw opt_interface_list {
        $$ := (Type_Def, Interface_Def, Def_List => $3.List,
               Def_Flags => (Is_Abstract => True,
                             Is_Limited => False,
                             Is_Synchronized => $1.Flag.Is_Synchronized,
                             Is_Task => $1.Flag.Is_Task,
                             Is_Protected => $1.Flag.Is_Protected,
                             Is_Limited_Interface => $1.Flag.Is_Limited
                               or else $1.Flag.Is_Synchronized,
                             others => False),
               Def_Class => Type_Decl.Formal_Interface,
               others => <>);
    }
  ;

------------------ Tasks and protected units (RM 9) ------------------

task_item :
    TASK_kw opt_TYPE_kw id opt_discriminants opt_aspects
      concurrent_definition ';' {
        Check_Aspects ($5.List, A_Task);
        Remove_After (Entry_Mark, $1.Source_Pos);
        Complain_After (Policy_Mark, $1.Source_Pos, Policy_Place);
        Check_Task_Items ($6.List);
        $$ := (One_List, Declare_Concurrent
          ($3.Tree, Is_Task => True, Is_Type => $2.Is_Present,
           Discriminants => $4, Items => $6.List, Aspects => $5.List));
    }
  | TASK_kw opt_TYPE_kw id opt_discriminants opt_aspects ';' {
        Check_Aspects ($5.List, A_Task);
        $$ := (One_List, Declare_Concurrent
          ($3.Tree, Is_Task => True, Is_Type => $2.Is_Present,
           Discriminants => $4, Items => Lists.Empty_List,
           Aspects => $5.List));
    }
  | task_body_head decl_part body_part opt_designator ';' {
        Check_End ($1, $4);
        Note_Task ($1.Tree);
        End_Of_Body (Find_Source_Pos ($1.Tree), Is_Task => True);
        Add_Subunit_Uses ($2.List, Body_Starts.Last_Element);
        $$ := (One_List, Lists.Make ((1 =>
          Define_Task ($1.Tree, $2.List, $3.Tree))));
        Unit_Names.Delete_Last;
        Body_Starts.Delete_Last;
    }
  | task_body_head SEPARATE_kw opt_aspects ';' {
        Check_Aspects ($3.List, A_Body);
        Mark (Body_Mark, Find_Source_Pos ($1.Tree));
        Unit_Names.Delete_Last;
        Body_Starts.Delete_Last;
        No_Subunit ($2);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

task_body_head :
    TASK_kw BODY_kw designator opt_aspects IS_kw {
        Check_Aspects ($4.List, A_Body);
        Unit_Names.Append (Id_Str ($3.Tree));
        Body_Starts.Append ($5.Source_Pos);
        $$ := $3;
    }
  ;

protected_item :
    protected_start opt_TYPE_kw id opt_discriminants opt_aspects
      concurrent_definition ';' {
        In_Protected := False;
        Check_Aspects ($5.List, A_Protected_Unit);
        Remove_After (Entry_Mark, $1.Source_Pos);
        Complain_After (Policy_Mark, $1.Source_Pos, Policy_Place);
        Check_Protected_Items (Visible_Items);
        $$ := (One_List, Declare_Concurrent
          ($3.Tree, Is_Task => False, Is_Type => $2.Is_Present,
           Discriminants => $4, Items => $6.List, Aspects => $5.List));
    }
  | protected_body_head decl_part END_kw opt_designator ';' {
        Check_End ($1, $4);
        Check_Protected_Items ($2.List, In_Body => True);
        Complain_After
          (Policy_Mark, Find_Source_Pos ($1.Tree), Policy_Place);
        End_Of_Body (Find_Source_Pos ($1.Tree));
        $$ := (One_List, Protected_Bodies
          ($1.Tree, $2.List, Subunit_Use_Names (Body_Starts.Last_Element)));
        Unit_Names.Delete_Last;
        Body_Starts.Delete_Last;
    }
  | protected_body_head SEPARATE_kw opt_aspects ';' {
        Check_Aspects ($3.List, A_Body);
        Mark (Body_Mark, Find_Source_Pos ($1.Tree));
        Unit_Names.Delete_Last;
        Body_Starts.Delete_Last;
        No_Subunit ($2);
        $$ := (One_List, Lists.Empty_List);
    }
  ;

protected_body_head :
    PROTECTED_kw BODY_kw designator opt_aspects IS_kw {
        Check_Aspects ($4.List, A_Body);
        Unit_Names.Append (Id_Str ($3.Tree));
        Body_Starts.Append ($5.Source_Pos);
        $$ := $3;
    }
  ;

protected_start :
    PROTECTED_kw {
        In_Protected := True;
        $$ := $1;
    }
  ;

opt_TYPE_kw : {
        $$ := (Optional, Is_Present => False);
    }
  | TYPE_kw {
        $$ := (Optional, Is_Present => True);
    }
  ;

concurrent_definition :
    IS_kw decl_part opt_private_part END_kw opt_id {
        Visible_Items := $2.List;
        Progenitors := Lists.Empty_List;
        $$ := $2;
        Append_List ($$.List, $3.List);
    }
  | IS_kw NEW_kw interface_names WITH_kw decl_part opt_private_part
      END_kw opt_id {
        Visible_Items := $5.List;
        Progenitors := $3.List;
        $$ := $5;
        Append_List ($$.List, $6.List);
    }
  ;

interface_names :
    name { $$ := (One_List, Lists.Make ((1 => Subtype_Mark ($1)))); }
  | interface_names AND_kw name {
        $$ := $1;
        Lists.Append ($$.List, Subtype_Mark ($3));
    }
  ;

entry_item :
    entry_heading opt_aspects ';' {
        Check_Aspects ($2.List, An_Entry);
        Mark (Entry_Mark, Find_Source_Pos ($1.Def_Tree));
        $$ := (One_List, Declare_Entry ($1, $2.List));
    }
  | overriding_indicator entry_heading opt_aspects ';' {
        Check_Aspects ($3.List, An_Entry);
        Mark (Entry_Mark, Find_Source_Pos ($2.Def_Tree));
        $$ := (One_List, Declare_Entry ($2, $3.List));
        Set_Indicator ($$.List, $1.Flag);
    }
  | entry_heading opt_aspects WHEN_kw expression IS_kw decl_part
      body_part opt_designator ';' {
        Check_Aspects ($2.List, A_Body);
        Check_End ((One_Tree, $1.Def_Tree), $8);
        $$ := (One_List, Entry_Body ($1, $4.Tree, $6.List, $7.Tree, $5));
    }
  ;

--  Def_Tree is the name, and Def_List has the parameters.  Def_Aspects has
--  the index subtype of a family, followed by the name of the index.
entry_heading :
    ENTRY_kw id opt_parameters {
        $$ := (Type_Def, Direct_Def, Def_Tree => $2.Tree,
               Def_List => $3.List, others => <>);
    }
  | ENTRY_kw id '(' discrete_range ')' opt_parameters {
        $$ := (Type_Def, Direct_Def, Def_Tree => $2.Tree,
               Def_List => $6.List,
               Def_Aspects => Lists.Make ((1 => $4.Tree)), others => <>);
    }
  | ENTRY_kw id '(' FOR_kw id IN_kw discrete_range opt_aspects ')'
      opt_parameters {
        Check_Aspects ($8.List, A_Parameter);
        $$ := (Type_Def, Direct_Def, Def_Tree => $2.Tree,
               Def_List => $10.List,
               Def_Aspects => Lists.Make (($7.Tree, $5.Tree)), others => <>);
    }
  ;

------------------ Representation (RM 13) ------------------

representation_clause :
    FOR_kw name USE_kw expression ';' {
        $$ := (One_List, Attribute_Clause ($2.Tree, $4.Tree));
    }
  | FOR_kw name USE_kw AT_kw expression ';' {
        --  There are no machine addresses
        $$ := (One_List, Lists.Empty_List);
    }
  | FOR_kw name USE_kw RECORD_kw opt_mod_clause component_clause_list
      END_kw RECORD_kw opt_id ';' {
        $$ := (One_List, Component_Clauses ($2.Tree, $6.List));
    }
  ;

opt_mod_clause : { null; }
  | AT_kw MOD_kw expression ';'
  ;

--  Each item is "Component => (Position => Range)"
component_clause_list : {
        $$ := (One_List, Lists.Empty_List);
    }
  | component_clause_list name AT_kw expression RANGE_kw range ';' {
        $$ := $1;
        Lists.Append ($$.List, Reference.Make
          (Key => $2.Tree,
           Referent => Reference.Make
             (Key => $4.Tree, Referent => $6.Tree)));
    }
  | component_clause_list pragma { $$ := $1; }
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
        Note_Global ($$);
    }
  | aspect_mark REFERS_TO expression {
	$$ := (One_Tree, Reference.Make
	  (Key => $1.Tree, Referent => $3.Tree));
        Note_Global ($$);
    }
  | aspect_mark REFERS_TO ALL_kw {
        --  Use_Formal => all (RM H.7.1), which is the default
        if Lower (Id_Str ($1.Tree)) /= "use_formal" then
           Complain ("Only the aspect Use_Formal can have the value ""all""",
                     $3.Source_Pos);
        end if;
	$$ := (One_Tree, Reference.Make
	  (Key => $1.Tree, Referent => Id_Tree ("all@", $3.Source_Pos)));
    }
  | aspect_mark REFERS_TO global_mode global_item {
	$$ := Make_Global ($1, Lists.Make
          ((1 => Global_Element ($3.Tree, $4.List))));
    }
  | aspect_mark REFERS_TO '(' global_list ')' {
	$$ := Make_Global ($1, $4.List);
    }
  ;

aspect_mark :
    id { $$ := $1; }
  | id PRIME id {
        $$ := $1;
        if Lower (Id_Str ($1.Tree)) = "global" then
           if Lower (Id_Str ($3.Tree)) /= "class" then
              Complain ("Only ""Class"" can follow ""Global'""",
                        Find_Source_Pos ($3.Tree));
           end if;
           $$.Tree := Id_Tree ("Global'Class", Find_Source_Pos ($1.Tree));
        else
           Note_Class_Mark ($1.Tree, $3.Tree);
        end if;
    }
  ;

--  global_aspect_definition (RM 6.1.2)

global_list :
    global_element { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | global_list ';' global_element {
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

global_element :
    global_mode global_set {
        $$ := (One_Tree, Global_Element ($1.Tree, $2.List));
    }
  ;

global_mode :
    IN_kw { $$ := (One_Tree, Id_Tree ("in", $1.Source_Pos)); }
  | OUT_kw { $$ := (One_Tree, Id_Tree ("out", $1.Source_Pos)); }
  | IN_kw OUT_kw { $$ := (One_Tree, Id_Tree ("in out", $1.Source_Pos)); }
--  extended_global_mode (RM H.7)
  | OVERRIDING_kw IN_kw {
        $$ := (One_Tree, Id_Tree ("overriding in", $1.Source_Pos));
    }
  | OVERRIDING_kw OUT_kw {
        $$ := (One_Tree, Id_Tree ("overriding out", $1.Source_Pos));
    }
  | OVERRIDING_kw IN_kw OUT_kw {
        $$ := (One_Tree, Id_Tree ("overriding in out", $1.Source_Pos));
    }
  ;

global_set :
    global_item { $$ := $1; }
  | global_set ',' name {
        $$ := $1;
        if Id_Str (Lists.Nth_Element ($1.List, 1)) in
          "all@" | "synchronized@"
        then
           Complain ("""all"" and ""synchronized"" cannot be in a list",
                     Token_Src_Pos ($2));
        end if;
        Lists.Append ($$.List, $3.Tree);
    }
  ;

global_item :
    ALL_kw {
        $$ := (One_List, Lists.Make
                 ((1 => Id_Tree ("all@", $1.Source_Pos))));
    }
  | SYNCHRONIZED_kw {
        $$ := (One_List, Lists.Make
                 ((1 => Id_Tree ("synchronized@", $1.Source_Pos))));
    }
  | name { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  ;

------------------ Statements (RM 5) ------------------

handled_statements :
    statement_list { $$ := (One_Tree, Sequence ($1.List)); }
  | statement_list EXCEPTION_kw handler_list {
        if Lists.Is_Empty ($3.List) then
           Complain ("an exception handler is missing",
                     Token_Src_Pos ((Optional, Is_Present => False)));
        end if;
        Check_Handlers ($2.Source_Pos);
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
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Not_Here_Policy;
    }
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
        Mark ((if Is_Others ($2.List) then Others_Mark else Handler_Mark),
              $1.Source_Pos);
        Start_Handler (Null_Optional_Tree, $1.Source_Pos);
        $$ := $2;
    }
  | WHEN_kw id ':' choice_list REFERS_TO {
        Mark ((if Is_Others ($4.List) then Others_Mark else Handler_Mark),
              $1.Source_Pos);
        Start_Handler ($2.Tree, $1.Source_Pos);
        $$ := $4;
    }
  ;

statement_list :
    labeled_statements { $$ := (One_List, Resolve_Labels ($1.List)); }
  ;

--  Returns a list that has a marker for each label.  See Label_Marker.
labeled_statements :
    statement { $$ := $1; }
  | labeled_statements statement {
        $$ := $1;
        Append_List ($$.List, $2.List);
    }
  ;

--  Returns a list, which is empty for a pragma
statement :
    simple_statement ';' { $$ := (One_List, As_List ($1.Tree)); }
  | compound_statement ';' {
        $$ := (One_List, As_List ($1.Tree));
    }
  | LLABEL id RLABEL {
        Mark (Label_Mark, $1.Source_Pos, Lower (Id_Str ($2.Tree)));
        $$ := (One_List, As_List (Label_Marker ($2.Tree)));
    }
  | pragma {
        $$ := $1;
        Not_Here_Policy;
    }
  | error ';' { $$ := (One_List, Lists.Empty_List); }
  ;

simple_statement :
    NULL_kw { $$ := (One_Tree, Null_Statement ($1)); }
  | name ASSIGN expression {
	$$ := (One_Tree, Make_Assignment ($1.Tree, $3.Tree));
    }
  | name { $$ := (One_Tree, Make_Call ($1)); }
  | EXIT_kw opt_id {
        $$ := (One_Tree, Make_Exit ($2.Tree, $1));
    }
  | EXIT_kw opt_id WHEN_kw expression {
	$$ := (One_Tree, Conditional.Make
          (Kind => Conditional.If_Stmt,
           Source_Pos => $1.Source_Pos,
	   Cond => Condition ($4.Tree),
	   Then_Part => Make_Exit ($2.Tree, $1),
	   Else_Part => Null_Optional_Tree,
	   End_With_Values => Null_Optional_Tree,
	   Check_Label => False,
           Label => Null_Optional_Tree));
    }
  | GOTO_kw name {
        $$ := (One_Tree, Make_Goto ($2.Tree, $1));
    }
  | RETURN_kw {
        Mark (Return_Mark, $1.Source_Pos);
        $$ := (One_Tree, Make_Control (Control_Stmt.Return_Stmt,
                 Control_Stmt.Operation_Body, Null_Optional_Tree,
                 Null_Optional_Tree, $1));
        Simple_Returns.Append (($$.Tree, $1.Source_Pos));
    }
  | RETURN_kw expression {
        Mark (Return_Mark, $1.Source_Pos);
        $$ := (One_Tree, Make_Control (Control_Stmt.Return_Stmt,
                 Control_Stmt.Operation_Body, Null_Optional_Tree,
                 $2.Tree, $1));
    }
  | RETURN_kw id ':' object_qualifier component_type opt_init opt_aspects {
        Check_Aspects ($7.List, An_Object);
        Mark (Return_Mark, $1.Source_Pos);
        $$ := (One_Tree, Make_Extended_Return
                 ($2.Tree, $4.Flag, $5.Tree, $6.Tree, Null_Optional_Tree,
                  $1));
    }
  | RETURN_kw id ':' object_qualifier component_type opt_init opt_aspects
      DO_kw handled_statements END_kw RETURN_kw {
        Check_Aspects ($7.List, An_Object);
        Mark (Return_Mark, $1.Source_Pos);
        $$ := (One_Tree, Make_Extended_Return
                 ($2.Tree, $4.Flag, $5.Tree, $6.Tree, $9.Tree, $1));
    }
  | RAISE_kw {
        Mark (Raise_Mark, $1.Source_Pos);
        $$ := (One_Tree, Make_Reraise ($1));
    }
  | RAISE_kw name {
        $$ := (One_Tree, Make_Raise ($2.Tree, Null_Optional_Tree, $1));
    }
  | RAISE_kw name WITH_kw expression {
        $$ := (One_Tree, Make_Raise ($2.Tree, $4.Tree, $1));
    }
  | DELAY_kw expression {
        $$ := (One_Tree, Make_Delay ($2.Tree, $1));
    }
  | DELAY_kw UNTIL_kw expression {
        $$ := (One_Tree, Make_Delay
          (Internal_Call ("until", $3.Tree, $1.Source_Pos), $1));
    }
  | ABORT_kw abort_list {
        $$ := (One_Tree, Sequence ($2.List));
    }
  | REQUEUE_kw name {
        $$ := (One_Tree, Make_Requeue ($2.Tree, False, $1));
    }
  | REQUEUE_kw name WITH_kw ABORT_kw {
        $$ := (One_Tree, Make_Requeue ($2.Tree, True, $1));
    }
  | TERMINATE_kw {
        --  Appears only in a select statement
        Mark (Terminate_Mark, $1.Source_Pos);
        $$ := (One_Tree, Null_Statement ($1));
        Note_Statement ((Terminate_Stmt, $$.Tree, others => <>));
    }
  | accept_heading {
        $$ := (One_Tree, Make_Accept ($1, Null_Optional_Tree));
    }
  | accept_heading DO_kw handled_statements END_kw opt_id {
        Check_End ((One_Tree, $1.Def_Tree), $5);
        $$ := (One_Tree, Make_Accept ($1, $3.Tree));
    }
  ;

abort_list :
    name { $$ := (One_List, Lists.Make ((1 => Abort_Task ($1.Tree)))); }
  | abort_list ',' name {
        $$ := $1;
        Lists.Append ($$.List, Abort_Task ($3.Tree));
    }
  ;

--  Like entry_heading, but Def_Aspects has the index of a family
accept_heading :
    ACCEPT_kw id opt_parameters {
        Mark (Accept_Mark, $1.Source_Pos);
        $$ := (Type_Def, Direct_Def, Def_Tree => $2.Tree,
               Def_List => $3.List, others => <>);
    }
  | ACCEPT_kw id '(' expression ')' opt_parameters {
        Mark (Accept_Mark, $1.Source_Pos);
        $$ := (Type_Def, Direct_Def, Def_Tree => $2.Tree,
               Def_List => $6.List,
               Def_Aspects => Lists.Make ((1 => $4.Tree)), others => <>);
    }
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
        if Lists.Is_Empty ($4.List) then
           Complain ("a case statement needs an alternative", $5.Source_Pos);
        end if;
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
  | pragma {
        $$ := (One_List, Lists.Empty_List);
        Not_Here_Policy;
    }
  | case_alternatives case_alternative {
        Check_After_Others ($1.List, $2.Tree);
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
        Check_Aspects ($3.List, A_Parallel_Loop);
        Set_Chunks ($$.Tree, $2.Tree);
        Check_Is_Forward ($5.Tree);
        Note_Parallel ($1, $4.Source_Pos, $5.Tree);
        if Is_Procedural ($5.Tree) then
           Note_Parallel ($1, Find_Source_Pos
             (Reference.Tree (Tree_Ptr_Of ($5.Tree).all).Key));
        end if;
    }
  ;

--  Strict_Ada.Expand_Loop handles this
opt_chunks : { $$ := (One_Tree, Null_Optional_Tree); }
  | '(' expression ')' { $$ := $2; }
  | '(' id IN_kw name RANGE_kw range_spec ')' {
        Qualify_Low_Bound (Subtype_Mark ($4), $6.Tree);
        $$ := (One_Tree, Make_Iterator
                 ($2.Tree, False, Subtype_Mark ($4), $6.Tree));
    }
  | '(' id IN_kw range_spec ')' {
        $$ := (One_Tree, Make_Iterator
                 ($2.Tree, False, Null_Optional_Tree, Typed_Range ($4.Tree)));
    }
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
--  Procedural iterators, which are allowed only in loop statements
  | '(' id_list ')' OF_kw name {
        $$ := (One_Tree, Make_Procedural_Iterator
                 (Make_Parameters
                    ($2.List, Param_Decl.Default_Param, Null_Optional_Tree,
                     Null_Optional_Tree), $5));
    }
  | '(' parameter_list ')' OF_kw name {
        $$ := (One_Tree, Make_Procedural_Iterator ($2.List, $5));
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
        End_Policies ($1.Source_Pos);
        Remove_After (Policy_Mark, $1.Source_Pos);
        Add_Activation ($2.List, $3.Tree, $1);
        $$ := (One_Tree, Block_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           Block_Body => Then_Statement ($2.List, $3.Tree, $1),
           Check_Label => True));
    }
  ;

parallel_block :
    PARALLEL_kw opt_chunks DO_kw parallel_arms END_kw DO_kw {
        Note_Parallel ($1, Find_Source_Pos ($4.Tree));
        $$ := (One_Tree, Block_Stmt.Make
          (Source_Pos => $1.Source_Pos,
           Block_Body => $4.Tree,
           Check_Label => False));
        if Not_Null ($2.Tree) then
           $$ := (One_Tree, Check_Chunks ($2.Tree, $$.Tree));
        end if;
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
    select_head select_alternatives select_ending END_kw SELECT_kw {
        Check_Select ($1.Source_Pos, $4.Source_Pos);
        $$ := (One_Tree, Make_Select ($1));
        Selects.Delete_Last;
    }
  ;

select_head :
    SELECT_kw {
        Selects.Append (Select_Info'(others => <>));
        $$ := $1;
    }
  ;

select_alternatives :
    select_alternative
  | select_alternatives OR_kw select_alternative
  ;

select_alternative :
    statement_list {
        Add_Select_Alternative (Null_Optional_Tree, $1.List);
    }
  | WHEN_kw expression REFERS_TO statement_list {
        Add_Select_Alternative ($2.Tree, $4.List);
    }
  ;

select_ending : { null; }
  | ELSE_kw statement_list {
        Selects (Selects.Last_Index).Ending := Else_Part;
        Selects (Selects.Last_Index).Ending_Pos := $1.Source_Pos;
        Selects (Selects.Last_Index).Ending_List := $2.List;
    }
  | THEN_kw ABORT_kw statement_list {
        Selects (Selects.Last_Index).Ending := Abortable_Part;
        Selects (Selects.Last_Index).Ending_List := $3.List;
    }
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
        $$ := (One_Tree, Tasking_Attribute ($1.Tree, $3.Tree));
        if Is_Null ($$.Tree) then
           $$ := (One_Tree, Property.Make
             (Operand => Expand_Call ($1.Tree),
              Property_Id =>
                --  All images have the same characters
                (if Lower (Id_Str ($3.Tree)) in
                   "@wide_width" | "@wide_wide_width"
                 then Id_Tree ("@Width", $2.Source_Pos) else $3.Tree),
              Source_Pos => $2.Source_Pos));
           if Lower (Id_Str ($3.Tree)) = "@parallel_reduce" then
              $$ := (One_Tree, Parallel_Reduction ($$.Tree));
              Note_Parallel ($2, $2.Source_Pos);
           end if;
        end if;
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
        Set_Operator_Keys ($3.List);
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
        $$ := (One_Tree, Raise_Expression ($2.Tree, Null_Optional_Tree, $1));
    }
  | RAISE_kw name WITH_kw simple_expression {
        $$ := (One_Tree, Raise_Expression ($2.Tree, $4.Tree, $1));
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
  | NOT_kw primary { $$ := (One_Tree, Negated ($2.Tree)); }
  ;

primary :
    name { $$ := (One_Tree, Expand_Attribute ($1.Tree)); }
  | Integer_Literal { $$ := Token_Id ($1); }
  | Real_Literal { $$ := Token_Id ($1); }
  | NULL_kw {
        $$ := (One_Tree, Id_Tree ("null", $1.Source_Pos));
        Tree_Ptr_Of ($$.Tree).Is_Written := True;
    }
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
            else Make_Attribute ($2.Tree, "Default_Object")),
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
        Check_Iterated ($2.List);
        $$ := (One_Tree, Class_Aggregate ($2.List, $1));
        Tree_Ptr_Of ($$.Tree).Is_Written := True;
    }
  | '(' NULL_kw RECORD_kw ')' {
        $$ := (One_Tree, Class_Aggregate (Lists.Empty_List, $1));
    }
  | '(' expression WITH_kw extension ')' {
        $$ := (One_Tree, Class_Aggregate
          (Extension_Items ("@Extend", $2.Tree, $4.List), $1));
    }
  | '(' expression WITH_kw delta_part ')' {
        $$ := (One_Tree, Class_Aggregate
          (Extension_Items ("@Delta", $2.Tree, $4.List), $1));
    }
  | '(' conditional ')' { $$ := $2; }
  ;

extension :
    assoc_list { $$ := $1; }
  | NULL_kw RECORD_kw { $$ := (One_List, Lists.Empty_List); }
  ;

--  The changes in a delta aggregate
delta_part :
    DELTA_kw assoc_list {
        Check_Delta ($2.List);
        $$ := $2;
    }
  | DELTA_kw NULL_kw RECORD_kw {
        Yyerror
          ("""null record"" is not permitted in a delta aggregate",
           At_Token => $2);
        $$ := (One_List, Lists.Empty_List);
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
        Check_Iterated ($2.List, Is_Bracketed => True);
        $$ := (One_Tree, Invocation.Make
          (Kind => Invocation.Container_Aggregate,
           Prefix => Null_Optional_Tree,
           Operands => $2.List,
           Source_Pos => $1.Source_Pos));
    }
  | '[' expression WITH_kw delta_part ']' {
        $$ := (One_Tree, Invocation.Make
          (Kind => Invocation.Container_Aggregate,
           Prefix => Null_Optional_Tree,
           Operands => Extension_Items ("@Delta", $2.Tree, $4.List),
           Source_Pos => $1.Source_Pos));
    }
  ;

--  The items of a call, conversion, slice, instantiation or aggregate,
--  which cannot be told apart here
assoc_list :
    assoc { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | assoc_list ',' assoc {
        Check_Association ($1.List, $3.Tree, $2.Source_Pos);
        $$ := $1;
        Lists.Append ($$.List, $3.Tree);
    }
  | conditional ',' assoc {
        Complain_Parentheses ($1.Tree);
        Check_Association
          (Lists.Make ((1 => $1.Tree)), $3.Tree, $2.Source_Pos);
        $$ := (One_List, Lists.Make (($1.Tree, $3.Tree)));
    }
  | conditional ',' conditional {
        Complain_Parentheses ($1.Tree);
        Complain_Parentheses ($3.Tree);
        $$ := (One_List, Lists.Make (($1.Tree, $3.Tree)));
    }
  | assoc_list ',' conditional {
        Complain_Parentheses ($3.Tree);
        Check_Association ($1.List, $3.Tree, $2.Source_Pos);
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
          (Key => Join ($1.List),
           Referent => $3.Tree));
    }
  | FOR_kw iterator opt_filter opt_key REFERS_TO assoc_value {
        Check_Not_Procedural ($2.Tree);
        $$ := (One_Tree, For_Loop_Construct.Make
          (Source_Pos => $1.Source_Pos,
           Kind => For_Loop_Construct.Container_Comprehension,
           Iterators => Lists.Make ((1 => $2.Tree)),
           Filter => $3.List,
           Loop_Body =>
             (if Is_Null ($4.Tree) then $6.Tree
              else Reference.Make (Key => $4.Tree, Referent => $6.Tree))));
    }
  | PARALLEL_kw opt_chunks opt_aspects FOR_kw iterator opt_filter opt_key
      REFERS_TO assoc_value {
        --  Only in a value sequence (RM 4.5.10)
        Check_Not_Procedural ($5.Tree);
        Check_Is_Forward ($5.Tree);
        $$ := (One_Tree, For_Loop_Construct.Make
          (Source_Pos => $4.Source_Pos,
           Kind => For_Loop_Construct.Container_Comprehension,
           Iterators => Lists.Make ((1 => $5.Tree)),
           Filter => $6.List,
           Loop_Body =>
             (if Is_Null ($7.Tree) then $9.Tree
              else Reference.Make (Key => $7.Tree, Referent => $9.Tree))));
        Check_Aspects ($3.List, A_Parallel_Loop);
        Make_Parallel_Sequence ($$.Tree, $2.Tree);
        Note_Parallel ($1, $4.Source_Pos, $5.Tree);
    }
  | FOR_kw id IN_kw opt_REVERSE_kw OTHERS_kw REFERS_TO assoc_value {
        --  Check_Delta and Expand_Container_Aggregate reject this
        if $4.Is_Present then
           Yyerror ("""reverse"" is not permitted here", At_Token => $3);
        end if;
        $$ := (One_Tree, For_Loop_Construct.Make
          (Source_Pos => $1.Source_Pos,
           Kind => For_Loop_Construct.Container_Comprehension,
           Iterators => Lists.Make ((1 => Make_Iterator
             ($2.Tree, False, Null_Optional_Tree, Full_Range ($5)))),
           Filter => Lists.Empty_List,
           Loop_Body => $7.Tree));
    }
  | FOR_kw id IN_kw opt_REVERSE_kw choice_list '|' choice
      REFERS_TO assoc_value {
        if $4.Is_Present then
           Yyerror ("""reverse"" is not permitted here", At_Token => $3);
        end if;
        if Is_Others ($5.List) or else Is_Others ($7.Tree) then
           Complain ("""others"" must be the only choice", $6.Source_Pos);
        end if;
        Lists.Append ($5.List, $7.Tree);
        $$ := (One_Tree, For_Loop_Construct.Make
          (Source_Pos => $1.Source_Pos,
           Kind => For_Loop_Construct.Container_Comprehension,
           Iterators => Lists.Make ((1 => Make_Iterator
             ($2.Tree, False, Null_Optional_Tree,
              Join ($5.List)))),
           Filter => Lists.Empty_List,
           Loop_Body => $9.Tree));
    }
  ;

--  The key of an iterated element association in a container aggregate
opt_key : {
        $$ := (One_Tree, Null_Optional_Tree);
    }
  | USE_kw expression { $$ := $2; }
  ;

assoc_value :
    any_expression { $$ := $1; }
  | BOX { $$ := (One_Tree, Full_Range ($1)); }
  ;

choice_list :
    choice { $$ := (One_List, Lists.Make ((1 => $1.Tree))); }
  | choice_list '|' choice {
        if Is_Others ($1.List) or else Is_Others ($3.Tree) then
           Complain ("""others"" must be the only choice", $2.Source_Pos);
        end if;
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
        $$ := (One_Tree, Declare_Expression ($2.List, $4.Tree, $1));
    }
  ;

--  A conditional expression needs parentheses unless it is the only item of a
--  list that has them (RM 4.4 (3.1/5), 4.5.7 (2/3), 4.5.8 (1/5)).  It is
--  accepted here for a better message.
any_expression :
    expression { $$ := $1; }
  | conditional {
        Complain_Parentheses ($1.Tree);
        $$ := $1;
    }
  ;

if_expression :
    IF_kw expression THEN_kw any_expression else_expression {
	$$ := (One_Tree, Conditional.Make
          (Kind => Conditional.If_Expr,
           Source_Pos => $1.Source_Pos,
	   Cond => Condition ($2.Tree),
	   Then_Part => $4.Tree,
	   Else_Part => Else_Or_True ($5.Tree, $1.Source_Pos)));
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
	   Else_Part => Else_Or_True ($5.Tree, $1.Source_Pos)));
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
        Check_Not_Procedural ($3.Tree);
        $$ := (One_Tree, Make_Quantified
          (For_Loop_Construct.Univ_Quantified_Expr, $3.Tree, $4.List,
           $6.Tree, $1));
    }
  | FOR_kw SOME_kw iterator opt_filter REFERS_TO any_expression {
        Check_Not_Procedural ($3.Tree);
        $$ := (One_Tree, Make_Quantified
          (For_Loop_Construct.Existential_Quantified_Expr, $3.Tree, $4.List,
           $6.Tree, $1));
    }
  ;

%%


with Ada_Strict_Tokens, Ada_Strict_Lex_IO, Ada_Strict_Goto;
with Ada_Strict_Shift_Reduce, Ada_Strict_Recovery, Text_IO;

use  Ada_Strict_Tokens, Ada_Strict_Lex_IO, Ada_Strict_Goto;
use  Ada_Strict_Shift_Reduce, Ada_Strict_Recovery, Text_IO;

with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with PSC.Ada_Aspects; use PSC.Ada_Aspects;
with PSC.Ada_Issues;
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
with PSC.Trees.Semantics.Access_Rules;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Preelaboration;
with PSC.Trees.Semantics.Slice_Views;
with PSC.Trees.Semantics.Strict_Ada;

package body Ada_Strict_Parser is

   --  "Identifier" is also the name of a token
   package Identifier renames PSC.Trees.Identifier;

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   Limited_Interfaces : Name_Sets.Set;
   --  The names of all limited interfaces.  Other types can have the same
   --  names; see Adapt_Companion in the semantic phase.

   Operator_Names : Name_Sets.Set;
   --  The operators declared so far in this file

   Has_Boolean_Literals : Boolean := False;
   --  Whether an enumeration type in this file has a literal True or False

   Local_Uses : Lists.List;
   Last_Unit : Optional_Tree;
   --  The name of the last library unit that was added

   procedure Remove_Categories;
   procedure Mark_Categories (Aspects : Lists.List);
   function Unit_Name_Of (Item : Optional_Tree) return Optional_Tree;
   --  Return the name of a library unit
   --  The units in the with clauses of subunits

   type Subunit_Use is record
      Pos : PSC.Source_Positions.Source_Position;
      --  The position of "is" in the body stub, which comes just before the
      --  declarations of the subunit
      Name : Optional_Tree;
   end record;

   package Subunit_Use_Vectors is new Ada.Containers.Vectors
     (Positive, Subunit_Use);

   Subunit_Uses : Subunit_Use_Vectors.Vector;
   --  The packages in the use clauses of the subunits that start here

   package Position_Vectors is new Ada.Containers.Vectors
     (Positive, PSC.Source_Positions.Source_Position,
      PSC.Source_Positions."=");

   Body_Starts : Position_Vectors.Vector;
   --  The positions of "is" in the bodies of tasks and protected units that
   --  are being parsed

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

   package Tree_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Optional_Tree);

   Discriminant_Names : Name_Sets.Set;
   --  Names (in lower case) of the discriminants of the current type

   Variant_Conditions : Tree_Maps.Map;
   --  For each component of the current type that belongs to a variant, the
   --  condition for its presence

   type Variant_Part_Info is record
      Discriminant : Optional_Tree;
      Choices      : Lists.List;
      --  The choices of the variants seen so far
   end record;

   package Variant_Part_Stacks is new Ada.Containers.Vectors
     (Positive, Variant_Part_Info);
   Variant_Parts : Variant_Part_Stacks.Vector;
   --  The variant parts being parsed, innermost last

   package Name_Vectors is new Ada.Containers.Indefinite_Vectors
     (Positive, String);
   Unit_Names : Name_Vectors.Vector;
   --  The names of the task and protected bodies being parsed, the innermost
   --  one last

   Num_Accepts : Natural := 0;
   --  Used to make names

   type Statement_Kind is
     (Other_Stmt, Accept_Stmt, Delay_Stmt, Terminate_Stmt);

   type Statement_Info is record
      Kind   : Statement_Kind := Other_Stmt;
      Tree   : Optional_Tree;
      --  The statement on its own
      Decl   : Optional_Tree;
      --  For an accept statement, the procedure with its body
      Call   : Optional_Tree;
      --  For an accept statement, the call that opens the alternative,
      --  without the number of the alternative
      Expr   : Optional_Tree;
      --  For a delay statement, the duration
   end record;

   package Statement_Vectors is new Ada.Containers.Vectors
     (Positive, Statement_Info);

   type Return_Info is record
      Block      : Optional_Tree;
      --  The block around the return statement
      Name       : Optional_Tree;
      Decls      : Lists.List;
      Statements : Optional_Tree;
      Token      : YYSType;
      Num_Simple : Natural;
      --  The number of elements of Simple_Returns up to the end of it
   end record;

   type Simple_Return is record
      Statement : Optional_Tree;
      Pos       : PSC.Source_Positions.Source_Position;
   end record;

   package Simple_Return_Vectors is new Ada.Containers.Vectors
     (Positive, Simple_Return);
   Simple_Returns : Simple_Return_Vectors.Vector;
   --  The statements "return;" of the current subprogram.  In a function they
   --  are inside an extended return statement.

   package Return_Vectors is new Ada.Containers.Vectors
     (Positive, Return_Info);
   Extended_Returns : Return_Vectors.Vector;
   --  The extended return statements of the current subprogram for which the
   --  return object is not class-wide
   Statements_Seen : Statement_Vectors.Vector;
   --  The accept, delay and terminate statements, which have to be taken
   --  apart if they start an alternative of a select statement

   type Select_Alternative is record
      Guard : Optional_Tree;
      First : Statement_Info;
      Rest  : Lists.List;
   end record;
   package Alternative_Vectors is new Ada.Containers.Vectors
     (Positive, Select_Alternative);

   type Ending_Kind is (No_Ending, Else_Part, Abortable_Part);

   type Select_Info is record
      Alternatives : Alternative_Vectors.Vector;
      Ending       : Ending_Kind := No_Ending;
      Ending_Pos   : PSC.Source_Positions.Source_Position;
      Ending_List  : Lists.List;
   end record;
   package Select_Vectors is new Ada.Containers.Vectors
     (Positive, Select_Info);
   Selects : Select_Vectors.Vector;
   --  The select statements being parsed, the innermost one last

   type Forbidden_Item is record
      What : Ada.Strings.Unbounded.Unbounded_String;
      Pos  : PSC.Source_Positions.Source_Position;
   end record;

   package Forbidden_Vectors is new Ada.Containers.Vectors
     (Positive, Forbidden_Item);
   Forbidden_Items : Forbidden_Vectors.Vector;
   --  The constructs seen in this unit that are illegal in a declare
   --  expression, in the order of the program

   Incomplete_Seen : Boolean := False;
   --  True if there was an incomplete type declaration in this file

   Visible_Items : Lists.List;
   --  The visible part of the last task or protected declaration

   Progenitors : Lists.List;
   --  The names of the interfaces in that declaration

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
      Report (S, Token_Src_Pos (At_Token));
   end Yyerror;

   procedure Complain
     (What : String; Pos : PSC.Source_Positions.Source_Position) is
   --  Report that the program is illegal
   begin
      PSC.Trees.Semantics.Legality_Error (What, Src_Pos => Pos);
   end Complain;

   procedure Not_Yet (What : String; At_Token : YYSType) is
   --  Report a construct that is legal, but that we cannot handle.
   --  The ACATS runner looks for this wording.
   begin
      Yyerror ("Not yet supported: " & What, At_Token => At_Token);
   end Not_Yet;

   -------------- Declare expressions --------------

   procedure Not_In_Declare (What : String; At_Token : YYSType) is
   --  Remember a construct that a declare expression must not contain
   begin
      Forbidden_Items.Append
        ((What => Ada.Strings.Unbounded.To_Unbounded_String (What),
          Pos  =>
            (case At_Token.Kind is
                when One_Tree => Find_Source_Pos (At_Token.Tree),
                when others   => At_Token.Source_Pos)));
   end Not_In_Declare;

   procedure Not_In_Declare (What : String; Names : Lists.List) is
   begin
      if not Lists.Is_Empty (Names) then
         Not_In_Declare (What, (One_Tree, Lists.Nth_Element (Names, 1)));
      end if;
   end Not_In_Declare;

   function Decl_Name (Decl : Optional_Tree) return String;

   function Declare_Expression
     (Decls : Lists.List; Value : Optional_Tree; Token : YYSType)
      return Optional_Tree is
   --  Return the tree for "(declare Decls begin Value)"
      use type PSC.Source_Positions.Line_Number;
      use type PSC.Source_Positions.Column_Number;

      procedure Check (Decl : Optional_Tree) is
      --  Check that Decl declares an object
         Is_Hidden : constant Boolean :=
           Tree_Ptr_Of (Decl).all in Type_Decl.Tree | Module.Tree
             | Operation.Tree
           and then Ada.Strings.Fixed.Index (Decl_Name (Decl), "@") > 0;
      begin
         if Tree_Ptr_Of (Decl).all in Obj_Decl.Tree then
            if Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Is_Var then
               Yyerror
                 ("An object declared in a declare expression must be a "
                  & "constant", At_Token => (One_Tree, Decl));
            end if;
         elsif not Is_Hidden and then Tree_Ptr_Of (Decl).all in
           Type_Decl.Tree | Module.Tree | Operation.Tree
         then
            Yyerror
              ("Only objects can be declared in a declare expression",
               At_Token => (One_Tree, Decl));
         end if;
      end Check;

   begin
      for I in 1 .. Lists.Length (Decls) loop
         if Not_Null (Lists.Nth_Element (Decls, I)) then
            Check (Lists.Nth_Element (Decls, I));
         end if;
      end loop;

      while not Forbidden_Items.Is_Empty loop
         declare
            Item : constant Forbidden_Item := Forbidden_Items.Last_Element;
         begin
            exit when Item.Pos.Line < Token.Source_Pos.Line
              or else (Item.Pos.Line = Token.Source_Pos.Line
                       and then Item.Pos.Col < Token.Source_Pos.Col);
            Yyerror
              ("A declare expression must not contain "
               & Ada.Strings.Unbounded.To_String (Item.What),
               At_Token => (One_Token, Item.Pos, PSC.Strings.Null_U_String));
            Forbidden_Items.Delete_Last;
         end;
      end loop;

      return For_Loop_Construct.Make_Declare
        (Prologue => Decls, Value => Value, Source_Pos => Token.Source_Pos);
   end Declare_Expression;

   -------------- Lists and simple trees --------------

   procedure Add_Contracts (Spec : Optional_Tree; Aspects : Lists.List);

   procedure Declare_Checked_Call
     (Name, Profile : Optional_Tree; Aspects : Lists.List;
      To : in out Lists.List);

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

   procedure Set_Operator_Keys (Items : in out Lists.List) is
   --  In a generic instantiation, a string literal before "=>" is the name
   --  of an operator; elsewhere it is an ordinary string
   begin
      for I in 1 .. Lists.Length (Items) loop
         if Not_Null (Lists.Nth_Element (Items, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all in
             Reference.Tree
         then
            declare
               Item : Reference.Tree renames Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all);
            begin
               Item.Key := As_Operator ((One_Tree, Item.Key)).Tree;
            end;
         end if;
      end loop;
   end Set_Operator_Keys;

   function Attribute (Token : YYSType) return YYSType is
   --  Add an '@' on the front of the attribute name
   begin
      if Lower (PSC.Strings.To_String (Token.Str))
        in "access" | "unchecked_access"
      then
         Not_In_Declare
           ("the attribute " & PSC.Strings.To_String (Token.Str), Token);
      end if;
      return
        (One_Tree, Id_Tree
          ("@" & PSC.Strings.To_String (PSC.Syntax.Canonical_Spelling
             (PSC.Strings.To_String (Token.Str))),
           Token.Source_Pos));
   end Attribute;

   function Expand_Call (Name : Optional_Tree) return Optional_Tree;
   --  Apply Expand_Attribute to the prefix of another name, if it is a call

   function Select_From (Prefix, Selector : YYSType) return YYSType is
     (One_Tree, Selection.Make
        (Prefix => Expand_Call (Prefix.Tree), Selector => Selector.Tree));

   function Else_Or_True
     (Else_Part : Optional_Tree;
      Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
   --  A conditional expression without "else" is True if no condition is,
   --  RM 4.5.7 (20/3)
     (if Not_Null (Else_Part) then Else_Part else Id_Tree ("#True", Pos));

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

   function Negated (Operand : Optional_Tree) return Optional_Tree is
   --  Return "not Operand".  For a literal return the other one, since the
   --  type of the literal is not known from the operator.
     (if Is_Id (Operand) and then Is_Boolean_Literal (Operand)
        and then not Operator_Names.Contains ("""not""")
      then Id_Tree
        ((if Lower (Id_Str (Operand)) = "true" then "False" else "True"),
         Find_Source_Pos (Operand))
      else Unary.Make (Unary.Not_Op, Operand));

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

   procedure Complain_Parentheses (Value : Optional_Tree) is
   --  Report the conditional, quantified or declare expression Value, which
   --  is not in parentheses
   begin
      Complain
        ((if Tree_Ptr_Of (Value).all in For_Loop_Construct.Tree
          then
            (if For_Loop_Construct."="
               (For_Loop_Construct.Tree (Tree_Ptr_Of (Value).all).Kind,
                For_Loop_Construct.Declare_Expr)
             then "a declare expression" else "a quantified expression")
          else "a conditional expression")
         & " must be in parentheses here", Find_Source_Pos (Value));
   end Complain_Parentheses;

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
      if Is_Selected
        and then
          (not Is_Id (Selection.Tree (T).Prefix)
           or else Lower (Id_Str (Selection.Tree (T).Prefix)) /= "standard")
      then
         --  P might declare the operator, but P has perhaps not been parsed
         --  yet.  The second pass handles the call if it is predefined.
         return Null_Optional_Tree;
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
      Remove_Categories;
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
         Last_Unit := Unit_Name_Of (Lists.Nth_Element (Items, I));
         if PSC.Syntax.Echo_Input then
            New_Line;
            Dump_Subtree (Lists.Nth_Element (Items, I));
         end if;
      end loop;
      Start_New_Unit;
   end Add_Units;

   function Local_Use (Names : Lists.List) return Lists.List is
   --  Return a use clause in a declarative part as a declaration, unless it
   --  is a use type clause, for which Names is empty
   begin
      if Lists.Is_Empty (Names) then
         return Lists.Empty_List;
      end if;
      return Result : constant Lists.List :=
        Lists.Make ((1 => Annotation.Make (Names)))
      do
         Annotation.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Result, 1)).all).Is_Use_Clause := True;
      end return;
   end Local_Use;

   function Subunit_Use_Names
     (After : PSC.Source_Positions.Source_Position) return Lists.List is
   --  Return the use clauses in the context clause of the subunit, if any,
   --  whose stub has "is" at After, and remove them from Subunit_Uses
      use type PSC.Source_Positions.Source_Position;
      First : Natural := Subunit_Uses.Last_Index + 1;
      Names : Lists.List;
   begin
      while First > 1 and then Subunit_Uses (First - 1).Pos = After loop
         First := First - 1;
      end loop;
      for I in First .. Subunit_Uses.Last_Index loop
         Lists.Append (Names, Subunit_Uses (I).Name);
      end loop;
      Subunit_Uses.Set_Length (Ada.Containers.Count_Type (First - 1));
      return Names;
   end Subunit_Use_Names;

   procedure Add_Subunit_Uses
     (Decls : in out Lists.List; After : PSC.Source_Positions.Source_Position)
   is
   --  If Decls are those of a subunit, whose stub has "is" at After, then
   --  add the use clauses in the context clause of the subunit in front
      Names : constant Lists.List := Subunit_Use_Names (After);
      Result : Lists.List;
   begin
      if not Lists.Is_Empty (Names) then
         Result := Local_Use (Names);
         Append_List (Result, Decls);
         Decls := Result;
      end if;
   end Add_Subunit_Uses;

   Aspect_Restriction : PSC.Source_Positions.Source_Position :=
     PSC.Source_Positions.Null_Source_Position;
   --  The place of pragma Restrictions (No_Unrecognized_Aspects), RM 13.12.1.
   --  It is valid for its file.

   In_Protected : Boolean := False;
   --  Whether this place is within the declaration of a protected unit

   function Subprogram_Kind return PSC.Ada_Aspects.Entity_Kind is
     (if In_Protected then A_Protected_Subprogram else A_Subprogram);

   Class_Marks : Position_Vectors.Vector;
   --  The places of the aspects given as X'Class; the trees do not have the
   --  'Class

   function Is_Class_Mark (Key : Optional_Tree) return Boolean is
     (Class_Marks.Contains (Find_Source_Pos (Key)));

   procedure Note_Class_Mark (Mark, Class : Optional_Tree) is
   --  The aspect Mark is followed by 'Class
   begin
      if Lower (Id_Str (Class)) /= "class"
        or else Lower (Id_Str (Mark)) not in
          "pre" | "post" | "type_invariant" | "stable_properties"
            | "read" | "write" | "input" | "output"
      then
         Complain ("there is no aspect """ & Id_Str (Mark) & "'"
                   & Id_Str (Class) & """", Find_Source_Pos (Mark));
      end if;
      Class_Marks.Append (Find_Source_Pos (Mark));
   end Note_Class_Mark;

   type Small_Kind is (Ordinary, Decimal, No_Small, Derived, A_Subtype);
   --  What is declared: an ordinary or decimal fixed point type, another
   --  type, a derived type, or a subtype

   type Type_Info is record
      Name : Optional_Tree;
      Def  : Optional_Tree;  --  The definition, if Kind = Ordinary
      Kind : Small_Kind;
      Has_Small : Boolean := False;  --  True if it has been specified
   end record;

   package Type_Info_Vectors is new Ada.Containers.Vectors
     (Positive, Type_Info);
   Type_Infos : Type_Info_Vectors.Vector;
   --  The types and subtypes that have been declared so far

   type Small_Info is record
      Name, Value : Optional_Tree;
   end record;
   No_Return_Names : Lists.List;
   --  The arguments of pragma No_Return, if that has just been seen
   Small_Clause : Small_Info;
   --  The clause "for Name'Small use Value;" that has just been seen, if any
   Formal_Is_Abstract : Boolean := False;
   --  True if the formal subprogram that is being parsed is abstract

   Last_Delta : Optional_Tree;
   --  That of the type definition that has just been seen, if any
   Is_Decimal : Boolean := False;
   --  Whether that is a decimal fixed point type

   Is_Off_Switch_Shown : Boolean := False;
   --  Whether the user has been told how to turn off warnings for aspects

   procedure Warn_About_Aspect
     (S : String; Pos : PSC.Source_Positions.Source_Position) is
   begin
      if not PSC.Ada_Aspects.Warnings_Off then
         PSC.Messages.Put_Warning (S, Src_Pos => Pos);
         if not Is_Off_Switch_Shown then
            Is_Off_Switch_Shown := True;
            PSC.Messages.Put_Message
              ("the flag -no-aspect-warnings turns off this kind of warning",
               Src_Pos => Pos, Message_Kind => "Info");
         end if;
      end if;
   end Warn_About_Aspect;

   function Is_False (Aspect : Optional_Tree) return Boolean is
   --  Return True for "Aspect => False"
     (Is_Id (Reference.Tree (Tree_Ptr_Of (Aspect).all).Referent)
      and then Lower (Id_Str (Reference.Tree
        (Tree_Ptr_Of (Aspect).all).Referent)) in "false" | "#false");

   function Has_No_Definition (Aspect : Optional_Tree) return Boolean is
   --  Return True for an aspect without "=>"; its value is #True at the place
   --  of the name
     (Is_Id (Reference.Tree (Tree_Ptr_Of (Aspect).all).Referent)
      and then Id_Str (Reference.Tree
        (Tree_Ptr_Of (Aspect).all).Referent) = "#True"
      and then PSC.Source_Positions."="
        (Find_Source_Pos (Reference.Tree
           (Tree_Ptr_Of (Aspect).all).Referent),
         Find_Source_Pos (Reference.Tree
           (Tree_Ptr_Of (Aspect).all).Key)));

   procedure Note_Class_Contract (Pos : PSC.Source_Positions.Source_Position);
   --  Pre'Class or Post'Class is given at Pos

   procedure Check_Variadic (Aspects : Lists.List; Spec : Optional_Tree) is
   --  Check a convention C_Variadic_n, RM B.3 (60.16/5).  Spec is the
   --  subprogram or access-to-subprogram type, if it is one.
      Prefix : constant String := "c_variadic";
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Of (Lists.Nth_Element (Aspects, I)));
            Name : constant String :=
              (if Lower (Id_Str (Aspect.Key)) = "convention"
                 and then Is_Id (Aspect.Referent)
               then Id_Str (Aspect.Referent) else "");
            Digits_First : constant Natural :=
              Name'First + Prefix'Length + 1;
            Needed : Natural := 0;
         begin
            if Name'Length < Prefix'Length
              or else Lower (Name (Name'First .. Digits_First - 2)) /= Prefix
            then
               null;
            elsif Name'Length not in Prefix'Length + 2 .. Prefix'Length + 5
              or else Name (Digits_First - 1) /= '_'
              or else (for some C of Name (Digits_First .. Name'Last) =>
                         C not in '0' .. '9')
              or else (Name (Digits_First) = '0'
                       and then Digits_First < Name'Last)
            then
               Complain ("the convention of a variadic function of C must be "
                         & "C_Variadic_n, where n is the number of its fixed "
                         & "parameters", Find_Source_Pos (Aspect.Referent));
            elsif Is_Null (Spec)
              or else Tree_Of (Qualifier.Unqualified_Tree (Spec)) not in
                Operation.Tree
            then
               Complain ("the convention " & Name & " can only be specified "
                         & "for a subprogram or an access-to-subprogram type",
                         Find_Source_Pos (Aspect.Referent));
            else
               Needed := Natural'Value (Name (Digits_First .. Name'Last));
               if Lists.Length (Operation.Tree (Tree_Of
                 (Qualifier.Unqualified_Tree (Spec))).Operation_Inputs) <
                   Needed
               then
                  Complain ("the convention " & Name & " needs at least"
                            & Needed'Image & " parameter"
                            & (if Needed = 1 then "" else "s"),
                            Find_Source_Pos (Aspect.Referent));
               end if;
            end if;
         end;
      end loop;
   end Check_Variadic;

   procedure Check_Aspects
     (Aspects : Lists.List; Kind : PSC.Ada_Aspects.Entity_Kind) is
   --  Report the aspects in the specification for an entity that are not
   --  known, RM 13.1.1 (14, 39)
   begin
      if Kind not in A_Type | A_Subprogram_Access_Type | A_Subprogram
        | A_Protected_Subprogram
      then
         --  The others are checked with their parameters
         Check_Variadic (Aspects, Null_Optional_Tree);
      end if;
      Mark_Categories (Aspects);
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Key : Optional_Tree renames Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key;
            Name : constant String := Id_Str (Key);
            Mark : constant String :=
              (if Lower (Name) = "global'class" then "Global" else Name);
            Pos : constant PSC.Source_Positions.Source_Position :=
              Find_Source_Pos (Key);
         begin
            if Semantics.Globals.Is_In_Library (Pos) then
               null;
            else
               case Status_Of (Mark, Kind) is
                  when Unknown =>
                     if PSC.Strings."=" (Pos.File, Aspect_Restriction.File)
                     then
                        Complain ("No_Unrecognized_Aspects: the aspect """
                                  & Mark & """ is not known" & Hint (Mark),
                                  Pos);
                     else
                        Warn_About_Aspect
                          ("the aspect """ & Mark & """ is not known, so it "
                           & "is ignored" & Hint (Mark), Pos);
                     end if;
                  when No_Effect =>
                     if not Is_False (Lists.Nth_Element (Aspects, I)) then
                        Warn_About_Aspect
                          ("the aspect """ & Mark & """ has no effect yet "
                           & "for " & Image (Kind), Pos);
                     end if;
                  when Not_Supported =>
                     if not Is_False (Lists.Nth_Element (Aspects, I)) then
                        Not_Yet
                          ("the aspect " & Mark, (One_Tree, Key));
                     end if;
                  when Not_Allowed =>
                     Complain ("the aspect """ & Mark & """ cannot be "
                               & "specified for " & Image (Kind), Pos);
                  when Fine =>
                     if Lower (Mark) = "constrained" then
                        PSC.Ada_Issues.Log_Use ("AI22-0148-3", Pos);
                     end if;
                     if Lower (Mark) = "parallel_calls"
                       and then Kind in A_Type | A_Subprogram_Access_Type
                         | A_Task | A_Protected_Unit | A_Formal_Type
                       and then not Is_False (Lists.Nth_Element (Aspects, I))
                     then
                        PSC.Ada_Issues.Log_Use ("AI22-0059-1", Pos);
                     end if;
               end case;
               if Lower (Mark) in "pre" | "post" and then Is_Class_Mark (Key)
                 and then Status_Of (Mark, Kind) /= Not_Allowed
               then
                  if Kind in A_Subprogram then
                     Note_Class_Contract (Pos);
                  else
                     Complain ("the aspect """ & Mark & "'Class"" cannot be "
                               & "specified for " & Image (Kind), Pos);
                  end if;
               end if;
               if Status_Of (Mark, Kind) not in Unknown | Not_Allowed then
                  if Has_No_Definition (Lists.Nth_Element (Aspects, I))
                    and then not Is_Boolean (Mark)
                  then
                     Complain ("the aspect """ & Mark & """ needs a value, "
                               & "since it is not a boolean aspect", Pos);
                  end if;
                  for J in 1 .. I - 1 loop
                     if Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Aspects, J)).all).Key))
                         = Lower (Name)
                       and then Is_Class_Mark (Reference.Tree (Tree_Ptr_Of
                         (Lists.Nth_Element (Aspects, J)).all).Key)
                           = Is_Class_Mark (Key)
                     then
                        Complain ("the aspect """ & Mark
                                  & """ is given twice", Pos);
                        exit;
                     end if;
                  end loop;
               end if;
            end if;
         end;
      end loop;
   end Check_Aspects;

   procedure Check_Contracts
     (Aspects : Lists.List; Name : Optional_Tree; Is_Function : Boolean);

   procedure No_Specific_Contract
     (Aspects : Lists.List; Where : String; Hint : Boolean := True) is
   --  Report the aspects Pre and Post, RM 6.1.1 (9/3)
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Key : Optional_Tree renames Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key;
         begin
            if Lower (Id_Str (Key)) in "pre" | "post"
              and then not Is_Class_Mark (Key)
              and then not Semantics.Globals.Is_In_Library
                (Find_Source_Pos (Key))
            then
               Complain ("the aspect """ & Id_Str (Key) & """ cannot be "
                         & "specified for " & Where
                         & (if Hint then ", only """ & Id_Str (Key)
                            & "'Class""" else ""), Find_Source_Pos (Key));
            end if;
         end;
      end loop;
   end No_Specific_Contract;

   procedure No_Aspects_Here (Aspects : Lists.List) is
   --  Report the aspects before "is", for a declaration where they are only
   --  allowed at the end
   begin
      if not Lists.Is_Empty (Aspects) then
         Complain ("the aspects of this declaration must be given at its end",
                   Find_Source_Pos (Reference.Tree (Tree_Ptr_Of
                     (Lists.Nth_Element (Aspects, 1)).all).Key));
      end if;
   end No_Aspects_Here;

   procedure Check_Clause (Name, Value : Optional_Tree) is
   --  The same for an attribute definition clause, for Name use ...;
      Attr : constant String := Id_Str (Property.Tree
        (Tree_Ptr_Of (Name).all).Property_Id);
      Mark : constant String := Attr (Attr'First + 1 .. Attr'Last);
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
   begin
      if Semantics.Globals.Is_In_Library (Pos) then
         return;
      end if;
      case Status_Of (Mark, A_Clause) is
         when Unknown =>
            Warn_About_Aspect
              ("the attribute """ & Mark & """ in a clause is not known, so "
               & "the clause is ignored" & Hint (Mark), Pos);
         when No_Effect | Not_Supported =>
            Warn_About_Aspect
              ("a clause for the attribute """ & Mark
               & """ has no effect yet", Pos);
         when Not_Allowed | Fine =>
            null;
      end case;
   end Check_Clause;

   procedure Set_Small
     (Info : in out Type_Info; Value : Optional_Tree;
      Pos : PSC.Source_Positions.Source_Position) is
   --  Value is specified as the small of the type, RM 3.5.10 (2)
   begin
      if Info.Has_Small then
         Complain ("""Small"" has already been specified for """
                   & Id_Str (Info.Name) & """", Pos);
         return;
      end if;
      case Info.Kind is
         when Ordinary =>
            Info.Has_Small := True;
            declare
               Params : Lists.List renames
                 Invocation.Tree (Tree_Ptr_Of (Qualified_Name.Tree
                   (Tree_Ptr_Of (Info.Def).all).Prefix).all).Operands;
            begin
               Params := Lists.Make
                 ((Lists.Nth_Element (Params, 1),
                   Lists.Nth_Element (Params, 2), Value));
            end;
         when Decimal =>
            Complain ("""Small"" cannot be specified for a decimal fixed "
                      & "point type", Pos);
         when No_Small =>
            Complain ("""Small"" can only be specified for an ordinary "
                      & "fixed point type", Pos);
         when Derived =>
            Warn_About_Aspect
              ("the aspect ""Small"" has no effect yet for a derived type",
               Pos);
         when A_Subtype =>
            Complain ("""Small"" can only be specified for a type, not for "
                      & "a subtype", Pos);
      end case;
   end Set_Small;

   procedure Set_Small (Name, Value : Optional_Tree; Decls : Lists.List) is
   --  Handle "for Name'Small use Value;", which comes after Decls in the same
   --  declarative part
      Found : Natural := 0;
      --  Index of the innermost type with this name
      Index_In_Decls : Natural := 0;
      --  Index of its declaration in Decls, if it is there

      function Index (Info : Type_Info) return Natural is
      --  Return the index in Decls, or zero
      begin
         for I in 1 .. Lists.Length (Decls) loop
            if Not_Null (Lists.Nth_Element (Decls, I))
              and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
                Type_Decl.Tree
              and then PSC.Source_Positions."="
                (Find_Source_Pos (Type_Decl.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Decls, I)).all).Name),
                 Find_Source_Pos (Info.Name))
            then
               return I;
            end if;
         end loop;
         return 0;
      end Index;

      function With_Numbers (Value : Optional_Tree) return Optional_Tree is
      --  The small becomes part of the type declaration.  So return Value
      --  with the names of constants that are declared between the type and
      --  the clause replaced by their values.
         Result : Optional_Tree := Value;
      begin
         if Is_Id (Value) then
            for I in Index_In_Decls + 1 .. Lists.Length (Decls) loop
               if Not_Null (Lists.Nth_Element (Decls, I))
                 and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
                   Obj_Decl.Tree
               then
                  declare
                     Decl : Obj_Decl.Tree renames Obj_Decl.Tree
                       (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all);
                  begin
                     if Decl.Is_Const and then Not_Null (Decl.Obj_Value)
                       and then Lower
                         (PSC.Strings.To_String (Decl.Name.Str)) =
                           Lower (Id_Str (Value))
                     then
                        return With_Numbers (Copy_Tree (Decl.Obj_Value));
                     end if;
                  end;
               end if;
            end loop;
         elsif Not_Null (Value) then
            for I in 1 .. Num_Operands (Tree_Ptr_Of (Value).all) loop
               Set_Nth_Operand
                 (Tree_Ptr_Of (Result).all, I,
                  With_Numbers (Nth_Operand (Tree_Ptr_Of (Value).all, I)));
            end loop;
         end if;
         return Result;
      end With_Numbers;
   begin
      Small_Clause := (others => <>);
      for I in reverse 1 .. Type_Infos.Last_Index loop
         if Lower (Id_Str (Type_Infos (I).Name)) = Lower (Id_Str (Name))
         then
            Index_In_Decls := Index (Type_Infos (I));
            if Index_In_Decls > 0 then
               Found := I;
               exit;
            elsif Found = 0 then
               --  Perhaps the clause is in the private part of a package, and
               --  the type in its visible part
               Found := I;
            end if;
         end if;
      end loop;
      if Found > 0 then
         Set_Small
           (Type_Infos (Found), With_Numbers (Value), Find_Source_Pos (Name));
      end if;
   end Set_Small;

   function Is_Reached (Pragma_Name : String) return Boolean is
     (Pragma_Name in "import" | "interface" | "export");
   --  Whether ignoring the pragma would change the meaning of the program

   subtype Src_Pos is PSC.Source_Positions.Source_Position;

   function Raise_Expression
     (Excep, Message : Optional_Tree; Token : YYSType) return Optional_Tree;

   function Core_Name
     (Name : String; Pos : PSC.Source_Positions.Source_Position)
      return Optional_Tree;

   type Policy_Info is record
      Aspect     : PSC.Strings.U_String := PSC.Strings.Null_U_String;
      --  In lower case, or null for all assertions
      Is_Ignored : Boolean;
      Pos        : Src_Pos;
   end record;

   package Policy_Vectors is new Ada.Containers.Vectors
     (Positive, Policy_Info);
   Policies : Policy_Vectors.Vector;
   --  The pragmas Assertion_Policy of the regions that surround this place

   function Is_Ignored
     (Aspect : String; Pos : PSC.Source_Positions.Source_Position)
      return Boolean is
   --  Return True if the assertions of this kind are not checked at Pos,
   --  which is the current place, RM 11.4.2 (10)
   begin
      for P of reverse Policies loop
         if PSC.Strings."=" (P.Aspect, PSC.Strings.Null_U_String)
           or else PSC.Strings.To_String (P.Aspect) = Aspect
         then
            return P.Is_Ignored;
         end if;
      end loop;
      return PSC.Ada_Aspects.Ignore_Assertions
        and then not Semantics.Globals.Is_In_Library (Pos);
   end Is_Ignored;

   function Unless_Ignored
     (Aspect : String; Value : Optional_Tree) return Optional_Tree is
   --  Return Value, or an expression that does not evaluate it
     (if not Is_Ignored (Aspect, Find_Source_Pos (Value)) then Value
      else Binary.Make
        (Operator => Binary.Or_Else_Op,
         Left_Operand => Id_Tree ("#True", Find_Source_Pos (Value)),
         Right_Operand => Value,
         Source_Pos => Find_Source_Pos (Value)));

   procedure Set_Policies (Name : YYSType; Args : Lists.List) is
   --  Handle pragma Assertion_Policy
      Aspect : PSC.Strings.U_String := PSC.Strings.Null_U_String;
      Policy : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Args) loop
         Policy := Lists.Nth_Element (Args, I);
         if Tree_Ptr_Of (Policy).all in Reference.Tree then
            Aspect := PSC.Strings.String_Lookup (Lower (Subtree_Image
              (Reference.Tree (Tree_Ptr_Of (Policy).all).Key)));
            Policy := Reference.Tree (Tree_Ptr_Of (Policy).all).Referent;
         end if;
         if Lower (Subtree_Image (Policy)) not in "check" | "ignore" then
            Complain ("the assertion policy must be Check or Ignore",
                      Find_Source_Pos (Policy));
         else
            Policies.Append
              ((Aspect, Lower (Subtree_Image (Policy)) = "ignore",
                Find_Source_Pos (Name.Tree)));
         end if;
      end loop;
   end Set_Policies;

   --  Pragma Conflict_Check_Policy (RM 9.10.1)

   subtype Conflict_Policy is PSC.Trees.Semantics.Globals.Conflict_Policy;

   type Conflict_Policy_Info is record
      Policy : Conflict_Policy;
      Pos    : Src_Pos;
   end record;

   package Conflict_Policy_Vectors is new Ada.Containers.Vectors
     (Positive, Conflict_Policy_Info);
   Conflict_Policies : Conflict_Policy_Vectors.Vector;
   --  The pragmas of the regions that surround this place

   function Policy_Here return Conflict_Policy is
     (if Conflict_Policies.Is_Empty then (others => <>)
      else Conflict_Policies.Last_Element.Policy);

   Last_Conflict_Policy : Src_Pos :=
     PSC.Source_Positions.Null_Source_Position;
   --  The last pragma that has been seen

   Policy_Place : constant String :=
     "pragma Conflict_Check_Policy is only allowed in a declarative part, a "
     & "package specification, or as a configuration pragma";

   procedure Not_Here_Policy is
   --  Report the pragma if the statement that has just been seen is one
      use type Src_Pos;
   begin
      if Last_Conflict_Policy /= PSC.Source_Positions.Null_Source_Position
      then
         Complain (Policy_Place, Last_Conflict_Policy);
         Last_Conflict_Policy := PSC.Source_Positions.Null_Source_Position;
      end if;
   end Not_Here_Policy;

   procedure Set_Conflict_Policy (Name : YYSType; Args : Lists.List) is
      use PSC.Trees.Semantics.Globals;
      Pos    : constant Src_Pos := Find_Source_Pos (Name.Tree);
      Result : Conflict_Policy;
      Has_Parallel, Has_Tasking, Has_Both : Boolean := False;
      Is_Wrong : Boolean := False;
   begin
      for I in 1 .. Lists.Length (Args) loop
         declare
            Arg : constant Optional_Tree := Lists.Nth_Element (Args, I);
            Str : constant String := Lower (Subtree_Image (Arg));
            Checks : constant Conflict_Checks :=
              (if Str'Length > 4 and then Str (Str'First .. Str'First + 3)
                    = "all_" then All_Conflicts
               elsif Str'Length > 6 and then Str (Str'First .. Str'First + 5)
                    = "known_" then Known_Conflicts
               else No_Conflicts);
         begin
            if Str in "no_parallel_conflict_checks"
              | "known_parallel_conflict_checks"
              | "all_parallel_conflict_checks"
            then
               Is_Wrong := Is_Wrong or else Has_Parallel;
               Has_Parallel := True;
               Result.In_Parallel := Checks;
            elsif Str in "no_tasking_conflict_checks"
              | "known_tasking_conflict_checks"
              | "all_tasking_conflict_checks"
            then
               Is_Wrong := Is_Wrong or else Has_Tasking;
               Has_Tasking := True;
               Result.In_Tasks := Checks;
            elsif Str in "no_conflict_checks" | "known_conflict_checks"
              | "all_conflict_checks"
            then
               Has_Both := True;
               Result := (Checks, Checks);
            else
               Complain ("This is not the name of a conflict check policy",
                         Find_Source_Pos (Arg));
               return;
            end if;
         end;
      end loop;
      if Is_Wrong or else Lists.Length (Args) not in 1 .. 2
        or else (if Lists.Length (Args) = 1 then not Has_Both
                 else Has_Both or else not (Has_Parallel and Has_Tasking))
      then
         Complain
           ("The conflict check policy must be one for all checks, or one for "
            & "Parallel and one for Tasking", Pos);
      end if;
      Conflict_Policies.Append ((Result, Pos));
      Last_Conflict_Policy := Pos;
   end Set_Conflict_Policy;

   function Aspect_Entities (Name : Optional_Tree; Aspects : Lists.List)
     return Lists.List;

   function Constrained_Value (Aspects : Lists.List) return Optional_Tree is
   --  Return the value given for the aspect Constrained, or a null tree
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) = "constrained" then
               return Copy_Tree (Aspect.Referent);
            end if;
         end;
      end loop;
      return Null_Optional_Tree;
   end Constrained_Value;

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
         if Lists.Length (Args) = 1 then
            return Lists.Make ((1 => Annotation.Make
              (Annotations => Lists.Make
                 ((1 => Unless_Ignored ("assert", Arg (1)))),
               Label => Name.Tree)));
         end if;
         --  The message is only evaluated if the check fails
         return Lists.Make ((1 => Annotation.Make
           (Annotations => Lists.Make
              ((1 => Unless_Ignored
                 ("assert",
                  Binary.Make
                    (Operator => Binary.Or_Else_Op,
                     Left_Operand => Arg (1),
                     Right_Operand => Raise_Expression
                       (Qualified_Name.Make
                          (Prefix => Core_Name
                             ("Exceptions", Find_Source_Pos (Name.Tree)),
                           Id => Id_Tree
                             ("Assertion_Error", Find_Source_Pos (Name.Tree))),
                        Arg (2),
                        (One_Token, Source_Pos => Find_Source_Pos (Name.Tree),
                         Str => PSC.Strings.Null_U_String)),
                     Source_Pos => Find_Source_Pos (Arg (1)))))),
            Label => Name.Tree)));
      elsif Str = "no_return" then
         No_Return_Names := Args;
      elsif Str = "preelaborable_initialization"
        and then Lists.Length (Args) = 1 and then Is_Id (Arg (1))
      then
         return Aspect_Entities
           (Arg (1), Lists.Make ((1 => Reference.Make
              (Key => Name.Tree,
               Referent => Id_Tree ("#True", Find_Source_Pos (Name.Tree))))));
      elsif Str = "assertion_policy" then
         Set_Policies (Name, Args);
      elsif Str = "conflict_check_policy" then
         Set_Conflict_Policy (Name, Args);
      elsif Str = "restrictions" then
         for I in 1 .. Lists.Length (Args) loop
            if Lower (Subtree_Image (Lists.Nth_Element (Args, I))) =
              "no_unrecognized_aspects"
            then
               Aspect_Restriction := Find_Source_Pos (Name.Tree);
            end if;
         end loop;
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

   Not_For_Global : constant String :=
     "The aspect Global is only for subprograms, entries, tasks, protected "
     & "units, access-to-subprogram types and library packages";

   function Task_Number_Function
     (Mark : Optional_Tree; Is_Abstract : Boolean) return Optional_Tree;

   function Semantic_Aspects (Aspects : Lists.List) return Lists.List;
   function Unit_Aspects
     (Aspects : Lists.List; Global, Nonblocking : Boolean := True)
      return Lists.List;
   function Assertions_Of (Aspects : Lists.List) return Lists.List;
   function Preelab_Aspects (Aspects : Lists.List) return Lists.List;
   function Formal_Aspects (Aspects : Lists.List) return Lists.List;
   function Aspect_Definition (Aspects : Lists.List; Mark : String)
     return Optional_Tree;

   function Is_Operation (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Operation.Tree);

   function Is_Subprogram_Type (Mark : Optional_Tree) return Boolean is
     (Not_Null (Mark)
      and then Is_Operation (Qualifier.Unqualified_Tree (Mark)));
   --  Return True for an anonymous access-to-subprogram type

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

   function Ordinary_Type
     (Its_Delta : Optional_Tree; Token : YYSType) return Optional_Tree is
   --  Return Fixeds (Delta, 0, Small).Fixed for an ordinary fixed point type,
   --  with the small that it has if none is specified; see Set_Small
      Pos : constant PSC.Source_Positions.Source_Position :=
        Token.Source_Pos;
   begin
      return Qualified_Name.Make
        (Prefix => Module_Instance
           ("Fixeds", Lists.Make
              ((Its_Delta, Id_Tree ("0", Pos),
                Invocation.Make
                  (Kind => Invocation.Operation_Call,
                   Prefix => Qualified_Name.Make
                     (Prefix => Core_Name ("Univ_Real", Pos),
                      Id => Id_Tree ("""binary_small""", Pos)),
                   Operands => Lists.Make ((1 => Copy_Tree (Its_Delta))),
                   Source_Pos => Pos))), Pos),
         Id => Id_Tree ("Fixed", Pos));
   end Ordinary_Type;

   procedure Note_Type
     (Name : Optional_Tree; Def : YYSType; Kind : Small_Kind;
      Aspects : Lists.List) is
   --  Remember the declaration of a type or subtype.  If the aspect Small is
   --  specified, then make it the small of the type.
      Info : Type_Info :=
        (Name => Name, Kind => Kind,
         Def => (if Kind = Ordinary then Def.Def_Tree
                 else Null_Optional_Tree), others => <>);
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) = "small"
              and then not Info.Has_Small
            then
               Set_Small
                 (Info, Aspect.Referent, Find_Source_Pos (Aspect.Key));
            end if;
         end;
      end loop;
      Type_Infos.Append (Info);
   end Note_Type;

   function Decimal_Type
     (Its_Delta, Its_Digits : Optional_Tree; Token : YYSType)
      return Optional_Tree is
     (Qualified_Name.Make
        (Prefix => Module_Instance
           ("Fixeds", Lists.Make ((Its_Delta, Its_Digits)), Token.Source_Pos),
         Id => Id_Tree ("Fixed", Token.Source_Pos)));

   function Decimal_Range
     (Its_Delta, Its_Digits : Optional_Tree; Token : YYSType)
      return Optional_Tree is
   --  Return the range -(10**Digits - 1)*Delta .. (10**Digits - 1)*Delta
      Pos : constant PSC.Source_Positions.Source_Position :=
        Token.Source_Pos;

      function Largest return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Qualified_Name.Make
              (Prefix => Core_Name ("Univ_Real", Pos),
               Id => Id_Tree ("""largest_decimal""", Pos)),
            Operands => Lists.Make
              ((Copy_Tree (Its_Delta), Copy_Tree (Its_Digits))),
            Source_Pos => Pos));
   begin
      return Binary.Make
        (Binary.Closed_Interval_Op,
         Unary.Make (Operator => Unary.Minus_Op, Operand => Largest),
         Largest, Source_Pos => Pos);
   end Decimal_Range;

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

   function Tasking_Name
     (Name : String; Pos : PSC.Source_Positions.Source_Position)
      return Optional_Tree is
   --  Return A2X.Core.Tasking.Name
     (Qualified_Name.Make
        (Prefix => Core_Name ("Tasking", Pos), Id => Id_Tree (Name, Pos)));

   function Tasking_Call
     (Name : String; Operands : Lists.List;
      Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Tasking_Name (Name, Pos),
         Operands => Operands,
         Source_Pos => Pos));

   function Qualified (Mark, Value : Optional_Tree) return Optional_Tree is
   --  Return Mark'(Value)
     (Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Mark,
         Operands => Lists.Make ((1 => Value)),
         Source_Pos => Find_Source_Pos (Value)));

   function Not_Null_Type (Item : YYSType) return Optional_Tree is
     (Qualifier.Qualify
        (Qualifiers => (Qualifier.Is_Not_Null => True, others => False),
         Operand => Item.Tree));

   function New_Type (Name, Definition : Optional_Tree)
     return Optional_Tree is
     (Type_Decl.Make
        (Name => Name,
         Is_New_Type => True,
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
      elsif Not_Null (Indication)
        and then Tree_Ptr_Of (Indication).all in Invocation.Tree
        and then Invocation."="
          (Invocation.Tree (Tree_Ptr_Of (Indication).all).Kind,
           Invocation.General_Invocation)
      then Copy_Tree
        (Invocation.Tree (Tree_Ptr_Of (Indication).all).Prefix)
      else Indication);

   function Hidden (Name : Optional_Tree; Suffix : String)
     return Optional_Tree is
   --  Return the name of an entity that belongs to the type Name.
   --  See psc-trees-semantics-strict_ada.ads for these.
     (Id_Tree (Id_Str (Name) & "@" & Suffix, Find_Source_Pos (Name)));

   function Has_Attribute_Of (Name, Value : Optional_Tree) return Boolean is
   --  Return True if Value, the aspect Default_Value of the scalar type Name,
   --  has an attribute of that type, as permitted by AI22-0036-1
      Text : constant String := " " & Lower (Subtree_Image (Value)) & " ";
      Mark : constant String := Lower (Id_Str (Name));
      At_Mark : Natural := Ada.Strings.Fixed.Index (Text, Mark);
      Next    : Positive;
   begin
      while At_Mark > 0 loop
         Next := At_Mark + Mark'Length;
         if Text (Next) in ''' | '#'
           and then Text (Next + 1) in 'a' .. 'z' | '@'
           and then Text (At_Mark - 1) not in 'a' .. 'z' | '0' .. '9' | '_'
             | '.'
         then
            return True;
         end if;
         At_Mark := Ada.Strings.Fixed.Index (Text, Mark, From => Next);
      end loop;
      return False;
   end Has_Attribute_Of;

   Last_Base_Mark : Tree_Ptr;
   --  The latest T that was made from T'Base by Subtype_Mark

   function Base_Mark (Name : Optional_Tree) return Optional_Tree is
   --  Return the name of the unconstrained subtype of the type of Name,
   --  T@Base.  Symbols.Lookup_In_Region finds it for any subtype T.
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
   begin
      if T in Identifier.Tree then
         return Hidden (Name, "Base");
      elsif T in Selection.Tree then
         return Selection.Make
           (Prefix => Selection.Tree (T).Prefix,
            Selector => Hidden (Selection.Tree (T).Selector, "Base"));
      else
         return Name;
      end if;
   end Base_Mark;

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
               return Result : constant Optional_Tree :=
                 Base_Mark (Prop.Operand)
               do
                  Last_Base_Mark := Tree_Ptr_Of (Result);
               end return;
            else
               Yyerror ("Only T'Class and T'Base are permitted as " &
                   "subtype marks",
                 At_Token => Name);
            end if;
         end;
      end if;
      return Name.Tree;
   end Subtype_Mark;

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

   function Default_Of (Indication : Optional_Tree) return Optional_Tree is
   --  Return the default initial value of a component
     (if Tree_Ptr_Of (Indication).all in Operation.Tree
        or else
          (Tree_Ptr_Of (Indication).all in Qualified_Name.Tree
           and then Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Indication).all).Prefix).all in Invocation.Tree)
      then Id_Tree ("null", Find_Source_Pos (Indication))
        --  An anonymous access type; see Access_To
      else Make_Attribute (Indication, "Default"));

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
         --  A conversion T'Base (X)
         Invocation.Tree (T).Prefix :=
           Base_Mark (Property.Tree (Tree_Ptr_Of (Prop).all).Operand);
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
         procedure Resolve_Base (Attribute : Optional_Tree) is
         --  Replace T'Base'First by T'Base_First, also as the prefix of
         --  another attribute, such as T'Base'First'Image.  All other
         --  attributes that are defined for T'Base are the same as for T.
         begin
            if Tree_Ptr_Of (Attribute).all not in Property.Tree
              or else Is_Null
                (Property.Tree (Tree_Ptr_Of (Attribute).all).Operand)
            then
               return;
            end if;
            declare
               Outer : Property.Tree renames
                 Property.Tree (Tree_Ptr_Of (Attribute).all);
               Attr : constant String := Lower (Id_Str (Outer.Property_Id));
            begin
               if Tree_Ptr_Of (Outer.Operand).all in Property.Tree
                 and then Lower (Id_Str (Property.Tree
                   (Tree_Ptr_Of (Outer.Operand).all).Property_Id)) = "@base"
               then
                  Outer.Operand :=
                    Property.Tree (Tree_Ptr_Of (Outer.Operand).all).Operand;
                  if Attr = "@first" then
                     Outer.Property_Id := Id_Tree ("@Base_First", Pos);
                  elsif Attr = "@last" then
                     Outer.Property_Id := Id_Tree ("@Base_Last", Pos);
                  elsif Attr = "@width" then
                     Outer.Property_Id := Id_Tree ("@Base_Width", Pos);
                  elsif Attr = "@nonblocking" then
                     Outer.Operand := Base_Mark (Outer.Operand);
                  end if;
               else
                  Resolve_Base (Outer.Operand);
               end if;
            end;
         end Resolve_Base;
      begin
         Resolve_Base (Prop);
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
            --  See Task_Identity in the semantic phase for a task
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
            if Attr = "@unrestricted_access" then
               Semantics.Access_Rules.Note_Unrestricted_Access
                 (Property.Tree (Tree_Ptr_Of (Prop).all).Operand);
            else
               Semantics.Access_Rules.Note_Attribute
                 (Property.Tree (Tree_Ptr_Of (Prop).all).Operand);
            end if;
            return Internal_Call
              ("access_to", Property.Tree (Tree_Ptr_Of (Prop).all).Operand,
               Pos);
         elsif Attr in "@value" | "@wide_value" | "@wide_wide_value"
           and then Lists.Length (Args) = 1
         then
            Property.Tree (Tree_Ptr_Of (Prop).all).Property_Id :=
              Id_Tree ("@Value", Pos);
            return Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Prop,
               Operands => Lists.Make ((1 => Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Qualified_Name.Make
                    (Prefix => Id_Tree ("Standard", Pos),
                     Id => Id_Tree
                       ((if Attr = "@value" then """value_arg"""
                         elsif Attr = "@wide_value" then """wide_value_arg"""
                         else """wide_wide_value_arg"""), Pos)),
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
   --  T (S), where S is a subtype, is left for the semantic phase.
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

   function Is_Composite_Constraint (Indication : Optional_Tree)
     return Boolean is
   --  Return True for T (...), with an index or discriminant constraint
     (Not_Null (Indication)
      and then Tree_Ptr_Of (Indication).all in Invocation.Tree
      and then Invocation."="
        (Invocation.Tree (Tree_Ptr_Of (Indication).all).Kind,
         Invocation.General_Invocation));

   function Constraint_Of (Indication : Optional_Tree)
     return Optional_Tree is
   --  Return the constraint, or a null tree if there is none
     (if Is_Composite_Constraint (Indication) then Indication
      elsif Not_Null (Indication)
        and then Tree_Ptr_Of (Indication).all in Reference.Tree
      then Reference.Tree (Tree_Ptr_Of (Indication).all).Referent
      else Null_Optional_Tree);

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

   procedure Declare_Constrained
     (Name : Optional_Tree; Aspects : Lists.List; To : in out Lists.List) is
   --  If the aspect Constrained is given for the subtype Name, then declare
   --  Name@Is_Constrained.  The semantic phase evaluates it.
      Value : constant Optional_Tree := Constrained_Value (Aspects);
      Pos   : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
   begin
      if Not_Null (Value) then
         Declare_Constant
           (Hidden (Name, "Is_Constrained"),
            Selection.Make
              (Prefix => Id_Tree ("Standard", Pos),
               Selector => Id_Tree ("Boolean", Pos)),
            Id_Tree ("#True", Pos), To);
         Obj_Decl.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (To, Lists.Length (To))).all)
             .Constrained_Aspect := Value;
      end if;
   end Declare_Constrained;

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

      function Prefix_Of (Bound : Optional_Tree) return Optional_Tree is
      --  Return X for X'First or X'First (N), else null
        (if Is_Null (Bound) then Bound
         elsif Tree_Ptr_Of (Bound).all in Property.Tree
         then Property.Tree (Tree_Ptr_Of (Bound).all).Operand
         elsif Tree_Ptr_Of (Bound).all in Invocation.Tree
           and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Bound).all).Prefix)
           and then Tree_Ptr_Of (Invocation.Tree
             (Tree_Ptr_Of (Bound).all).Prefix).all in Property.Tree
         then Prefix_Of (Invocation.Tree (Tree_Ptr_Of (Bound).all).Prefix)
         else Null_Optional_Tree);

      function Might_Call (Prefix : Optional_Tree) return Boolean is
      --  Return False for a null tree and an attribute
        (Not_Null (Prefix)
         and then Tree_Ptr_Of (Prefix).all in
           Invocation.Tree | Identifier.Tree | Selection.Tree);
   begin
      if Is_Range (Rng) and then Not_Null (Its_Type)
        and then Might_Call (Prefix_Of (Low_Bound (Rng)))
        and then Might_Call (Prefix_Of (High_Bound (Rng)))
        and then PSC.Source_Positions."="
          (Find_Source_Pos (Prefix_Of (Low_Bound (Rng))),
           Find_Source_Pos (Prefix_Of (High_Bound (Rng))))
      then
         --  X'Range.  If X has a function call, then the constant for the
         --  lower bound assigns the upper bound to this variable, so that X
         --  is evaluated once; see Strict_Ada.Evaluate_Range_Once.
         Lists.Append (To, Obj_Decl.Make
           (Name => Identifier.Tree
              (Tree_Of (Hidden (Name, "High" & Suffix))),
            Is_Var => True,
            Is_Const => False,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Base_Mark (Copy_Tree (Its_Type)),
            Obj_Value => Null_Optional_Tree));
      end if;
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

   procedure Declare_Fits (Name : Optional_Tree; To : in out Lists.List);

   procedure Declare_Predicates
     (Name : Optional_Tree; Aspects : Lists.List; To : in out Lists.List);
   --  Declare the functions that check the predicates in Aspects, if any,
   --  of the type or subtype Name

   type Type_View is (Partial_View, Full_View, Interface_View);

   procedure Declare_Invariants
     (Name : Optional_Tree; Aspects : Lists.List; View : Type_View;
      Is_Tagged, Is_Extension, Is_Abstract, Has_Unknown : Boolean;
      To : in out Lists.List);
   --  Declare the functions that check the type invariants in Aspects, if
   --  any, of the type Name

   procedure Declare_Formal_Condition
     (Name : Optional_Tree; Aspects : Lists.List;
      Is_Allowed, Has_Unknown : Boolean; To : Optional_Tree);
   --  Declare the functions that check the Default_Initial_Condition of the
   --  formal type Name, if any.  To is its declaration made by Formal_Type.
   --  Is_Allowed is False if it is not a private or derived type.

   procedure Declare_Subtype
     (Name, Indication : Optional_Tree; To : in out Lists.List;
      Aspects : Lists.List := Lists.Empty_List) is
   --  Declare a subtype, and its bounds if it has a constraint
      Mark : constant Optional_Tree := Mark_Of (Indication);
   begin
      if Is_Index_Constraint (Indication) then
         Declare_Index_Bounds (Name, Indication, To);
      elsif Is_Composite_Constraint (Indication) then
         --  Name@Constraint is an object that satisfies the constraint
         Declare_Constant
           (Hidden (Name, "Constraint"), Mark,
            Make_Attribute (Indication, "Constraint"), To);
      else
         if Last_Base_Mark /= null and then Tree_Ptr_Of (Mark) = Last_Base_Mark
         then
            --  The bounds don't have to be in the range of Mark
            Declare_Alias (Hidden (Name, "Of_Base"), Mark, To);
         end if;
         Declare_Bounds
           (Name, Mark, Constraint_Of (Indication), "", To);
      end if;
      Declare_Alias (Name, Mark, To);
      Annotation.Add_Annotation
        (Lists.Nth_Element (To, Lists.Length (To)), Aspects);
      if Is_Composite_Constraint (Indication) then
         Declare_Fits (Name, To);
      end if;
      Declare_Constrained (Name, Aspects, To);
      Declare_Predicates (Name, Aspects, To);
   end Declare_Subtype;

   function Named_Subtype (Indication : Optional_Tree)
     return Optional_Tree is
   --  If Indication has a constraint, or is an anonymous
   --  access-to-subprogram type, then declare a subtype in Pending and return
   --  its name.  Otherwise return Indication.
      Name : Optional_Tree;
   begin
      if Is_Null (Constraint_Of (Indication))
        and then not Is_Subprogram_Type (Indication)
      then
         return Indication;
      end if;
      Num_Named := Num_Named + 1;
      Name := Id_Tree
        (Suffixed ("anonymous@subtype", Num_Named),
         Find_Source_Pos (Indication));
      if Is_Subprogram_Type (Indication) then
         Declare_Alias
           (Name, Qualifier.Unqualified_Tree (Indication), Pending);
         if Qualifier.Qualifiers (Indication) (Qualifier.Is_Not_Null) then
            return Not_Null_Type ((One_Tree, Copy_Tree (Name)));
         end if;
      else
         Declare_Subtype (Name, Indication, Pending);
      end if;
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
      Qualified_Name.Tree (Tree_Ptr_Of (Type_Decl.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (To, Lists.Length (To))).all).Type_Definition).all)
          .Is_Aliased := Def.Def_Flags.Is_Aliased;
   end Declare_Array;


   function Depends_On_Discriminant (OT : Optional_Tree) return Boolean;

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
      elsif In_Protected
        and then Depends_On_Discriminant (Constraint_Of (Obj_Type.Tree))
      then
         --  A component of a protected unit; see Declare_Concurrent
         Mark := Obj_Type.Tree;
      elsif Not_Null (Constraint_Of (Obj_Type.Tree)) then
         Mark := Hidden (Name, "Type");
         Declare_Subtype (Mark, Obj_Type.Tree, Result);
      elsif Is_Subprogram_Type (Obj_Type.Tree) then
         Mark := Hidden (Name, "Type");
         Declare_Alias
           (Mark, Qualifier.Unqualified_Tree (Obj_Type.Tree), Result);
         if Qualifier.Qualifiers (Obj_Type.Tree) (Qualifier.Is_Not_Null) then
            Mark := Not_Null_Type ((One_Tree, Mark));
         end if;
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
      if T in Invocation.Tree
        and then not Is_Slice (LHS)
        and then Not_Null (Invocation.Tree (T).Prefix)
        and then Is_Slice (Invocation.Tree (T).Prefix)
        and then Tree_Of (Invocation.Tree
          (Tree_Of (Invocation.Tree (T).Prefix)).Prefix) in
            Identifier.Tree | Selection.Tree
      then
         null;  --  See Semantics.Slice_Views.Expand
      elsif T in Invocation.Tree then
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
      return Result : constant Optional_Tree := Assign_Stmt.Make
        (Assign_Operator => Assign_Stmt.Assign_Op,
         LHS => LHS,
         RHS => RHS)
      do
         Tree_Ptr_Of (Result).Is_Written := True;
      end return;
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
      Param_Type, Default : Optional_Tree;
      Aspects : Lists.List := Lists.Empty_List) return Lists.List is
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Names) loop
         Lists.Append (Result, Make_Parameter
           (Lists.Nth_Element (Names, I), Kind,
            Copy_If_Not_First (Param_Type, I),
            Copy_If_Not_First (Default, I)));
         Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all)
           .Constrained_Aspect := Constrained_Value (Aspects);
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

   function Make_Components
     (Names : Lists.List; Comp_Type, Value : Optional_Tree;
      Aspects : Lists.List) return Lists.List;

   function Component_Name (Comp : Optional_Tree) return String;

   function Module_Type
     (Name : Optional_Tree; Discriminants : YYSType; Flags : Flag_Set;
      Category : Module.Category_Enum; Is_Private : Boolean;
      Parent : Optional_Tree; Components : Lists.List;
      Interfaces : Lists.List := Lists.Empty_List)
      return Optional_Tree is
   --  Return the declaration of a record or private type or an extension.
   --  The type is represented as an instance of a module of its own.
      Exports : Lists.List;
      Unit : Optional_Tree;
   begin
      --  A discriminant is a component, and comes first
      if Discriminants.Kind = One_List then
         for I in 1 .. Lists.Length (Discriminants.List) loop
            declare
               Param : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Discriminants.List, I)).all);
            begin
               Append_List (Exports, Make_Components
                 (Lists.Make ((1 => Copy_Tree (Param.Name))),
                  Copy_Tree (Param.Param_Type), Null_Optional_Tree,
                  Lists.Empty_List));
            end;
         end loop;
      end if;
      for I in 1 .. Lists.Length (Components) loop
         declare
            Comp : constant Optional_Tree := Lists.Nth_Element (Components, I);
            Name : constant String := Component_Name (Comp);
            Decl : Optional_Tree := Comp;
         begin
            if Name /= "" and then
              (Variant_Conditions.Contains (Name)
               or else not Discriminant_Names.Is_Empty)
            then
               --  Its default is in T@Init, where the discriminants are
               --  known.  The components of the other variants can be left
               --  out of an aggregate.
               Decl := Copy_Tree (Comp);
               Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Obj_Value :=
                 (if Variant_Conditions.Contains (Name)
                  then Id_Tree ("null", Find_Source_Pos (Comp))
                  else Null_Optional_Tree);
               if Variant_Conditions.Contains (Name) then
                  Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Presence :=
                    Copy_Tree (Variant_Conditions (Name));
               end if;
            end if;
            Lists.Append (Exports, Decl);
         end;
      end loop;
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
      Unit := Module.Make
           (Name => Name,
            Add_On_Label => Lists.Empty_List,
            Is_Interface => True,
            Is_Abstract => Flags.Is_Abstract,
            Is_Private => Is_Private,
            Is_Concurrent => False,
            --  Not even for a synchronized interface, since that is for the
            --  concurrent types of ParaSail, which are locked by each call
            Is_Limited => Is_Private and Flags.Is_Limited,
            --  The engine passes unassignable objects by value, even when
            --  they are small, and within its package a limited private
            --  type might well be assignable.  Only the full declaration
            --  gets there (see Complete_Private_Types).
            Has_Formals => False,
            Treat_As_Type => True,
            Module_Formals => Lists.Empty_List,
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
              Flags.Is_Tagged or Flags.Is_Abstract or Not_Null (Parent));
      Module.Tree (Tree_Ptr_Of (Unit).all).Category := Category;
      return New_Type (Name, Invocation.Make
        (Kind => Invocation.Module_Instantiation,
         Prefix => Unit,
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

   function Copy_List (List : Lists.List) return Lists.List is
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (List) loop
         Lists.Append (Result, Copy_Tree (Lists.Nth_Element (List, I)));
      end loop;
      return Result;
   end Copy_List;

   function Require (Value : Optional_Tree) return Optional_Tree is
   --  Return a Boolean expression that raises Constraint_Error if Value is
   --  not True
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Value);

      function Its_Type return Optional_Tree is
        (Selection.Make
           (Prefix => Id_Tree ("Standard", Pos),
            Selector => Id_Tree ("Boolean", Pos)));

      function Its_True return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Its_Type,
            Operands => Lists.Make ((1 => Id_Tree ("#True", Pos))),
            Source_Pos => Pos));
   begin
      return Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Qualified_Name.Make
           (Prefix => Its_Type, Id => Id_Tree ("""check_range""", Pos)),
         Operands => Lists.Make ((Value, Its_True, Its_True)),
         Source_Pos => Pos);
   end Require;

   procedure Note_Discriminants (Params : Lists.List) is
   --  Start a new type with the given discriminants
   begin
      Discriminant_Names.Clear;
      Variant_Conditions.Clear;
      for I in 1 .. Lists.Length (Params) loop
         Discriminant_Names.Include (Lower (Id_Str
           (Param_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all).Name)));
      end loop;
   end Note_Discriminants;

   --  Return the name, in lower case, of a component, or "" if Comp is not
   --  the declaration of one
   function Component_Name (Comp : Optional_Tree) return String is
     (if Tree_Ptr_Of (Comp).all in Obj_Decl.Tree
      then Lower (PSC.Strings.To_String
        (Obj_Decl.Tree (Tree_Ptr_Of (Comp).all).Name.Str))
      else "");

   procedure Note_Variant (Choices, Components : Lists.List) is
   --  Record the condition for the presence of each of Components
      Part : Variant_Part_Info renames
        Variant_Parts (Variant_Parts.Last_Index);
      First : constant Optional_Tree := Lists.Nth_Element (Choices, 1);
      Is_Others : constant Boolean :=
        Tree_Ptr_Of (First).all in Binary.Tree
        and then Is_Null
          (Binary.Tree (Tree_Ptr_Of (First).all).Left_Operand);

      function Condition return Optional_Tree is
         function Test (Choices : Lists.List) return Optional_Tree is
           (Binary.Make
              (Operator => Binary.In_Op,
               Left_Operand => Copy_Tree (Part.Discriminant),
               Right_Operand => Copy_Tree (Join (Choices)),
               Source_Pos => Find_Source_Pos (First)));
      begin
         if not Is_Others then
            return Test (Choices);
         elsif Lists.Is_Empty (Part.Choices) then
            return Null_Optional_Tree;
         else
            return Unary.Make
              (Operator => Unary.Not_Op, Operand => Test (Part.Choices));
         end if;
      end Condition;
   begin
      for I in 1 .. Lists.Length (Components) loop
         declare
            Name : constant String :=
              Component_Name (Lists.Nth_Element (Components, I));
            Cond : constant Optional_Tree := Condition;
         begin
            if Name = "" or else Is_Null (Cond) then
               null;
            elsif Variant_Conditions.Contains (Name) then
               --  A nested variant part
               Variant_Conditions (Name) := Binary.Make
                 (Operator => Binary.And_Then_Op,
                  Left_Operand => Cond,
                  Right_Operand => Variant_Conditions (Name),
                  Source_Pos => Find_Source_Pos (First));
            else
               Variant_Conditions.Insert (Name, Cond);
            end if;
         end;
      end loop;
      Append_List (Part.Choices, Choices);
   end Note_Variant;

   function Depends_On_Discriminant (OT : Optional_Tree) return Boolean is
   --  Return True if OT mentions a discriminant of the current type
   begin
      if Is_Null (OT) or else Discriminant_Names.Is_Empty then
         return False;
      end if;
      declare
         T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree then
            return Discriminant_Names.Contains (Lower (Id_Str (OT)));
         end if;
         return (for some I in 1 .. Num_Operands (T) =>
                   Depends_On_Discriminant (Nth_Operand (T, I)));
      end;
   end Depends_On_Discriminant;

   procedure Check_Discriminant_Use (Indication : Optional_Tree) is
   --  A discriminant has to appear alone in the constraint of a component,
   --  and it cannot constrain a scalar type (RM 3.8 (12/3)).

      function Inner_Use (OT : Optional_Tree) return Optional_Tree is
      --  Return the first use of a discriminant as a direct name in OT, if any
         Result : Optional_Tree;
      begin
         if Is_Null (OT) then
            return Null_Optional_Tree;
         end if;
         declare
            T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
         begin
            if T in Identifier.Tree then
               return
                 (if Depends_On_Discriminant (OT) then OT
                  else Null_Optional_Tree);
            elsif T in Selection.Tree then
               return Inner_Use (Selection.Tree (T).Prefix);
            elsif T in Reference.Tree then
               return Inner_Use (Reference.Tree (T).Referent);
            end if;
            for I in 1 .. Num_Operands (T) loop
               Result := Inner_Use (Nth_Operand (T, I));
               exit when Not_Null (Result);
            end loop;
            return Result;
         end;
      end Inner_Use;

      procedure Check (Value : Optional_Tree) is
      --  Value is a bound, or the value of a discriminant
         Found : Optional_Tree;
      begin
         if Not_Null (Value)
           and then Tree_Ptr_Of (Value).all not in Identifier.Tree
         then
            Found := Inner_Use (Value);
            if Not_Null (Found) then
               Complain
                 ("the discriminant " & Id_Str (Found)
                  & " has to appear alone in a constraint (RM 3.8 (12/3))",
                  Find_Source_Pos (Found));
            end if;
         end if;
      end Check;

      Found : Optional_Tree;
   begin
      if not Is_Composite_Constraint (Indication) then
         Found := Inner_Use (Constraint_Of (Indication));
         if Not_Null (Found) then
            Complain
              ("the discriminant " & Id_Str (Found)
               & " cannot be used in the constraint of a scalar type "
               & "(RM 3.8 (12/3))", Find_Source_Pos (Found));
         end if;
         return;
      end if;
      declare
         Operands : Lists.List renames
           Invocation.Tree (Tree_Ptr_Of (Indication).all).Operands;
         Item : Optional_Tree;
      begin
         for I in 1 .. Lists.Length (Operands) loop
            Item := Lists.Nth_Element (Operands, I);
            if Tree_Ptr_Of (Item).all in Reference.Tree then
               Item := Reference.Tree (Tree_Ptr_Of (Item).all).Referent;
            end if;
            if Not_Null (Item) and then Tree_Ptr_Of (Item).all in Binary.Tree
              and then Binary."="
                (Binary.Tree (Tree_Ptr_Of (Item).all).Operator,
                 Binary.Closed_Interval_Op)
            then
               Check (Binary.Tree (Tree_Ptr_Of (Item).all).Left_Operand);
               Check (Binary.Tree (Tree_Ptr_Of (Item).all).Right_Operand);
            else
               Check (Item);
            end if;
         end loop;
      end;
   end Check_Discriminant_Use;

   function Constrained_Aggregate (Indication, Value : Optional_Tree)
     return Optional_Tree is
   --  Return T (...)'(Value), where T (...) is Indication.
   --  See Constrained_By_Prefix in the semantic phase.
     (Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Indication,
         Operands => Lists.Make ((1 => Value)),
         Source_Pos => Find_Source_Pos (Value)));

   function Declare_Components
     (Names : Lists.List; Indication, Value : Optional_Tree;
      Aspects : Lists.List) return Lists.List is
   begin
      if Depends_On_Discriminant (Constraint_Of (Indication)) then
         Check_Discriminant_Use (Indication);
         --  Only T@Init knows the values of the discriminants, so it applies
         --  the constraint.
         return Result : constant Lists.List := Make_Components
           (Names, Mark_Of (Indication),
            (if Not_Null (Value)
             then Constrained_Aggregate (Indication, Value)
             else Default_Of (Indication)), Aspects)
         do
            if Is_Composite_Constraint (Indication) then
               for I in 1 .. Lists.Length (Result) loop
                  if Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all
                    in Obj_Decl.Tree
                  then
                     Obj_Decl.Tree
                       (Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all)
                         .Constraint := Copy_Tree (Indication);
                  end if;
               end loop;
            end if;
         end return;
      end if;
      return Make_Components
        (Names, Named_Subtype (Indication), Value, Aspects);
   end Declare_Components;

   function Initial_Value (Comp : Obj_Decl.Tree) return Optional_Tree is
   --  Return the value of the component if none is given
      Name : constant String := Lower (PSC.Strings.To_String (Comp.Name.Str));
      Result : constant Optional_Tree :=
        (if Not_Null (Comp.Obj_Value) then Copy_Tree (Comp.Obj_Value)
         elsif Qualifier.Qualifiers (Comp.Obj_Type) (Qualifier.Is_Not_Null)
           and then Tree_Of (Qualifier.Unqualified_Tree (Comp.Obj_Type)) in
             Identifier.Tree | Selection.Tree
         then Make_Attribute (Copy_Tree (Comp.Obj_Type), "Default")
         else Default_Of (Qualifier.Unqualified_Tree (Comp.Obj_Type)));

      function No_Value return Optional_Tree is
      --  The value of a component that does not exist.  It needs no check.
      begin
         return Value : constant Optional_Tree := Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Copy_Tree (Qualifier.Unqualified_Tree (Comp.Obj_Type)),
            Operands => Lists.Make
              ((1 => Id_Tree ("null", Comp.Name.Source_Pos))),
            Source_Pos => Comp.Name.Source_Pos)
         do
            Invocation.Tree (Tree_Ptr_Of (Value).all).Is_Checked := True;
         end return;
      end No_Value;

      function Is_Others (Item : Optional_Tree) return Boolean is
        (Tree_Of (Item) in Reference.Tree
         and then Not_Null (Reference.Tree (Tree_Of (Item)).Key)
         and then Tree_Of (Reference.Tree (Tree_Of (Item)).Key) in Binary.Tree
         and then Binary."="
           (Binary.Tree (Tree_Of (Reference.Tree (Tree_Of (Item)).Key))
              .Operator, Binary.Closed_Interval_Op)
         and then Is_Null (Binary.Tree (Tree_Of
           (Reference.Tree (Tree_Of (Item)).Key)).Left_Operand));
   begin
      if Variant_Conditions.Contains (Name) then
         if Tree_Of (Result) in Invocation.Tree
           and then Invocation."=" (Invocation.Tree (Tree_Of (Result)).Kind,
                                    Invocation.Class_Aggregate)
           and then Is_Null (Invocation.Tree (Tree_Of (Result)).Prefix)
           and then not Lists.Is_Empty
             (Invocation.Tree (Tree_Of (Result)).Operands)
           and then Is_Others (Lists.Nth_Element
             (Invocation.Tree (Tree_Of (Result)).Operands,
              Lists.Length (Invocation.Tree (Tree_Of (Result)).Operands)))
         then
            --  The constraint of the component is not known within a
            --  conditional expression, so qualify the aggregate
            Invocation.Tree (Tree_Ptr_Of (Result).all).Prefix :=
              Copy_Tree (Qualifier.Unqualified_Tree (Comp.Obj_Type));
         end if;
         return Conditional.Make
           (Source_Pos => Comp.Name.Source_Pos,
            Kind => Conditional.If_Expr,
            Cond => Condition (Copy_Tree (Variant_Conditions (Name))),
            Then_Part => Result,
            --  An untyped null does not go with a string literal
            Else_Part => No_Value);
      end if;
      return Result;
   end Initial_Value;

   procedure Declare_Attribute
     (Name : Optional_Tree; Attribute, Type_Name : String;
      Value : Optional_Tree; To : in out Lists.List) is
   --  Declare the constant Name@Attribute
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
   begin
      Declare_Constant
        (Hidden (Name, Attribute),
         (if Type_Name = "Univ_Real"
          then Qualified_Name.Make
            (Prefix => Core_Name ("Univ_Real", Pos),
             Id => Id_Tree ("Univ_Real", Pos))
          else Selection.Make
            (Prefix => Id_Tree ("Standard", Pos),
             Selector => Id_Tree (Type_Name, Pos))),
         Value, To);
   end Declare_Attribute;

   procedure Declare_Stream_Op
     (Name : Optional_Tree; Is_Class : Boolean; Attribute : String;
      Value : Optional_Tree; To : in out Lists.List) is
   --  Handle "for Name'Attribute use Value;" for a stream-oriented attribute
   --  such as "read".  Name@stream_read calls the subprogram.  For the
   --  attribute of a class it is Name@class_stream_read.  There is also
   --  "@stream_read", which becomes an operation of a record type.  See
   --  Find_Stream_Ops in the semantic phase.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Value);

      function The_Type return Optional_Tree is
        (if Is_Class then Qualifier.Qualify
           (Qualifiers => (Qualifier.Is_Polymorphic => True, others => False),
            Operand => Copy_Tree (Name))
         else Copy_Tree (Name));

      procedure Define (Op_Name : Optional_Tree) is
         Inputs : Lists.List := Lists.Make ((1 => Make_Parameter
           (Id_Tree ("Stream", Pos), Param_Decl.Default_Param,
            Access_To
              ("Access_Values",
               Qualifier.Qualify
                 (Qualifiers =>
                    (Qualifier.Is_Polymorphic => True, others => False),
                  Operand => Selection.Make
                    (Prefix => Selection.Make
                       (Prefix => Id_Tree ("Ada", Pos),
                        Selector => Id_Tree ("Streams", Pos)),
                     Selector => Id_Tree ("Root_Stream_Type", Pos))),
               (One_Token, Source_Pos => Pos, others => <>)),
            Null_Optional_Tree)));
         Args : Lists.List := Lists.Make ((1 => Id_Tree ("Stream", Pos)));
         Result, Op_Call : Optional_Tree;
      begin
         if Attribute /= "input" then
            Lists.Append (Inputs, Make_Parameter
              (Id_Tree ("Item", Pos),
               (if Attribute = "read" then Param_Decl.Out_Param
                else Param_Decl.Default_Param),
               The_Type, Null_Optional_Tree));
            Lists.Append (Args, Id_Tree ("Item", Pos));
         end if;
         Result := Make_Operation
           (Op_Name,
            (if Attribute = "input" then Operation.Function_Operation
             else Operation.Procedure_Operation),
            Inputs,
            (if Attribute = "input" then The_Type else Null_Optional_Tree));
         Op_Call := Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Copy_Tree (Value),
            Operands => Args,
            Source_Pos => Pos);
         declare
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Result).all);
         begin
            Op.Is_Def := True;
            if Attribute = "input" then
               Op.Is_Expression_Function := True;
               Op.Statements := Invocation.Make
                 (Kind => Invocation.Class_Aggregate,
                  Prefix => Null_Optional_Tree,
                  Operands => Lists.Make ((1 => Op_Call)),
                  Source_Pos => Pos);
            else
               Op.Statements := Op_Call;
            end if;
         end;
         Lists.Append (To, Result);
      end Define;
   begin
      Define
        (Hidden
           (Name, (if Is_Class then "class_stream_" else "stream_")
                  & Attribute));
      if not Is_Class then
         Define (Id_Tree ("@stream_" & Attribute, Pos));
      end if;
   end Declare_Stream_Op;

   function As_Class_Aggregate (Item : YYSType) return Optional_Tree;

   procedure Declare_Class_Op
     (Name : Optional_Tree; Op_Name, Attribute, Result_Module : String;
      Is_Body : Boolean; To : in out Lists.List) is
   --  Append the declaration or the body of the function Op_Name for the
   --  tagged type Name, which returns the attribute of its argument
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Result : constant Optional_Tree := Make_Operation
        (Id_Tree (Op_Name, Pos), Operation.Function_Operation,
         Lists.Make
           ((1 => Make_Parameter
               (Id_Tree ("Arg", Pos), Param_Decl.Default_Param,
                Copy_Tree (Name), Null_Optional_Tree))),
         Qualified_Name.Make
           (Prefix => Core_Name (Result_Module, Pos),
            Id => Id_Tree (Result_Module, Pos)));
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      if Is_Body then
         Op.Is_Def := True;
         Op.Is_Expression_Function := True;
         Op.Statements := Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make
              ((1 => Make_Attribute (Id_Tree ("Arg", Pos), Attribute))),
            Source_Pos => Pos);
      end if;
      Lists.Append (To, Result);
   end Declare_Class_Op;

   procedure Declare_Class_Image
     (Name : Optional_Tree; Is_Body : Boolean; To : in out Lists.List) is
   --  Declare a primitive operation of tagged type Name, which returns the
   --  image of an object of this specific type.  The image of a class-wide
   --  object is made by a dispatching call of it.  The declaration must be
   --  next to the type, before any extension of it, and the body after the
   --  aspects, which it can depend on.
   begin
      Declare_Class_Op
        (Name, "@Class_Image", "Image_Text", "Univ_String", Is_Body, To);
      --  The same for the size of a class-wide object
      Declare_Class_Op
        (Name, "@Class_Size", "Size", "Univ_Integer", Is_Body, To);
   end Declare_Class_Image;

   procedure Declare_Put_Image
     (Name, Value : Optional_Tree; To : in out Lists.List) is
   --  Handle "for Name'Put_Image use Value;".  Name@Put_Image calls the
   --  procedure.  Name@Image_Text returns what it writes.  The constant
   --  Name@Put_Image_Name is for the check of the procedure's profile.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Value);

      function Local (Id : String) return Optional_Tree is
        (Id_Tree (Id, Pos));

      function Of_Buffers (Id : String) return Optional_Tree is
        (Selection.Make
           (Prefix => Selection.Make
              (Prefix => Selection.Make
                 (Prefix => Local ("Ada"), Selector => Local ("Strings")),
               Selector => Local ("Text_Buffers")),
            Selector => Local (Id)));

      function Arg return Optional_Tree is
        (Make_Parameter
           (Local ("Arg"), Param_Decl.Default_Param, Copy_Tree (Name),
            Null_Optional_Tree));

      function Call_Of (Prefix : Optional_Tree; Args : Lists.List)
        return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Prefix,
            Operands => Args,
            Source_Pos => Pos));

      Put : constant Optional_Tree := Make_Operation
        (Hidden (Name, "Put_Image"), Operation.Procedure_Operation,
         Lists.Make
           ((Make_Parameter
               (Local ("Buffer"), Param_Decl.Ref_Var_Param,
                Qualifier.Qualify
                  (Qualifiers =>
                     (Qualifier.Is_Polymorphic => True, others => False),
                   Operand => Of_Buffers ("Root_Buffer_Type")),
                Null_Optional_Tree),
             Arg)),
         Null_Optional_Tree);
      Text : constant Optional_Tree := Make_Operation
        (Hidden (Name, "Image_Text"), Operation.Function_Operation,
         Lists.Make ((1 => Arg)),
         Qualified_Name.Make
           (Prefix => Core_Name ("Univ_String", Pos),
            Id => Local ("Univ_String")));
      Put_Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Put).all);
      Text_Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Text).all);
   begin
      Put_Op.Is_Def := True;
      Put_Op.Statements := Call_Of
        (Copy_Tree (Value), Lists.Make ((Local ("Buffer"), Local ("Arg"))));
      Text_Op.Is_Def := True;
      Text_Op.Is_Expression_Function := True;
      Text_Op.Statements := As_Class_Aggregate
        ((One_Tree, For_Loop_Construct.Make_Declare
           (Prologue => Lists.Make
              ((Obj_Decl.Make
                  (Name => Identifier.Tree
                     (Tree_Ptr_Of (Local ("@Buffer")).all),
                   Is_Var => True,
                   Is_Const => False,
                   Is_Ref => False,
                   Is_Optional => False,
                   Obj_Type => Of_Buffers ("Image_Buffer"),
                   Obj_Value => Make_Attribute
                     (Of_Buffers ("Image_Buffer"), "Default")),
                Call_Of
                  (Hidden (Name, "Put_Image"),
                   Lists.Make ((Local ("@Buffer"), Local ("Arg")))))),
            Value => Call_Of
              (Of_Buffers ("Image_Text"),
               Lists.Make ((1 => Local ("@Buffer")))),
            Source_Pos => Pos)));
      Lists.Append (To, Put);
      Lists.Append (To, Text);
      Lists.Append (To, Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Of (Hidden (Name, "Put_Image_Name"))),
         Is_Var => False,
         Is_Const => True,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Selection.Make
           (Prefix => Local ("Standard"), Selector => Local ("String")),
         Obj_Value => Local
           ('"' & Id_Str
              (if Tree_Of (Value) in Selection.Tree
               then Selection.Tree (Tree_Of (Value)).Selector
               else Value) & '"')));
   end Declare_Put_Image;

   procedure Move_Class_Image (Items : in out Lists.List; First : Positive) is
   --  If the items from First on are those of "for T'Put_Image use ...", then
   --  move the body made by Declare_Class_Image for T after them, since it
   --  refers to them

      function Name_Of (Item : Optional_Tree) return String is
        (if Not_Null (Item) and then Tree_Ptr_Of (Item).all in Operation.Tree
           and then Operation.Tree (Tree_Ptr_Of (Item).all).Is_Def
           and then Is_Id (Operation.Tree (Tree_Ptr_Of (Item).all).Name)
         then Id_Str (Operation.Tree (Tree_Ptr_Of (Item).all).Name) else "");

      Suffix : constant String := "@Put_Image";
      Length : constant Natural := Lists.Length (Items);
      Found  : Natural := 0;
      Result : Lists.List;
   begin
      for I in First .. Length loop
         declare
            Name : constant String := Name_Of (Lists.Nth_Element (Items, I));
         begin
            if Name'Length > Suffix'Length
              and then Name (Name'Last - Suffix'Length + 1 .. Name'Last) =
                Suffix
            then
               for J in 1 .. First - 1 loop
                  if Name_Of (Lists.Nth_Element (Items, J)) = "@Class_Image"
                    and then Lower (Subtree_Image (Param_Decl.Tree
                      (Tree_Ptr_Of (Lists.Nth_Element (Operation.Tree
                         (Tree_Ptr_Of (Lists.Nth_Element (Items, J)).all)
                         .Operation_Inputs, 1)).all).Param_Type)) =
                      Lower (Name (Name'First .. Name'Last - Suffix'Length))
                  then
                     Found := J;
                  end if;
               end loop;
            end if;
         end;
      end loop;
      if Found = 0 then
         return;
      end if;
      for I in 1 .. Length loop
         if I /= Found then
            Lists.Append (Result, Lists.Nth_Element (Items, I));
         end if;
      end loop;
      Lists.Append (Result, Lists.Nth_Element (Items, Found));
      Items := Result;
   end Move_Class_Image;

   function Stream_Ops_Last (Items : Lists.List) return Lists.List is
   --  Return Items with those made by Declare_Stream_Op and
   --  Declare_Put_Image moved to the end,
   --  since an aspect like "Read => Get" can name a subprogram that is
   --  declared after the type
      Result : Lists.List;

      function Is_Stream_Op (Item : Optional_Tree) return Boolean is
        (Not_Null (Item) and then Tree_Ptr_Of (Item).all in Operation.Tree
         and then Is_Id (Operation.Tree (Tree_Ptr_Of (Item).all).Name)
         and then
           (Ada.Strings.Fixed.Index
              (Id_Str (Operation.Tree (Tree_Ptr_Of (Item).all).Name),
               "stream_") > 1
            or else Ada.Strings.Fixed.Index
              (Id_Str (Operation.Tree (Tree_Ptr_Of (Item).all).Name),
               "@Put_Image") > 1
            or else Ada.Strings.Fixed.Index
              (Id_Str (Operation.Tree (Tree_Ptr_Of (Item).all).Name),
               "@Image_Text") > 1
            or else
              (Operation.Tree (Tree_Ptr_Of (Item).all).Is_Def
               and then
                 Id_Str (Operation.Tree (Tree_Ptr_Of (Item).all).Name) in
                   "@Class_Image" | "@Class_Size")));
   begin
      for Want_Stream_Op in Boolean loop
         for I in 1 .. Lists.Length (Items) loop
            if Is_Stream_Op (Lists.Nth_Element (Items, I)) = Want_Stream_Op
            then
               Lists.Append (Result, Lists.Nth_Element (Items, I));
            end if;
         end loop;
      end loop;
      return Result;
   end Stream_Ops_Last;

   function Attribute_Clause (Name, Value : Optional_Tree)
     return Lists.List is
   --  Return the declarations for "for T'Attribute use Value;".  They only
   --  make T'Attribute return the value; the representation of an object
   --  is always the same.  For 'Small, 'Address and so on see PSC.Ada_Aspects
      Result : Lists.List;
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
   begin
      if T in Property.Tree then
         Check_Clause (Name, Value);
         if Lower (Id_Str (Property.Tree (T).Property_Id)) = "@small"
           and then Is_Id (Property.Tree (T).Operand)
         then
            Small_Clause := (Property.Tree (T).Operand, Value);
         end if;
      end if;
      if T in Property.Tree and then Is_Id (Property.Tree (T).Operand) then
         declare
            Attr : constant String :=
              Lower (Id_Str (Property.Tree (T).Property_Id));
            Item : constant Optional_Tree := Property.Tree (T).Operand;
            Pos : constant PSC.Source_Positions.Source_Position :=
              Find_Source_Pos (Name);
         begin
            if Attr in "@size" | "@alignment" | "@component_size"
              | "@storage_size" | "@stream_size" | "@machine_radix"
            then
               Declare_Attribute
                 (Item, Attr (Attr'First + 1 .. Attr'Last), "Integer",
                  Value, Result);
            elsif Attr = "@external_tag" then
               Declare_Attribute
                 (Item, "external_tag", "String", Value, Result);
            elsif Attr = "@put_image" then
               Declare_Put_Image (Item, Value, Result);
            elsif Attr in "@read" | "@write" | "@input" | "@output" then
               Declare_Stream_Op
                 (Item, False, Attr (Attr'First + 1 .. Attr'Last), Value,
                  Result);
            end if;
         end;
      elsif T in Property.Tree
        and then Tree_Ptr_Of (Property.Tree (T).Operand).all in Property.Tree
        and then Lower (Id_Str (Property.Tree (Tree_Ptr_Of
          (Property.Tree (T).Operand).all).Property_Id)) = "@class"
        and then Lower (Id_Str (Property.Tree (T).Property_Id)) in
          "@read" | "@write" | "@input" | "@output"
      then
         declare
            Attr : constant String :=
              Lower (Id_Str (Property.Tree (T).Property_Id));
         begin
            Declare_Stream_Op
              (Property.Tree (Tree_Ptr_Of
                 (Property.Tree (T).Operand).all).Operand,
               True, Attr (Attr'First + 1 .. Attr'Last), Value, Result);
         end;
      elsif Is_Id (Name) and then Tree_Of (Value) in Invocation.Tree
        and then Invocation.Tree (Tree_Of (Value)).Kind in
          Invocation.Container_Aggregate | Invocation.Class_Aggregate
      then
         --  for T use (...); see PSC.Trees.Semantics.Enum_Codes
         declare
            Pos : constant PSC.Source_Positions.Source_Position :=
              Find_Source_Pos (Name);
            Func : constant Optional_Tree := Make_Operation
              (Hidden (Name, "Enum_Codes"), Operation.Function_Operation,
               Lists.Empty_List, Selection.Make
                 (Prefix => Id_Tree ("Standard", Pos),
                  Selector => Id_Tree ("Boolean", Pos)));
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Func).all);
         begin
            Op.Is_Def := True;
            Op.Is_Expression_Function := True;
            Op.Statements := As_Class_Aggregate
              ((One_Tree, Id_Tree ("#True", Pos)));
            Op.Aspects := Lists.Make ((1 => Reference.Make
              (Key => Id_Tree ("enum_codes", Pos), Referent => Value)));
            Lists.Append (Result, Func);
         end;
      end if;
      return Result;
   end Attribute_Clause;

   function Component_Clauses (Name : Optional_Tree; Clauses : Lists.List)
     return Lists.List is
   --  Return declarations of the constants T@Component@Position and so on
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Clauses) loop
         declare
            Clause : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Clauses, I)).all);
            Place : Reference.Tree renames
              Reference.Tree (Tree_Ptr_Of (Clause.Referent).all);
            Prefix : constant String := Lower (Id_Str (Clause.Key));
         begin
            if Is_Id (Clause.Key) and then Is_Id (Name) then
               Declare_Attribute
                 (Name, Prefix & "@position", "Integer", Place.Key, Result);
               Declare_Attribute
                 (Name, Prefix & "@first_bit", "Integer",
                  Low_Bound (Place.Referent), Result);
               Declare_Attribute
                 (Name, Prefix & "@last_bit", "Integer",
                  High_Bound (Place.Referent), Result);
            end if;
         end;
      end loop;
      return Result;
   end Component_Clauses;

   function Default_Function
     (Name : Optional_Tree; Components : Lists.List;
      Discriminants : Lists.List := Lists.Empty_List)
      return Optional_Tree is
   --  Return the declaration of Name@Init, which returns the value of an
   --  uninitialized record.  The discriminants are its parameters.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Values : Lists.List;
      Result : constant Optional_Tree := Make_Operation
        (Hidden (Name, "Init"), Operation.Function_Operation,
         Copy_List (Discriminants), Copy_Tree (Name));
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      for I in 1 .. Lists.Length (Discriminants) loop
         declare
            Param : Param_Decl.Tree renames Param_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Discriminants, I)).all);
         begin
            Lists.Append (Values, Reference.Make
              (Key => Copy_Tree (Param.Name),
               Referent => Copy_Tree (Param.Name)));
         end;
      end loop;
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
                  Referent => Initial_Value (Comp)));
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

   procedure Declare_Fits (Name : Optional_Tree; To : in out Lists.List) is
   --  Declare Name@Checked_Access (V), which returns V, or raises
   --  Constraint_Error if Name is an access subtype with a constraint that V
   --  does not satisfy.  The semantic phase does not use it if Name is
   --  something else.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Func : constant Optional_Tree := Make_Operation
        (Hidden (Name, "Checked_Access"), Operation.Function_Operation,
         Lists.Make ((1 => Make_Parameter
           (Id_Tree ("@V", Pos), Param_Decl.Default_Param, Copy_Tree (Name),
            Null_Optional_Tree))), Copy_Tree (Name));
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Func).all);
   begin
      Op.Is_Def := True;
      Op.Is_Expression_Function := True;
      Op.Statements := As_Class_Aggregate ((One_Tree, Conditional.Make
        (Source_Pos => Pos,
         Kind => Conditional.If_Expr,
         Cond => Require (Make_Attribute
           (Invocation.Make
              (Kind => Invocation.General_Invocation,
               Prefix => Copy_Tree (Name),
               Operands => Lists.Make ((1 => Id_Tree ("@V", Pos))),
               Source_Pos => Pos), "Fits")),
         Then_Part => Id_Tree ("@V", Pos),
         Else_Part => Id_Tree ("@V", Pos))));
      Lists.Append (To, Func);
   end Declare_Fits;

   function Needed_Param (Pos : Src_Pos) return Optional_Tree is
   --  Return the last parameter of T@Checked.  It is False for an assignment
   --  to a formal parameter whose actual parameter is unconstrained.
     (Make_Parameter
        (Id_Tree ("@N", Pos), Param_Decl.Default_Param,
         Selection.Make
           (Prefix => Id_Tree ("Standard", Pos),
            Selector => Id_Tree ("Boolean", Pos)),
         Id_Tree ("#True", Pos)));

   function If_Needed (Test : Optional_Tree; Pos : Src_Pos)
     return Optional_Tree is
     (Binary.Make
        (Operator => Binary.Or_Else_Op,
         Left_Operand => Unary.Make
           (Operator => Unary.Not_Op, Operand => Id_Tree ("@N", Pos)),
         Right_Operand => Test,
         Source_Pos => Pos));

   procedure Discriminant_Functions
     (Name : Optional_Tree; Discriminants, Components : Lists.List;
      Result : in out Lists.List;
      Parent : Optional_Tree := Null_Optional_Tree) is
   --  Append the functions that support discriminants to Result:
   --    T@Constrain (D1, D2, ...)  value with only the discriminants set
   --    T@Init_From (C)            T@Init with the discriminants of C
   --    T@Matches (C, V)           whether C and V have the same ones
   --    T@Checked (C, V, Needed)   V, or Constraint_Error if they do not
   --    T@Present (D1, D2, ..., I, C) whether component I, not counting the
   --                               discriminants, is there.  It is declared
   --                               only if T has variants.
   --  Parent is the parent subtype of an extension.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);

      function Local (Id : String) return Optional_Tree is
        (Id_Tree (Id, Pos));

      function Param (Id : String) return Optional_Tree is
        (Make_Parameter
           (Local (Id), Param_Decl.Default_Param, Copy_Tree (Name),
            Null_Optional_Tree));

      procedure Define
        (Suffix : String; Params : Lists.List;
         Its_Type, Value : Optional_Tree) is
         Func : constant Optional_Tree := Make_Operation
           (Hidden (Name, Suffix), Operation.Function_Operation, Params,
            Its_Type);
         Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Func).all);
      begin
         Op.Is_Def := True;
         Op.Is_Expression_Function := True;
         Op.Statements := As_Class_Aggregate ((One_Tree, Value));
         Lists.Append (Result, Func);
      end Define;

      function Aggregate (Items : Lists.List) return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Items,
            Source_Pos => Pos));

      function Discriminant (Obj : String; I : Positive)
        return Optional_Tree is
        (Selection.Make
           (Prefix => Local (Obj),
            Selector => Copy_Tree (Param_Decl.Tree
              (Tree_Ptr_Of
                 (Lists.Nth_Element (Discriminants, I)).all).Name)));

      Params, Values, From_C : Lists.List;
      Matches : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Discriminants) loop
         declare
            Formal : constant Optional_Tree :=
              Copy_Tree (Lists.Nth_Element (Discriminants, I));
            Param : Param_Decl.Tree renames
              Param_Decl.Tree (Tree_Ptr_Of (Formal).all);
            Equal : constant Optional_Tree := Binary.Make
              (Operator => Binary.Equal_Op,
               Left_Operand => Discriminant ("@C", I),
               Right_Operand => Discriminant ("@V", I),
               Source_Pos => Pos);
         begin
            Param.Param_Default := Null_Optional_Tree;
            Lists.Append (Params, Formal);
            Lists.Append (Values, Reference.Make
              (Key => Copy_Tree (Param.Name),
               Referent => Copy_Tree (Param.Name)));
            Lists.Append (From_C, Discriminant ("@C", I));
            Matches :=
              (if I = 1 then Equal
               else Binary.Make
                 (Operator => Binary.And_Then_Op,
                  Left_Operand => Matches,
                  Right_Operand => Equal,
                  Source_Pos => Pos));
         end;
      end loop;
      for I in 1 .. Lists.Length (Components) loop
         if Component_Name (Lists.Nth_Element (Components, I)) /= "" then
            Lists.Append (Values, Reference.Make
              (Key => Id_Tree (PSC.Strings.To_String (Obj_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Components, I)).all)
                    .Name.Str), Pos),
               Referent => Local ("null")));
         end if;
      end loop;

      if Not_Null (Parent) then
         Values := Extension_Items
           ("@Extend",
            Make_Attribute
              (Parent, (if Is_Composite_Constraint (Parent) then "Constraint"
                        else "Default")), Values);
      end if;
      Define ("Constrain", Params, Copy_Tree (Name), Aggregate (Values));
      Define
        ("Init_From", Lists.Make ((1 => Param ("@C"))), Copy_Tree (Name),
         Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Hidden (Name, "Init"),
            Operands => From_C,
            Source_Pos => Pos));
      Define
        ("Matches", Lists.Make ((Param ("@C"), Param ("@V"))),
         Selection.Make
           (Prefix => Local ("Standard"), Selector => Local ("Boolean")),
         Matches);
      Define
        ("Checked",
         Lists.Make ((Param ("@C"), Param ("@V"), Needed_Param (Pos))),
         Copy_Tree (Name),
         Conditional.Make
           (Source_Pos => Pos,
            Kind => Conditional.If_Expr,
            Cond => Require (If_Needed (Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Hidden (Name, "Matches"),
               Operands => Lists.Make ((Local ("@C"), Local ("@V"))),
               Source_Pos => Pos), Pos)),
            Then_Part => Local ("@V"),
            Else_Part => Local ("@V")));

      if Is_Null (Parent) and then not Variant_Conditions.Is_Empty then
         declare
            Present : Optional_Tree := Local ("#True");
            Num : Natural := 0;
            Its_Params : Lists.List := Copy_List (Params);
         begin
            Lists.Append (Its_Params, Make_Parameter
              (Local ("@I"), Param_Decl.Default_Param,
               Selection.Make
                 (Prefix => Local ("Standard"),
                  Selector => Local ("Integer")), Null_Optional_Tree));
            Lists.Append (Its_Params, Param ("@C"));
            --  Not used, but this makes it an operation of the type
            for I in 1 .. Lists.Length (Components) loop
               declare
                  Comp : constant String :=
                    Component_Name (Lists.Nth_Element (Components, I));
                  Img : constant String := Natural'Image (Num + 1);
               begin
                  if Comp /= "" then
                     Num := Num + 1;
                     if Variant_Conditions.Contains (Comp) then
                        Present := Conditional.Make
                          (Source_Pos => Pos,
                           Kind => Conditional.If_Expr,
                           Cond => Binary.Make
                             (Operator => Binary.Equal_Op,
                              Left_Operand => Local ("@I"),
                              Right_Operand =>
                                Local (Img (Img'First + 1 .. Img'Last)),
                              Source_Pos => Pos),
                           Then_Part =>
                             Copy_Tree (Variant_Conditions (Comp)),
                           Else_Part => Present);
                     end if;
                  end if;
               end;
            end loop;
            Define
              ("Present", Its_Params,
               Selection.Make
                 (Prefix => Local ("Standard"),
                  Selector => Local ("Boolean")),
               Present);
         end;
      end if;
   end Discriminant_Functions;

   procedure Extension_Functions
     (Name, Indication : Optional_Tree;
      Discriminants, Components : Lists.List;
      Result : in out Lists.List) is
   --  Append two functions to Result.  Name@Extend returns the value of an
   --  extension aggregate, given the ancestor part and the values of the
   --  components.  Name@Init is like the one of Default_Function.
   --  Without discriminants there is also Name@Checked, for those that are
   --  inherited, if any.  Name@Fixed says that they have a constraint.
      Parent : constant Optional_Tree := Mark_Of (Indication);
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Params : Lists.List := Lists.Make ((1 => Make_Parameter
        (Id_Tree ("@Ancestor", Pos), Param_Decl.Default_Param,
         Copy_Tree (Parent), Null_Optional_Tree)));
      Values, Defaults : Lists.List;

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
      for I in 1 .. Lists.Length (Discriminants) loop
         declare
            Formal : constant Optional_Tree :=
              Copy_Tree (Lists.Nth_Element (Discriminants, I));
            Param : Param_Decl.Tree renames
              Param_Decl.Tree (Tree_Ptr_Of (Formal).all);
            function Item return Optional_Tree is
              (Reference.Make
                 (Key => Copy_Tree (Param.Name),
                  Referent => Copy_Tree (Param.Name)));
         begin
            Param.Param_Default := Null_Optional_Tree;
            Lists.Append (Params, Formal);
            Lists.Append (Values, Item);
            Lists.Append (Defaults, Item);
         end;
      end loop;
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
                  (if Qualifier.Qualifiers (Comp.Obj_Type)
                     (Qualifier.Is_Polymorphic)
                   then Qualifier.Qualify
                     ((Qualifier.Is_Polymorphic => True, others => False),
                      Copy_Tree (Qualifier.Unqualified_Tree (Comp.Obj_Type)))
                   else Copy_Tree
                     (Qualifier.Unqualified_Tree (Comp.Obj_Type))),
                  (if not Lists.Is_Empty (Discriminants)
                   then Null_Optional_Tree
                   elsif Not_Null (Comp.Obj_Value)
                   then Copy_Tree (Comp.Obj_Value)
                   else Make_Attribute
                     (Qualifier.Unqualified_Tree (Comp.Obj_Type),
                      "Default"))));
               Lists.Append (Values, Reference.Make
                 (Key => Comp_Name, Referent => Comp_Name));
               if not Lists.Is_Empty (Discriminants) then
                  Lists.Append (Defaults, Reference.Make
                    (Key => Comp_Name, Referent => Initial_Value (Comp)));
               end if;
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
            Copy_List (Discriminants), Copy_Tree (Name)),
         Aggregate (Extension_Items
           ("@Extend",
            (if Is_Composite_Constraint (Indication)
             then Default_Of (Indication)
             else Copy_Tree (Parent)), Defaults)));
      if not Lists.Is_Empty (Discriminants) then
         return;
      elsif Is_Composite_Constraint (Indication) then
         Declare_Constant
           (Hidden (Name, "Fixed"),
            Selection.Make
              (Prefix => Id_Tree ("Standard", Pos),
               Selector => Id_Tree ("Boolean", Pos)),
            Standard_Boolean (Id_Tree ("True", Pos)), Result);
      else
         Define
           (Make_Operation
              (Hidden (Name, "Checked"), Operation.Function_Operation,
               Lists.Make
                 ((Make_Parameter
                     (Id_Tree ("@C", Pos), Param_Decl.Default_Param,
                      Copy_Tree (Name), Null_Optional_Tree),
                   Make_Parameter
                     (Id_Tree ("@V", Pos), Param_Decl.Default_Param,
                      Copy_Tree (Name), Null_Optional_Tree),
                   Needed_Param (Pos))),
               Copy_Tree (Name)),
            As_Class_Aggregate ((One_Tree, Conditional.Make
              (Source_Pos => Pos,
               Kind => Conditional.If_Expr,
               Cond => If_Needed (Make_Attribute
                 (Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Copy_Tree (Parent),
                     Operands => Lists.Make
                       ((Id_Tree ("@C", Pos), Id_Tree ("@V", Pos))),
                     Source_Pos => Pos), "Same"), Pos),
               Then_Part => Id_Tree ("@V", Pos),
               Else_Part => Id_Tree ("@V", Pos)))));
      end if;
   end Extension_Functions;

   procedure Set_Current_Instance (OT : Optional_Tree; Type_Name : String) is
   --  Within the predicate OT, Type_Name denotes the value that is tested, so
   --  replace it by the name of the parameter
   begin
      if Is_Null (OT) then
         return;
      end if;
      declare
         T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree then
            if Lower (Id_Str (OT)) = Type_Name then
               Identifier.Tree (T).Str := PSC.Strings.String_Lookup ("@V");
            end if;
         elsif T in Selection.Tree then
            Set_Current_Instance (Selection.Tree (T).Prefix, Type_Name);
         elsif T in Property.Tree then
            Set_Current_Instance (Property.Tree (T).Operand, Type_Name);
         elsif T in Reference.Tree
           and then Not_Null (Reference.Tree (T).Key)
           and then Tree_Ptr_Of (Reference.Tree (T).Key).all in
             Identifier.Tree
         then
            --  The name of a parameter or component
            Set_Current_Instance (Reference.Tree (T).Referent, Type_Name);
         else
            for I in 1 .. Num_Operands (T) loop
               Set_Current_Instance (Nth_Operand (T, I), Type_Name);
            end loop;
         end if;
      end;
   end Set_Current_Instance;

   procedure Bind_Components
     (Name : Optional_Tree; Discriminants : YYSType;
      Components, Aspects : Lists.List) is
   --  The components of a type are directly visible in its aspects, RM
   --  13.1.1 (12), so replace component C by Name.C in its predicates and
   --  invariants.  Name is then replaced by the value that is tested.
   --  Components that are inherited by an extension are not known here.
      All_Components : Lists.List;

      function Its_Name (Comp : Optional_Tree) return String is
        (if Tree_Ptr_Of (Comp).all in Param_Decl.Tree
         then Lower (Id_Str (Param_Decl.Tree (Tree_Ptr_Of (Comp).all).Name))
         else Component_Name (Comp));

      function Is_Component (Id : String) return Boolean is
        (for some I in 1 .. Lists.Length (All_Components) =>
           Its_Name (Lists.Nth_Element (All_Components, I)) = Id);

      function Bound (OT : Optional_Tree) return Optional_Tree is
      --  Return OT with the names of components replaced
      begin
         if Is_Null (OT) then
            return OT;
         end if;
         declare
            T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
         begin
            if T in Identifier.Tree then
               if Is_Component (Lower (Id_Str (OT))) then
                  return Selection.Make
                    (Prefix => Id_Tree (Id_Str (Name), Find_Source_Pos (OT)),
                     Selector => OT);
               end if;
            elsif T in Selection.Tree then
               Selection.Tree (T).Prefix :=
                 Bound (Selection.Tree (T).Prefix);
            elsif T in Property.Tree then
               Property.Tree (T).Operand :=
                 Bound (Property.Tree (T).Operand);
            elsif T in Reference.Tree
              and then Is_Id (Reference.Tree (T).Key)
            then
               --  The name of a parameter or component
               Reference.Tree (T).Referent :=
                 Bound (Reference.Tree (T).Referent);
            else
               for I in 1 .. Num_Operands (T) loop
                  declare
                     Operand : constant Optional_Tree := Nth_Operand (T, I);
                     Result : constant Optional_Tree := Bound (Operand);
                  begin
                     if Not_Null (Operand)
                       and then Tree_Ptr_Of (Result) /= Tree_Ptr_Of (Operand)
                     then
                        Set_Nth_Operand (T, I, Result);
                     end if;
                  end;
               end loop;
            end if;
            return OT;
         end;
      end Bound;
   begin
      if Discriminants.Kind = One_List then
         Append_List (All_Components, Discriminants.List);
      end if;
      Append_List (All_Components, Components);
      if Lists.Is_Empty (All_Components) then
         return;
      end if;
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames
              Reference.Tree
                (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) in
              "type_invariant" | "default_initial_condition"
                | "dynamic_predicate" | "static_predicate" | "predicate"
            then
               Aspect.Referent := Bound (Aspect.Referent);
            end if;
         end;
      end loop;
   end Bind_Components;

   procedure Declare_Predicates
     (Name : Optional_Tree; Aspects : Lists.List; To : in out Lists.List) is
   --  For a subtype S with predicates, declare
   --    S@Plain              S without its predicates
   --    S@Satisfies (V)      whether V satisfies the predicates given for S
   --    S@Required (V)       True, or the exception for a failed check
   --    S@Enforced (V)       V, or this exception
   --    S@Static_Predicate   a constant, if there is no Dynamic_Predicate
   --    S@Unchecked          a constant, if the assertion policy is Ignore
   --  They concern only the predicates given for S itself, not those of the
   --  subtype from which it is made.
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Name);
      Token : constant YYSType := 
        (One_Token, Source_Pos => Pos, Str => PSC.Strings.Null_U_String);
      Type_Name : constant String := Lower (Id_Str (Name));
      Predicate, Failure : Optional_Tree;
      Is_Static : Boolean := True;
      Is_Checked : Boolean := False;

      function Local (Id : String) return Optional_Tree is
        (Id_Tree (Id, Pos));

      function Its_Boolean return Optional_Tree is
        (Selection.Make
           (Prefix => Local ("Standard"), Selector => Local ("Boolean")));

      function Test (Suffix : String) return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Hidden (Name, Suffix),
            Operands => Lists.Make ((1 => Local ("@V"))),
            Source_Pos => Pos));

      function In_Predicate (Value : Optional_Tree) return Optional_Tree is
      begin
         return Result : constant Optional_Tree := Copy_Tree (Value) do
            Set_Current_Instance (Result, Type_Name);
         end return;
      end In_Predicate;

      procedure Define (Suffix : String; Its_Type, Value : Optional_Tree) is
         Func : constant Optional_Tree := Make_Operation
           (Hidden (Name, Suffix), Operation.Function_Operation,
            Lists.Make ((1 => Make_Parameter
              (Local ("@V"), Param_Decl.Default_Param,
               Hidden (Name, "Plain"), Null_Optional_Tree))),
            Its_Type);
         Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Func).all);
      begin
         Op.Is_Def := True;
         Op.Is_Expression_Function := True;
         Op.Statements := As_Class_Aggregate ((One_Tree, Value));
         Op.Aspects := Unit_Aspects (Aspects, Global => False);
         Lists.Append (To, Func);
      end Define;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames
              Reference.Tree (Tree_Of (Lists.Nth_Element (Aspects, I)));
            Mark : constant String := Lower (Id_Str (Aspect.Key));
         begin
            if Mark in "static_predicate" | "dynamic_predicate" then
               Is_Static := Is_Static and then Mark = "static_predicate";
               Is_Checked := Is_Checked
                 or else not Is_Ignored (Mark, Pos);
               Predicate :=
                 (if Is_Null (Predicate) then In_Predicate (Aspect.Referent)
                  else Binary.Make
                    (Operator => Binary.And_Then_Op,
                     Left_Operand => Predicate,
                     Right_Operand => In_Predicate (Aspect.Referent),
                     Source_Pos => Pos));
            elsif Mark = "predicate_failure" then
               Failure := In_Predicate (Aspect.Referent);
            end if;
         end;
      end loop;
      if Is_Null (Predicate) then
         if Not_Null (Failure) then
            Complain
              ("Predicate_Failure needs a predicate of the same subtype",
               Find_Source_Pos (Failure));
         end if;
         return;
      end if;
      if Is_Null (Failure) then
         Failure := Local
           ("""the predicate of " & Id_Str (Name) & " is not satisfied""");
      end if;
      Declare_Alias (Hidden (Name, "Plain"), Copy_Tree (Name), To);
      if Is_Static then
         Declare_Constant
           (Hidden (Name, "Static_Predicate"), Its_Boolean,
            Local ("#True"), To);
      end if;
      if not Is_Checked then
         Declare_Constant
           (Hidden (Name, "Unchecked"), Its_Boolean, Local ("#True"), To);
      end if;
      Define ("Satisfies", Its_Boolean, Predicate);
      Define
        ("Required", Its_Boolean,
         Binary.Make
           (Operator => Binary.Or_Else_Op,
            Left_Operand => Test ("Satisfies"),
            Right_Operand => Raise_Expression
              (Qualified_Name.Make
                 (Prefix => Core_Name ("Exceptions", Pos),
                  Id => Local ("Assertion_Error")),
               Failure,
               (if Is_Null (Failure) then Token
                else (One_Token, Source_Pos => Find_Source_Pos (Failure),
                      Str => PSC.Strings.Null_U_String))),
            Source_Pos => Pos));
      Define
        ("Enforced", Hidden (Name, "Plain"),
         Conditional.Make
           (Source_Pos => Pos,
            Kind => Conditional.If_Expr,
            Cond => Test ("Required"),
            Then_Part => Local ("@V"),
            Else_Part => Local ("@V")));
   end Declare_Predicates;

   procedure Declare_Aggregate_Names
     (Name, Value : Optional_Tree; Pos : Src_Pos;
      To : in out Lists.List) is
   --  Append hidden constants with the names of the operations in the value
   --  of the aspect Aggregate of type Name, and check RM 4.3.5 (5/7)
      type Part is
        (Empty, Add_Named, Add_Unnamed, New_Indexed, Assign_Indexed);
      Seen : array (Part) of Boolean := (others => False);

      function Image (P : Part) return String is
        (case P is
            when Empty          => "Empty",
            when Add_Named      => "Add_Named",
            when Add_Unnamed    => "Add_Unnamed",
            when New_Indexed    => "New_Indexed",
            when Assign_Indexed => "Assign_Indexed");

      procedure Declare_Name (Key, Op : Optional_Tree) is
      begin
         if Tree_Of (Key) in Identifier.Tree
           and then Tree_Of (Op) in Identifier.Tree | Selection.Tree
         then
            for P in Part loop
               if Lower (Id_Str (Key)) = Lower (Image (P)) then
                  if Seen (P) then
                     Complain (Image (P) & " is given twice",
                               Find_Source_Pos (Key));
                     return;
                  end if;
                  Seen (P) := True;
                  Lists.Append (To, Obj_Decl.Make
                    (Name => Identifier.Tree (Tree_Of
                       (Hidden (Name, "Agg_" & Image (P)))),
                     Is_Var => False,
                     Is_Const => True,
                     Is_Ref => False,
                     Is_Optional => False,
                     Obj_Type => Selection.Make
                       (Prefix => Id_Tree ("Standard", Pos),
                        Selector => Id_Tree ("String", Pos)),
                     Obj_Value => Id_Tree
                       ('"' & Id_Str
                          (if Tree_Of (Op) in Selection.Tree
                           then Selection.Tree (Tree_Of (Op)).Selector
                           else Op) & '"', Find_Source_Pos (Op))));
                  return;
               end if;
            end loop;
         end if;
         Complain ("Empty, Add_Named, Add_Unnamed, New_Indexed or "
                   & "Assign_Indexed, and the name of an operation, expected",
                   Find_Source_Pos (Key));
      end Declare_Name;

   begin
      if Is_Null (Value)
        or else Tree_Of (Value) not in Invocation.Tree
        or else Not_Null (Invocation.Tree (Tree_Of (Value)).Prefix)
      then
         Complain ("The value of the aspect Aggregate must have the form "
                   & "(Empty => F, Add_Unnamed => P)", Pos);
         return;
      end if;
      declare
         Items : Lists.List renames
           Invocation.Tree (Tree_Of (Value)).Operands;
      begin
         for I in 1 .. Lists.Length (Items) loop
            declare
               Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
            begin
               if Not_Null (Item) and then Tree_Of (Item) in Reference.Tree
               then
                  Declare_Name
                    (Reference.Tree (Tree_Of (Item)).Key,
                     Reference.Tree (Tree_Of (Item)).Referent);
               else
                  Complain ("""=>"" expected in the aspect Aggregate", Pos);
                  return;
               end if;
            end;
         end loop;
      end;
      if not Seen (Empty) then
         Complain ("Empty is missing in the aspect Aggregate", Pos);
      elsif Seen (New_Indexed) /= Seen (Assign_Indexed) then
         Complain ("New_Indexed and Assign_Indexed must be specified "
                   & "together", Pos);
      elsif not (Seen (Add_Named) or Seen (Add_Unnamed)
                 or Seen (Assign_Indexed))
      then
         Complain ("Add_Named, Add_Unnamed or Assign_Indexed is missing in "
                   & "the aspect Aggregate", Pos);
      elsif Seen (Add_Named) and Seen (Assign_Indexed) then
         Complain ("Add_Named and Assign_Indexed cannot both be specified",
                   Pos);
      elsif Seen (Add_Named) and Seen (Add_Unnamed) then
         PSC.Ada_Issues.Log_Use ("AI22-0134-1", Pos);
      end if;
   end Declare_Aggregate_Names;

   function Aspect_Entities (Name : Optional_Tree; Aspects : Lists.List)
     return Lists.List is
   --  Return hidden declarations for the aspects that concern user-defined
   --  indexing and iteration, default values, streams and representation.
   --  Those for indexing and iteration name a subprogram or component that
   --  might be declared later, so the entity is a string with the name.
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
            if Mark in "nonblocking" | "parallel_calls"
              | "preelaborable_initialization"
            then
               --  A function that is never called, for the checks in
               --  PSC.Trees.Semantics.Globals and .Preelaboration
               declare
                  Func : constant Optional_Tree := Make_Operation
                    (Hidden (Name,
                       (if Mark = "nonblocking" then "Blocking"
                        elsif Mark = "parallel_calls" then "Parallel"
                        else "Preelab")), Operation.Function_Operation,
                     Lists.Empty_List, Selection.Make
                       (Prefix => Id_Tree ("Standard", Pos),
                        Selector => Id_Tree ("Boolean", Pos)));
                  Op : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Func).all);
               begin
                  Op.Is_Def := True;
                  Op.Is_Expression_Function := True;
                  Op.Statements := As_Class_Aggregate
                    ((One_Tree, Id_Tree ("#True", Pos)));
                  Op.Aspects := Lists.Make ((1 => Optional (Aspect)));
                  if Mark = "preelaborable_initialization" then
                     if Semantics.Globals.Is_In_Library (Pos) then
                        return Result;
                     end if;
                  elsif not Semantics.Globals.Is_In_Library (Pos) then
                     Semantics.Globals.Is_Used := True;
                  end if;
                  Lists.Append (Result, Func);
               end;
            elsif Mark = "constrained" then
               Declare_Constrained (Name, Aspects, Result);
            elsif Mark = "iterator_element" then
               Lists.Append (Result, Type_Decl.Make
                 (Name => Hidden (Name, "Iterator_Element"),
                  Is_New_Type => False,
                  Type_Definition => Aspect.Referent));
            elsif Mark = "default_value" then
               if Has_Attribute_Of (Name, Aspect.Referent) then
                  PSC.Ada_Issues.Log_Use
                    ("AI22-0036-1", Find_Source_Pos (Aspect.Referent));
               end if;
               --  See Default_Value in the semantic phase
               Declare_Constant
                 (Hidden (Name, "Initial"), Copy_Tree (Name),
                  Aspect.Referent, Result);
            elsif Mark = "default_component_value" then
               Declare_Constant
                 (Hidden (Name, "Initial_Comp"),
                  Hidden (Name, "Comp"), Aspect.Referent, Result);
            elsif Mark in "size" | "alignment" | "component_size"
              | "storage_size" | "stream_size" | "machine_radix"
            then
               Declare_Attribute
                 (Name, Mark, "Integer", Aspect.Referent, Result);
            elsif Mark = "external_tag" then
               Declare_Attribute
                 (Name, "external_tag", "String", Aspect.Referent, Result);
            elsif Mark = "put_image" then
               Declare_Put_Image (Name, Aspect.Referent, Result);
            elsif Mark in "read" | "write" | "input" | "output" then
               Declare_Stream_Op (Name, False, Mark, Aspect.Referent, Result);
            elsif Mark = "aggregate" then
               Declare_Aggregate_Names
                 (Name, Aspect.Referent, Pos, Result);
            elsif Mark = "iterator_view" then
               --  The type is usually declared later, so keep its name.  See
               --  PSC.Trees.Semantics.Iterator_Views.
               Lists.Append (Result, Obj_Decl.Make
                 (Name => Identifier.Tree
                    (Tree_Of (Hidden (Name, "Iterator_View"))),
                  Is_Var => False,
                  Is_Const => True,
                  Is_Ref => False,
                  Is_Optional => False,
                  Obj_Type => Selection.Make
                    (Prefix => Id_Tree ("Standard", Pos),
                     Selector => Id_Tree ("String", Pos)),
                  Obj_Value => Id_Tree
                    ('"' & Subtree_Image (Aspect.Referent) & '"', Pos)));
            elsif Mark in "constant_indexing" | "variable_indexing"
              | "default_iterator" | "implicit_dereference"
              | "integer_literal" | "real_literal" | "string_literal"
              | "image_function"
              or else (Mark = "convention"
                and then Tree_Of (Aspect.Referent) in Identifier.Tree
                and then Lower (Id_Str (Aspect.Referent)) = "fortran")
              --  Loops over the components of an array depend on it
            then
               Lists.Append (Result, Obj_Decl.Make
                 (Name => Identifier.Tree (Tree_Of (Hidden (Name,
                    (if Mark = "constant_indexing" then "Constant_Indexing"
                     elsif Mark = "variable_indexing"
                     then "Variable_Indexing"
                     elsif Mark = "integer_literal" then "Integer_Literal"
                     elsif Mark = "real_literal" then "Real_Literal"
                     elsif Mark = "string_literal" then "String_Literal"
                     elsif Mark = "image_function" then "Image_Function"
                     elsif Mark = "convention" then "Convention"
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
                    ('"' & Id_Str
                       (if Tree_Of (Aspect.Referent) in Selection.Tree
                        then Selection.Tree
                          (Tree_Of (Aspect.Referent)).Selector
                        else Aspect.Referent) & '"', Pos)));
            end if;
         end;
      end loop;
      Declare_Predicates (Name, Aspects, Result);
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
               Category =>
                 (if Def.Def_Flags.Is_Limited then Module.Limited_Record_Type
                  else Module.Record_Type),
               Is_Private => Def.Def_Kind = Private_Def,
               Parent => Null_Optional_Tree,
               Components => Def.Def_List)));
            if Def.Def_Kind = Record_Def
              and then not Def.Def_Flags.Is_Synchronized
            then
               if Discriminants.Kind = One_List then
                  Lists.Append (Result, Default_Function
                    (Name, Def.Def_List, Discriminants.List));
                  Discriminant_Functions
                    (Name, Discriminants.List, Def.Def_List, Result);
               else
                  Lists.Append
                    (Result, Default_Function (Name, Def.Def_List));
               end if;
            end if;
         when Interface_Def =>
            --  The first parent is extended and the others are implemented
            declare
               Others_List : Lists.List;
            begin
               if Def.Def_Flags.Is_Limited_Interface then
                  Limited_Interfaces.Include (Lower (Id_Str (Name)));
               end if;
               for I in 2 .. Lists.Length (Def.Def_List) loop
                  Lists.Append
                    (Others_List, Lists.Nth_Element (Def.Def_List, I));
               end loop;
               Result := Lists.Make ((1 => Module_Type
                 (Name, Discriminants, Def.Def_Flags,
                  Category =>
                    (if Def.Def_Flags.Is_Task then Module.Task_Interface
                     elsif Def.Def_Flags.Is_Protected
                     then Module.Protected_Interface
                     elsif Def.Def_Flags.Is_Synchronized
                     then Module.Synchronized_Interface
                     elsif Def.Def_Flags.Is_Limited_Interface
                     then Module.Limited_Interface
                     else Module.Nonlimited_Interface),
                  Is_Private => False,
                  Parent =>
                    (if Lists.Is_Empty (Def.Def_List)
                     then Null_Optional_Tree
                     else Lists.Nth_Element (Def.Def_List, 1)),
                  Components => Lists.Empty_List,
                  Interfaces => Others_List)));
               Lists.Append
                 (Result, Default_Function (Name, Lists.Empty_List));
               if Def.Def_Flags.Is_Task then
                  Lists.Append
                    (Result, Task_Number_Function (Name, Is_Abstract => True));
               end if;
            end;
         when Array_Def =>
            Declare_Array (Name, Def, Result);
         when others =>
            if Is_Operation (Def.Def_Tree) then
               Operation.Tree (Tree_Ptr_Of (Def.Def_Tree).all).Aspects :=
                 Semantic_Aspects (Aspects);
            end if;
            Result := Lists.Make ((1 => New_Type (Name, Def.Def_Tree)));
            if Is_Operation (Def.Def_Tree) then
               Declare_Checked_Call (Name, Def.Def_Tree, Aspects, Result);
            end if;
            if Lists.Length (Def.Def_List) = 1 then
               --  The range of a real type
               Declare_Bounds
                 (Name, Name, Lists.Nth_Element (Def.Def_List, 1), "",
                  Result, To_New_Type => True);
            end if;
            if Ada.Strings.Fixed.Index
              (Lower (Subtree_Image (Def.Def_Tree)), "values<") = 0
            then
               --  Not an access type, which Defer_Access_Types might move
               Declare_Alias (Hidden (Name, "Base"), Copy_Tree (Name), Result);
            end if;
      end case;
      if (Def.Def_Kind = Record_Def and then Def.Def_Flags.Is_Tagged)
        or else Def.Def_Kind = Interface_Def
      then
         Declare_Class_Image (Name, False, Result);
      end if;
      Annotation.Add_Annotation
        (Lists.Nth_Element
           (Result,
            (if Def.Def_Kind = Array_Def then Lists.Length (Result) else 1)),
         (if Def.Def_Kind = Direct_Def and then Is_Operation (Def.Def_Tree)
          then Lists.Empty_List
          else Assertions_Of (Aspects)));
      if Def.Def_Kind = Interface_Def then
         for I in 1 .. Lists.Length (Aspects) loop
            declare
               Aspect : constant Optional_Tree := Lists.Nth_Element (Aspects, I);
            begin
               if Tree_Of (Aspect) in Reference.Tree
                 and then Lower (Id_Str
                   (Reference.Tree (Tree_Of (Aspect)).Key)) = "put_image"
               then
                  Complain
                    ("Put_Image cannot be specified for an interface type",
                     Find_Source_Pos (Aspect));
                  return Result;
               end if;
            end;
         end loop;
      end if;
      Append_List (Result, Aspect_Entities (Name, Aspects));
      if (Def.Def_Kind = Record_Def and then Def.Def_Flags.Is_Tagged)
        or else Def.Def_Kind = Interface_Def
      then
         Declare_Class_Image (Name, True, Result);
      end if;
      return Result;
   end Make_Type;

   function Derived_Type (Name, Indication : Optional_Tree)
     return Lists.List is
      Result : Lists.List;
   begin
      if Is_Index_Constraint (Indication) then
         Declare_Index_Bounds (Name, Indication, Result);
         Lists.Append (Result, New_Type (Name, Mark_Of (Indication)));
         Declare_Fits (Name, Result);
      elsif Is_Composite_Constraint (Indication) then
         Declare_Constant
           (Hidden (Name, "Constraint"), Mark_Of (Indication),
            Make_Attribute (Indication, "Constraint"), Result);
         Lists.Append (Result, New_Type (Name, Mark_Of (Indication)));
         Declare_Fits (Name, Result);
      else
         Lists.Append (Result, New_Type (Name, Mark_Of (Indication)));
         Declare_Alias (Hidden (Name, "Base"), Copy_Tree (Name), Result);
         Declare_Bounds
           (Name, Name, Constraint_Of (Indication), "", Result,
            To_New_Type => True);
      end if;
      return Result;
   end Derived_Type;

   function Make_Derived
     (Name : Optional_Tree; Discriminants, Head, Tail : YYSType;
      Is_Formal : Boolean := False)
      return Lists.List is
   --  Is_Formal is True for a formal private extension.  Tail is a record
   --  extension then, for a type that takes the place of the actual type.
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
            Category =>
              (if Tail.Def_Kind = Private_Ext_Def or else Is_Formal
               then
                 (if Head.Def_Flags.Is_Synchronized
                  then Module.Synchronized_Private_Extension
                  elsif Head.Def_Flags.Is_Limited
                  then Module.Limited_Private_Extension
                  else Module.Private_Extension)
               elsif Head.Def_Flags.Is_Limited then Module.Limited_Extension
               else Module.Extension),
            Is_Private => Tail.Def_Kind = Private_Ext_Def,
            Parent => Mark_Of (Head.Def_Tree),
            Components => Tail.Def_List,
            Interfaces => Head.Def_List)))
         do
            if Tail.Def_Kind = Extension_Def
              and then not Head.Def_Flags.Is_Synchronized
            then
               Extension_Functions
                 (Name, Head.Def_Tree,
                  (if Discriminants.Kind = One_List then Discriminants.List
                   else Lists.Empty_List), Tail.Def_List, Result);
               if Discriminants.Kind = One_List then
                  Discriminant_Functions
                    (Name, Discriminants.List, Tail.Def_List, Result,
                     Parent => Head.Def_Tree);
               end if;
               Declare_Class_Image (Name, False, Result);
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
               Is_Ref => False,  --  Any variable can be aliased
               Is_Optional => False,
               Obj_Type => Copy_If_Not_First (Obj_Type, I),
               Obj_Value => Copy_If_Not_First (Value, I));
         begin
            Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Is_Aliased :=
              Flags.Is_Aliased;
            Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Constrained_Aspect :=
              Constrained_Value (Aspects);
            --  TBD: The aspects are shared
            Annotation.Add_Annotation (Decl, Aspects);
            Lists.Append (Result, Decl);
         end;
      end loop;
      return Result;
   end Make_Objects;

   procedure Mark_Aliased (Decls : Lists.List) is
   --  Decls has the declarations of aliased components
   begin
      for I in 1 .. Lists.Length (Decls) loop
         if Tree_Of (Lists.Nth_Element (Decls, I)) in Obj_Decl.Tree then
            Obj_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all)
              .Is_Aliased := True;
         end if;
      end loop;
   end Mark_Aliased;

   function Make_Components
     (Names : Lists.List; Comp_Type, Value : Optional_Tree;
      Aspects : Lists.List) return Lists.List is
     (Make_Objects
        (Names, (others => False),
         Qualifier.Qualify
           (Qualifiers => (others => False), Operand => Comp_Type),
         Value, Aspects));

   function Make_Renaming
     (Name, Obj_Type, Value : Optional_Tree) return Optional_Tree is
     (Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Of (Name)),
         Is_Var => False,
         Is_Const => False,
         Is_Ref => True,
         Is_Optional => False,
         Obj_Type => Obj_Type,
         Obj_Value => Value));

   function Make_Renamings
     (Names : Lists.List; Obj_Type, Value : Optional_Tree)
      return Lists.List is
   begin
      if Lists.Length (Names) > 1 then
         Yyerror ("Only one name can be declared by a renaming",
           At_Token => (One_Tree, Lists.Nth_Element (Names, 2)));
      end if;
      if Tree_Of (Value) in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Of (Value)).Prefix)
        and then Lists.Length (Invocation.Tree (Tree_Of (Value)).Operands) = 1
        and then Is_Range (Lists.Nth_Element
          (Invocation.Tree (Tree_Of (Value)).Operands, 1))
      then
         return Semantics.Slice_Views.Declarations
           (Lists.Nth_Element (Names, 1), Obj_Type, Value);
      end if;
      return Lists.Make
        ((1 => Make_Renaming
                 (Lists.Nth_Element (Names, 1), Obj_Type, Value)));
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

   function Is_Class_Contract (Aspect : Optional_Tree) return Boolean is
   --  Return True for Pre'Class and Post'Class
      Key : constant Optional_Tree :=
        Reference.Tree (Tree_Ptr_Of (Aspect).all).Key;
   begin
      return Lower (Id_Str (Key)) in "pre" | "post"
        and then Is_Class_Mark (Key);
   end Is_Class_Contract;

   function Is_Stable_Aspect (Aspect : Optional_Tree) return Boolean is
     (Lower (Id_Str (Reference.Tree (Tree_Ptr_Of (Aspect).all).Key)) =
        "stable_properties");

   function Stable_Aspect (Aspect : Optional_Tree; For_Type : Boolean)
     return Optional_Tree is
   --  Aspect is Stable_Properties or Stable_Properties'Class.  Check its
   --  syntax, RM 7.3.4 (3/5, 5/5, 7/5, 15/5), and return it as it is needed
   --  by PSC.Trees.Semantics.Stable_Properties, or a null tree.
      use type Unary.Unary_Operator_Enum;
      A : Reference.Tree renames Reference.Tree (Tree_Ptr_Of (Aspect).all);
      Num_Not : Natural := 0;
      Items : Lists.List;
   begin
      if Is_Null (A.Referent) then
         return Null_Optional_Tree;  --  This has been reported
      elsif Tree_Ptr_Of (A.Referent).all not in Invocation.Tree
        or else Invocation.Tree (Tree_Ptr_Of (A.Referent).all).Kind not in
          Invocation.Class_Aggregate | Invocation.Container_Aggregate
        or else Lists.Is_Empty
          (Invocation.Tree (Tree_Ptr_Of (A.Referent).all).Operands)
      then
         Complain ("The value of Stable_Properties must be a list of names "
                   & "of functions, such as (F, G)",
                   Find_Source_Pos (A.Key));
         return Null_Optional_Tree;
      end if;
      Items := Invocation.Tree (Tree_Ptr_Of (A.Referent).all).Operands;
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : Optional_Tree := Lists.Nth_Element (Items, I);
            Pos : constant Src_Pos := Find_Source_Pos (Item);
         begin
            if Tree_Ptr_Of (Item).all in Unary.Tree
              and then Unary.Tree (Tree_Ptr_Of (Item).all).Operator =
                Unary.Not_Op
            then
               if For_Type then
                  Complain ("""not"" is only allowed in the aspect "
                            & "Stable_Properties of a subprogram", Pos);
                  return Null_Optional_Tree;
               end if;
               Num_Not := Num_Not + 1;
               Item := Unary.Tree (Tree_Ptr_Of (Item).all).Operand;
            end if;
            if Tree_Ptr_Of (Item).all not in Identifier.Tree
              and then Tree_Ptr_Of (Item).all not in Selection.Tree
              and then Tree_Ptr_Of (Item).all not in Qualified_Name.Tree
            then
               Complain ("The name of a function is expected here", Pos);
               return Null_Optional_Tree;
            end if;
         end;
      end loop;
      if Num_Not not in 0 | Lists.Length (Items) then
         Complain ("Either all or none of the stable properties must have "
                   & """not""", Find_Source_Pos (A.Key));
         return Null_Optional_Tree;
      end if;
      PSC.Ada_Aspects.Has_Stable_Properties := True;
      if Is_Class_Mark (A.Key) then
         --  They become part of the class-wide postconditions
         PSC.Ada_Aspects.Has_Class_Contracts := True;
      end if;
      return Reference.Make
        (Key => Id_Tree
           ((if Is_Class_Mark (A.Key) then "Stable_Properties@Class"
             else "Stable_Properties"), Find_Source_Pos (A.Key)),
         Referent => A.Referent);
   end Stable_Aspect;

   function Is_No_Return (Aspect : Optional_Tree) return Boolean is
   --  Return True for No_Return, and note that it is used
   begin
      if Lower (Id_Str (Reference.Tree (Tree_Ptr_Of (Aspect).all).Key)) =
        "no_return"
      then
         PSC.Ada_Aspects.Has_No_Return := True;
         return True;
      end if;
      return False;
   end Is_No_Return;

   procedure Set_No_Return (Decls : Lists.List) is
   --  Handle pragma No_Return, which comes after Decls in the same
   --  declarative part, RM J.15.2.  It is for all subprograms that have been
   --  declared there with one of the names.
      Names : constant Lists.List := No_Return_Names;
      Is_Found : Boolean;

      procedure Visit (Decls : Lists.List; Name : Optional_Tree) is
      begin
         for I in 1 .. Lists.Length (Decls) loop
            if Is_Null (Lists.Nth_Element (Decls, I)) then
               null;
            elsif Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
              Operation.Tree
            then
               declare
                  Op : Operation.Tree renames Operation.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all);
                  Pos : constant Src_Pos := Find_Source_Pos (Name);
               begin
                  if Lower (Subtree_Image (Op.Name)) =
                    Lower (Subtree_Image (Name))
                    and then not (Op.Is_Def and then Is_Found)
                    --  not for a body that follows the declaration
                  then
                     Is_Found := True;
                     Lists.Append
                       (Op.Aspects, Reference.Make
                          (Key => Id_Tree ("No_Return", Pos),
                           Referent => Id_Tree ("#true", Pos)));
                  end if;
               end;
            elsif Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in Module.Tree
              and then Lower (Subtree_Image (Module.Tree (Tree_Ptr_Of
                (Lists.Nth_Element (Decls, I)).all).Name)) =
                  Lower (Subtree_Image (Name))
            then
               --  A generic subprogram
               Visit (Module.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Decls, I)).all).Module_Exports, Name);
            end if;
         end loop;
      end Visit;
   begin
      No_Return_Names := Lists.Empty_List;
      PSC.Ada_Aspects.Has_No_Return := True;
      for N in 1 .. Lists.Length (Names) loop
         Is_Found := False;
         Visit (Decls, Lists.Nth_Element (Names, N));
         if not Is_Found then
            Complain
              ("""" & Subtree_Image (Lists.Nth_Element (Names, N))
               & """ is not a subprogram that is declared in the same "
               & "declarative part",
               Find_Source_Pos (Lists.Nth_Element (Names, N)));
         end if;
      end loop;
   end Set_No_Return;

   function No_Return_Of (Aspects : Lists.List) return Lists.List is
   --  Return a list with only the aspect No_Return, if that is given
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if Is_No_Return (Lists.Nth_Element (Aspects, I)) then
            Lists.Append (Result, Lists.Nth_Element (Aspects, I));
         end if;
      end loop;
      return Result;
   end No_Return_Of;

   function Semantic_Aspects (Aspects : Lists.List) return Lists.List is
   --  Return the aspects that are checked by the semantic phase
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if Is_Class_Contract (Lists.Nth_Element (Aspects, I)) then
            declare
               Aspect : Reference.Tree renames Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
            begin
               PSC.Ada_Aspects.Has_Class_Contracts := True;
               Lists.Append (Result, Reference.Make
                 (Key => Id_Tree
                    ((if Lower (Id_Str (Aspect.Key)) = "pre"
                      then "Pre@Class" else "Post@Class"),
                     Find_Source_Pos (Aspect.Key)),
                  Referent => Aspect.Referent));
            end;
         elsif Is_Stable_Aspect (Lists.Nth_Element (Aspects, I)) then
            declare
               Aspect : constant Optional_Tree := Stable_Aspect
                 (Lists.Nth_Element (Aspects, I), For_Type => False);
            begin
               if Not_Null (Aspect) then
                  Lists.Append (Result, Aspect);
               end if;
            end;
         elsif Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Aspects, I)).all).Key)) in
             "allows_exit" | "parallel_iterator" | "parallel_calls"
               | "global" | "global'class" | "use_formal" | "nonblocking"
               | "pre" | "post" | "synchronization" | "static"
           or else Is_No_Return (Lists.Nth_Element (Aspects, I))
         then
            Lists.Append (Result, Lists.Nth_Element (Aspects, I));
         end if;
      end loop;
      return Result;
   end Semantic_Aspects;

   function Is_Global (Aspect : Optional_Tree) return Boolean is
     (Lower (Id_Str (Reference.Tree (Tree_Ptr_Of (Aspect).all).Key)) in
        "global" | "global'class");

   function Has_Global (Aspects : Lists.List) return Boolean is
     (for some I in 1 .. Lists.Length (Aspects) =>
        Is_Global (Lists.Nth_Element (Aspects, I)));

   function Is_Nonblocking (Aspect : Optional_Tree) return Boolean is
     (Lower (Id_Str (Reference.Tree (Tree_Ptr_Of (Aspect).all).Key)) =
        "nonblocking");

   function Has_Nonblocking (Aspects : Lists.List) return Boolean is
     (for some I in 1 .. Lists.Length (Aspects) =>
        Is_Nonblocking (Lists.Nth_Element (Aspects, I)));

   function Unit_Aspects
     (Aspects : Lists.List; Global, Nonblocking : Boolean := True)
      return Lists.List is
   --  Return the aspects Global and Nonblocking, if they are given and asked
   --  for, and No_Return
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if (Global and then Is_Global (Lists.Nth_Element (Aspects, I)))
           or else (Nonblocking
                    and then Is_Nonblocking (Lists.Nth_Element (Aspects, I)))
           or else Is_No_Return (Lists.Nth_Element (Aspects, I))
         then
            Lists.Append (Result, Lists.Nth_Element (Aspects, I));
         end if;
      end loop;
      return Result;
   end Unit_Aspects;

   function Aspect_Definition (Aspects : Lists.List; Mark : String)
     return Optional_Tree is
   --  Return the definition of the aspect Mark, or a null tree
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) = Mark then
               return Aspect.Referent;
            end if;
         end;
      end loop;
      return Null_Optional_Tree;
   end Aspect_Definition;

   function Preelab_Aspects (Aspects : Lists.List) return Lists.List is
   --  Return the aspect Preelaborable_Initialization, if it is given
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key)) =
            "preelaborable_initialization"
         then
            Lists.Append (Result, Lists.Nth_Element (Aspects, I));
         end if;
      end loop;
      return Result;
   end Preelab_Aspects;

   function Formal_Aspects (Aspects : Lists.List) return Lists.List is
   --  Return the aspects of a formal type that matter
      Result : Lists.List := Unit_Aspects (Aspects, Global => False);
   begin
      Append_List (Result, Preelab_Aspects (Aspects));
      return Result;
   end Formal_Aspects;

   procedure No_Nonblocking (Op : Operation.Tree; Whose : String) is
   --  Report the aspect Nonblocking if it is given for Op
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         if Is_Nonblocking (Lists.Nth_Element (Op.Aspects, I)) then
            Complain
              ("The aspect Nonblocking can't be specified for " & Whose,
               Find_Source_Pos (Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all).Key));
         end if;
      end loop;
   end No_Nonblocking;

   function Assertions_Of (Aspects : Lists.List) return Lists.List is
   --  Return the aspects other than Global, Pre'Class and Post'Class, which
   --  are handled by the semantic phase.  Preconditions and postconditions
   --  are not evaluated if the assertion policy is Ignore.
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if not Is_Global (Lists.Nth_Element (Aspects, I)) then
            declare
               Aspect : Reference.Tree renames Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
               Mark : constant String := Lower (Id_Str (Aspect.Key));
            begin
               if Mark in "pre" | "post" and then Not_Null (Aspect.Referent)
               then
                  Aspect.Referent := Unless_Ignored
                    ((if Is_Class_Mark (Aspect.Key) then Mark & "'class"
                      else Mark), Aspect.Referent);
               end if;
            end;
            if not Is_Class_Contract (Lists.Nth_Element (Aspects, I))
              and then not Is_Stable_Aspect (Lists.Nth_Element (Aspects, I))
            then
               Lists.Append (Result, Lists.Nth_Element (Aspects, I));
            end if;
         end if;
      end loop;
      return Result;
   end Assertions_Of;

   procedure No_Global (Aspects : Lists.List) is
   --  Report the aspect Global of an entity that can't have it
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         if Is_Global (Lists.Nth_Element (Aspects, I)) then
            Complain (Not_For_Global, Find_Source_Pos
              (Reference.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Aspects, I)).all).Key));
         end if;
      end loop;
   end No_Global;

   procedure No_Predicate (Aspects : Lists.List) is
   --  Report the predicates of an entity that is not a subtype
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Key : Optional_Tree renames Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key;
         begin
            if Lower (Id_Str (Key)) in
              "static_predicate" | "dynamic_predicate" | "predicate_failure"
            then
               Complain ("only a type or subtype can have a predicate",
                         Find_Source_Pos (Key));
            end if;
         end;
      end loop;
   end No_Predicate;

   procedure Note_Global (Aspect : YYSType) is
   begin
      if (Is_Global (Aspect.Tree) or else Is_Nonblocking (Aspect.Tree))
        and then not Semantics.Globals.Is_In_Library
          (Find_Source_Pos (Aspect.Tree))
      then
         Semantics.Globals.Is_Used := True;
      end if;
   end Note_Global;

   procedure Note_Parallel
     (Token : YYSType; Pos : Src_Pos;
      Iter : Optional_Tree := Null_Optional_Tree) is
   --  Have a parallel construct checked, which starts with Token.  The tree
   --  for it has position Pos, and Iter is the iterator of a loop.
   begin
      if not Semantics.Globals.Is_In_Library (Token.Source_Pos) then
         Semantics.Globals.Is_Used := True;
         Semantics.Globals.Set_Policy
           (Pos, Start => Token.Source_Pos,
            Iterable =>
              (if Not_Null (Iter)
                 and then Tree_Ptr_Of (Iter).all in Iterator.Tree
               then Find_Source_Pos
                 (Iterator.Tree (Tree_Ptr_Of (Iter).all).Obj_Value)
               else PSC.Source_Positions.Null_Source_Position),
            Checks => Policy_Here.In_Parallel);
      end if;
   end Note_Parallel;

   procedure Note_Task (Name : Optional_Tree) is
   --  Have the body of the task checked for conflicts, if a policy says so
      Checks : constant Semantics.Globals.Conflict_Checks :=
        Policy_Here.In_Tasks;
      Pos : constant Src_Pos := Find_Source_Pos (Name);
      use type Semantics.Globals.Conflict_Checks;
   begin
      if Checks /= Semantics.Globals.No_Conflicts
        and then not Semantics.Globals.Is_In_Library (Pos)
      then
         Semantics.Globals.Is_Used := True;
         Semantics.Globals.Set_Policy
           (Pos, Start => Pos, Checks => Checks,
            Iterable => PSC.Source_Positions.Null_Source_Position);
      end if;
   end Note_Task;

   function Global_Element (Mode : Optional_Tree; Names : Lists.List)
     return Optional_Tree is
     (Reference.Make
        (Key => Mode, Referent => Invocation.Make
           (Kind => Invocation.Container_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Names,
            Source_Pos => Find_Source_Pos (Mode))));

   function Make_Global (Key : YYSType; Elements : Lists.List)
     return YYSType is
   --  Return Global => (Mode => (Name, ...), ...), for
   --  PSC.Trees.Semantics.Globals
      Pos : constant PSC.Source_Positions.Source_Position :=
        Find_Source_Pos (Key.Tree);
   begin
      if Lower (Id_Str (Key.Tree)) not in "global" | "global'class" then
         Complain ("Only the aspect Global can have a value with a mode",
                   Pos);
      end if;
      if not Semantics.Globals.Is_In_Library (Pos) then
         Semantics.Globals.Is_Used := True;
      end if;
      return (One_Tree, Reference.Make
        (Key => Key.Tree, Referent => Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Id_Tree ("Global@", Pos),
            Operands => Elements,
            Source_Pos => Pos)));
   end Make_Global;

   procedure Set_Aspects
     (Units : Lists.List; Aspects : Lists.List; Is_Pure : Boolean) is
   --  Set the aspects of the package that is the last one of Units
      Unit : Module.Tree renames Module.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (Units, Lists.Length (Units))).all);
      Pure : Boolean := Is_Pure;
   begin
      No_Predicate (Aspects);
      Unit.Aspects := Unit_Aspects (Aspects);
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) = "pure"
              and then not (Is_Id (Aspect.Referent)
                and then Lower (Id_Str (Aspect.Referent)) in
                  "false" | "#false")
            then
               Pure := True;
            end if;
         end;
      end loop;
      if Pure then
         Lists.Append (Unit.Aspects, Reference.Make
           (Key => Id_Tree ("Pure", Find_Source_Pos (Unit.Name)),
            Referent => Id_Tree ("#True", Find_Source_Pos (Unit.Name))));
      end if;
   end Set_Aspects;

   procedure Check_Contracts
     (Aspects : Lists.List; Name : Optional_Tree; Is_Function : Boolean) is
   --  Report the attributes Old and Result where they aren't allowed in the
   --  contracts of Name, a subprogram, entry or access-to-subprogram type:
   --  RM 6.1.1 (27/5, 30/3)

      function Simple_Name (OT : Optional_Tree) return String is
      --  Return the last part of a name, without the mark of an operator
        (if Not_Null (OT) and then Tree_Ptr_Of (OT).all in Selection.Tree
         then Simple_Name (Selection.Tree (Tree_Ptr_Of (OT).all).Selector)
         elsif Is_Id (OT) and then Id_Str (OT)'Length > 1
           and then Id_Str (OT) (Id_Str (OT)'First) = '!'
         then Ada.Strings.Fixed.Tail
           (Lower (Id_Str (OT)), Id_Str (OT)'Length - 1)
         elsif Is_Id (OT) then Lower (Id_Str (OT))
         elsif Not_Null (OT)
           and then Tree_Ptr_Of (OT).all in Invocation.Tree
           and then Lists.Is_Empty
             (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands)
         then Simple_Name (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
         else "");

      procedure Check (OT : Optional_Tree; In_Post : Boolean) is
      begin
         if Is_Null (OT) then
            return;
         end if;
         declare
            T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
         begin
            if T in Property.Tree then
               declare
                  Attribute : constant String :=
                    Lower (Id_Str (Property.Tree (T).Property_Id));
                  Prefix : constant Optional_Tree := Property.Tree (T).Operand;
               begin
                  if Attribute = "@old" and then not In_Post then
                     Complain ("'Old is only allowed in a postcondition",
                               Find_Source_Pos (OT));
                  elsif Attribute = "@result" then
                     if not In_Post then
                        Complain ("'Result is only allowed in a "
                                  & "postcondition", Find_Source_Pos (OT));
                     elsif not Is_Function then
                        Complain ("'Result is only allowed in the "
                                  & "postcondition of a function",
                                  Find_Source_Pos (OT));
                     elsif Simple_Name (Prefix) /= Simple_Name (Name) then
                        Complain ("the prefix of 'Result must be "
                                  & Id_Str (Name), Find_Source_Pos (OT));
                     end if;
                  end if;
               end;
            end if;
            for I in 1 .. Num_Operands (T) loop
               Check (Nth_Operand (T, I), In_Post);
            end loop;
         end;
      end Check;

   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
            Mark : constant String := Lower (Id_Str (Aspect.Key));
         begin
            if Mark in "pre" | "post"
              and then not Semantics.Globals.Is_In_Library
                (Find_Source_Pos (Aspect.Key))
            then
               Check (Aspect.Referent, In_Post => Mark = "post");
            end if;
         end;
      end loop;
   end Check_Contracts;

   procedure Declare_Checked_Call
     (Name, Profile : Optional_Tree; Aspects : Lists.List;
      To : in out Lists.List) is
   --  If access-to-subprogram type Name has the aspects Pre or Post, then
   --  declare the "notional wrapper subprogram" of RM 6.1.1 (40.a/5):
   --     procedure Name@Call (@Target : Name; <Profile>) with Pre, Post is
   --     begin
   --        @Target (<parameters>);
   --     end;
   --  The calls through values of the type become calls of it, except those
   --  in its own body.  See Strict_Ada.Checked_Call.
      Pos : constant Src_Pos := Find_Source_Pos (Name);
      Type_Op : Operation.Tree renames Operation.Tree
        (Tree_Ptr_Of (Qualifier.Unqualified_Tree (Profile)).all);
      Is_Function : constant Boolean :=
        not Lists.Is_Empty (Type_Op.Operation_Outputs);
      Inputs, Args : Lists.List;
      Result, Call : Optional_Tree;
   begin
      if (for all I in 1 .. Lists.Length (Aspects) =>
            Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key)) not in
                "pre" | "post"
            or else Is_Class_Mark (Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key))
      then
         return;
      end if;
      Check_Contracts (Aspects, Name, Is_Function);
      Lists.Append
        (Inputs, Make_Parameter
           (Id_Tree ("@Target", Pos), Param_Decl.Default_Param,
            Copy_Tree (Name), Null_Optional_Tree));
      for I in 1 .. Lists.Length (Type_Op.Operation_Inputs) loop
         declare
            Input : constant Optional_Tree :=
              Lists.Nth_Element (Type_Op.Operation_Inputs, I);
         begin
            Lists.Append (Inputs, Copy_Tree (Input));
            Lists.Append
              (Args, Id_Tree
                 (Id_Str (Param_Decl.Tree (Tree_Ptr_Of (Input).all).Name),
                  Pos));
         end;
      end loop;
      Result := Make_Operation
        (Hidden (Name, "Call"),
         (if Is_Function then Operation.Function_Operation
          else Operation.Procedure_Operation),
         Inputs, Null_Optional_Tree);
      Call := Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Id_Tree ("@Target", Pos),
         Operands => Args,
         Source_Pos => Pos);
      declare
         Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Result).all);
      begin
         if Is_Function then
            Op.Operation_Outputs := Lists.Make
              ((1 => Copy_Tree
                  (Lists.Nth_Element (Type_Op.Operation_Outputs, 1))));
            Op.Is_Expression_Function := True;
            Op.Statements := Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Call)),
               Source_Pos => Pos);
         else
            Op.Statements := Call;
         end if;
         Op.Is_Def := True;
         Op.Aspects := Unit_Aspects (Aspects);
      end;
      Add_Contracts (Result, Aspects);
      Lists.Append (To, Result);
      PSC.Ada_Aspects.Has_Access_Contracts := True;
   end Declare_Checked_Call;

   procedure Add_Contracts (Spec : Optional_Tree; Aspects : Lists.List) is
   --  Add the aspects Pre and Post to Spec, a formal subprogram, or the
   --  profile of an access-to-subprogram type (RM 6.1.1 (1/5))
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Spec).all);
      Contracts : Lists.List;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Key : Optional_Tree renames Reference.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Aspects, I)).all).Key;
         begin
            if Lower (Id_Str (Key)) in "pre" | "post"
              and then not Is_Class_Mark (Key)
            then
               Lists.Append (Contracts, Lists.Nth_Element (Aspects, I));
            end if;
         end;
      end loop;
      if not Lists.Is_Empty (Contracts) then
         Annotation.Add_Annotation (Spec, Assertions_Of (Contracts));
         Op.Has_Contract := True;
         Op.Post_Is_Ignored :=
           Is_Ignored ("post", Find_Source_Pos (Spec));
      end if;
   end Add_Contracts;

   function Declare_Operation (Spec : YYSType; Aspects : Lists.List)
     return YYSType is
   begin
      No_Predicate (Aspects);
      Check_Variadic (Aspects, Spec.Tree);
      Check_Contracts
        (Aspects, Operation.Tree (Tree_Ptr_Of (Spec.Tree).all).Name,
         Is_Function => not Lists.Is_Empty
           (Operation.Tree (Tree_Ptr_Of (Spec.Tree).all).Operation_Outputs));
      Annotation.Add_Annotation (Spec.Tree, Assertions_Of (Aspects));
      declare
         Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Spec.Tree).all);
         Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
      begin
         Op.Aspects := Semantic_Aspects (Aspects);
         Op.Post_Is_Ignored := Is_Ignored ("post", Pos);
         Op.Class_Post_Is_Ignored := Is_Ignored ("post'class", Pos);
      end;
      return (One_List, Lists.Make ((1 => Spec.Tree)));
   end Declare_Operation;

   procedure Change_Class_Wide_Returns (Op : Operation.Tree);

   function Define_Operation
     (Spec : YYSType; Statements : Optional_Tree; Aspects : Lists.List;
      Is_Expression : Boolean := False) return YYSType is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Spec.Tree).all);
   begin
      Op.Is_Def := True;
      Op.Is_Expression_Function := Is_Expression;
      Op.Statements := Statements;
      if not Is_Expression then
         Change_Class_Wide_Returns (Op);
      end if;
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

   function Decl_Name (Decl : Optional_Tree) return String is
   --  Return the name that is declared by Decl, in lower case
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

   procedure Defer_Access_Types (Decls : in out Lists.List) is
   --  Move the declaration of an access type after that of its designated
   --  type, if that is a scalar or array type that was incomplete.  Its
   --  parameters must be known for Access_Values to be instantiated.
      Num : constant Natural := Lists.Length (Decls);

      function Decl (I : Positive) return Optional_Tree is
        (Lists.Nth_Element (Decls, I));

      function Is_Type (I : Positive) return Boolean is
        (Not_Null (Decl (I))
         and then Tree_Ptr_Of (Decl (I)).all in Type_Decl.Tree);

      function Mentions (I : Positive; Name : String) return Boolean is
        (Not_Null (Decl (I))
         and then Ada.Strings.Fixed.Index
           (Lower (Subtree_Image (Decl (I))), Name) > 0);

      function Designated (I : Positive) return String is
      --  Return the name of the designated type of an access type, or ""
         Marker : constant String := "values<";
         Image : constant String :=
           (if Is_Type (I) then Lower (Subtree_Image (Type_Decl.Tree
              (Tree_Ptr_Of (Decl (I)).all).Type_Definition)) else "");
         First : constant Natural := Ada.Strings.Fixed.Index (Image, Marker);
         Last : Natural;
      begin
         if First = 0 then
            return "";
         end if;
         Last := Ada.Strings.Fixed.Index (Image, ">", From => First);
         return (if Last = 0 then ""
                 else Image (First + Marker'Length .. Last - 1));
      end Designated;

      function Place_For (I : Positive) return Natural is
      --  Return the index of the declaration after which the one at I should
      --  be moved, or 0
         Name : constant String :=
           (if Is_Type (I) then Decl_Name (Decl (I)) else "");
         Wanted : constant String := Designated (I);
      begin
         if Wanted = "" then
            return 0;
         end if;
         for J in I + 1 .. Num loop
            if Mentions (J, Name) then
               return 0;
            elsif Is_Type (J) and then Decl_Name (Decl (J)) = Wanted then
               return J;
            end if;
         end loop;
         return 0;
      end Place_For;

      Places : array (1 .. Num) of Natural := (others => 0);
      Result : Lists.List;
   begin
      for I in Places'Range loop
         Places (I) := Place_For (I);
      end loop;
      if (for all P of Places => P = 0) then
         return;
      end if;
      for I in Places'Range loop
         if Places (I) = 0 then
            Lists.Append (Result, Decl (I));
            for J in 1 .. I - 1 loop
               if Places (J) = I then
                  Lists.Append (Result, Decl (J));
               end if;
            end loop;
         end if;
      end loop;
      if Lists.Length (Result) = Num then
         --  Otherwise one of them designates another
         Decls := Result;
      end if;
   end Defer_Access_Types;

   procedure Defer_Constraints
     (Decls : in out Lists.List; First : Positive := 1) is
   --  A discriminant constraint can be given before the type is completed:
   --     type T (D : Integer) is private;
   --     subtype S is T (5);
   --  or as the constraint of an access type.  Move each S@Constraint that
   --  precedes T@Constrain in Decls to the end of the declarations that
   --  belong to T.  Only consider the types declared at First or later.

      function Has_Suffix (Name, Suffix : String) return Boolean is
        (Name'Length > Suffix'Length
         and then Name (Name'Last - Suffix'Length + 1 .. Name'Last) = Suffix);

      function Is_Constraint_Name (Name : String) return Boolean is
        (Has_Suffix (Name, "@constraint"));

      function Constrained_Type (Decl : Optional_Tree) return String is
      --  Return the name of the type to which the constraint applies if Decl
      --  is a declaration of S@Constraint
         Value, Prefix : Optional_Tree;
      begin
         if Is_Null (Decl) or else Tree_Ptr_Of (Decl).all not in Obj_Decl.Tree
           or else not Has_Suffix (Decl_Name (Decl), "@constraint")
         then
            return "";
         end if;
         Value := Obj_Decl.Tree (Tree_Ptr_Of (Decl).all).Obj_Value;
         if Is_Null (Value) or else Tree_Ptr_Of (Value).all not in Property.Tree
         then
            return "";
         end if;
         Value := Property.Tree (Tree_Ptr_Of (Value).all).Operand;
         if Is_Null (Value)
           or else Tree_Ptr_Of (Value).all not in Invocation.Tree
         then
            return "";
         end if;
         Prefix := Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix;
         return (if Is_Id (Prefix) then Lower (Id_Str (Prefix)) else "");
      end Constrained_Type;

      function Designates (Name, Type_Name : String) return Boolean is
      --  Return True if Name is declared in Decls as an access type with
      --  Type_Name as its designated type
      begin
         for I in 1 .. Lists.Length (Decls) loop
            declare
               Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            begin
               if Not_Null (Decl)
                 and then Tree_Ptr_Of (Decl).all in Type_Decl.Tree
                 and then Decl_Name (Decl) = Name
               then
                  return Ada.Strings.Fixed.Index
                    (Lower (Subtree_Image (Type_Decl.Tree
                       (Tree_Ptr_Of (Decl).all).Type_Definition)),
                     "values<" & Type_Name & ">") > 0;
               end if;
            end;
         end loop;
         return False;
      end Designates;

      function Belongs (Decl, Constraint : Optional_Tree) return Boolean is
      --  Return True if Decl is a function that belongs to the same subtype
      --  as Constraint
         Name : constant String := Decl_Name (Constraint);
      begin
         return Not_Null (Decl) and then Tree_Ptr_Of (Decl).all in Operation.Tree
           and then Is_Constraint_Name (Name)
           and then Ada.Strings.Fixed.Index
             (Decl_Name (Decl), Name (Name'First .. Name'Last - 10)) = 1;
      end Belongs;

      Suffix : constant String := "@constrain";
      I : Positive := First;
   begin
      while I <= Lists.Length (Decls) loop
         declare
            Name : constant String :=
              Decl_Name (Lists.Nth_Element (Decls, I));
            Kept, Moved : Lists.List;
            Last : Natural := I;
         begin
            if Has_Suffix (Name, Suffix) then
               declare
                  Type_Name : constant String :=
                    Name (Name'First .. Name'Last - Suffix'Length);
               begin
                  for J in 1 .. I - 1 loop
                     declare
                        Decl : constant Optional_Tree :=
                          Lists.Nth_Element (Decls, J);
                        Of_Type : constant String := Constrained_Type (Decl);
                     begin
                        if Of_Type /= ""
                          and then (Of_Type = Type_Name
                                    or else Designates (Of_Type, Type_Name))
                        then
                           Lists.Append (Moved, Decl);
                        elsif (for some K in 1 .. Lists.Length (Moved) =>
                          Belongs (Decl, Lists.Nth_Element (Moved, K)))
                        then
                           --  S@Fits and so on
                           Lists.Append (Moved, Decl);
                        else
                           Lists.Append (Kept, Decl);
                        end if;
                     end;
                  end loop;
                  if not Lists.Is_Empty (Moved) then
                     while Last < Lists.Length (Decls)
                       and then Ada.Strings.Fixed.Index
                         (Decl_Name (Lists.Nth_Element (Decls, Last + 1)),
                          Type_Name & "@") = 1
                     loop
                        Last := Last + 1;
                     end loop;
                     for J in I .. Last loop
                        Lists.Append (Kept, Lists.Nth_Element (Decls, J));
                     end loop;
                     Append_List (Kept, Moved);
                     for J in Last + 1 .. Lists.Length (Decls) loop
                        Lists.Append (Kept, Lists.Nth_Element (Decls, J));
                     end loop;
                     Decls := Kept;
                     I := Last;
                  end if;
               end;
            end if;
         end;
         I := I + 1;
      end loop;
   end Defer_Constraints;

   procedure Complete_Private_Types
     (Visible_Part, Private_Part : in out Lists.List) is
   --  Remove the private types and the deferred constants from Visible_Part
   --  and put their full declarations at its end instead, together with
   --  everything that precedes these in Private_Part.
   --  So a private type can be completed by any kind of type, and it can have
   --  discriminants.  The full declaration refers to the private one, so that
   --  the semantic phase can tell what is visible (see Has_Full_View).
   --  An expression function that uses a deferred constant is split, and its
   --  second part put after these declarations.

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
      Constants : Lists.List;
      --  The deferred constants so far that are completed in Private_Part
      Completions : Lists.List;
      --  The expression functions that follow the full declarations

      function Uses_Constant (Value : Optional_Tree) return Boolean is
      --  Return True if one of the Constants might be named in Value
         Image : constant String := ' ' & Lower (Subtree_Image (Value)) & ' ';

         function Is_Part (C : Character) return Boolean is
           (C in 'a' .. 'z' | '0' .. '9' | '_' | '@' | '#');

         function Is_Named (Name : String) return Boolean is
           (for some I in Image'First + 1 .. Image'Last - Name'Length =>
              Image (I .. I + Name'Length - 1) = Name
              and then not Is_Part (Image (I - 1))
              and then not Is_Part (Image (I + Name'Length)));
      begin
         return (for some I in 1 .. Lists.Length (Constants) =>
                   Is_Named (Name_Of (Lists.Nth_Element (Constants, I))));
      end Uses_Constant;

      procedure Split_Function (Decl : Optional_Tree) is
      --  If Decl is an expression function that uses a deferred constant,
      --  change it into a declaration, and add the expression function that
      --  completes it to Completions, so that the constant has its value.
      begin
         if Lists.Is_Empty (Constants) or else Is_Null (Decl)
           or else Tree_Ptr_Of (Decl).all not in Operation.Tree
           or else Ada.Strings.Fixed.Index (Name_Of (Decl), "@") > 0
           --  Not for the default value of a type
         then
            return;
         end if;
         declare
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Decl).all);
            Completion : Optional_Tree;
         begin
            if Op.Is_Expression_Function and then Uses_Constant (Op.Statements)
            then
               Completion := Operation.Make
                 (Name => Copy_Tree (Op.Name),
                  Operation_Kind => Op.Operation_Kind,
                  Operation_Inputs => Copy_List (Op.Operation_Inputs),
                  Operation_Outputs => Copy_List (Op.Operation_Outputs),
                  Preconditions => Null_Optional_Tree,
                  Postconditions => Null_Optional_Tree,
                  Is_Def => True,
                  Is_Expression_Function => True,
                  Statements => Op.Statements);
               Lists.Append (Completions, Completion);
               Op.Is_Def := False;
               Op.Is_Expression_Function := False;
               Op.Statements := Null_Optional_Tree;
            end if;
         end;
      end Split_Function;

      procedure Check_Nonblocking (Name : String) is
      --  Report the aspect Nonblocking of the full view of type Name
      begin
         for I in 1 .. Lists.Length (Private_Part) loop
            if Name_Of (Lists.Nth_Element (Private_Part, I)) =
              Name & "@blocking"
            then
               No_Nonblocking
                 (Operation.Tree (Tree_Ptr_Of
                    (Lists.Nth_Element (Private_Part, I)).all),
                  "the full view of a private type, only for the partial "
                  & "view");
            end if;
         end loop;
      end Check_Nonblocking;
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
                     Check_Nonblocking (Name_Of (Decl));
                     if Is_Private_Type (Decl)
                       and then Tree_Ptr_Of (Lists.Nth_Element
                         (Private_Part, J)).all in Type_Decl.Tree
                     then
                        Type_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                          (Private_Part, J)).all).Partial_View := Decl;
                     elsif not Is_Private_Type (Decl)
                       and then Tree_Ptr_Of (Lists.Nth_Element
                         (Private_Part, J)).all in Obj_Decl.Tree
                     then
                        Obj_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                          (Private_Part, J)).all).Partial_View := Decl;
                     end if;
                     if Tree_Ptr_Of (Decl).all in Obj_Decl.Tree then
                        Tree_Ptr_Of (Lists.Nth_Element (Private_Part, J)).Place
                          := Deferred_Constant;
                     end if;
                     exit;
                  end if;
               end loop;
            end if;
            if Completion = 0 then
               Split_Function (Decl);
               Lists.Append (New_Visible, Decl);
            else
               if Tree_Ptr_Of (Decl).all in Obj_Decl.Tree then
                  Lists.Append (Constants, Decl);
               end if;
               Last := Natural'Max (Last, Completion);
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
            declare
               Decl : constant Optional_Tree :=
                 Lists.Nth_Element (Private_Part, I);
               Name : constant String := Name_Of (Decl);
            begin
               if Name /= ""
                 and then not (for some J in Name'First + 1 .. Name'Last =>
                                 Name (J) = '@')
                 and then not
                   (for some J in 1 .. Lists.Length (Visible_Part) =>
                      Name_Of (Lists.Nth_Element (Visible_Part, J)) = Name)
               then
                  Tree_Ptr_Of (Decl).From_Private_Part := True;
               end if;
            end;
            Lists.Append (New_Visible, Lists.Nth_Element (Private_Part, I));
         else
            Lists.Append (New_Private, Lists.Nth_Element (Private_Part, I));
         end if;
      end loop;
      Append_List (New_Visible, Completions);
      Visible_Part := New_Visible;
      Private_Part := New_Private;
   end Complete_Private_Types;

   procedure Allow_Class_Contracts (Items, Tagged_Types : Lists.List);

   procedure Add_Checked_Operations (Visible_Part, Private_Part : in out Lists.List)
   is
   --  For each operation S with the aspect Pre'Class, declare S@Checked.  The
   --  tagged types of the package become class-wide in its parameters, and it
   --  calls S.  Dispatching calls of S are changed to calls of it, which
   --  check the precondition of S.  See "Dispatching calls" in
   --  design/rm_6_1_1_class_wide_contracts_plan.md.
      Tagged_Types : Lists.List;

      function Is_Operation (Item : Optional_Tree) return Boolean is
        (Not_Null (Item) and then Tree_Ptr_Of (Item).all in Operation.Tree
         and then Is_Id (Operation.Tree (Tree_Ptr_Of (Item).all).Name));

      procedure Note_Tagged_Types (Items : Lists.List) is
      --  Each tagged type has an operation "@Class_Image"
      begin
         for I in 1 .. Lists.Length (Items) loop
            if Is_Operation (Lists.Nth_Element (Items, I)) then
               declare
                  Op : Operation.Tree renames Operation.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all);
               begin
                  if Id_Str (Op.Name) = "@Class_Image" then
                     Lists.Append
                       (Tagged_Types, Param_Decl.Tree (Tree_Ptr_Of
                          (Lists.Nth_Element (Op.Operation_Inputs, 1)).all)
                             .Param_Type);
                  end if;
               end;
            end if;
         end loop;
      end Note_Tagged_Types;

      function Class_Wide (Mark : Optional_Tree) return Optional_Tree is
      --  Return a copy of Mark, or T'Class if it is a tagged type T
      begin
         if Is_Id (Mark)
           and then (for some I in 1 .. Lists.Length (Tagged_Types) =>
             Lower (Id_Str (Lists.Nth_Element (Tagged_Types, I))) =
               Lower (Id_Str (Mark)))
         then
            return Qualifier.Qualify
              (Qualifiers =>
                 (Qualifier.Is_Polymorphic => True, others => False),
               Operand => Copy_Tree (Mark));
         else
            return Copy_Tree (Mark);
         end if;
      end Class_Wide;

      function With_Class_Wide (Params : Lists.List) return Lists.List is
         Result : Lists.List;
         Param  : Optional_Tree;
      begin
         for I in 1 .. Lists.Length (Params) loop
            Param := Copy_Tree (Lists.Nth_Element (Params, I));
            if Tree_Ptr_Of (Param).all in Param_Decl.Tree then
               Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type :=
                 Class_Wide
                   (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type);
            end if;
            Lists.Append (Result, Param);
         end loop;
         return Result;
      end With_Class_Wide;

      function Is_Precondition (Aspect : Optional_Tree) return Boolean is
        (Id_Str (Reference.Tree (Tree_Ptr_Of (Aspect).all).Key) =
           "Pre@Class");

      procedure Add_To (Items : in out Lists.List) is
         Actuals, Kept : Lists.List;
      begin
         for I in 1 .. Lists.Length (Items) loop
            if Is_Operation (Lists.Nth_Element (Items, I)) then
               declare
                  Op : Operation.Tree renames Operation.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all);
                  Pos : constant PSC.Source_Positions.Source_Position :=
                    Find_Source_Pos (Op.Name);
                  Item, Call : Optional_Tree;
               begin
                  if Id_Str (Op.Name) (1) /= '"'
                    and then (for some J in 1 .. Lists.Length (Op.Aspects) =>
                      Is_Precondition (Lists.Nth_Element (Op.Aspects, J)))
                  then
                     Actuals := Lists.Empty_List;
                     Kept := Lists.Empty_List;
                     for J in 1 .. Lists.Length (Op.Operation_Inputs) loop
                        Lists.Append
                          (Actuals, Copy_Tree (Param_Decl.Tree (Tree_Ptr_Of
                             (Lists.Nth_Element
                                (Op.Operation_Inputs, J)).all).Name));
                     end loop;
                     for J in 1 .. Lists.Length (Op.Aspects) loop
                        if (for all C of Id_Str (Reference.Tree (Tree_Ptr_Of
                          (Lists.Nth_Element (Op.Aspects, J)).all).Key) =>
                              C /= '@')
                          and then Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
                            (Lists.Nth_Element (Op.Aspects, J)).all).Key))
                              not in "pre" | "post" | "stable_properties"
                        then
                           Lists.Append
                             (Kept, Lists.Nth_Element (Op.Aspects, J));
                        end if;
                     end loop;
                     Item := Operation.Make
                       (Name => Hidden (Op.Name, "Checked"),
                        Operation_Kind => Op.Operation_Kind,
                        Operation_Inputs =>
                          With_Class_Wide (Op.Operation_Inputs),
                        Operation_Outputs =>
                          With_Class_Wide (Op.Operation_Outputs),
                        Preconditions => Null_Optional_Tree,
                        Postconditions => Null_Optional_Tree);
                     Call := Invocation.Make
                       (Kind => Invocation.Operation_Call,
                        Prefix => Copy_Tree (Op.Name),
                        Operands => Actuals,
                        Source_Pos => Pos);
                     declare
                        Checked : Operation.Tree renames
                          Operation.Tree (Tree_Ptr_Of (Item).all);
                     begin
                        Checked.Is_Def := True;
                        Checked.Aspects := Kept;
                        if Lists.Is_Empty (Op.Operation_Outputs) then
                           Checked.Statements := Call;
                        else
                           Checked.Is_Expression_Function := True;
                           Checked.Statements := Invocation.Make
                             (Kind => Invocation.Class_Aggregate,
                              Prefix => Null_Optional_Tree,
                              Operands => Lists.Make ((1 => Call)),
                              Source_Pos => Pos);
                        end if;
                     end;
                     Lists.Append (Items, Item);
                  end if;
               end;
            end if;
         end loop;
      end Add_To;
   begin
      if not PSC.Ada_Aspects.Has_Class_Contracts then
         return;
      end if;
      Note_Tagged_Types (Visible_Part);
      Note_Tagged_Types (Private_Part);
      if not Lists.Is_Empty (Tagged_Types) then
         Allow_Class_Contracts (Visible_Part, Tagged_Types);
         Allow_Class_Contracts (Private_Part, Tagged_Types);
         Add_To (Visible_Part);
         Add_To (Private_Part);
      end if;
   end Add_Checked_Operations;

   function Make_Control
     (Kind : Control_Stmt.Control_Stmt_Enum;
      Applies_To : Control_Stmt.Exitable_Construct_Enum;
      Id, Values : Optional_Tree; Token : YYSType) return Optional_Tree;

   function With_Param_Checks (Op_Decl : Optional_Tree; Decls : Lists.List)
     return Lists.List;

   function Null_Statement (Token : YYSType) return Optional_Tree;

   function Then_Statement
     (Decls : Lists.List; Statements : Optional_Tree; Token : YYSType)
      return Optional_Tree;

   function Param_Names (Params : Lists.List) return Lists.List;

   function Standard_Name (Name : String; Pos : Src_Pos)
     return Optional_Tree;

   function Subprogram_Body
     (Name : Optional_Tree; Inputs : Lists.List; Result_Type : Optional_Tree;
      Statements : Optional_Tree) return Optional_Tree;

   function "&" (Left, Right : Lists.List) return Lists.List;

   function Make_Raise (Excep, Message : Optional_Tree; Token : YYSType)
     return Optional_Tree;

   function With_Abort_Param (Pos : Src_Pos) return Optional_Tree is
   --  The last parameter of a hidden procedure for requeue statements
     (Make_Parameter
        (Id_Tree ("With_Abort@", Pos), Param_Decl.Default_Param,
         Standard_Name ("Boolean", Pos), Null_Optional_Tree));

   function Wait_Param (Pos : Src_Pos) return Optional_Tree is
   --  The last parameter of a hidden procedure for timed calls
     (Make_Parameter
        (Id_Tree ("Wait@", Pos), Param_Decl.Default_Param,
         Standard_Name ("Duration", Pos), Null_Optional_Tree));

   function With_Companions (Decls, Other_Decls : Lists.List)
     return Lists.List is
   --  Return the declarations Decls of a package, with a companion after each
   --  subprogram that has a parameter "X : access T", for a type T declared
   --  in Decls or Other_Decls.  The companion P@Access of a subprogram P has
   --  a parameter "X : in out T" and calls P (X'Unchecked_Access).  It takes
   --  part in dispatching (see Access_Call in the semantic phase), since the
   --  parameter that controls a call must be an object for the interpreter.
      Result : Lists.List;
      Suffix : constant String := "@Access";
      Types : Name_Sets.Set;

      procedure Add_Types (List : Lists.List) is
      begin
         for I in 1 .. Lists.Length (List) loop
            if Not_Null (Lists.Nth_Element (List, I))
              and then Tree_Ptr_Of (Lists.Nth_Element (List, I)).all in
                Type_Decl.Tree
            then
               Types.Include (Decl_Name (Lists.Nth_Element (List, I)));
            end if;
         end loop;
      end Add_Types;

      function Designated (Access_Def : Optional_Tree) return Optional_Tree is
      --  Return the name of T if Access_Def is "access T", or
      --  "not null access T"; see Access_To
         Mark : constant Optional_Tree :=
           (if Is_Null (Access_Def) then Access_Def
            else Qualifier.Unqualified_Tree (Access_Def));
      begin
         if Not_Null (Mark) and then Tree_Of (Mark) in Qualified_Name.Tree
         then
            declare
               Prefix : constant Optional_Tree :=
                 Qualified_Name.Tree (Tree_Ptr_Of (Mark).all).Prefix;
            begin
               if Not_Null (Prefix) and then Tree_Of (Prefix) in Invocation.Tree
                 and then Lists.Length (Invocation.Tree
                   (Tree_Ptr_Of (Prefix).all).Operands) = 1
                 and then Ada.Strings.Fixed.Index
                   (Subtree_Image
                      (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Prefix),
                    "Core'Access_") > 0
               then
                  return Lists.Nth_Element (Invocation.Tree
                    (Tree_Ptr_Of (Prefix).all).Operands, 1);
               end if;
            end;
         end if;
         return Null_Optional_Tree;
      end Designated;

      function Is_Constant (Mark : Optional_Tree) return Boolean is
        (Ada.Strings.Fixed.Index (Subtree_Image (Mark), "Constant") > 0);

      function Is_Null_Procedure (Op : Operation.Tree) return Boolean is
      --  Return True for "procedure P (...) is null", perhaps with checks of
      --  the parameters
         Stmt : Optional_Tree := Op.Statements;
      begin
         while Not_Null (Stmt) and then Tree_Of (Stmt) in Binary.Tree loop
            Stmt := Binary.Tree (Tree_Ptr_Of (Stmt).all).Right_Operand;
         end loop;
         return Not_Null (Stmt) and then Tree_Of (Stmt) in Control_Stmt.Tree
           and then Control_Stmt."="
             (Control_Stmt.Tree (Tree_Ptr_Of (Stmt).all).Kind,
              Control_Stmt.Null_Stmt);
      end Is_Null_Procedure;

      procedure Add_Companion (Op : Operation.Tree; Of_Type : String) is
         Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
         Inputs : constant Lists.List := Copy_List (Op.Operation_Inputs);
         Actuals : Lists.List;
         Changed : Natural := 0;
         Is_Function : constant Boolean :=
           not Lists.Is_Empty (Op.Operation_Outputs);
         Companion, Call : Optional_Tree;
      begin
         for I in 1 .. Lists.Length (Inputs) loop
            declare
               Param : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all);
               Mark : constant Optional_Tree := Designated (Param.Param_Type);
               Actual : Optional_Tree := Copy_Tree (Param.Name);
            begin
               if Not_Null (Mark) and then Is_Id (Mark)
                 and then Lower (Id_Str (Mark)) = Of_Type
               then
                  Actual := Internal_Call ("access_to", Actual, Pos);
                  if not Is_Constant (Param.Param_Type) then
                     Param.Kind := Param_Decl.Var_Param;
                  end if;
                  Param.Param_Type := Copy_Tree (Mark);
                  Param.Param_Default := Null_Optional_Tree;
                  --  It would be of the access type.  A call that uses it
                  --  calls P itself; see Make_Access_Call.
                  if Changed = 0 then
                     Changed := I;
                  end if;
               end if;
               Lists.Append (Actuals, Actual);
            end;
         end loop;
         Call := Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Copy_Tree (Op.Name),
            Operands => Actuals,
            Source_Pos => Pos);
         Companion := Make_Operation
           (Id_Tree (Id_Str (Op.Name) & Suffix, Pos), Op.Operation_Kind,
            Inputs,
            (if Is_Function
             then Copy_Tree (Param_Decl.Tree (Tree_Ptr_Of
               (Lists.Nth_Element (Op.Operation_Outputs, 1)).all).Param_Type)
             else Null_Optional_Tree));
         declare
            New_Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Companion).all);
         begin
            New_Op.Companion_Param := Changed;
            if Op.Is_Abstract then
               New_Op.Is_Abstract := True;
            elsif Is_Null_Procedure (Op) then
               --  This can be inherited from any progenitor; see
               --  Inherited_Interface_Operations
               New_Op.Is_Def := True;
               declare
                  Token : constant YYSType :=
                    (One_Token, Pos, PSC.Strings.Null_U_String);
                  Checks : constant Lists.List :=
                    With_Param_Checks (Companion, Lists.Empty_List);
               begin
                  New_Op.Statements :=
                    (if Lists.Is_Empty (Checks) then Null_Statement (Token)
                     else Then_Statement
                       (Checks, Null_Statement (Token), Token));
               end;
            else
               New_Op.Is_Def := True;
               New_Op.Statements :=
                 (if Is_Function
                  then Make_Control
                    (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
                     Null_Optional_Tree, Call,
                     (One_Token, Pos, PSC.Strings.Null_U_String))
                  else Call);
            end if;
         end;
         Lists.Append (Result, Companion);
      end Add_Companion;
   begin
      Add_Types (Decls);
      Add_Types (Other_Decls);
      for I in 1 .. Lists.Length (Decls) loop
         Lists.Append (Result, Lists.Nth_Element (Decls, I));
         if Not_Null (Lists.Nth_Element (Decls, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
             Operation.Tree
         then
            declare
               Op : Operation.Tree renames Operation.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all);
               Seen : Name_Sets.Set;
            begin
               if Is_Id (Op.Name) and then Is_Null (Op.Op_Equiv)
                 and then Op.Implementation = 0
                 and then (for all C of Id_Str (Op.Name) => C not in '@' | '"')
               then
                  for J in 1 .. Lists.Length (Op.Operation_Inputs) loop
                     declare
                        Mark : constant Optional_Tree := Designated
                          (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                             (Op.Operation_Inputs, J)).all).Param_Type);
                     begin
                        if Not_Null (Mark) and then Is_Id (Mark)
                          and then Types.Contains (Lower (Id_Str (Mark)))
                          and then not Seen.Contains (Lower (Id_Str (Mark)))
                        then
                           Seen.Include (Lower (Id_Str (Mark)));
                           Add_Companion (Op, Lower (Id_Str (Mark)));
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end if;
      end loop;
      return Result;
   end With_Companions;

   function With_Timed_Calls (Decls : Lists.List) return Lists.List is
   --  Return the declarations Decls of a package, with a hidden procedure
   --  P@Timed (X; ...; Wait@ : Duration) after each primitive procedure
   --  P (X; ...) of a limited interface.  It is for a timed or conditional
   --  call of P, RM 9.7.2 (3/2).  Its body calls P, which is right unless P is
   --  implemented by an entry.  In that case it is overridden (see
   --  Declare_Implementation).
   --
   --  If the aspect Synchronization of P is By_Entry, then there is also a
   --  hidden procedure p@Requeue (X; With_Abort@ : Boolean), for a requeue
   --  statement with the target X.P, RM 9.5.4 (3.1/3).  It is overridden for
   --  each type that implements P.
      Result : Lists.List;
      Is_By_Entry : Boolean := False;

      function Has_By_Entry (Aspects : Lists.List) return Boolean is
        (for some I in 1 .. Lists.Length (Aspects) =>
           Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Aspects, I)).all).Key)) = "synchronization"
           and then Is_Id (Reference.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Aspects, I)).all).Referent)
           and then Lower (Id_Str (Reference.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Aspects, I)).all).Referent)) = "by_entry");

      Requeue_Names : Name_Sets.Set;
      --  "type procedure" for each p@Requeue that is declared

      procedure Declare_Requeue (Op : Operation.Tree; Mark : Optional_Tree) is
         Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
         Image : constant String := Lower (Id_Str (Op.Name));
         At_Suffix : constant Natural :=
           Ada.Strings.Fixed.Index (Image, "@");  --  p@Access
         Name : constant String :=
           (if At_Suffix = 0 then Image
            else Image (Image'First .. At_Suffix - 1));
         Hidden_Op : Optional_Tree;
      begin
         if Requeue_Names.Contains (Lower (Id_Str (Mark)) & " " & Name) then
            return;
         end if;
         Requeue_Names.Include (Lower (Id_Str (Mark)) & " " & Name);
         Hidden_Op := Subprogram_Body
           (Id_Tree (Name & "@Requeue", Pos),
            Lists.Make
              ((Make_Parameter
                  (Id_Tree ("Self@", Pos), Param_Decl.Var_Param,
                   Copy_Tree (Mark), Null_Optional_Tree),
                With_Abort_Param (Pos))),
            Null_Optional_Tree,
            Make_Raise
              (Qualified_Name.Make
                 (Prefix => Core_Name ("Exceptions", Pos),
                  Id => Id_Tree ("Program_Error", Pos)),
               Null_Optional_Tree,
               (One_Token, Pos, PSC.Strings.Null_U_String)));
         Operation.Tree (Tree_Ptr_Of (Hidden_Op).all).Companion_Param := 1;
         Lists.Append (Result, Hidden_Op);
      end Declare_Requeue;
   begin
      for I in 1 .. Lists.Length (Decls) loop
         Lists.Append (Result, Lists.Nth_Element (Decls, I));
         if Not_Null (Lists.Nth_Element (Decls, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
             Operation.Tree
         then
            declare
               Op : Operation.Tree renames Operation.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all);
               Is_Candidate : constant Boolean :=
                 Is_Id (Op.Name) and then Is_Null (Op.Op_Equiv)
                 and then Op.Implementation = 0
                 and then Lists.Is_Empty (Op.Operation_Outputs)
                 and then not Lists.Is_Empty (Op.Operation_Inputs)
                 and then
                   (Op.Companion_Param > 0
                    or else (for all C of Id_Str (Op.Name) => C /= '@'));
               Mark : constant Optional_Tree :=
                 (if Is_Candidate
                  then Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                    (Op.Operation_Inputs, 1)).all).Param_Type
                  else Null_Optional_Tree);
               Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
               Actuals : Lists.List;
               Timed : Optional_Tree;
            begin
               if Op.Companion_Param = 0 then
                  Is_By_Entry := Has_By_Entry (Op.Aspects);
               end if;
               if Not_Null (Mark) and then Is_Id (Mark)
                 and then Limited_Interfaces.Contains (Lower (Id_Str (Mark)))
               then
                  Actuals := Param_Names (Op.Operation_Inputs);
                  Actuals := Lists.Replace_Nth_Element
                    (Actuals, 1, Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Qualifier.Qualify
                       ((Qualifier.Is_Polymorphic => True, others => False),
                        Copy_Tree (Mark)),
                     Operands => Lists.Make
                       ((1 => Lists.Nth_Element (Actuals, 1))),
                     Source_Pos => Pos));
                  Timed := Subprogram_Body
                    (Id_Tree (Id_Str (Op.Name) & "@Timed", Pos),
                     Copy_List (Op.Operation_Inputs)
                       & Lists.Make ((1 => Wait_Param (Pos))),
                     Null_Optional_Tree,
                     Invocation.Make
                       (Kind => Invocation.Operation_Call,
                        Prefix => Copy_Tree (Op.Name),
                        Operands => Actuals,
                        Source_Pos => Pos));
                  Operation.Tree (Tree_Ptr_Of (Timed).all).Companion_Param :=
                    1;
                  Lists.Append (Result, Timed);
                  if Is_By_Entry then
                     Declare_Requeue (Op, Mark);
                  end if;
               end if;
            end;
         end if;
      end loop;
      return Result;
   end With_Timed_Calls;

   function Declare_Package
     (Name : Optional_Tree; Visible_Part, Private_Part : Lists.List)
      return YYSType is
      Exports : Lists.List := With_Timed_Calls
        (With_Companions (Visible_Part, Private_Part));
      Implements : Lists.List := With_Timed_Calls
        (With_Companions (Private_Part, Visible_Part));

      procedure Set_Place (Decls : Lists.List; Place : Package_Part) is
      begin
         for I in 1 .. Lists.Length (Decls) loop
            if Not_Null (Lists.Nth_Element (Decls, I))
              and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).Place =
                Elsewhere
              --  See Declare_Concurrent
            then
               Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).Place := Place;
            end if;
         end loop;
      end Set_Place;
   begin
      Add_Checked_Operations (Exports, Implements);
      Set_Place (Exports, PSC.Trees.Visible_Part);
      Set_Place (Implements, PSC.Trees.Private_Part);
      Complete_Private_Types (Exports, Implements);
      Defer_Constraints (Exports);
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

   procedure Mark_Base_Actuals (Unit : Optional_Tree) is
   --  Replace an actual T'Base by the name of the unconstrained subtype
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Unit).all;

      function Is_Base (Actual : Optional_Tree) return Boolean is
        (Not_Null (Actual)
         and then Tree_Ptr_Of (Actual).all in Property.Tree
         and then Lower (Id_Str (Property.Tree
           (Tree_Ptr_Of (Actual).all).Property_Id)) = "@base");
   begin
      if T not in Invocation.Tree then
         return;
      end if;
      for I in 1 .. Num_Operands (T) loop
         declare
            Actual : constant Optional_Tree := Nth_Operand (T, I);
         begin
            if Is_Base (Actual) then
               Set_Nth_Operand
                 (T, I, Base_Mark
                    (Property.Tree (Tree_Ptr_Of (Actual).all).Operand));
            elsif Not_Null (Actual)
              and then Tree_Ptr_Of (Actual).all in Reference.Tree
              and then Is_Base (Reference.Tree
                (Tree_Ptr_Of (Actual).all).Referent)
            then
               Reference.Tree (Tree_Ptr_Of (Actual).all).Referent :=
                 Base_Mark (Property.Tree (Tree_Ptr_Of (Reference.Tree
                   (Tree_Ptr_Of (Actual).all).Referent).all).Operand);
            end if;
         end;
      end loop;
   end Mark_Base_Actuals;

   function Instantiate (Name, Unit, Subprogram : Optional_Tree)
     return YYSType is
   --  Return the spec and body of an instance, which are filled in later by
   --  PSC.Trees.Semantics.Instances.  Unit is the name of the generic, with
   --  any actuals.
      Result : YYSType := Make_Package
        (Name, True, Null_Optional_Tree, Lists.Empty_List, Lists.Empty_List,
         Lists.Empty_List);
   begin
      Mark_Base_Actuals (Unit);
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

   function Instantiate_Subprogram
     (Name : Optional_Tree; Unit : YYSType; Aspects : Lists.List)
     return YYSType is
      Result : constant YYSType := Instantiate
        (Hidden (Name, "Instance" & Line_Suffix (Find_Source_Pos (Name))),
         Unit.Tree, Name);
   begin
      Module.Tree
        (Tree_Ptr_Of (Lists.Nth_Element (Result.List, 1)).all).Aspects :=
           Aspects;
      return Result;
   end Instantiate_Subprogram;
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
            for I in 1 .. Lists.Length (Formals) loop
               if Tree_Ptr_Of (Lists.Nth_Element (Formals, I)).all
                 in Annotation.Tree
               then
                  Append_List
                    (Mod_Tree.Use_Clauses,
                     Annotation.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Formals, I)).all).Annotations);
               else
                  Lists.Append (Mod_Tree.Module_Formals,
                                Lists.Nth_Element (Formals, I));
               end if;
            end loop;
         end;
      end if;
   end Add_Formals;

   function Known (Discriminants : YYSType) return YYSType is
   --  Return Discriminants, or an absent part instead of "(<>)"
     (if Discriminants.Kind = One_List
        and then Lists.Is_Empty (Discriminants.List)
      then (Optional, Is_Present => False)
      else Discriminants);

   procedure Note_Constraint (Definition, Indication : Optional_Tree) is
   --  Definition is what Access_To returns for the designated subtype that
   --  Indication gives
   begin
      Qualified_Name.Tree (Tree_Ptr_Of (Definition).all).Has_Constraint :=
        Is_Index_Constraint (Indication)
        or else Is_Composite_Constraint (Indication)
        or else Not_Null (Constraint_Of (Indication));
   end Note_Constraint;

   function Is_Box_Part (Discriminants : YYSType) return Boolean is
     (Discriminants.Kind = One_List
        and then Lists.Is_Empty (Discriminants.List));
   --  Return True for "(<>)"

   function Sample_Range (Bound : String; Token : YYSType)
     return Optional_Tree is
   --  Return the range -Bound .. Bound
     (Binary.Make
        (Binary.Closed_Interval_Op,
         Unary.Make (Operator => Unary.Minus_Op,
                     Operand => Id_Tree (Bound, Token.Source_Pos)),
         Id_Tree (Bound, Token.Source_Pos), Source_Pos => Token.Source_Pos));

   function Formal_Type
     (Name : Optional_Tree; Sample : Lists.List; Is_Private : Boolean := False;
      Aspects : Lists.List := Lists.Empty_List;
      Is_Incomplete : Boolean := False;
      Default : Optional_Tree := Null_Optional_Tree;
      Info : Type_Decl.Formal_Info := (others => <>))
     return Optional_Tree is
   --  Sample has the declarations of a type that takes the place of an actual
   --  type when the generic unit itself is analyzed.  They are kept in a
   --  module, which is never analyzed as such.  Is_Private is True for a type
   --  that is just "private"; see Can_Share in the semantic phase.
   --  Aspects has the aspect Nonblocking, if it is given.
   --  Is_Incomplete is True for a formal incomplete type.
      Decls : Lists.List := Sample;
      Result : Optional_Tree;
   begin
      Append_List (Decls, Aspect_Entities (Name, Aspects));
      Take_Pending (Decls);
      for I in 1 .. Lists.Length (Decls) loop
         if Tree_Of (Lists.Nth_Element (Decls, I)) in Type_Decl.Tree
           and then Id_Str (Type_Decl.Tree (Tree_Of
             (Lists.Nth_Element (Decls, I))).Name) = Id_Str (Name)
         then
            Type_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all).Info := Info;
         end if;
      end loop;
      Result := Type_Decl.Make
        (Name => Name,
         Is_New_Type => False,
         Type_Definition => Lists.Nth_Element
           (Make_Package
              (Id_Tree ((if Is_Private then "@Private" else "@Sample"),
                        Find_Source_Pos (Name)), True,
               Null_Optional_Tree, Lists.Empty_List, Decls,
               Lists.Empty_List).List, 1));
      Annotation.Add_Annotation (Result, Aspects);
      Type_Decl.Tree (Tree_Ptr_Of (Result).all).Is_Incomplete :=
        Is_Incomplete;
      Type_Decl.Tree (Tree_Ptr_Of (Result).all).Default := Default;
      Type_Decl.Tree (Tree_Ptr_Of (Result).all).Info := Info;
      Type_Decl.Tree (Tree_Ptr_Of (Result).all).Info.Preelab :=
        Aspect_Definition (Aspects, "preelaborable_initialization");
      return Result;
   end Formal_Type;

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

   procedure Check_Iterated
     (Items : Lists.List; Is_Bracketed : Boolean := False) is
   --  Report iterated components with a key in parentheses
      Item : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Items) loop
         Item := Lists.Nth_Element (Items, I);
         if Not_Null (Item)
           and then Tree_Ptr_Of (Item).all in For_Loop_Construct.Tree
           and then not Lists.Is_Empty (For_Loop_Construct.Tree
             (Tree_Ptr_Of (Item).all).Iterators)
         then
            declare
               Value : constant Optional_Tree := For_Loop_Construct.Tree
                 (Tree_Ptr_Of (Item).all).Loop_Body;
            begin
               if not Is_Bracketed and then PSC.Strings."="
                 (For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all).Direction,
                  For_Loop_Construct.Concurrent_Str)
               then
                  Complain ("""parallel"" is permitted only in the value "
                            & "sequence of a reduction, which has brackets",
                            Find_Source_Pos (Item));
               elsif not Is_Bracketed and then Not_Null (Value)
                 and then Tree_Ptr_Of (Value).all in Reference.Tree
               then
                  Complain ("""use"" is permitted only in a container "
                            & "aggregate, which has brackets",
                            Find_Source_Pos (Value));
               end if;
            end;
         end if;
      end loop;
   end Check_Iterated;

   procedure Check_Delta (Items : Lists.List) is
   --  Check the associations of a delta aggregate
      Item : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Items) loop
         Item := Lists.Nth_Element (Items, I);
         if Is_Null (Item) then
            null;
         elsif Tree_Ptr_Of (Item).all in Reference.Tree then
            declare
               Ref : Reference.Tree renames
                 Reference.Tree (Tree_Ptr_Of (Item).all);
            begin
               if Semantics.Strict_Ada.Is_Box (Ref.Key) then
                  Complain
                    ("""others"" is not permitted in a delta aggregate",
                     Find_Source_Pos (Item));
               elsif Semantics.Strict_Ada.Is_Box (Ref.Referent) then
                  Complain
                    ("""<>"" is not permitted in a delta aggregate",
                     Find_Source_Pos (Item));
               end if;
            end;
         elsif Tree_Ptr_Of (Item).all in For_Loop_Construct.Tree then
            declare
               T : For_Loop_Construct.Tree renames
                 For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all);
               Iter : constant Optional_Tree :=
                 Lists.Nth_Element (T.Iterators, 1);
            begin
               if Semantics.Strict_Ada.Is_Box (T.Loop_Body) then
                  Complain
                    ("""<>"" is not permitted in a delta aggregate",
                     Find_Source_Pos (Item));
               elsif Not_Null (Iter)
                 and then Tree_Ptr_Of (Iter).all in Iterator.Tree
                 and then Semantics.Strict_Ada.Is_Box
                   (Iterator.Tree (Tree_Ptr_Of (Iter).all).Obj_Value)
               then
                  Complain
                    ("""others"" is not permitted in a delta aggregate",
                     Find_Source_Pos (Item));
               end if;
            end;
         else
            Complain ("""=>"" expected in a delta aggregate",
                      Find_Source_Pos (Item));
            return;
         end if;
      end loop;
   end Check_Delta;

   function Qualify (Type_Name : YYSType; Aggregate : Optional_Tree)
     return Optional_Tree is
   --  Return a qualified expression
      Items : Lists.List renames
        Invocation.Tree (Tree_Ptr_Of (Aggregate).all).Operands;
   begin
      if not Lists.Is_Empty (Items)
        and then Not_Null (Lists.Nth_Element (Items, 1))
        and then Tree_Ptr_Of (Lists.Nth_Element (Items, 1)).all in
          Reference.Tree
        and then Subtree_Image (Reference.Tree (Tree_Ptr_Of
          (Lists.Nth_Element (Items, 1)).all).Key) = "@Delta"
      then
         --  Treat T'(X with delta ...) as T'((X with delta ...))
         return Qualify
           (Type_Name, Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Aggregate)),
               Source_Pos => Find_Source_Pos (Aggregate)));
      end if;
      Invocation.Tree (Tree_Ptr_Of (Aggregate).all).Prefix :=
        (if Tree_Ptr_Of (Type_Name.Tree).all in Property.Tree
           and then Lower (Id_Str (Property.Tree
             (Tree_Ptr_Of (Type_Name.Tree).all).Property_Id)) = "@class"
         then Subtype_Mark (Type_Name) else Type_Name.Tree);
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
         or else
           (Tree_Ptr_Of (Mark).all not in Identifier.Tree | Selection.Tree
            and then not Qualifier.Qualifiers (Mark) (Qualifier.Is_Not_Null))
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
   --  object on the left.  The result is inside a block, so that
   --  Change_Class_Wide_Returns can replace it.
      Decls : constant Lists.List := Make_Objects
        (Lists.Make ((1 => Name)), Flags, Mark_Of (Obj_Type),
         (if not Is_Composite_Constraint (Obj_Type) then Value
          elsif Not_Null (Value)
          then Constrained_Aggregate (Copy_Tree (Obj_Type), Copy_Tree (Value))
          else Make_Attribute (Copy_Tree (Obj_Type), "Default")),
         Lists.Empty_List);
      Result : constant Optional_Tree := Block_Stmt.Make
        (Source_Pos => Token.Source_Pos,
         Block_Body => Make_Control
           (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
            Null_Optional_Tree, Then_Statement (Decls, Statements, Token),
            Token),
         Check_Label => False);
   begin
      if Tree_Ptr_Of (Mark_Of (Obj_Type)).all not in Qualifier.Tree
        or else not Qualifier.Tree (Tree_Ptr_Of (Mark_Of (Obj_Type)).all)
          .Qualifiers (Qualifier.Is_Polymorphic)
      then
         Extended_Returns.Append
           ((Result, Copy_Tree (Name),
             With_Object_Type
               (Lists.Make ((1 => Copy_Tree (Name))),
                (One_Tree, Copy_Tree (Obj_Type)),
                Make_Objects
                  (Lists.Make ((1 => Copy_Tree (Name))), Flags,
                   Null_Optional_Tree, Copy_Tree (Value),
                   Lists.Empty_List)),
             Statements, Token,
             Num_Simple => Natural (Simple_Returns.Length)));
      end if;
      return Result;
   end Make_Extended_Return;

   function Only_Assigns (Extended_Return : Optional_Tree) return Boolean;
   --  Return True if this block is inside the body of a loop with a procedural
   --  iterator, so that its return statement only sets the result

   function Is_Before
     (Left, Right : PSC.Source_Positions.Source_Position) return Boolean is
     (PSC.Source_Positions."<" (Left.Line, Right.Line)
      or else
        (PSC.Source_Positions."=" (Left.Line, Right.Line)
         and then PSC.Source_Positions."<" (Left.Col, Right.Col)));

   procedure Change_Class_Wide_Returns (Op : Operation.Tree) is
   --  Op is the body of a function, which might have a class-wide result.
   --  Then change
   --     return X : T do S; end return;
   --  to
   --     declare X : T; begin S; return X; end;
   --  where the last statement moves X into the result.  A statement "return;"
   --  in S becomes "return X;" too.
      Is_Class_Wide : Boolean := False;
      Start : constant PSC.Source_Positions.Source_Position :=
        Operation.Find_Source_Pos (Op);
   begin
      if Lists.Length (Op.Operation_Outputs) = 1 then
         declare
            Output : PSC.Trees.Tree'Class renames Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Outputs, 1)).all;
            Result_Type : constant Optional_Tree :=
              (if Output in Param_Decl.Tree
               then Param_Decl.Tree (Output).Param_Type
               else Lists.Nth_Element (Op.Operation_Outputs, 1));
         begin
            Is_Class_Wide :=
              Tree_Ptr_Of (Result_Type).all in Qualifier.Tree
              and then Qualifier.Tree (Tree_Ptr_Of (Result_Type).all)
                .Qualifiers (Qualifier.Is_Polymorphic);
         end;
      end if;
      if Is_Class_Wide then
         for Info of Extended_Returns loop
            if Is_Before (Info.Token.Source_Pos, Start) then
               goto Continue;
            end if;
            declare
               Return_It : constant Optional_Tree := Make_Control
                 (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
                  Null_Optional_Tree, Info.Name, Info.Token);
            begin
               Control_Stmt.Tree (Tree_Ptr_Of (Return_It).all).Only_Assigns :=
                 Only_Assigns (Info.Block);
               Control_Stmt.Tree (Tree_Ptr_Of (Return_It).all).Moves_Object :=
                 True;
               for I in reverse 1 .. Info.Num_Simple loop
                  exit when Is_Before
                    (Simple_Returns (I).Pos, Info.Token.Source_Pos);
                  declare
                     Early : Control_Stmt.Tree renames Control_Stmt.Tree
                       (Tree_Ptr_Of (Simple_Returns (I).Statement).all);
                  begin
                     Early.Values := Copy_Tree (Info.Name);
                     Early.Moves_Object := True;
                  end;
               end loop;
               Block_Stmt.Tree (Tree_Ptr_Of (Info.Block).all).Block_Body :=
                 Then_Statement
                   (Info.Decls,
                    (if Is_Null (Info.Statements) then Return_It
                     else Then_Statement
                       (Lists.Make ((1 => Info.Statements)), Return_It,
                        Info.Token)),
                    Info.Token);
            end;
            <<Continue>>
         end loop;
      end if;
      --  Keep those of an enclosing subprogram
      while not Extended_Returns.Is_Empty
        and then not Is_Before
          (Extended_Returns.Last_Element.Token.Source_Pos, Start)
      loop
         Extended_Returns.Delete_Last;
      end loop;
      while not Simple_Returns.Is_Empty
        and then not Is_Before (Simple_Returns.Last_Element.Pos, Start)
      loop
         Simple_Returns.Delete_Last;
      end loop;
   end Change_Class_Wide_Returns;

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

   function Or_Program_Error (Statements : Optional_Tree; Token : YYSType)
     return Optional_Tree is
   --  Add "raise Program_Error;" to the statements of a function, unless they
   --  end with a return statement
      Last : Optional_Tree := Statements;
   begin
      while Not_Null (Last) and then Tree_Ptr_Of (Last).all in Binary.Tree loop
         Last := Binary.Tree (Tree_Ptr_Of (Last).all).Right_Operand;
      end loop;
      if Is_Null (Last)
        or else (Tree_Ptr_Of (Last).all in Control_Stmt.Tree
                 and then Control_Stmt."="
                   (Control_Stmt.Tree (Tree_Ptr_Of (Last).all).Kind,
                    Control_Stmt.Return_Stmt))
      then
         return Statements;
      end if;
      return Binary.Make
        (Operator => Binary.Then_Stmt_Op,
         Left_Operand => Statements,
         Right_Operand => Make_Raise
           (Qualified_Name.Make
              (Prefix => Core_Name ("Exceptions", Token.Source_Pos),
               Id => Id_Tree ("Program_Error", Token.Source_Pos)),
            Null_Optional_Tree, Token),
         Source_Pos => Token.Source_Pos);
   end Or_Program_Error;

   function Raise_Expression
     (Excep, Message : Optional_Tree; Token : YYSType) return Optional_Tree is
   --  (if Exception_Type.Raise_Value (Excep.Create ([Message])) then null
   --   else null), which is of any type
     (Conditional.Make
        (Kind => Conditional.If_Expr,
         Source_Pos => Token.Source_Pos,
         Cond => Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Qualified_Name.Make
              (Prefix => Core_Name ("Exception_Type", Token.Source_Pos),
               Id => Id_Tree ("Raise_Value", Token.Source_Pos)),
            Operands => Lists.Make ((1 => Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Qualified_Name.Make
                 (Prefix => Excep,
                  Id => Id_Tree ("""create""", Token.Source_Pos)),
               Operands => As_List (Message))))),
         Then_Part => Id_Tree ("null", Token.Source_Pos),
         Else_Part => Id_Tree ("null", Token.Source_Pos)));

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
         --  End_Of_Body complains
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
   begin
      return Not_Null (Choice)
        and then Tree_Ptr_Of (Choice).all in Binary.Tree
        and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
          Binary.Closed_Interval_Op
        and then Is_Null
          (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand);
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

   function Is_Procedural (Iter : Optional_Tree; Is_Parallel : Boolean := False)
     return Boolean;
   --  Return True if Iter is a procedural iterator.  Remember whether the loop
   --  is parallel.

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
           (if Is_Parallel and then not Is_Procedural (Iter, True) then For_Loop_Construct.Concurrent_Str
            else PSC.Strings.Null_U_String),
         End_With_Values => Null_Optional_Tree,
         Check_Label => True,
         Label => Null_Optional_Tree));

   procedure Check_Is_Forward (Iter : Optional_Tree) is
   --  Report "reverse" in a parallel loop, and ignore it (RM 5.5 (6/5),
   --  5.5.2 (4/5))
   begin
      if Tree_Ptr_Of (Iter).all in Iterator.Tree
        and then PSC.Strings."="
          (Iterator.Tree (Tree_Ptr_Of (Iter).all).Direction,
           For_Loop_Construct.Reverse_Str)
      then
         Complain ("""reverse"" is not permitted in a parallel loop",
                   Find_Source_Pos (Iter));
         Iterator.Add_Direction (Iter, PSC.Strings.Null_U_String);
      end if;
   end Check_Is_Forward;

   procedure Set_Chunks (Statement, Chunks : Optional_Tree) is
   --  Add a chunk specification to a parallel loop
      T : For_Loop_Construct.Tree renames
        For_Loop_Construct.Tree (Tree_Ptr_Of (Statement).all);
   begin
      if Is_Null (Chunks) then
         null;
      elsif Is_Procedural (Lists.Nth_Element (T.Iterators, 1), True) then
         Complain ("a loop with a procedural iterator cannot have a chunk "
                   & "specification", Find_Source_Pos (Chunks));
      else
         T.Chunk_Spec := Chunks;
      end if;
   end Set_Chunks;

   procedure Make_Parallel_Sequence (Sequence, Chunks : Optional_Tree) is
   --  Sequence is the loop of a value sequence.  Make it parallel, and
   --  declare the objects that Strict_Ada.Expand_Reduction needs.  It
   --  declares N@ and the subtypes Accum@ and Integer@ in front of them.
   --  All of the names end with the source position, because a type descriptor
   --  is found by the name of its type.
      T : For_Loop_Construct.Tree renames
        For_Loop_Construct.Tree (Tree_Ptr_Of (Sequence).all);
      Pos : constant Src_Pos := Find_Source_Pos (Sequence);

      function Unique (Name : String) return Optional_Tree is
        (Id_Tree (PSC.Strings.To_String
           (PSC.Symbols.Label_At (Pos, Name)), Pos));

      procedure Declare_Partial (Name : String; Comp, Value : Optional_Tree) is
         Names : constant Lists.List :=
           Lists.Make ((1 => Unique (Name)));
      begin
         Append_List (T.Prologue, With_Object_Type
           (Names,
            (Type_Def, Array_Def,
             Def_List => Lists.Make ((1 => Binary.Make
               (Operator => Binary.Closed_Interval_Op,
                Left_Operand => Id_Tree ("1", Pos),
                Right_Operand => Unique ("N@"),
                Source_Pos => Pos))),
             Def_Tree => Comp, Def_Pos => Pos, others => <>),
            Make_Objects
              (Names, (others => False), Null_Optional_Tree, Value,
               Lists.Empty_List)));
      end Declare_Partial;
   begin
      T.Direction := For_Loop_Construct.Concurrent_Str;
      if Not_Null (Chunks) and then Tree_Ptr_Of (Chunks).all in Iterator.Tree
      then
         Complain ("a value sequence cannot have a chunk parameter",
                   Find_Source_Pos (Chunks));
      else
         T.Chunk_Spec := Chunks;
      end if;
      Declare_Partial ("T@", Unique ("Accum@"), Null_Optional_Tree);
      Declare_Partial
        ("U@", Unique ("Integer@"), Null_Optional_Tree);
   end Make_Parallel_Sequence;

   function Parallel_Reduction (Attribute : Optional_Tree)
     return Optional_Tree is
   --  Change X'Parallel_Reduce to [parallel for E@1 of X => E@1]'Reduce
      T : Property.Tree renames Property.Tree (Tree_Ptr_Of (Attribute).all);
      Pos : constant Src_Pos := T.Source_Pos;
      Iter : constant Optional_Tree := Make_Iterator
        (Id_Tree ("E@1", Pos), False, Null_Optional_Tree, T.Operand,
         Iterator.Each_Value);
      Sequence : constant Optional_Tree := For_Loop_Construct.Make
        (Source_Pos => Pos,
         Kind => For_Loop_Construct.Container_Comprehension,
         Iterators => Lists.Make ((1 => Iter)),
         Filter => Lists.Empty_List,
         Loop_Body => Id_Tree ("E@1", Pos));
   begin
      Make_Parallel_Sequence (Sequence, Null_Optional_Tree);
      return Property.Make
        (Operand => Invocation.Make
           (Kind => Invocation.Container_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make ((1 => Sequence)),
            Source_Pos => Pos),
         Property_Id => Id_Tree ("@Reduce", Pos),
         Source_Pos => Pos);
   end Parallel_Reduction;

   function Make_Block (Decls : Lists.List; Statements : Optional_Tree;
     Pos : Src_Pos) return Optional_Tree;

   function Check_Chunks (Chunks, Statement : Optional_Tree)
     return Optional_Tree is
   --  Check the maximum number of chunks of a parallel block, which has no
   --  other effect
      Pos : constant Src_Pos := Find_Source_Pos (Chunks);
   begin
      if Tree_Ptr_Of (Chunks).all in Iterator.Tree then
         Complain ("a parallel block cannot have a chunk parameter", Pos);
         return Statement;
      end if;
      return Make_Block
        (Lists.Make ((1 => Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Of (Id_Tree ("Chunks@", Pos))),
            Is_Var => False,
            Is_Const => True,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Standard_Name ("Integer", Pos),
            Obj_Value => PSC.Trees.Semantics.Strict_Ada.Max_Chunks
              (Chunks)))), Statement, Pos);
   end Check_Chunks;

   ----------------- Labels and goto statements -----------------



   function Make_If (Cond, Then_Part, Else_Part : Optional_Tree;
     Pos : Src_Pos) return Optional_Tree;

   --  A list of statements with labels that are used in goto statements
   --
   --     S0; <<L1>> S1; <<L2>> S2;
   --
   --  becomes
   --
   --     declare
   --        Next@N : Integer := 0;
   --     begin
   --        Done@N : loop
   --           Again@N : loop
   --              if Next@N <= 0 then S0; end if;
   --              if Next@N <= 1 then Next@N := 0; S1; end if;
   --              S2;
   --              exit Done@N;
   --           end loop;
   --        end loop;
   --     end;
   --
   --  and "goto L1" becomes "Next@N := 1; exit Again@N;".  An "exit" without
   --  a name that is within S0, etc., needs the name of its loop, which gets
   --  the name Loop@N if it has none.

   function Trim (Img : String) return String is
     (Img (Img'First + 1 .. Img'Last));

   type Goto_Info is record
      Label, Variable, Value, Leave : Optional_Tree;
      --  The operands of the assignment, and the exit statement
   end record;

   package Goto_Vectors is new Ada.Containers.Vectors (Positive, Goto_Info);
   Gotos : Goto_Vectors.Vector;
   --  The goto statements whose label has not been found yet

   type Exit_Info is record
      Statement : Optional_Tree;
      In_Labeled_List : Boolean := False;
      --  Whether it is in a list that has become a loop
   end record;

   package Exit_Vectors is new Ada.Containers.Vectors (Positive, Exit_Info);
   Exits : Exit_Vectors.Vector;
   --  The exit statements without a name whose loop is not complete yet

   Num_Generated_Loops : Natural := 0;

   function Generated_Name (Prefix : String; Number : Natural) return String
     is (Prefix & '@' & Trim (Natural'Image (Number)));

   procedure Rename_Id (Id : Optional_Tree; Name : String) is
   begin
      Identifier.Tree (Tree_Ptr_Of (Id).all).Str :=
        PSC.Strings.String_Lookup (Name);
   end Rename_Id;

   function Label_Marker (Label : Optional_Tree) return Optional_Tree is
   --  Return what stands for a label until Resolve_Labels
     (Id_Tree ("<<" & Id_Str (Label), Find_Source_Pos (Label)));

   function Is_Label_Marker (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Identifier.Tree
      and then Id_Str (OT)'Length > 2
      and then Id_Str (OT) (Id_Str (OT)'First .. Id_Str (OT)'First + 1) =
        "<<");

   function Make_Exit (Id : Optional_Tree; Token : YYSType)
     return Optional_Tree is
      Result : constant Optional_Tree := Make_Control
        (Control_Stmt.Exit_Stmt, Control_Stmt.Loop_Stmt, Id,
         Null_Optional_Tree, Token);
   begin
      if Is_Null (Id) then
         Exits.Append ((Statement => Result, others => <>));
      end if;
      return Result;
   end Make_Exit;

   function Make_Goto (Label : Optional_Tree; Token : YYSType)
     return Optional_Tree is
      Info : constant Goto_Info :=
        (Label => Label,
         Variable => Id_Tree ("Next@", Token.Source_Pos),
         Value => Id_Tree ("0", Token.Source_Pos),
         Leave => Make_Control
           (Control_Stmt.Exit_Stmt, Control_Stmt.Loop_Stmt,
            Id_Tree ("Again@", Token.Source_Pos), Null_Optional_Tree, Token));
   begin
      if Tree_Ptr_Of (Label).all in Selection.Tree then
         --  Like "goto Proc.Label"
         return Make_Goto
           (Selection.Tree (Tree_Ptr_Of (Label).all).Selector, Token);
      elsif Tree_Ptr_Of (Label).all not in Identifier.Tree then
         Yyerror ("Label expected", At_Token => Token);
         return Null_Optional_Tree;
      end if;
      Gotos.Append (Info);
      return Sequence
        (Lists.Make
           ((Assign_Stmt.Make
               (Assign_Stmt.Assign_Op, Info.Variable, Info.Value), Info.Leave)));
   end Make_Goto;

   procedure Check_All_Gotos is
   --  Complain about the goto statements without a label
   begin
      for G of Gotos loop
         Yyerror ("Label " & Id_Str (G.Label) & " is not visible here",
           At_Token => (One_Tree, G.Label));
      end loop;
      Gotos.Clear;
      Exits.Clear;
   end Check_All_Gotos;

   function Resolve_Labels (Statements : Lists.List) return Lists.List is
   --  Return Statements without the markers for labels
      Result, Part : Lists.List;
      Number : Natural := 0;
      Num_Parts : Natural := 0;
      Pos : Src_Pos;
      Remaining : Goto_Vectors.Vector;
      Has_Labels : Boolean := False;

      function Next_Var return Optional_Tree is
        (Id_Tree (Generated_Name ("Next", Number), Pos));

      function Make_Loop (Name : String; Statements : Lists.List)
        return Optional_Tree is
        (While_Stmt.Make
           (Source_Pos => Pos,
            While_Cond => Null_Optional_Tree,
            Loop_Body => Sequence (Statements),
            End_With_Values => Null_Optional_Tree,
            Check_Label => False,
            Label => Id_Tree (Generated_Name (Name, Number), Pos)));

      procedure Finish_Part is
      --  Append the statements up to the next label
      begin
         if not Lists.Is_Empty (Part) then
            Lists.Append (Result, Make_If
              (Binary.Make
                 (Binary.LEQ_Op, Next_Var,
                  Id_Tree (Trim (Natural'Image (Num_Parts)), Pos),
                  Source_Pos => Pos),
               Sequence (Part), Null_Optional_Tree, Pos));
         end if;
         Part := Lists.Empty_List;
      end Finish_Part;

      function Is_Used (Marker : Optional_Tree; Index : Positive)
        return Boolean is
      --  Return True if there is a goto for the label, and complete it
         Name : constant String := Lower (Id_Str (Marker));
         Found : Boolean := False;
      begin
         Remaining.Clear;
         for G of Gotos loop
            if "<<" & Lower (Id_Str (G.Label)) = Name then
               if Number = 0 then
                  Num_Generated_Loops := Num_Generated_Loops + 1;
                  Number := Num_Generated_Loops;
               end if;
               Found := True;
               Rename_Id (G.Variable, Generated_Name ("Next", Number));
               Rename_Id (G.Value, Trim (Positive'Image (Index)));
               Rename_Id
                 (Control_Stmt.Tree (Tree_Ptr_Of (G.Leave).all).Id,
                  Generated_Name ("Again", Number));
            else
               Remaining.Append (G);
            end if;
         end loop;
         Gotos := Remaining;
         return Found;
      end Is_Used;

      Count : Natural := 0;
      Used : array (1 .. Lists.Length (Statements)) of Boolean :=
        (others => False);
   begin
      for I in Used'Range loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Statements, I);
         begin
            if Is_Label_Marker (Item) then
               Has_Labels := True;
               if Is_Used (Item, Count + 1) then
                  Used (I) := True;
                  Count := Count + 1;
               end if;
            end if;
         end;
      end loop;
      if not Has_Labels then
         return Statements;
      end if;
      if Used'Length > 0 then
         Pos := Find_Source_Pos (Lists.Nth_Element (Statements, 1));
      end if;
      for I in Used'Range loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Statements, I);
         begin
            if Used (I) then
               Finish_Part;
               Num_Parts := Num_Parts + 1;
               --  Execute all of the following parts
               Lists.Append (Part, Assign_Stmt.Make
                 (Assign_Stmt.Assign_Op, Next_Var, Id_Tree ("0", Pos)));
            elsif not Is_Label_Marker (Item) then
               Lists.Append (Part, Item);
            end if;
         end;
      end loop;
      if Number = 0 then
         return Part;
      end if;
      Finish_Part;
      for E of Exits loop
         E.In_Labeled_List := True;
      end loop;
      Lists.Append (Result, Make_Control
        (Control_Stmt.Exit_Stmt, Control_Stmt.Loop_Stmt,
         Id_Tree (Generated_Name ("Done", Number), Pos),
         Null_Optional_Tree, (One_Token, Source_Pos => Pos, others => <>)));
      return Lists.Make ((1 => Make_Block
        (Lists.Make ((1 => Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Of (Next_Var)),
            Is_Var => True,
            Is_Const => False,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Standard_Name ("Integer", Pos),
            Obj_Value => Id_Tree ("0", Pos)))),
         Make_Loop
           ("Done", Lists.Make ((1 => Make_Loop ("Again", Result)))),
         Pos)));
   end Resolve_Labels;

   procedure Finish_Loop (Statement : Optional_Tree) is
   --  Give a name to the exits for this loop that need one
      Stmt : Compound_Stmt.Tree'Class renames
        Compound_Stmt.Tree'Class (Tree_Ptr_Of (Statement).all);
      Start : constant Src_Pos := Find_Source_Pos (Statement);
      Is_Parallel : constant Boolean := Stmt in For_Loop_Construct.Tree
        and then PSC.Strings."="
          (For_Loop_Construct.Tree (Stmt).Direction,
           For_Loop_Construct.Concurrent_Str);
      --  Then the statements might be put into a loop inside of this one
      use type PSC.Source_Positions.Line_Number;
      use type PSC.Source_Positions.Column_Number;
   begin
      while not Exits.Is_Empty loop
         declare
            Pos : constant Src_Pos :=
              Find_Source_Pos (Exits.Last_Element.Statement);
         begin
            exit when Pos.Line < Start.Line
              or else (Pos.Line = Start.Line and then Pos.Col < Start.Col);
         end;
         if Exits.Last_Element.In_Labeled_List or else Is_Parallel then
            if Is_Null (Stmt.Label) then
               Num_Generated_Loops := Num_Generated_Loops + 1;
               Stmt.Label := Id_Tree
                 (Generated_Name ("Loop", Num_Generated_Loops), Start);
            end if;
            Control_Stmt.Tree
              (Tree_Ptr_Of (Exits.Last_Element.Statement).all).Id :=
                Copy_Tree (Stmt.Label);
         end if;
         Exits.Delete_Last;
      end loop;
   end Finish_Loop;

   ----------------- Procedural iterators -----------------

   --  If no statement leaves it, the loop
   --
   --     for (X, Y) of Iterate (A, P => <>) when F loop S; end loop;
   --
   --  becomes
   --
   --     Iterate (A, P => lambda (X, Y) -> if F then S; end if);
   --
   --  The lambda gets the types and modes of X and Y from P when the call is
   --  resolved.  Without "<>", the name of the parameter is "<>last", which
   --  Canonicalize_Operand_List understands.  Otherwise the loop becomes
   --
   --     declare
   --        Leave@N : Integer := 0;
   --        Token@N : Integer := Procedural_Loops.New_Token;
   --        procedure Loop_Call@N is begin Iterate (...); end;
   --     begin
   --        Procedural_Loops.Execute (Token@N, Loop_Call@N);
   --        if Leave@N = 1 then <first statement that left it>; end if;
   --        ...
   --     end;
   --
   --  and the statements that leave it are replaced with
   --  "Leave@N := 1; Procedural_Loops.Leave (Token@N);".
   --  The original statements might have to leave an enclosing loop as well.

   function Is_Dereference (OT : Optional_Tree) return Boolean is
   --  Return True for Name.all
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Invocation.Tree
      and then Id_Str (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix) =
        """deref""");

   procedure Check_No_Accepts (Start : Src_Pos);
   --  Check the body of a loop with a procedural iterator

   function Make_Procedural_Iterator (Params : Lists.List; Name : YYSType)
     return Optional_Tree is
      Loop_Body : constant Optional_Tree := Make_Operation
        (Null_Optional_Tree, Operation.Lambda_Operation, Params,
         Null_Optional_Tree);
   begin
      Operation.Tree (Tree_Ptr_Of (Loop_Body).all).Loop_Part :=
        Operation.Unresolved_Loop_Body;
      Operation.Tree (Tree_Ptr_Of (Loop_Body).all).Loop_Has_Parentheses :=
        Tree_Ptr_Of (Name.Tree).all in Invocation.Tree;
      return Reference.Make
        (Key => Loop_Body,
         Referent =>
           (if Is_Dereference (Name.Tree)
            then Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Name.Tree,
               Operands => Lists.Empty_List)
            else Make_Call (Name)));
   end Make_Procedural_Iterator;

   function Is_Procedural (Iter : Optional_Tree; Is_Parallel : Boolean := False)
     return Boolean is
   begin
      if Is_Null (Iter) or else Tree_Ptr_Of (Iter).all not in Reference.Tree
      then
         return False;
      end if;
      if Is_Parallel then
         Operation.Tree
           (Tree_Ptr_Of (Reference.Tree (Tree_Ptr_Of (Iter).all).Key).all)
           .Loop_Is_Parallel := True;
      end if;
      return True;
   end Is_Procedural;

   procedure Check_Not_Procedural (Iter : in out Optional_Tree) is
   begin
      if Is_Procedural (Iter) then
         Yyerror
           ("A procedural iterator is allowed only in a loop statement",
            At_Token => (One_Tree, Reference.Tree
              (Tree_Ptr_Of (Iter).all).Referent));
         Iter := Make_Iterator
           (Id_Tree ("Error@", Find_Source_Pos (Iter)), False,
            Null_Optional_Tree, Id_Tree ("Error@", Find_Source_Pos (Iter)),
            Iterator.Each_Value);
      end if;
   end Check_Not_Procedural;

   function Loop_Name (Name : String; Pos : Src_Pos) return Optional_Tree is
     (Qualified_Name.Make
        (Prefix => Core_Name ("Procedural_Loops", Pos),
         Id => Id_Tree (Name, Pos)));

   function Loop_Support_Call
     (Name : String; Operands : Lists.List; Pos : Src_Pos)
      return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Loop_Name (Name, Pos),
         Operands => Operands,
         Source_Pos => Pos));

   function Integer_Variable (Name, Value : Optional_Tree)
     return Optional_Tree is
     (Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Of (Name)),
         Is_Var => True,
         Is_Const => False,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Standard_Name ("Integer", Find_Source_Pos (Name)),
         Obj_Value => Value));

   function Only_Assigns (Extended_Return : Optional_Tree) return Boolean is
      Item : constant Optional_Tree :=
        Block_Stmt.Tree (Tree_Ptr_Of (Extended_Return).all).Block_Body;
   begin
      return Not_Null (Item)
        and then Tree_Ptr_Of (Item).all in Control_Stmt.Tree
        and then Control_Stmt.Tree (Tree_Ptr_Of (Item).all).Only_Assigns;
   end Only_Assigns;

   function Is_Box (OT : Optional_Tree) return Boolean is
      use type Binary.Binary_Operator_Enum;
   begin
      if Is_Null (OT) or else Tree_Ptr_Of (OT).all not in Binary.Tree then
         return False;
      end if;
      declare
         T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (OT).all);
      begin
         return T.Operator = Binary.Closed_Interval_Op
           and then Is_Null (T.Left_Operand)
           and then Is_Null (T.Right_Operand);
      end;
   end Is_Box;

   function Make_Procedural_Loop (Statement : Optional_Tree)
     return Optional_Tree is
      Stmt : For_Loop_Construct.Tree renames
        For_Loop_Construct.Tree (Tree_Ptr_Of (Statement).all);
      Iter : Reference.Tree renames Reference.Tree
        (Tree_Ptr_Of (Lists.Nth_Element (Stmt.Iterators, 1)).all);
      Pos : constant Src_Pos := Find_Source_Pos (Statement);
      Loop_Body : constant Optional_Tree := Iter.Key;
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Loop_Body).all);
      Call : constant Optional_Tree := Iter.Referent;
      Label : constant String := Lower (Id_Str (Stmt.Label));

      Number : Natural := 0;
      Leaves : Lists.List;
      --  The statements to be executed after the call
      Inner_Labels : Name_Vectors.Vector;

      function Numbered (Name : String) return Optional_Tree is
        (Id_Tree (Generated_Name (Name, Number), Pos));

      function Leave_By (Outside : Optional_Tree; Source : Src_Pos)
        return Optional_Tree is
      --  Return the statements that leave the loop and then execute Outside
      begin
         if Number = 0 then
            Num_Generated_Loops := Num_Generated_Loops + 1;
            Number := Num_Generated_Loops;
         end if;
         Lists.Append (Leaves, Outside);
         return Sequence (Lists.Make
           ((Assign_Stmt.Make
               (Assign_Stmt.Assign_Op, Numbered ("Leave"),
                Id_Tree (Trim (Positive'Image (Lists.Length (Leaves))), Pos)),
             Loop_Support_Call
               ("Leave", Lists.Make ((1 => Numbered ("Token"))), Source))));
      end Leave_By;

      function Replaced (OT : Optional_Tree; Is_In_Loop : Boolean)
        return Optional_Tree;
      --  Return OT with the statements that leave the loop replaced.
      --  Is_In_Loop is True within a loop inside of this one.

      procedure Replace_In (OT : Optional_Tree; Is_In_Loop : Boolean) is
      begin
         if Is_Null (OT) then
            return;
         end if;
         declare
            T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
            Is_Loop : constant Boolean :=
              T in While_Stmt.Tree | For_Loop_Construct.Tree;
            Has_Label : constant Boolean := Is_Loop
              and then Not_Null (Compound_Stmt.Tree'Class (T).Label);
         begin
            if T in Operation.Tree | Module.Tree | Type_Decl.Tree
              | Identifier.Tree | Invocation.Tree
            then
               return;
            end if;
            if Has_Label then
               Inner_Labels.Append
                 (Lower (Id_Str (Compound_Stmt.Tree'Class (T).Label)));
            end if;
            if T in Block_Stmt.Tree then
               Block_Stmt.Tree (T).Block_Body :=
                 Replaced (Block_Stmt.Tree (T).Block_Body, Is_In_Loop);
            elsif T in For_Loop_Construct.Tree then
               For_Loop_Construct.Tree (T).Loop_Body := Replaced
                 (For_Loop_Construct.Tree (T).Loop_Body, True);
            else
               for I in 1 .. Num_Operands (T) loop
                  declare
                     Old_Item : constant Optional_Tree := Nth_Operand (T, I);
                     New_Item : constant Optional_Tree :=
                       Replaced (Old_Item, Is_In_Loop or Is_Loop);
                     use type Tree_Ptr;
                  begin
                     if Not_Null (New_Item)
                       and then Tree_Ptr_Of (Old_Item) /=
                         Tree_Ptr_Of (New_Item)
                     then
                        Set_Nth_Operand (T, I, New_Item);
                     end if;
                  end;
               end loop;
            end if;
            if Has_Label then
               Inner_Labels.Delete_Last;
            end if;
         end;
      end Replace_In;

      function Replaced (OT : Optional_Tree; Is_In_Loop : Boolean)
        return Optional_Tree is
      begin
         if Is_Null (OT) or else Tree_Ptr_Of (OT).all not in Control_Stmt.Tree
         then
            Replace_In (OT, Is_In_Loop);
            return OT;
         end if;
         declare
            T : Control_Stmt.Tree renames
              Control_Stmt.Tree (Tree_Ptr_Of (OT).all);
            Source : constant Src_Pos := Find_Source_Pos (OT);
            Id : constant String := Lower (Id_Str (T.Id));
         begin
            if T.Kind in Control_Stmt.Null_Stmt or else T.Only_Assigns
              or else
                (T.Kind in Control_Stmt.Exit_Stmt
                 and then (if Is_Null (T.Id) then Is_In_Loop
                           else Inner_Labels.Contains (Id)))
            then
               return OT;
            end if;
            Lists.Append (Op.Loop_Leaves, OT);
            if T.Kind in Control_Stmt.Exit_Stmt then
               return Leave_By
                 ((if Is_Null (T.Id) or else Id = Label
                   then Null_Optional_Tree else OT), Source);
            elsif Is_Null (T.Values) then
               return Leave_By (OT, Source);
            else
               T.Only_Assigns := True;
               Replace_In (T.Values, Is_In_Loop);
               return Sequence (Lists.Make
                 ((OT,
                   Leave_By
                     (Control_Stmt.Make
                        (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
                         Null_Optional_Tree, Null_Optional_Tree, Source),
                      Source))));
            end if;
         end;
      end Replaced;

      procedure Add_Loop_Body is
      --  Add the lambda expression to the operands of the call
         T : Invocation.Tree renames
           Invocation.Tree (Tree_Ptr_Of (Call).all);
         Operands : Lists.List;
         Num_Boxes : Natural := 0;
      begin
         for I in 1 .. Lists.Length (T.Operands) loop
            declare
               Item : Optional_Tree := Lists.Nth_Element (T.Operands, I);
               Is_Named : constant Boolean :=
                 Tree_Ptr_Of (Item).all in Reference.Tree;
               Value : constant Optional_Tree :=
                 (if Is_Named
                  then Reference.Tree (Tree_Ptr_Of (Item).all).Referent
                  else Item);
            begin
               if Is_Box (Value) then
                  Num_Boxes := Num_Boxes + 1;
                  if Num_Boxes > 1 then
                     Yyerror ("Only one <> is allowed here",
                       At_Token => (One_Token, Find_Source_Pos (Value),
                                    others => <>));
                  elsif Is_Named then
                     Reference.Tree (Tree_Ptr_Of (Item).all).Referent :=
                       Loop_Body;
                  else
                     Item := Loop_Body;
                  end if;
               end if;
               Lists.Append (Operands, Item);
            end;
         end loop;
         if Num_Boxes = 0 then
            Lists.Append (Operands, Reference.Make
              (Key => Id_Tree ("<>last", Pos), Referent => Loop_Body));
         end if;
         T.Operands := Operands;
      end Add_Loop_Body;

   begin
      Check_No_Accepts (Pos);
      Op.Is_Def := True;
      Op.Statements := Replaced (Stmt.Loop_Body, False);
      if Not_Null (Stmt.Filter) then
         Op.Statements := Make_If
           (Nth_Operand (Tree_Ptr_Of (Stmt.Filter).all, 1), Op.Statements,
            Null_Optional_Tree, Pos);
      end if;
      Add_Loop_Body;
      if Number = 0 then
         return Call;
      end if;

      declare
         Loop_Call : constant Optional_Tree := Subprogram_Body
           (Numbered ("Loop_Call"), Lists.Empty_List, Null_Optional_Tree,
            Call);
         Statements : Lists.List := Lists.Make
           ((1 => Loop_Support_Call
               ("Execute",
                Lists.Make ((Numbered ("Token"), Numbered ("Loop_Call"))),
                Pos)));
      begin
         Operation.Tree (Tree_Ptr_Of (Loop_Call).all).Loop_Part :=
           Operation.Loop_Call;
         for I in 1 .. Lists.Length (Leaves) loop
            if Not_Null (Lists.Nth_Element (Leaves, I)) then
               Lists.Append (Statements, Make_If
                 (Loop_Support_Call
                    ("Is_Equal",
                     Lists.Make
                       ((Numbered ("Leave"),
                         Id_Tree (Trim (Positive'Image (I)), Pos))), Pos),
                  Lists.Nth_Element (Leaves, I), Null_Optional_Tree, Pos));
            end if;
         end loop;
         return Make_Block
           (Lists.Make
              ((Integer_Variable (Numbered ("Leave"), Id_Tree ("0", Pos)),
                Integer_Variable
                  (Numbered ("Token"),
                   Loop_Support_Call ("New_Token", Lists.Empty_List, Pos)),
                Loop_Call)),
            Sequence (Statements), Pos);
      end;
   end Make_Procedural_Loop;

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
      if Stmt not in Block_Stmt.Tree then
         Finish_Loop (Statement);
         if Stmt in For_Loop_Construct.Tree
           and then Is_Procedural
             (Lists.Nth_Element (For_Loop_Construct.Tree (Stmt).Iterators, 1))
         then
            return Make_Procedural_Loop (Statement);
         end if;
      end if;
      return Statement;
   end Label_Statement;

   -------------- Tasks and protected units --------------

   function Standard_Name (Name : String; Pos : Src_Pos)
     return Optional_Tree is
     (Selection.Make
        (Prefix => Id_Tree ("Standard", Pos), Selector => Id_Tree (Name, Pos)));

   function Unit_Entity (Unit, Suffix : String; Pos : Src_Pos)
     return Optional_Tree is
     (Id_Tree (Unit & "@" & Suffix, Pos));
   --  Return the name of a hidden entity of a task or protected unit

   function Self_Name (Pos : Src_Pos) return Optional_Tree is
     (Id_Tree ("Self@", Pos));

   function Object_Id (Object : Optional_Tree) return Optional_Tree is
   --  If Object is of the class of a task interface, then the semantic phase
   --  calls Task_Number_Function for this
     (Selection.Make
        (Prefix => Object, Selector => Id_Tree ("Id@", Find_Source_Pos (Object))));

   function Make_Block (Decls : Lists.List; Statements : Optional_Tree;
     Pos : Src_Pos) return Optional_Tree is
     (Block_Stmt.Make
        (Source_Pos => Pos,
         Block_Body => Binary.Make
           (Operator => Binary.Then_Stmt_Op,
            Left_Operand => Sequence (Decls),
            Right_Operand => Statements,
            Source_Pos => Pos),
         Check_Label => True));

   function Make_If (Cond, Then_Part, Else_Part : Optional_Tree;
     Pos : Src_Pos) return Optional_Tree is
     (Conditional.Make
        (Kind => Conditional.If_Stmt,
         Source_Pos => Pos,
         Cond => Condition (Cond),
         Then_Part => Then_Part,
         Else_Part => Else_Part,
         End_With_Values => Null_Optional_Tree,
         Check_Label => False,
         Label => Null_Optional_Tree));

   function Integer_Params (Names : Lists.List; Pos : Src_Pos)
     return Lists.List is
     (Make_Parameters
        (Names, Param_Decl.Default_Param, Standard_Name ("Integer", Pos),
         Null_Optional_Tree));

   function Without_Defaults (Params : Lists.List) return Lists.List is
   --  Return a copy of Params
      Result : constant Lists.List := Copy_List (Params);
   begin
      for I in 1 .. Lists.Length (Result) loop
         Param_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all).Param_Default :=
             Null_Optional_Tree;
      end loop;
      return Result;
   end Without_Defaults;

   function Param_Names (Params : Lists.List) return Lists.List is
   --  Return the actuals for passing Params on
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Params) loop
         Lists.Append (Result, Copy_Tree (Param_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all).Name));
      end loop;
      return Result;
   end Param_Names;

   function "&" (Left, Right : Lists.List) return Lists.List is
   begin
      return Result : Lists.List do
         Append_List (Result, Left);
         Append_List (Result, Right);
      end return;
   end "&";

   function "&" (Left : Lists.List; Right : Optional_Tree)
     return Lists.List is (Left & Lists.Make ((1 => Right)));

   function Code_Param
     (Name : String; Inputs : Lists.List; Result_Type : Optional_Tree;
      Pos : Src_Pos) return Optional_Tree is
   --  Return a parameter that stands for a subprogram
     (Make_Parameter
        (Id_Tree (Name, Pos), Param_Decl.Default_Param,
         Make_Operation
           (Null_Optional_Tree,
            (if Is_Null (Result_Type) then Operation.Proc_Type_Specifier
             else Operation.Func_Type_Specifier),
            Inputs, Result_Type),
         Null_Optional_Tree));

   function Built_In
     (Name : Optional_Tree; Inputs : Lists.List; Result_Type : Optional_Tree;
      External_Name : String) return Optional_Tree is
      Result : constant Optional_Tree := Make_Operation
        (Name,
         (if Is_Null (Result_Type) then Operation.Procedure_Operation
          else Operation.Function_Operation),
         Inputs, Result_Type);
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      Op.Is_Import := True;
      Op.Is_Def := True;
      Op.Import_Info := Lists.Make
        ((1 => Id_Tree (External_Name, Find_Source_Pos (Name))));
      return Result;
   end Built_In;

   function Subprogram_Body
     (Name : Optional_Tree; Inputs : Lists.List; Result_Type : Optional_Tree;
      Statements : Optional_Tree) return Optional_Tree is
      Result : constant Optional_Tree := Make_Operation
        (Name,
         (if Is_Null (Result_Type) then Operation.Procedure_Operation
          else Operation.Function_Operation),
         Inputs, Result_Type);
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Result).all);
   begin
      Op.Is_Def := True;
      Op.Statements := Statements;
      return Result;
   end Subprogram_Body;

   function Self_Param
     (Unit_Type : Optional_Tree; Is_Var : Boolean) return Optional_Tree;

   function Task_Number_Function
     (Mark : Optional_Tree; Is_Abstract : Boolean) return Optional_Tree is
   --  Return the declaration of a primitive function Task@Number of the task
   --  interface or task type Mark, which returns the number of a task.  It is
   --  for the attributes of tasks and for abort statements, if the object is
   --  of type T'Class for a task interface T.
      Pos : constant Src_Pos := Find_Source_Pos (Mark);
      Name : constant Optional_Tree := Id_Tree ("Task@Number", Pos);
      Params : constant Lists.List :=
        Lists.Make ((1 => Self_Param (Mark, Is_Var => False)));
      Result : Optional_Tree;
   begin
      if Is_Abstract then
         Result := Make_Operation
           (Name, Operation.Function_Operation, Params,
            Standard_Name ("Integer", Pos));
         Operation.Tree (Tree_Ptr_Of (Result).all).Is_Abstract := True;
         return Result;
      end if;
      return Subprogram_Body
        (Name, Params, Standard_Name ("Integer", Pos),
         Make_Control
           (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
            Null_Optional_Tree, Object_Id (Self_Name (Pos)),
            (One_Token, Pos, PSC.Strings.Null_U_String)));
   end Task_Number_Function;

   function With_Operand (Call, Operand : Optional_Tree)
     return Optional_Tree is
   --  Add an operand to Call
   begin
      Lists.Append
        (Invocation.Tree (Tree_Ptr_Of (Call).all).Operands, Operand);
      return Call;
   end With_Operand;

   function With_Checks (Params : Lists.List; Statement : Optional_Tree)
     return Lists.List is
   --  Return the declarations that check Params, followed by Statement
      Op : constant Optional_Tree := Make_Operation
        (Null_Optional_Tree, Operation.Procedure_Operation, Params,
         Null_Optional_Tree);
      Checks : constant Lists.List :=
        With_Param_Checks (Op, Lists.Empty_List);
   begin
      if Lists.Is_Empty (Checks) then
         return Lists.Make ((1 => Statement));
      else
         return Lists.Make ((1 => Make_Block
           (Checks, Statement, Find_Source_Pos (Statement))));
      end if;
   end With_Checks;

   function Type_Of_Range (Rng : Optional_Tree) return Optional_Tree is
   --  Return the type mark of a range that has none, or a null tree if it
   --  has to be found from the bounds
      Low : constant Optional_Tree := Low_Bound (Rng);
      High : constant Optional_Tree := High_Bound (Rng);

      function Is_Number (Bound : Optional_Tree) return Boolean is
        (Is_Id (Bound) and then Id_Str (Bound)'Length > 0
         and then Id_Str (Bound) (Id_Str (Bound)'First) in '0' .. '9');
   begin
      if Not_Null (Low) and then Tree_Ptr_Of (Low).all in Invocation.Tree then
         declare
            T : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (Low).all);
            use type Invocation.Invocation_Kind_Enum;
         begin
            if T.Kind = Invocation.Class_Aggregate
              and then Not_Null (T.Prefix)
            then
               return Copy_Tree (T.Prefix);
            end if;
         end;
      end if;
      if Is_Number (Low) or else Is_Number (High) then
         return Standard_Name ("Integer", Find_Source_Pos (Low));
      end if;
      return Null_Optional_Tree;
   end Type_Of_Range;

   procedure Set_Indicator (Items : Lists.List; Flag : Flag_Set) is
   --  Items has the declarations made for a subprogram or entry, which has
   --  an overriding indicator
   begin
      for I in 1 .. Lists.Length (Items) loop
         if Is_Operation (Lists.Nth_Element (Items, I)) then
            Operation.Tree (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all)
              .Indicator :=
                (if Flag.Is_Overriding then Operation.Overriding_Op
                 else Operation.Not_Overriding_Op);
         end if;
      end loop;
   end Set_Indicator;

   function Declare_Entry (Heading : YYSType; Aspects : Lists.List)
     return Lists.List is
   --  Return a procedure Name@Entry, for Declare_Concurrent.  The first
   --  parameter gives the index subtype of a family.
      Pos : constant Src_Pos := Find_Source_Pos (Heading.Def_Tree);
      Params : Lists.List;
      Result : Optional_Tree;
   begin
      Check_Contracts (Aspects, Heading.Def_Tree, Is_Function => False);
      if not Lists.Is_Empty (Heading.Def_Aspects) then
         Lists.Append (Params, Make_Parameter
           (Id_Tree ("Family@", Pos), Param_Decl.Default_Param,
            Lists.Nth_Element (Heading.Def_Aspects, 1), Null_Optional_Tree));
      end if;
      Append_List (Params, Heading.Def_List);
      Result := Make_Operation
        (Hidden (Heading.Def_Tree, "Entry"), Operation.Procedure_Operation,
         Params, Null_Optional_Tree);
      Operation.Tree (Tree_Ptr_Of (Result).all).Aspects :=
        Semantic_Aspects (Assertions_Of (Aspects));
      return Lists.Make ((1 => Result));
   end Declare_Entry;

   function Self_Param
     (Unit_Type : Optional_Tree; Is_Var : Boolean) return Optional_Tree is
     (Make_Parameter
        (Self_Name (Find_Source_Pos (Unit_Type)),
         (if Is_Var then Param_Decl.Var_Param else Param_Decl.Default_Param),
         Copy_Tree (Unit_Type), Null_Optional_Tree));

   procedure Copy_Aspects
     (Op : Operation.Tree; Result : Lists.List; Is_Entry : Boolean) is
   --  Copy the aspects of a protected operation to the last one of Result,
   --  which is the one that is called
      Last : Operation.Tree renames Operation.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (Result, Lists.Length (Result))).all);
   begin
      Last.Aspects := Op.Aspects;
      Last.Indicator := Op.Indicator;
      Last.Is_Entry := Is_Entry;
   end Copy_Aspects;

   procedure Set_Internal_Calls
     (OT : in out Optional_Tree; Unit, Self : String; Params, Items : Lists.List;
      Discriminants : YYSType) is
   --  Within the postcondition OT of an entry or a protected operation, change
   --  F (X), where F is one of the Items of the protected Unit, to a call of
   --  its body with the parameter Self, and a discriminant D to Self.D
      Pos : Src_Pos;

      function Is_Named (Item : Optional_Tree; Name : String)
        return Boolean is
        (Not_Null (Item)
         and then
           ((Tree_Ptr_Of (Item).all in Param_Decl.Tree
             and then Not_Null (Param_Decl.Tree (Tree_Ptr_Of (Item).all).Name)
             and then Lower (Id_Str
               (Param_Decl.Tree (Tree_Ptr_Of (Item).all).Name)) = Name)
            or else
              (Tree_Ptr_Of (Item).all in Operation.Tree
               and then not Lists.Is_Empty (Operation.Tree
                 (Tree_Ptr_Of (Item).all).Operation_Outputs)
               and then Lower (Id_Str (Operation.Tree
                 (Tree_Ptr_Of (Item).all).Name)) = Name)));

      function Is_In (List : Lists.List; Name : Optional_Tree)
        return Boolean is
        (Is_Id (Name)
         and then (for some I in 1 .. Lists.Length (List) =>
           Is_Named (Lists.Nth_Element (List, I), Lower (Id_Str (Name)))));

      function Is_Discriminant (Name : Optional_Tree) return Boolean is
        (Discriminants.Kind = One_List
         and then Is_Id (Name)
         and then (for some I in 1 .. Lists.Length (Discriminants.List) =>
           Not_Null (Lists.Nth_Element (Discriminants.List, I))
           and then
             (Is_Named (Lists.Nth_Element (Discriminants.List, I),
                        Lower (Id_Str (Name)))
              or else
                (Tree_Ptr_Of (Lists.Nth_Element (Discriminants.List, I)).all
                   in Obj_Decl.Tree
                 and then Lower (PSC.Strings.To_String (Obj_Decl.Tree
                   (Tree_Ptr_Of (Lists.Nth_Element
                     (Discriminants.List, I)).all).Name.Str)) =
                       Lower (Id_Str (Name))))));

      procedure Set_In (Operand : in out Optional_Tree) is
      begin
         Set_Internal_Calls (Operand, Unit, Self, Params, Items, Discriminants);
      end Set_In;

      procedure Set_In (Operands : in out Lists.List) is
         New_List : Lists.List;
      begin
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Operand : Optional_Tree := Lists.Nth_Element (Operands, I);
            begin
               Set_In (Operand);
               Lists.Append (New_List, Operand);
            end;
         end loop;
         Operands := New_List;
      end Set_In;

      function Internal (Name : Optional_Tree; Operands : Lists.List)
        return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Unit_Entity
              (Unit, "Body@" & Lower (Id_Str (Name)), Pos),
            Operands => Lists.Make ((1 => Id_Tree (Self, Pos))) & Operands,
            Source_Pos => Pos));
   begin
      if Is_Null (OT) then
         return;
      end if;
      Pos := Find_Source_Pos (OT);
      if Is_Id (OT) then
         if Is_In (Params, OT) then
            null;
         elsif Is_In (Items, OT) then
            OT := Internal (OT, Lists.Empty_List);
         elsif Is_Discriminant (OT) then
            OT := Selection.Make
              (Prefix => Id_Tree (Self, Pos), Selector => OT);
         end if;
         return;
      end if;
      declare
         T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Invocation.Tree then
            Set_In (Invocation.Tree (T).Operands);
            if Is_In (Items, Invocation.Tree (T).Prefix)
              and then not Is_In (Params, Invocation.Tree (T).Prefix)
            then
               OT := Internal
                 (Invocation.Tree (T).Prefix, Invocation.Tree (T).Operands);
            else
               Set_In (Invocation.Tree (T).Prefix);
            end if;
         elsif T in Selection.Tree then
            Set_In (Selection.Tree (T).Prefix);
         elsif T in Reference.Tree then
            Set_In (Reference.Tree (T).Referent);
         elsif T in Property.Tree then
            if Lower (Id_Str (Property.Tree (T).Property_Id)) /= "@result" then
               Set_In (Property.Tree (T).Operand);
            end if;
         else
            for I in 1 .. Num_Operands (T) loop
               declare
                  Operand : Optional_Tree := Nth_Operand (T, I);
               begin
                  Set_In (Operand);
                  Set_Nth_Operand (T, I, Operand);
               end;
            end loop;
         end if;
      end;
   end Set_Internal_Calls;

   procedure Add_Contract
     (To : Optional_Tree; Op : Operation.Tree; Mark, Unit, Self : String;
      Items : Lists.List; Discriminants : YYSType) is
   --  Add the aspects Mark ("pre" or "post") of Op, an entry or protected
   --  subprogram of Unit, to the operation To, which has a parameter Self
      Items_Used : constant Lists.List :=
        (if Mark = "post" then Items else Lists.Empty_List);
      --  RM 6.1.1 (36/5): no internal calls in preconditions
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all);
            Value : Optional_Tree;
         begin
            if Lower (Id_Str (Aspect.Key)) = Mark then
               Value := Copy_Tree (Aspect.Referent);
               Set_Internal_Calls
                 (Value, Unit, Self, Op.Operation_Inputs, Items_Used,
                  Discriminants);
               Annotation.Add_Annotation
                 (To, Lists.Make ((1 => Reference.Make
                    (Key => Copy_Tree (Aspect.Key), Referent => Value))));
            end if;
         end;
      end loop;
   end Add_Contract;

   function Post_Aspects
     (Op : Operation.Tree; Unit, Self : String; Items : Lists.List;
      Discriminants : YYSType) return Lists.List is
   --  Return the aspects of a task entry, with a postcondition in which Self
   --  is the task
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all);
            Value : Optional_Tree;
         begin
            if Lower (Id_Str (Aspect.Key)) = "post" then
               Value := Copy_Tree (Aspect.Referent);
               Set_Internal_Calls
                 (Value, Unit, Self, Op.Operation_Inputs, Items, Discriminants);
               Lists.Append (Result, Reference.Make
                 (Key => Copy_Tree (Aspect.Key), Referent => Value));
            else
               Lists.Append (Result, Lists.Nth_Element (Op.Aspects, I));
            end if;
         end;
      end loop;
      return Result;
   end Post_Aspects;

   Select_Suffix : constant String := "@Select";
   --  For the operation of an entry that is used by timed and conditional
   --  calls.  Its last parameter, Wait@, is how long to wait.

   function Has_Family (Op : Operation.Tree) return Boolean is
   --  Return True for an entry family
     (not Lists.Is_Empty (Op.Operation_Inputs)
      and then Id_Str (Param_Decl.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (Op.Operation_Inputs, 1)).all).Name) = "Family@");

   procedure Declare_Entry_Operations
     (Unit : String; Unit_Type : Optional_Tree; Is_Task : Boolean;
      Index : Positive; Op : Operation.Tree; Name : String;
      Items : Lists.List; Discriminants : YYSType;
      Result : in out Lists.List) is
   --  Append the declarations for the entry Name to Result
      Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
      Count : constant Natural := Lists.Length (Op.Operation_Inputs);
      Has_Family : constant Boolean := Count > 0
        and then Id_Str (Param_Decl.Tree (Tree_Ptr_Of
          (Lists.Nth_Element (Op.Operation_Inputs, 1)).all).Name) = "Family@";
      Params : Lists.List;

      function Entity (Suffix : String) return Optional_Tree is
        (Unit_Entity (Unit, Suffix & "@" & Name, Pos));

      function Family_Type return Optional_Tree is
        (if Has_Family then Entity ("Family")
         else Standard_Name ("Integer", Pos));

      function Family_Param (Name : String) return Lists.List is
        (Lists.Make ((1 => Make_Parameter
           (Id_Tree (Name, Pos), Param_Decl.Default_Param, Family_Type,
            Null_Optional_Tree))));

      function Self return Lists.List is
        (Lists.Make ((1 => Self_Param (Unit_Type, Is_Var => not Is_Task))));

      function Body_Params return Lists.List is
        (Self & Family_Param ("Family@") & Without_Defaults (Params));

      function Codes return Lists.List is
        --  The body and the barrier of the entry of a protected unit
        (if Is_Task then Lists.Empty_List
         else Lists.Make
           ((Code_Param ("Code@", Body_Params, Null_Optional_Tree, Pos),
             Code_Param ("Barrier@", Self & Family_Param ("Family@"),
               Standard_Name ("Boolean", Pos), Pos))));

      function Code_Names return Lists.List is
        (if Is_Task then Lists.Empty_List
         else Lists.Make ((Entity ("Body"), Entity ("Barrier"))));

      function Family_Value return Optional_Tree is
        (Id_Tree ((if Has_Family then "Family@" else "0"), Pos));

      function Family_If_Any return Lists.List is
        (if Has_Family then Family_Param ("Family@") else Lists.Empty_List);

      procedure Append_Call (Suffix : String; Extra, Before : Lists.List) is
      --  Append the procedure Op@Name & Suffix, which calls the entry after
      --  the statements Before.  Extra has more parameters.
         Is_Copy : constant Boolean := Suffix /= "";
         Its_Params : constant Lists.List := Self & Family_If_Any
           & (if Is_Copy then Copy_List (Params) else Params) & Extra;
      begin
         Lists.Append (Result, Subprogram_Body
           (Unit_Entity (Unit, "Op@" & Name & Suffix, Pos), Its_Params,
            Null_Optional_Tree,
            Sequence (With_Checks
              (Its_Params,
               Sequence (Before & Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Entity ("Call"),
                  Operands => Code_Names
                    & Lists.Make
                        ((Id_Tree (Suffixed
                            ("", Lists.Length (Params) + 2) (2 ..
                             Suffixed ("", Lists.Length (Params) + 2)'Last),
                             Pos),
                          Object_Id (Self_Name (Pos)), Entity ("Index"),
                          Family_Value, Self_Name (Pos), Family_Value))
                    & Param_Names (Params)))))));
         Copy_Aspects (Op, Result, Is_Entry => True);
         declare
            Decl : Operation.Tree renames Operation.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Result, Lists.Length (Result))).all);
         begin
            if Is_Copy then
               --  Do not report errors in the other aspects twice
               Decl.Aspects := Copy_List (Unit_Aspects (Op.Aspects));
            elsif Is_Task then
               Decl.Aspects := Post_Aspects
                 (Op, Unit, "Acceptor@", Lists.Empty_List, Discriminants);
            end if;
         end;
         Add_Contract
           (Lists.Nth_Element (Result, Lists.Length (Result)), Op, "pre",
            Unit, "Self@", Items, Discriminants);
      end Append_Call;
   begin
      Declare_Constant
        (Entity ("Index"), Standard_Name ("Integer", Pos),
         Id_Tree (Positive'Image (Index) (2 .. Positive'Image (Index)'Last),
           Pos), Result);
      for I in (if Has_Family then 2 else 1) .. Count loop
         Lists.Append (Params, Lists.Nth_Element (Op.Operation_Inputs, I));
      end loop;
      if Has_Family then
         declare
            Mark : constant Optional_Tree := Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Inputs, 1)).all).Param_Type;
         begin
            if Is_Range (Mark) then
               Declare_Bounds
                 (Family_Type, Type_Of_Range (Typed_Range (Mark)), Mark, "",
                  Result);
               Declare_Alias (Family_Type, Copy_Tree (Mark), Result);
            else
               Declare_Subtype (Family_Type, Mark, Result);
            end if;
         end;
      end if;

      if Is_Task then
         Lists.Append (Result, Built_In
           (Entity ("Open"),
            Lists.Make ((1 => Code_Param
              ("Code@", Body_Params, Null_Optional_Tree, Pos)))
              & Integer_Params (Lists.Make ((1 => Id_Tree ("Index@", Pos))), Pos)
              & Family_Param ("Family@")
              & Integer_Params
                  (Lists.Make ((1 => Id_Tree ("Number@", Pos))), Pos),
            Null_Optional_Tree, "#task_open_accept"));
      else
         Lists.Append (Result, Make_Operation
           (Entity ("Body"), Operation.Procedure_Operation, Body_Params,
            Null_Optional_Tree));
         Lists.Append (Result, Make_Operation
           (Entity ("Barrier"), Operation.Function_Operation,
            Self & Family_Param ("Family@"), Standard_Name ("Boolean", Pos)));
         for I in Lists.Length (Result) - 1 .. Lists.Length (Result) loop
            Operation.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Result, I)).all).Aspects :=
                Unit_Aspects (Op.Aspects);
         end loop;
         Add_Contract
           (Lists.Nth_Element (Result, Lists.Length (Result) - 1), Op, "post",
            Unit, "Self@", Items, Discriminants);
      end if;

      Lists.Append (Result, Built_In
        (Entity ("Count"),
         Integer_Params
           (Lists.Make ((Id_Tree ("Of@", Pos), Id_Tree ("Index@", Pos))), Pos)
           & Family_Param ("Family@"),
         Standard_Name ("Integer", Pos), "#task_count"));

      Lists.Append (Result, Built_In
        (Entity ("Call"),
         Codes
           & Integer_Params (Lists.Make
               ((Id_Tree ("Count@", Pos), Id_Tree ("Of@", Pos),
                 Id_Tree ("Index@", Pos))), Pos)
           & Family_Param ("Index_2@") & Body_Params,
         Null_Optional_Tree,
         (if Is_Task then "#task_entry_call" else "#protected_entry_call")));

      Append_Call ("", Lists.Empty_List, Lists.Empty_List);
      Append_Call
        (Select_Suffix,
         Lists.Make ((1 => Wait_Param (Pos))),
         Lists.Make ((1 => Tasking_Call
           ("Begin_Timed_Call", Lists.Make ((1 => Id_Tree ("Wait@", Pos))),
            Pos))));

      Lists.Append (Result, Built_In
        (Entity ("Do_Requeue"),
         Codes
           & Integer_Params (Lists.Make
               ((Id_Tree ("Of@", Pos), Id_Tree ("Index@", Pos))), Pos)
           & Family_Param ("Family@")
           & Make_Parameter
               (Id_Tree ("With_Abort@", Pos), Param_Decl.Default_Param,
                Standard_Name ("Boolean", Pos), Null_Optional_Tree)
           & Self,
         Null_Optional_Tree,
         (if Is_Task then "#task_requeue" else "#protected_requeue")));

      Lists.Append (Result, Subprogram_Body
        (Entity ("Requeue"),
         Self & Family_If_Any
           & Make_Parameter
               (Id_Tree ("With_Abort@", Pos), Param_Decl.Default_Param,
                Standard_Name ("Boolean", Pos), Null_Optional_Tree),
         Null_Optional_Tree,
         Sequence (With_Checks (Self & Family_If_Any, Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Entity ("Do_Requeue"),
            Operands => Code_Names & Lists.Make
              ((Object_Id (Self_Name (Pos)), Entity ("Index"), Family_Value,
                Id_Tree ("With_Abort@", Pos), Self_Name (Pos))))))));
   end Declare_Entry_Operations;

   procedure Declare_Protected_Operation
     (Unit : String; Unit_Type : Optional_Tree; Op : Operation.Tree;
      Items : Lists.List; Discriminants : YYSType;
      Result : in out Lists.List) is
   --  Append the declarations for a protected subprogram to Result
      Pos : constant Src_Pos := Find_Source_Pos (Op.Name);
      Name : constant String := Lower (Id_Str (Op.Name));
      Is_Function : constant Boolean :=
        not Lists.Is_Empty (Op.Operation_Outputs);

      function Entity (Suffix : String) return Optional_Tree is
        (Unit_Entity (Unit, Suffix & "@" & Name, Pos));

      function Result_Type return Optional_Tree is
        (if Is_Function
         then Copy_Tree (Param_Decl.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Op.Operation_Outputs, 1)).all).Param_Type)
         else Null_Optional_Tree);

      function Self return Lists.List is
        (Lists.Make
          ((1 => Self_Param (Unit_Type, Is_Var => not Is_Function))));

      function Body_Params return Lists.List is
        (Self & Without_Defaults (Op.Operation_Inputs));

      Count : constant String :=
        Natural'Image (Lists.Length (Op.Operation_Inputs) + 1);
      Call : constant Optional_Tree := Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Entity ("Call"),
         Operands => Lists.Make
           ((Entity ("Body"), Id_Tree (Count (2 .. Count'Last), Pos),
             Object_Id (Self_Name (Pos)), Self_Name (Pos)))
           & Param_Names (Op.Operation_Inputs));
   begin
      Lists.Append (Result, Make_Operation
        (Entity ("Body"),
         (if Is_Function then Operation.Function_Operation
          else Operation.Procedure_Operation),
         Body_Params, Result_Type));
      Operation.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (Result, Lists.Length (Result))).all).Aspects :=
          Unit_Aspects (Op.Aspects);
      Add_Contract
        (Lists.Nth_Element (Result, Lists.Length (Result)), Op, "post",
         Unit, "Self@", Items, Discriminants);
      Lists.Append (Result, Built_In
        (Entity ("Call"),
         Lists.Make ((1 => Code_Param
             ("Code@", Body_Params, Result_Type, Pos)))
           & Integer_Params (Lists.Make
               ((Id_Tree ("Count@", Pos), Id_Tree ("Of@", Pos))), Pos)
           & Body_Params,
         Result_Type,
         (if Is_Function then "#protected_function"
          else "#protected_call")));
      Lists.Append (Result, Subprogram_Body
        (Entity ("Op"), Self & Op.Operation_Inputs, Result_Type,
         (if Is_Function
          then Make_Control
            (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
             Null_Optional_Tree, Call,
             (One_Token, Pos, PSC.Strings.Null_U_String))
          else Call)));
      Copy_Aspects (Op, Result, Is_Entry => False);
      Add_Contract
        (Lists.Nth_Element (Result, Lists.Length (Result)), Op, "pre",
         Unit, "Self@", Items, Discriminants);
   end Declare_Protected_Operation;

   function Declare_Concurrent
     (Name : Optional_Tree; Is_Task, Is_Type : Boolean;
      Discriminants : YYSType; Items : Lists.List; Aspects : Lists.List)
      return Lists.List is
   --  Return the declarations for a task or protected type, or a single task
   --  or protected object.  Type T is represented by a record with the
   --  discriminants, the components, and a number that identifies the object
   --  to PSC.Interpreter.Tasking.  A single object T has type T@Unit.
      Unit : constant String := Id_Str (Name);
      Pos : constant Src_Pos := Find_Source_Pos (Name);
      Unit_Type : constant Optional_Tree :=
        (if Is_Type then Name else Hidden (Name, "Unit"));
      Result, Components, Init_Values, Others_List : Lists.List;
      Num_Entries : Natural := 0;

      procedure Declare_Implementation
        (Op : Operation.Tree; To : in out Lists.List) is
      --  For the entry or protected operation Op of a unit with progenitors,
      --  declare the primitive subprograms with the same name that can
      --  implement an inherited one, RM 9.1 (9.2/3), 9.4 (11.1/3).  The
      --  semantic phase gives them the profile of what they implement, and
      --  hides those that do not implement anything (see
      --  Adapt_Implementation).
         Is_Function : constant Boolean :=
           not Lists.Is_Empty (Op.Operation_Outputs);
         Name : constant String := Id_Str (Op.Name);
         Plain : constant String :=
           (if Name'Length > 6
              and then Name (Name'Last - 5 .. Name'Last) = "@Entry"
            then Name (Name'First .. Name'Last - 6) else Name);

         procedure Declare_Requeue is
         --  Declare the one that implements p@Requeue; see With_Timed_Calls
         begin
            Lists.Append (To, Subprogram_Body
              (Id_Tree (Lower (Plain) & "@Requeue",
                        Find_Source_Pos (Op.Name)),
               Lists.Make
                 ((Self_Param (Unit_Type, Is_Var => not Is_Task),
                   With_Abort_Param (Pos))),
               Null_Optional_Tree,
               Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Unit_Entity
                    (Unit, "Requeue@" & Lower (Plain), Pos),
                  Operands => Lists.Make
                    ((Self_Name (Pos), Id_Tree ("With_Abort@", Pos))))));
            Operation.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (To, Lists.Length (To))).all)
                .Implementation := 1;
         end Declare_Requeue;

         procedure Declare_All (Suffix : String; Is_Timed : Boolean) is
         --  Declare those that implement subprograms named Plain & Suffix
            Extra : constant Lists.List :=
              (if Is_Timed then Lists.Make ((1 => Wait_Param (Pos)))
               else Lists.Empty_List);
         begin
            for I in 1 .. (if Suffix = "" then Operation.Max_Implementations
                           else 2)
            loop
               --  Only those without a suffix can have access parameters
               declare
                  Call : constant Optional_Tree := Invocation.Make
                    (Kind => Invocation.Operation_Call,
                     Prefix => Unit_Entity
                       (Unit, "Op@" & Lower (Plain)
                          & (if Is_Timed then Select_Suffix else ""), Pos),
                     Operands => Lists.Make ((1 => Self_Name (Pos)))
                       & Param_Names (Op.Operation_Inputs)
                       & Param_Names (Extra));
               begin
                  Lists.Append (To, Subprogram_Body
                    (Id_Tree (Plain & Suffix, Find_Source_Pos (Op.Name)),
                     Lists.Make ((1 => Self_Param
                       (Unit_Type,
                        Is_Var => not Is_Function and then not Is_Task)))
                       & Copy_List (Op.Operation_Inputs) & Copy_List (Extra),
                     (if Is_Function
                      then Copy_Tree (Param_Decl.Tree (Tree_Ptr_Of
                        (Lists.Nth_Element
                           (Op.Operation_Outputs, 1)).all).Param_Type)
                      else Null_Optional_Tree),
                     (if Is_Function
                      then Make_Control
                        (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
                         Null_Optional_Tree, Call,
                         (One_Token, Pos, PSC.Strings.Null_U_String))
                      else Call)));
                  Operation.Tree (Tree_Ptr_Of
                    (Lists.Nth_Element (To, Lists.Length (To))).all)
                      .Implementation := I;
               end;
            end loop;
         end Declare_All;
      begin
         Declare_All ("", Is_Timed => False);
         Declare_All ("@Access", Is_Timed => False);
         --  See With_Companions
         if Plain /= Name then
            --  An entry; see With_Timed_Calls
            Declare_All ("@Timed", Is_Timed => True);
            Declare_All ("@Access@Timed", Is_Timed => True);
            Declare_Requeue;
         end if;
      end Declare_Implementation;

      procedure Add_Component (Comp_Name : String;
        Comp_Type, Value : Optional_Tree) is
      begin
         Append_List (Components, Make_Components
           (Lists.Make ((1 => Id_Tree (Comp_Name, Pos))),
            Comp_Type, Null_Optional_Tree, Lists.Empty_List));
         Append_List (Init_Values, Make_Components
           (Lists.Make ((1 => Id_Tree (Comp_Name, Pos))),
            Copy_Tree (Comp_Type), Value, Lists.Empty_List));
      end Add_Component;

      function Task_Body_Params return Lists.List is
      --  The parameter is a variable so that T'Access can be used in the body
        (Lists.Make ((1 => Self_Param (Unit_Type, Is_Var => True))));

      function Is_Protected_Operation (Item : Optional_Tree) return Boolean is
      --  Return True for an entry or protected subprogram, and False for the
      --  hidden functions of an anonymous type
      begin
         if Tree_Ptr_Of (Item).all not in Operation.Tree then
            return False;
         end if;
         declare
            Op_Name : constant String := Id_Str
              (Operation.Tree (Tree_Ptr_Of (Item).all).Name);
         begin
            return (for all C of Op_Name => C /= '@')
              or else (Op_Name'Length > 6 and then
                Op_Name (Op_Name'Last - 5 .. Op_Name'Last) = "@Entry");
         end;
      end Is_Protected_Operation;
   begin
      if Is_Task then
         Add_Component
           ("Id@", Standard_Name ("Integer", Pos), Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Unit_Entity (Unit, "New", Pos),
               Operands => Lists.Make
                 ((1 => Unit_Entity (Unit, "Body", Pos)))));
         Add_Component
           ("Handle@", Tasking_Name ("Handle", Pos),
            Tasking_Call ("No_Handle", Lists.Empty_List, Pos));
      else
         Add_Component
           ("Id@", Standard_Name ("Integer", Pos),
            Tasking_Call ("New_Protected", Lists.Empty_List, Pos));
         Add_Component
           ("Lock@", Tasking_Name ("Lock", Pos),
            Tasking_Call ("New_Lock", Lists.Empty_List, Pos));
      end if;

      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            if Is_Null (Item) or else Is_Protected_Operation (Item) then
               null;
            elsif Tree_Ptr_Of (Item).all in Obj_Decl.Tree
              and then Obj_Decl.Tree (Tree_Ptr_Of (Item).all).Is_Var
            then
               declare
                  Obj : Obj_Decl.Tree renames
                    Obj_Decl.Tree (Tree_Ptr_Of (Item).all);
                  Comp : constant Lists.List := Declare_Components
                    (Lists.Make ((1 => Id_Tree
                       (PSC.Strings.To_String (Obj.Name.Str),
                        Obj.Name.Source_Pos))),
                     Obj.Obj_Type, Obj.Obj_Value, Lists.Empty_List);
               begin
                  for J in 1 .. Lists.Length (Comp) loop
                     if Tree_Ptr_Of (Lists.Nth_Element (Comp, J)).all in
                       Obj_Decl.Tree
                     then
                        Obj_Decl.Tree
                          (Tree_Ptr_Of (Lists.Nth_Element (Comp, J)).all)
                            .Constrained_Aspect := Obj.Constrained_Aspect;
                        Obj_Decl.Tree
                          (Tree_Ptr_Of (Lists.Nth_Element (Comp, J)).all)
                            .Is_Aliased := Obj.Is_Aliased;
                     end if;
                  end loop;
                  Append_List (Components, Comp);
                  Append_List (Init_Values, Copy_List (Comp));
               end;
            else
               --  A hidden declaration
               Lists.Append (Result, Item);
            end if;
         end;
      end loop;

      for I in 2 .. Lists.Length (Progenitors) loop
         Lists.Append (Others_List, Lists.Nth_Element (Progenitors, I));
      end loop;
      Lists.Append (Result, Module_Type
        (Unit_Type, Discriminants, (Is_Limited => True, others => False),
         Category =>
           (if Is_Task then Module.Task_Type else Module.Protected_Type),
         Is_Private => False,
         Parent => (if Lists.Is_Empty (Progenitors) then Null_Optional_Tree
                    else Lists.Nth_Element (Progenitors, 1)),
         Components => Components, Interfaces => Others_List));
      if not Lists.Is_Empty (Progenitors) then
         Declare_Class_Image (Unit_Type, False, Result);
      end if;
      Declare_Alias
        (Unit_Entity (Unit, "Self", Pos), Copy_Tree (Unit_Type), Result);

      if Is_Task then
         Lists.Append (Result, Make_Operation
           (Unit_Entity (Unit, "Body", Pos), Operation.Procedure_Operation,
            Task_Body_Params, Null_Optional_Tree));
         Operation.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Result, Lists.Length (Result))).all).Aspects :=
             Unit_Aspects (Aspects);
         Lists.Append (Result, Built_In
           (Unit_Entity (Unit, "New", Pos),
            Lists.Make ((1 => Code_Param
              ("Code@", Task_Body_Params, Null_Optional_Tree, Pos))),
            Standard_Name ("Integer", Pos), "#new_task"));
         Lists.Append (Result, Built_In
           (Unit_Entity (Unit, "Set_Self", Pos),
            Integer_Params (Lists.Make ((1 => Id_Tree ("Of@", Pos))), Pos)
              & Lists.Make ((1 => Self_Param (Unit_Type, Is_Var => False))),
            Null_Optional_Tree, "#task_set_self"));
         if not Lists.Is_Empty (Progenitors) then
            Lists.Append
              (Result, Task_Number_Function (Unit_Type, Is_Abstract => False));
         end if;
      end if;

      declare
         Discr_List : constant Lists.List :=
           (if Discriminants.Kind = One_List then Discriminants.List
            else Lists.Empty_List);
         Init : constant Optional_Tree :=
           Default_Function (Unit_Type, Init_Values, Discr_List);
         Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Init).all);
      begin
         if Is_Task then
            Op.Is_Expression_Function := False;
            Op.Statements := Make_Extended_Return
              (Id_Tree ("Result@", Pos), (others => False),
               Copy_Tree (Unit_Type), Op.Statements,
               Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Unit_Entity (Unit, "Set_Self", Pos),
                  Operands => Lists.Make
                    ((Object_Id (Id_Tree ("Result@", Pos)),
                      Id_Tree ("Result@", Pos)))),
               (One_Token, Pos, PSC.Strings.Null_U_String));
         end if;
         Lists.Append (Result, Init);
         if Discriminants.Kind = One_List then
            Discriminant_Functions
              (Unit_Type, Discriminants.List, Components, Result);
         end if;
      end;

      if Is_Type then
         Append_List
           (Result, Aspect_Entities (Name, Preelab_Aspects (Aspects)));
      end if;

      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            if Not_Null (Item) and then Is_Protected_Operation (Item) then
               declare
                  Op : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Item).all);
                  Op_Name : constant String := Id_Str (Op.Name);
                  Last_Visible : constant Natural :=
                    (if (for some J in 1 .. Lists.Length (Visible_Items) =>
                           Lists.Nth_Element (Visible_Items, J) = Item)
                     then Natural'Last else Lists.Length (Result));
                  --  What follows is for a private operation
               begin
                  No_Nonblocking
                    (Op, "an entry or a protected operation, only for the "
                         & "whole protected unit");
                  if not Is_Task then
                     --  The default is the aspect of the protected unit
                     Append_List
                       (Op.Aspects, Unit_Aspects
                          (Aspects, Global => not Has_Global (Op.Aspects)));
                  end if;
                  if Op_Name'Length > 6 and then
                    Op_Name (Op_Name'Last - 5 .. Op_Name'Last) = "@Entry"
                  then
                     Num_Entries := Num_Entries + 1;
                     Declare_Entry_Operations
                       (Unit, Unit_Type, Is_Task, Num_Entries, Op,
                        Lower (Op_Name (Op_Name'First .. Op_Name'Last - 6)),
                        Items, Discriminants, Result);
                  else
                     Declare_Protected_Operation
                       (Unit, Unit_Type, Op, Items, Discriminants, Result);
                  end if;
                  if not Lists.Is_Empty (Progenitors)
                    and then not Has_Family (Op)
                  then
                     Declare_Implementation (Op, Result);
                  end if;
                  if Last_Visible < Natural'Last then
                     for J in Last_Visible + 1 .. Lists.Length (Result) loop
                        if Tree_Ptr_Of (Lists.Nth_Element (Result, J)).all in
                          Operation.Tree
                        then
                           Tree_Ptr_Of (Lists.Nth_Element (Result, J)).Place :=
                             PSC.Trees.Private_Part;
                        end if;
                     end loop;
                  end if;
               end;
            end if;
         end;
      end loop;

      if not Is_Task then
         --  A protected function that returns the image
         declare
            Image : constant Optional_Tree := Make_Operation
              (Id_Tree ("image", Pos), Operation.Function_Operation,
               Lists.Empty_List,
               Qualified_Name.Make
                 (Prefix => Core_Name ("Univ_String", Pos),
                  Id => Id_Tree ("Univ_String", Pos)));
            Position : constant Positive := Lists.Length (Result) + 1;
         begin
            Declare_Protected_Operation
              (Unit, Unit_Type,
               Operation.Tree (Tree_Ptr_Of (Image).all), Items, Discriminants,
               Result);
            declare
               Op : Operation.Tree renames Operation.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Result, Position)).all);
            begin
               Op.Is_Def := True;
               Op.Is_Expression_Function := True;
               Op.Statements := Invocation.Make
                 (Kind => Invocation.Class_Aggregate,
                  Prefix => Null_Optional_Tree,
                  Operands => Lists.Make
                    ((1 => Make_Attribute (Self_Name (Pos), "Unlocked_Text"))),
                  Source_Pos => Pos);
            end;
         end;
      end if;

      if not Is_Type then
         Lists.Append (Result, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Of (Name)),
            Is_Var => True,
            Is_Const => False,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Copy_Tree (Unit_Type),
            Obj_Value => Null_Optional_Tree));
      elsif Is_Task then
         --  Tasks created by allocators belong to the scope of the type
         Lists.Append (Result, Obj_Decl.Make
           (Name => Identifier.Tree
              (Tree_Of (Unit_Entity (Unit, "Master", Pos))),
            Is_Var => True,
            Is_Const => False,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Tasking_Name ("Handle", Pos),
            Obj_Value => Tasking_Call ("New_Master", Lists.Empty_List, Pos)));
      end if;
      if not Lists.Is_Empty (Progenitors) then
         Declare_Class_Image (Unit_Type, True, Result);
      end if;
      Discriminant_Names.Clear;
      Progenitors := Lists.Empty_List;
      return Result;
   end Declare_Concurrent;

   procedure Insert_Statement (Statements, First : Optional_Tree) is
   --  Insert the statement First in front of Statements, the result of
   --  handled_statements, so that handlers apply to it.
   --  This changes the tree of Statements.
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Statements).all;
      use type Binary.Binary_Operator_Enum;
   begin
      if T in Binary.Tree
        and then Binary.Tree (T).Operator = Binary.Handled_Stmt_Op
      then
         Binary.Tree (T).Left_Operand := Sequence
           (Lists.Make ((First, Binary.Tree (T).Left_Operand)));
      else
         raise Program_Error;
      end if;
   end Insert_Statement;

   procedure Add_First (Statements : in out Optional_Tree;
     First : Optional_Tree) is
      T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Statements).all;
      use type Binary.Binary_Operator_Enum;
   begin
      if T in Binary.Tree
        and then Binary.Tree (T).Operator = Binary.Handled_Stmt_Op
      then
         Insert_Statement (Statements, First);
      else
         Statements := Sequence (Lists.Make ((First, Statements)));
      end if;
   end Add_First;

   procedure Add_Activation
     (Decls : in out Lists.List; Statements : in out Optional_Tree;
      Token : YYSType) is
   --  If Decls might declare tasks, then activate them at the beginning of
   --  Statements
      Pos : constant Src_Pos := Token.Source_Pos;

      function Might_Have_Tasks (Decl : Optional_Tree) return Boolean is
      begin
         if Is_Null (Decl) or else Tree_Ptr_Of (Decl).all not in Obj_Decl.Tree
         then
            return False;
         end if;
         declare
            Obj : Obj_Decl.Tree renames
              Obj_Decl.Tree (Tree_Ptr_Of (Decl).all);
         begin
            return Obj.Is_Var
              and then Lower (Id_Str
                (Qualifier.Unqualified_Tree (Obj.Obj_Type)))
                  not in "integer" | "boolean" | "natural" | "positive"
                    | "float" | "character" | "string";
         end;
      end Might_Have_Tasks;
      Result : Lists.List;
   begin
      if (for some I in 1 .. Lists.Length (Decls) =>
            Might_Have_Tasks (Lists.Nth_Element (Decls, I)))
      then
         Declare_Constant
           (Id_Tree ("Mark@", Pos), Standard_Name ("Integer", Pos),
            Tasking_Call ("Mark", Lists.Empty_List, Pos), Result);
         Append_List (Result, Decls);
         Decls := Result;
         Add_First
           (Statements, Tasking_Call
              ("Activate", Lists.Make ((1 => Id_Tree ("Mark@", Pos))), Pos));
      end if;
   end Add_Activation;

   function Define_Task
     (Name : Optional_Tree; Decls : Lists.List; Statements : Optional_Tree)
      return Optional_Tree is
      Unit : constant String := Id_Str (Name);
      Pos : constant Src_Pos := Find_Source_Pos (Name);
      Token : constant YYSType := (One_Token, Pos, PSC.Strings.Null_U_String);
      All_Decls : Lists.List := Decls;
      All_Statements : Optional_Tree := Statements;
   begin
      Add_First
        (All_Statements, Tasking_Call ("Activated", Lists.Empty_List, Pos));
      Add_Activation (All_Decls, All_Statements, Token);
      return Subprogram_Body
        (Unit_Entity (Unit, "Body", Pos),
         Lists.Make ((1 => Self_Param
           (Unit_Entity (Unit, "Self", Pos), Is_Var => True))),
         Null_Optional_Tree,
         Then_Statement (All_Decls, All_Statements, Token));
   end Define_Task;

   function Protected_Bodies
     (Name : Optional_Tree; Items, Uses : Lists.List) return Lists.List is
   --  Uses are the use clauses of a subunit
      Unit : constant String := Id_Str (Name);
      Pos : constant Src_Pos := Find_Source_Pos (Name);
   begin
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            if Not_Null (Item) and then Tree_Ptr_Of (Item).all in Operation.Tree
            then
               declare
                  Op : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Item).all);
                  Op_Name : constant String := Id_Str (Op.Name);
               begin
                  Append_List (Op.Use_Clauses, Uses);
                  if (for all C of Op_Name => C /= '@') then
                     Op.Name := Unit_Entity
                       (Unit, "Body@" & Lower (Op_Name),
                        Find_Source_Pos (Op.Name));
                     Op.Operation_Inputs :=
                       Lists.Make ((1 => Self_Param
                         (Unit_Entity (Unit, "Self", Pos),
                          Is_Var => Lists.Is_Empty (Op.Operation_Outputs))))
                       & Without_Defaults (Op.Operation_Inputs);
                  end if;
               end;
            end if;
         end;
      end loop;
      return Items;
   end Protected_Bodies;

   function Entry_Body
     (Heading : YYSType; Barrier : Optional_Tree; Decls : Lists.List;
      Statements : Optional_Tree; Token : YYSType) return Lists.List is
      Pos : constant Src_Pos := Find_Source_Pos (Heading.Def_Tree);
      Name : constant String := Lower (Id_Str (Heading.Def_Tree));
      Has_Family : constant Boolean :=
        not Lists.Is_Empty (Heading.Def_Aspects);

      function Entity (Suffix : String) return Optional_Tree is
        (Unit_Entity
           ((if Unit_Names.Is_Empty then "" else Unit_Names.Last_Element),
            Suffix, Pos));

      function First_Params return Lists.List is
        (Lists.Make
           ((Self_Param (Entity ("Self"), Is_Var => True),
             Make_Parameter
               (Id_Tree ("Family@", Pos),
                Param_Decl.Default_Param,
                (if Has_Family then Entity ("Family@" & Name)
                 else Standard_Name ("Integer", Pos)),
                Null_Optional_Tree))));

      function Index_Decl return Lists.List is
      --  Declare the name of the index of an entry family
         Result : Lists.List;
      begin
         if Lists.Length (Heading.Def_Aspects) = 2 then
            Declare_Constant
              (Copy_Tree (Lists.Nth_Element (Heading.Def_Aspects, 2)),
               Entity ("Family@" & Name), Id_Tree ("Family@", Pos), Result);
         end if;
         return Result;
      end Index_Decl;

      All_Decls : Lists.List := Decls;
      All_Statements : Optional_Tree := Statements;
   begin
      Add_Activation (All_Decls, All_Statements, Token);
      All_Decls := Index_Decl & All_Decls;
      return Lists.Make
        ((Subprogram_Body
            (Entity ("Barrier@" & Name), First_Params,
             Standard_Name ("Boolean", Pos),
             Then_Statement
               (Index_Decl, Make_Control
                  (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
                   Null_Optional_Tree,
                   Qualified (Standard_Name ("Boolean", Pos), Barrier),
                   Token), Token)),
          Subprogram_Body
            (Entity ("Body@" & Name),
             First_Params & Without_Defaults (Heading.Def_List),
             Null_Optional_Tree,
             Then_Statement (All_Decls, All_Statements, Token))));
   end Entry_Body;

   -------------- Statements for tasks --------------

   procedure Note_Statement (Info : Statement_Info) is
   begin
      Statements_Seen.Append (Info);
   end Note_Statement;

   function Info_For (Stmt : Optional_Tree) return Statement_Info is
   begin
      for Info of Statements_Seen loop
         if Tree_Ptr_Of (Info.Tree) = Tree_Ptr_Of (Stmt) then
            return Info;
         end if;
      end loop;
      return (Kind => Other_Stmt, Tree => Stmt, others => <>);
   end Info_For;

   function Make_Delay (Time : Optional_Tree; Token : YYSType)
     return Optional_Tree is
   begin
      return Result : constant Optional_Tree := Tasking_Call
        ("Delay_For", Lists.Make ((1 => Time)), Token.Source_Pos)
      do
         Note_Statement
           ((Delay_Stmt, Result, Expr => Time, others => <>));
      end return;
   end Make_Delay;

   function Abort_Task (Name : Optional_Tree) return Optional_Tree is
     (Tasking_Call
        ("Abort_Task", Lists.Make ((1 => Object_Id (Expand_Call (Name)))),
         Find_Source_Pos (Name)));

   function Make_Requeue
     (Name : Optional_Tree; With_Abort : Boolean; Token : YYSType)
      return Optional_Tree is
      Pos : constant Src_Pos := Token.Source_Pos;
      Target : Optional_Tree := Name;
      Actuals : Lists.List;
      Flag : constant Optional_Tree := Qualified
        (Standard_Name ("Boolean", Pos),
         Id_Tree ((if With_Abort then "#True" else "#False"), Pos));
      Call : Optional_Tree;
   begin
      if Tree_Ptr_Of (Name).all in Invocation.Tree then
         --  An entry of a family
         Target := Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix;
         Actuals := Invocation.Tree (Tree_Ptr_Of (Name).all).Operands;
      end if;
      if Tree_Ptr_Of (Target).all in Selection.Tree then
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Target).all);
         begin
            --  See Concurrent_Call and Resolve_Requeue in the semantic phase
            Call := Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Selection.Make
                 (Prefix => Sel.Prefix,
                  Selector => Id_Tree
                    ("Requeue@" & Lower (Id_Str (Sel.Selector)), Pos)),
               Operands => Actuals & Flag);
         end;
      elsif Is_Id (Target) and then not Unit_Names.Is_Empty then
         Call := Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Unit_Entity
              (Unit_Names.Last_Element, "Requeue@" & Lower (Id_Str (Target)),
               Pos),
            Operands => Lists.Make ((1 => Self_Name (Pos))) & Actuals & Flag);
      else
         Yyerror ("Invalid name in requeue statement", Token);
         return Null_Optional_Tree;
      end if;
      return Sequence (Lists.Make
        ((Call,
          Make_Control (Control_Stmt.Return_Stmt, Control_Stmt.Operation_Body,
            Null_Optional_Tree, Null_Optional_Tree, Token))));
   end Make_Requeue;

   function Make_Accept (Heading : YYSType; Statements : Optional_Tree)
     return Optional_Tree is
      Pos : constant Src_Pos := Find_Source_Pos (Heading.Def_Tree);
      Token : constant YYSType := (One_Token, Pos, PSC.Strings.Null_U_String);
      Name : constant String := Lower (Id_Str (Heading.Def_Tree));
      Has_Family : constant Boolean :=
        not Lists.Is_Empty (Heading.Def_Aspects);

      function Entity (Suffix : String) return Optional_Tree is
        (Unit_Entity
           ((if Unit_Names.Is_Empty then "" else Unit_Names.Last_Element),
            Suffix, Pos));
      Info : Statement_Info := (Kind => Accept_Stmt, others => <>);

      function Body_Name return Optional_Tree is
        (Id_Tree (Suffixed ("Accept@", Num_Accepts), Pos));
   begin
      if Unit_Names.Is_Empty then
         Yyerror ("An accept statement must be in a task body", Token);
         return Null_Optional_Tree;
      end if;
      Num_Accepts := Num_Accepts + 1;
      Info.Decl := Subprogram_Body
        (Body_Name,
         Lists.Make
           ((Make_Parameter
               (Id_Tree ("Acceptor@", Pos), Param_Decl.Default_Param,
                Entity ("Self"), Null_Optional_Tree),
             Make_Parameter
               (Id_Tree ("Family@", Pos), Param_Decl.Default_Param,
                (if Has_Family then Entity ("Family@" & Name)
                 else Standard_Name ("Integer", Pos)),
                Null_Optional_Tree)))
           & Without_Defaults (Heading.Def_List),
         Null_Optional_Tree,
         (if Is_Null (Statements) then Null_Statement (Token)
          else Statements));
      Operation.Tree (Tree_Ptr_Of (Info.Decl).all).Accepted_Entry :=
        Entity ("Op@" & Name);
      Info.Call := Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Entity ("Open@" & Name),
         Operands => Lists.Make
           ((Body_Name, Entity ("Index@" & Name),
             (if Has_Family
              then Qualified (Entity ("Family@" & Name),
                              Lists.Nth_Element (Heading.Def_Aspects, 1))
              else Id_Tree ("0", Pos)))));
      Info.Tree := Make_Block
        (Lists.Make ((1 => Info.Decl)),
         Sequence (Lists.Make
           ((Tasking_Call ("Begin_Select", Lists.Empty_List, Pos),
             With_Operand (Copy_Tree (Info.Call), Id_Tree ("1", Pos)),
             Tasking_Call ("Accept_One", Lists.Empty_List, Pos)))),
         Pos);
      Note_Statement (Info);
      return Info.Tree;
   end Make_Accept;

   procedure Add_Select_Alternative
     (Guard : Optional_Tree; Statements : Lists.List) is
      Result : Select_Alternative;
   begin
      Result.Guard := Guard;
      if not Lists.Is_Empty (Statements) then
         Result.First := Info_For (Lists.Nth_Element (Statements, 1));
      end if;
      for I in 2 .. Lists.Length (Statements) loop
         Lists.Append (Result.Rest, Lists.Nth_Element (Statements, I));
      end loop;
      Selects (Selects.Last_Index).Alternatives.Append (Result);
   end Add_Select_Alternative;

   function Selected_Call
     (Call, Wait : Optional_Tree; Pos : Src_Pos) return Lists.List is
   --  Return the statements for Call, the first statement of a timed entry
   --  call that waits for the duration Wait.  A conditional call does not
   --  wait, which is the same as waiting for 0.0, RM 9.7.3 (3).
   --  X.E (A) becomes X.Op@e@Select (A, Wait@ => Wait), so that the call is
   --  timed only after A has been evaluated, RM 9.7.2 (4/2).  P (A) becomes
   --  P (A, Wait@ => Wait).  The semantic phase decides what is called (see
   --  Resolve_Timed_Call).  Only for an entry renamed as a procedure
   --  "is_renamed" is True.
      Result : Lists.List;
      Begin_Call : constant Optional_Tree := Tasking_Call
        ("Begin_Timed_Call", Lists.Make ((1 => Wait)), Pos);
      Name : Optional_Tree := Call;
   begin
      while Not_Null (Name) and then Tree_Ptr_Of (Name).all in Invocation.Tree
      loop
         Name := Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix;
      end loop;
      if Is_Null (Name) or else Tree_Ptr_Of (Call).all not in Invocation.Tree
        or else
          (if Tree_Ptr_Of (Name).all in Selection.Tree
           then not Is_Id (Selection.Tree (Tree_Ptr_Of (Name).all).Selector)
           else not Is_Id (Name))
      then
         return Lists.Make ((Begin_Call, Call));
      end if;
      if Tree_Ptr_Of (Name).all in Selection.Tree then
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Name).all);
         begin
            Sel.Selector := Id_Tree
              ("Op@" & Id_Str (Sel.Selector) & Select_Suffix,
               Find_Source_Pos (Sel.Selector));
         end;
      end if;
      declare
         New_Call : constant Optional_Tree := With_Operand
           (Call, Reference.Make
              (Key => Id_Tree ("Wait@", Pos), Referent => Copy_Tree (Wait)));
      begin
         Lists.Append (Result, Make_If
           (Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Id_Tree ("""is_renamed""", Pos),
               Operands => Lists.Make ((1 => Copy_Tree (New_Call))),
               Source_Pos => Pos),
            Begin_Call, Null_Optional_Tree, Pos));
         Lists.Append (Result, New_Call);
      end;
      return Result;
   end Selected_Call;

   function Make_Select (Token : YYSType) return Optional_Tree is
      Info : constant Select_Info := Selects.Last_Element;
      --  Not a renaming, here and below, since with -gnatn GNAT finalizes
      --  the reference to the element of a renaming wrongly (GNAT 15)
      Pos : constant Src_Pos := Token.Source_Pos;

      function Statements (List : Lists.List) return Optional_Tree is
        (if Lists.Is_Empty (List) then Null_Statement (Token)
         else Sequence (List));

      function Number (I : Natural) return Optional_Tree is
        (Id_Tree (Natural'Image (I) (2 .. Natural'Image (I)'Last), Pos));

      function Selective_Accept return Optional_Tree is
         Decls, Stmts, Choice : Lists.List;
         Chain : Optional_Tree := Statements (Info.Ending_List);
      begin
         Lists.Append
           (Stmts, Tasking_Call ("Begin_Select", Lists.Empty_List, Pos));
         for I in 1 .. Info.Alternatives.Last_Index loop
            declare
               Alt : constant Select_Alternative :=
                 Info.Alternatives.Element (I);
               Open : Optional_Tree;
            begin
               case Alt.First.Kind is
                  when Accept_Stmt =>
                     Lists.Append (Decls, Alt.First.Decl);
                     Open := With_Operand (Alt.First.Call, Number (I));
                  when Delay_Stmt =>
                     Open := Tasking_Call
                       ("Open_Delay",
                        Lists.Make ((Alt.First.Expr, Number (I))), Pos);
                  when Terminate_Stmt =>
                     Open := Tasking_Call
                       ("Open_Terminate", Lists.Empty_List, Pos);
                  when Other_Stmt =>
                     Yyerror ("Expecting an accept, delay or terminate " &
                       "alternative", (One_Tree, Alt.First.Tree));
                     return Null_Optional_Tree;
               end case;
               Lists.Append
                 (Stmts,
                  (if Is_Null (Alt.Guard) then Open
                   else Make_If
                     (Alt.Guard, Open, Null_Optional_Tree, Pos)));
            end;
         end loop;
         Declare_Constant
           (Id_Tree ("Choice@", Pos), Standard_Name ("Integer", Pos),
            Tasking_Call
              ("Accept_Call",
               Lists.Make ((1 => Qualified
                 (Standard_Name ("Boolean", Pos),
                  Id_Tree
                    ((if Info.Ending = Else_Part then "#True"
                      else "#False"), Pos)))), Pos),
            Choice);
         for I in reverse 1 .. Info.Alternatives.Last_Index loop
            if Info.Alternatives.Element (I).First.Kind /= Terminate_Stmt then
               Chain := Make_If
                 (Tasking_Call
                    ("Is_Equal",
                     Lists.Make ((Id_Tree ("Choice@", Pos), Number (I))),
                     Pos),
                  Statements (Info.Alternatives.Element (I).Rest), Chain, Pos);
            end if;
         end loop;
         Lists.Append (Stmts, Make_Block (Choice, Chain, Pos));
         return
           (if Lists.Is_Empty (Decls) then Sequence (Stmts)
            else Make_Block (Decls, Sequence (Stmts), Pos));
      end Selective_Accept;

      function Procedure_For (Name : String; List : Lists.List)
        return Optional_Tree is
        (Subprogram_Body
           (Id_Tree (Name, Pos), Lists.Empty_List, Null_Optional_Tree,
            Statements (List)));
   begin
      if Info.Alternatives.Is_Empty then
         return Null_Optional_Tree;
      end if;
      declare
         First : constant Select_Alternative :=
           Info.Alternatives.First_Element;
      begin
         if Info.Ending = Abortable_Part then
            return Make_Block
              (Lists.Make
                 ((Procedure_For
                     ("Trigger@", Lists.Make ((1 => First.First.Tree))),
                   Procedure_For ("Abortable@", Info.Ending_List))),
               Make_If
                 (Tasking_Call
                    ("Asynchronous",
                     Lists.Make ((Id_Tree ("Trigger@", Pos),
                                  Id_Tree ("Abortable@", Pos))), Pos),
                  Statements (First.Rest), Null_Optional_Tree, Pos),
               Pos);
         elsif First.First.Kind /= Other_Stmt then
            return Selective_Accept;
         elsif Info.Ending = Else_Part
           or else (Info.Alternatives.Last_Index = 2
                    and then Info.Alternatives.Element (2).First.Kind = Delay_Stmt)
         then
            return Sequence (Selected_Call
              (First.First.Tree,
               (if Info.Ending = Else_Part then Id_Tree ("0.0", Pos)
                else Info.Alternatives.Element (2).First.Expr), Pos)
              & Lists.Make
              ((1 => Make_If
                  (Tasking_Call ("Call_Completed", Lists.Empty_List, Pos),
                   Statements (First.Rest),
                   Statements
                     (if Info.Ending = Else_Part then Info.Ending_List
                      else Info.Alternatives.Element (2).Rest), Pos))));
         else
            Yyerror ("Invalid select statement", Token);
            return Null_Optional_Tree;
         end if;
      end;
   end Make_Select;

   -------------- Checks that concern several constructs --------------

   type Mark_Kind is
     (Return_Mark, Label_Mark, Body_Mark, Entry_Mark, Accept_Mark,
      Terminate_Mark, Raise_Mark, Handler_Mark, Others_Mark, Component_Mark,
      Accuracy_Mark, Variant_Mark, Package_Mark, Pure_Mark, Category_Mark,
      Policy_Mark, Partial_Mark, Invariant_Mark, Contract_Mark);
   --  Partial_Mark is for the partial view of a type, and Invariant_Mark for
   --  one with the aspect Type_Invariant.  Package_Mark is for a package with
   --  the aspect Global.  Contract_Mark is for Pre'Class and Post'Class, and
   --  removed if they are given for a primitive operation of a tagged type.

   type Mark_Info is record
      Kind : Mark_Kind;
      Pos  : Src_Pos;
      Name : PSC.Strings.U_String := PSC.Strings.Null_U_String;
      --  Name of a label, or "pure" or "preelaborate"
      Value : Optional_Tree;
      --  The definition of the aspect, or the argument of the pragma
      Is_Pragma : Boolean := False;
   end record;
   --  Category_Mark is for the aspects and pragmas Pure and Preelaborate

   package Mark_Vectors is new Ada.Containers.Vectors (Positive, Mark_Info);
   Marks : Mark_Vectors.Vector;
   --  The constructs seen whose legality depends on what is around them.
   --  The enclosing construct is reduced later, and it removes the marks that
   --  come after its own start.

   use type Src_Pos;
   package Claim_Vectors is new Ada.Containers.Vectors (Positive, Src_Pos);
   Claims : Claim_Vectors.Vector;
   --  For each mark that was claimed in the current library unit, the
   --  position of the name of the package, and that of the mark

   procedure Mark (Kind : Mark_Kind; Pos : Src_Pos; Name : String := "") is
   begin
      Marks.Append
        ((Kind, Pos,
          (if Name = "" then PSC.Strings.Null_U_String
           else PSC.Strings.String_Lookup (Name)), others => <>));
   end Mark;

   function Is_After (Pos, Start : Src_Pos) return Boolean is
      use PSC.Source_Positions;
      use type PSC.Strings.U_String_Index;
   begin
      return Pos.File = Start.File
        and then (Pos.Line > Start.Line
          or else (Pos.Line = Start.Line and then Pos.Col >= Start.Col));
   end Is_After;

   function Found_After (Kind : Mark_Kind; Start : Src_Pos) return Boolean is
     (for some M of Marks => M.Kind = Kind and then Is_After (M.Pos, Start));

   procedure Remove_After (Kind : Mark_Kind; Start : Src_Pos) is
   begin
      for I in reverse 1 .. Marks.Last_Index loop
         if Marks (I).Kind = Kind and then Is_After (Marks (I).Pos, Start) then
            Marks.Delete (I);
         end if;
      end loop;
   end Remove_After;

   procedure Mark_Category
     (Name : String; Pos : Src_Pos; Args : Lists.List := Lists.Empty_List) is
   --  Note the pragma Name, if it is Pure or Preelaborate
   begin
      if Lower (Name) in "pure" | "preelaborate" then
         Marks.Append
           ((Category_Mark, Pos, PSC.Strings.String_Lookup (Lower (Name)),
             Value => (if Lists.Is_Empty (Args) then Null_Optional_Tree
                       else Lists.Nth_Element (Args, 1)),
             Is_Pragma => True));
      end if;
   end Mark_Category;

   procedure Mark_Categories (Aspects : Lists.List) is
   --  Note the aspects Pure and Preelaborate
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Lower (Id_Str (Aspect.Key)) in "pure" | "preelaborate" then
               Marks.Append
                 ((Category_Mark, Find_Source_Pos (Aspect.Key),
                   PSC.Strings.String_Lookup (Lower (Id_Str (Aspect.Key))),
                   Value => Aspect.Referent, Is_Pragma => False));
            end if;
         end;
      end loop;
   end Mark_Categories;

   procedure Remove_Categories is
   begin
      Claims.Clear;
      for I in reverse 1 .. Marks.Last_Index loop
         if Marks (I).Kind = Category_Mark then
            Marks.Delete (I);
         end if;
      end loop;
   end Remove_Categories;

   procedure Complain_Category (Pos : Src_Pos) is
   begin
      Complain
        ("Pure and Preelaborate can only be specified for a library unit "
         & "(RM 13.1.1)", Pos);
   end Complain_Category;

   procedure Check_Claims (Items : Lists.List) is
   --  Report the marks that were not for the library unit in Items
      Name : constant Optional_Tree :=
        (if Lists.Is_Empty (Items) then Null_Optional_Tree
         else Unit_Name_Of (Lists.Nth_Element (Items, 1)));
   begin
      if Not_Null (Name) then
         for I in 1 .. Claims.Last_Index / 2 loop
            if Claims (2 * I - 1) /= Find_Source_Pos (Name)
              or else
                (Tree_Ptr_Of (Lists.Nth_Element (Items, 1)).all in Module.Tree
                 and then not Module.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Items, 1)).all).Is_Interface)
               --  A package body
            then
               Complain_Category (Claims (2 * I));
            end if;
         end loop;
      end if;
      Claims.Clear;
   end Check_Claims;

   procedure Check_Pragma_Place (Decls : Lists.List; Start : Src_Pos) is
   --  Decls are the visible declarations of the package that starts at
   --  Start.  Report a pragma that comes after the first one, RM 10.1.5.
      First : Src_Pos;
   begin
      if Lists.Is_Empty (Decls)
        or else Is_Null (Lists.Nth_Element (Decls, 1))
      then
         return;
      end if;
      First := Find_Source_Pos (Lists.Nth_Element (Decls, 1));
      if not Is_After (First, Start) then
         return;
      end if;
      for M of Marks loop
         if M.Kind = Category_Mark and then M.Is_Pragma
           and then Is_After (M.Pos, First)
         then
            Complain
              ("This pragma must come before the first declaration in the "
               & "package (RM 10.1.5)", M.Pos);
         end if;
      end loop;
   end Check_Pragma_Place;

   procedure Claim_Categories (Name : Optional_Tree; Start : Src_Pos) is
   --  The marks after Start are for the unit Name
      package Rules renames Semantics.Preelaboration;
   begin
      for M of Marks loop
         if M.Kind = Category_Mark and then Is_After (M.Pos, Start) then
            Claims.Append (Find_Source_Pos (Name));
            Claims.Append (M.Pos);
            Rules.Note_Unit
              (Find_Source_Pos (Name),
               (if PSC.Strings.To_String (M.Name) = "pure" then Rules.Pure
                else Rules.Preelaborated),
               (if M.Is_Pragma then Null_Optional_Tree else M.Value));
         end if;
      end loop;
      Remove_After (Category_Mark, Start);
   end Claim_Categories;

   function Unit_Name_Of (Item : Optional_Tree) return Optional_Tree is
     (if Is_Null (Item) then Null_Optional_Tree
      elsif Tree_Ptr_Of (Item).all in Module.Tree
      then Module.Tree (Tree_Ptr_Of (Item).all).Name
      elsif Tree_Ptr_Of (Item).all in Operation.Tree
      then Operation.Tree (Tree_Ptr_Of (Item).all).Name
      else Null_Optional_Tree);

   procedure Claim_Categories (Items : Lists.List) is
   --  The marks that are left are for the library unit in Items
   begin
      if not Lists.Is_Empty (Items)
        and then Not_Null (Unit_Name_Of (Lists.Nth_Element (Items, 1)))
      then
         declare
            Name : constant Optional_Tree :=
              Unit_Name_Of (Lists.Nth_Element (Items, 1));
         begin
            Claim_Categories (Name, Find_Source_Pos (Name));
         end;
      end if;
   end Claim_Categories;

   procedure Claim_Late_Category is
   --  A pragma in a context clause can be for the unit before it
   begin
      if not Marks.Is_Empty and then Marks.Last_Element.Kind = Pure_Mark then
         Marks.Delete_Last;
      end if;
      if not Marks.Is_Empty and then Marks.Last_Element.Kind = Category_Mark
        and then Not_Null (Marks.Last_Element.Value)
        and then Not_Null (Last_Unit)
        and then Lower (Subtree_Image (Marks.Last_Element.Value)) =
          Lower (Subtree_Image (Last_Unit))
      then
         Claim_Categories (Last_Unit, Marks.Last_Element.Pos);
         Claims.Clear;
      elsif not Marks.Is_Empty and then Marks.Last_Element.Kind = Category_Mark
      then
         Complain
           ("This pragma must be in a library unit, or come directly after "
            & "one and name it (RM 10.1.5)", Marks.Last_Element.Pos);
         Marks.Delete_Last;
      end if;
   end Claim_Late_Category;

   procedure Note_Limited (Names : Lists.List) is
   begin
      for I in 1 .. Lists.Length (Names) loop
         Semantics.Preelaboration.Note_Limited
           (Find_Source_Pos (Lists.Nth_Element (Names, I)));
      end loop;
   end Note_Limited;

   function Test_Function
     (Its_Name, Of_Type, Value : Optional_Tree; Aspects : Lists.List)
      return Optional_Tree is
   --  Return "function Its_Name (@V : Of_Type) return Boolean is (Value)"
      Pos : constant Src_Pos := Find_Source_Pos (Its_Name);
      Func : constant Optional_Tree := Make_Operation
        (Its_Name, Operation.Function_Operation,
         Lists.Make ((1 => Make_Parameter
           (Id_Tree ("@V", Pos), Param_Decl.Default_Param,
            Of_Type, Null_Optional_Tree))),
         Selection.Make
           (Prefix => Id_Tree ("Standard", Pos),
            Selector => Id_Tree ("Boolean", Pos)));
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Func).all);
   begin
      Op.Is_Def := True;
      Op.Is_Expression_Function := True;
      Op.Statements := As_Class_Aggregate ((One_Tree, Value));
      Op.Aspects := Unit_Aspects (Aspects, Global => False);
      return Func;
   end Test_Function;

   function Holds_Function
     (Its_Name, Of_Type, Value : Optional_Tree; Type_Name : String;
      Aspects : Lists.List) return Optional_Tree is
   --  Return a function that tells whether the condition Value for the type
   --  Type_Name, in lower case, holds.  Value can be of any boolean type.
      Pos : constant Src_Pos := Find_Source_Pos (Its_Name);
      Test : constant Optional_Tree := Copy_Tree (Value);
   begin
      if Subtree_Image (Value) = "null" then
         Complain ("A boolean expression is expected here, not null",
                   Find_Source_Pos (Value));
      end if;
      Set_Current_Instance (Test, Type_Name);
      return Test_Function
        (Its_Name, Of_Type,
         Conditional.Make
           (Source_Pos => Find_Source_Pos (Value),
            Kind => Conditional.If_Expr,
            Cond => Test,
            Then_Part => Id_Tree ("#True", Pos),
            Else_Part => Id_Tree ("#False", Pos)), Aspects);
   end Holds_Function;

   function Upheld_Function
     (Its_Name, Of_Type, Holds, Name : Optional_Tree; What : String;
      Aspects : Lists.List) return Optional_Tree is
   --  Return a function that calls Holds, and raises the exception for a
   --  failed check of What, which has been specified for the type Name
      Pos : constant Src_Pos := Find_Source_Pos (Its_Name);
   begin
      return Test_Function
        (Its_Name, Of_Type,
         Binary.Make
           (Operator => Binary.Or_Else_Op,
            Left_Operand => Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Holds,
               Operands => Lists.Make ((1 => Id_Tree ("@V", Pos))),
               Source_Pos => Pos),
            Right_Operand => Raise_Expression
              (Qualified_Name.Make
                 (Prefix => Core_Name ("Exceptions", Pos),
                  Id => Id_Tree ("Assertion_Error", Pos)),
               Id_Tree
                 ("""the " & What & " of " & Id_Str (Name)
                  & " is not satisfied""", Pos),
               (One_Token, Source_Pos => Pos,
                Str => PSC.Strings.Null_U_String)),
            Source_Pos => Pos), Aspects);
   end Upheld_Function;

   Unknown_Problem : constant String :=
     "Default_Initial_Condition cannot be specified for a type with unknown "
     & "discriminants";

   procedure Declare_Formal_Condition
     (Name : Optional_Tree; Aspects : Lists.List;
      Is_Allowed, Has_Unknown : Boolean; To : Optional_Tree) is
   --  For Default_Initial_Condition of a formal type T, declare
   --    T@Default_Condition_Holds (V)
   --    T@Default_Condition_Upheld (V)   unless the policy is Ignore
   --  They are put aside as Class_Locals of the sample for T.  Instances
   --  declares them after all of the formal parameters, since the condition
   --  can use those that follow T.
      Its_Decls : Lists.List;
      Place : Src_Pos;
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames
              Reference.Tree (Tree_Of (Lists.Nth_Element (Aspects, I)));
         begin
            if Lower (Id_Str (Aspect.Key)) = "default_initial_condition"
              and then Not_Null (Aspect.Referent)
            then
               Place := Find_Source_Pos (Aspect.Key);
               if not Is_Allowed then
                  Complain
                    ("Default_Initial_Condition can only be specified for a "
                     & "formal private type or a formal derived type", Place);
                  return;
               elsif Has_Unknown then
                  Complain (Unknown_Problem, Place);
                  return;
               end if;
               PSC.Ada_Aspects.Has_Default_Conditions := True;
               Lists.Append (Its_Decls, Holds_Function
                 (Hidden (Name, "Default_Condition_Holds"), Copy_Tree (Name),
                  Aspect.Referent, Lower (Id_Str (Name)), Lists.Empty_List));
               if not Is_Ignored ("default_initial_condition", Place) then
                  Lists.Append (Its_Decls, Upheld_Function
                    (Hidden (Name, "Default_Condition_Upheld"),
                     Copy_Tree (Name),
                     Hidden (Name, "Default_Condition_Holds"), Name,
                     "default initial condition", Lists.Empty_List));
               end if;
               Module.Tree (Tree_Ptr_Of (Type_Decl.Tree
                 (Tree_Ptr_Of (To).all).Type_Definition).all).Class_Locals :=
                   Its_Decls;
            end if;
         end;
      end loop;
   end Declare_Formal_Condition;

   procedure Declare_Invariants
     (Name : Optional_Tree; Aspects : Lists.List; View : Type_View;
      Is_Tagged, Is_Extension, Is_Abstract, Has_Unknown : Boolean;
      To : in out Lists.List) is
   --  For Type_Invariant of a type T, declare
   --    T@Holds (V)                  whether V satisfies the invariant
   --    T@Upheld (V)                 True, or the exception for a failed check
   --    T@Invariant_Unchecked        a constant, if the policy is Ignore
   --    T@Partial_View               a constant, if T is a tagged private
   --                                 type or a private extension
   --    T@Private_Extension          a constant
   --    T@Unknown_Discriminants      a constant, if the partial view has them;
   --                                 objects can then have a default value
   --                                 that is not checked, RM 7.3.2 (10/4)
   --  and for Type_Invariant'Class
   --    T@Class_Invariant            a generic package with such functions
   --    T@Class_Invariant_Unchecked  a constant, if the policy is Ignore
   --  and in the same way for Default_Initial_Condition
   --    T@Default_Condition, T@Default_Condition_Unchecked
   --    T@Default_Condition_Place    a constant for a private extension; its
   --                                 value has the position of the aspect
   --  For Stable_Properties and Stable_Properties'Class, declare
   --    T@Stable, T@Stable_Class     a function that has the aspect and is
   --                                 not called
   --  The formal type NT of the generic package is derived from T, so that
   --  each descendant of T gets a copy of the expression that is bound to
   --  its own operations, RM 7.3.2 (5/6, 22.1/4), 7.3.3 (4/5, 9/5).
      Pos : constant Src_Pos := Find_Source_Pos (Name);
      Type_Name : constant String := Lower (Id_Str (Name));

      function Its_Boolean return Optional_Tree is
        (Selection.Make
           (Prefix => Id_Tree ("Standard", Pos),
            Selector => Id_Tree ("Boolean", Pos)));

      function Holds
        (Its_Name, Of_Type, Value : Optional_Tree) return Optional_Tree is
        (Holds_Function (Its_Name, Of_Type, Value, Type_Name, Aspects));

      function Upheld
        (Its_Name, Of_Type, Holds : Optional_Tree;
         What : String := "invariant") return Optional_Tree is
        (Upheld_Function (Its_Name, Of_Type, Holds, Name, What, Aspects));

      procedure Declare_Unit
        (Its_Name : String; Value : Optional_Tree; What : String) is
      --  Declare the generic package T@Its_Name
         function NT return Optional_Tree is (Id_Tree ("@NT", Pos));

         Unit : constant YYSType := Make_Package
           (Hidden (Name, Its_Name), True, Null_Optional_Tree,
            Lists.Empty_List,
            Lists.Make
              ((Holds (Id_Tree ("Holds", Pos), NT, Value),
                Upheld (Id_Tree ("Upheld", Pos), NT,
                        Id_Tree ("Holds", Pos), What))),
            Lists.Empty_List);
      begin
         Add_Formals
           (Unit, Lists.Make ((1 => Formal_Type
             (NT, Make_Derived
                (NT, (Optional, Is_Present => False),
                 (Type_Def, Derived_Def, Def_Tree => Copy_Tree (Name),
                  Def_Pos => Pos, others => <>),
                 (Type_Def, (if Is_Tagged then Extension_Def else Derived_Def),
                  others => <>))))));
         Append_List (To, Unit.List);
      end Declare_Unit;

      procedure Declare_Default_Condition (Key, Value : Optional_Tree) is
         Place : constant Src_Pos := Find_Source_Pos (Key);
      begin
         if Is_Null (Value) then
            return;  --  This has been reported
         elsif View /= Partial_View then
            Complain
              ("Default_Initial_Condition can only be specified for a private "
               & "type or a private extension, and not for the completion of "
               & "one", Place);
            return;
         elsif Has_Unknown then
            Complain (Unknown_Problem, Place);
            return;
         end if;
         PSC.Ada_Aspects.Has_Default_Conditions := True;
         Declare_Unit
           ("Default_Condition", Value, "default initial condition");
         if Is_Extension then
            Declare_Constant
              (Hidden (Name, "Default_Condition_Place"),
               Its_Boolean, Id_Tree ("#True", Place), To);
         end if;
         if Is_Ignored ("default_initial_condition", Pos) then
            Declare_Constant
              (Hidden (Name, "Default_Condition_Unchecked"),
               Its_Boolean, Id_Tree ("#True", Pos), To);
         end if;
      end Declare_Default_Condition;

      procedure Declare_Stable (Aspect : Optional_Tree) is
         Key : Optional_Tree renames
           Reference.Tree (Tree_Ptr_Of (Aspect).all).Key;
         Value : constant Optional_Tree :=
           Stable_Aspect (Aspect, For_Type => True);
         Func : Optional_Tree;
      begin
         if Is_Null (Value) then
            return;
         elsif Is_Class_Mark (Key) and then not Is_Tagged
           and then View /= Interface_View
         then
            Complain
              ("Stable_Properties'Class cannot be specified for an untagged "
               & "type", Find_Source_Pos (Key));
            return;
         elsif View = Full_View
           and then (for some M of Marks => M.Kind = Partial_Mark
             and then PSC.Strings.To_String (M.Name) = Type_Name)
         then
            Complain
              ("Stable_Properties must be specified for the partial view of "
               & "the type, not for its completion", Find_Source_Pos (Key));
            return;
         end if;
         Func := Make_Operation
           (Hidden (Name, (if Is_Class_Mark (Key) then "Stable_Class"
                           else "Stable")),
            Operation.Function_Operation, Lists.Empty_List, Its_Boolean);
         declare
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Func).all);
         begin
            Op.Is_Def := True;
            Op.Is_Expression_Function := True;
            Op.Statements := As_Class_Aggregate
              ((One_Tree, Id_Tree ("#True", Pos)));
            Op.Aspects := Lists.Make ((1 => Value));
            --  These are for the inherited subprograms
            Op.Post_Is_Ignored := Is_Ignored ("post", Pos);
            Op.Class_Post_Is_Ignored := Is_Ignored ("post'class", Pos);
         end;
         Lists.Append (To, Func);
      end Declare_Stable;

      procedure Declare_One (Key, Value : Optional_Tree) is
         Is_Class : constant Boolean := Is_Class_Mark (Key);
         Place : constant Src_Pos := Find_Source_Pos (Key);
      begin
         if Is_Null (Value) then
            return;  --  This has been reported
         elsif Is_Class then
            if View = Full_View then
               Complain
                 ("Type_Invariant'Class can only be specified for a private "
                  & "type, a private extension or an interface", Place);
               return;
            elsif View = Partial_View and then not Is_Tagged then
               Complain
                 ("Type_Invariant'Class cannot be specified for an untagged "
                  & "type", Place);
               return;
            end if;
         elsif View = Interface_View or else
           (View = Full_View
            and then not (for some M of Marks => M.Kind = Partial_Mark
              and then PSC.Strings.To_String (M.Name) = Type_Name))
         then
            Complain
              ("Type_Invariant can only be specified for a private type, a "
               & "private extension or the completion of one", Place);
            return;
         elsif Is_Abstract then
            Complain
              ("Type_Invariant cannot be specified for an abstract type, only "
               & "Type_Invariant'Class", Place);
            return;
         elsif View = Full_View
           and then (for some M of Marks => M.Kind = Invariant_Mark
             and then PSC.Strings.To_String (M.Name) = Type_Name)
         then
            Complain
              ("Type_Invariant has already been specified for the partial "
               & "view of the type", Place);
            return;
         end if;
         PSC.Ada_Aspects.Has_Invariants := True;
         if not Is_Class then
            if View = Partial_View then
               Mark (Invariant_Mark, Place, Type_Name);
            end if;
            Lists.Append
              (To, Holds (Hidden (Name, "Holds"), Copy_Tree (Name), Value));
            Lists.Append
              (To, Upheld
                 (Hidden (Name, "Upheld"), Copy_Tree (Name),
                  Hidden (Name, "Holds")));
         else
            Declare_Unit ("Class_Invariant", Value, "invariant");
         end if;
         if Is_Ignored
           ((if Is_Class then "type_invariant'class" else "type_invariant"),
            Pos)
         then
            Declare_Constant
              (Hidden (Name, (if Is_Class then "Class_Invariant_Unchecked"
                              else "Invariant_Unchecked")),
               Its_Boolean, Id_Tree ("#True", Pos), To);
         end if;
      end Declare_One;
   begin
      if View = Partial_View then
         Mark (Partial_Mark, Pos, Type_Name);
         if Is_Tagged then
            Declare_Constant
              (Hidden (Name, "Partial_View"), Its_Boolean,
               Id_Tree ("#True", Pos), To);
         end if;
         if Is_Extension then
            Declare_Constant
              (Hidden (Name, "Private_Extension"), Its_Boolean,
               Id_Tree ("#True", Pos), To);
         end if;
         if Has_Unknown then
            Declare_Constant
              (Hidden (Name, "Unknown_Discriminants"), Its_Boolean,
               Id_Tree ("#True", Pos), To);
         end if;
      end if;
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames
              Reference.Tree (Tree_Of (Lists.Nth_Element (Aspects, I)));
         begin
            if Lower (Id_Str (Aspect.Key)) = "type_invariant" then
               Declare_One (Aspect.Key, Aspect.Referent);
            elsif Lower (Id_Str (Aspect.Key)) = "default_initial_condition"
            then
               Declare_Default_Condition (Aspect.Key, Aspect.Referent);
            elsif Is_Stable_Aspect (Lists.Nth_Element (Aspects, I)) then
               Declare_Stable (Lists.Nth_Element (Aspects, I));
            end if;
         end;
      end loop;
   end Declare_Invariants;

   procedure Complain_After
     (Kind : Mark_Kind; Start : Src_Pos; What : String) is
   --  Report and remove the marks of the given kind
   begin
      for M of Marks loop
         if M.Kind = Kind and then Is_After (M.Pos, Start) then
            Complain (What, M.Pos);
         end if;
      end loop;
      Remove_After (Kind, Start);
   end Complain_After;

   procedure Note_Class_Contract
     (Pos : PSC.Source_Positions.Source_Position) is
   begin
      Mark (Contract_Mark, Pos);
   end Note_Class_Contract;

   procedure Allow_Class_Contracts (Items, Tagged_Types : Lists.List) is
   --  Remove the marks for the class-wide contracts of those of Items that are
   --  primitive operations of one of the types
      function Is_Tagged (Param : Optional_Tree) return Boolean is
         Mark : Optional_Tree :=
           (if Tree_Ptr_Of (Param).all in Param_Decl.Tree
            then Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type
            else Null_Optional_Tree);
      begin
         if Is_Null (Mark) then
            return False;
         elsif Tree_Ptr_Of (Mark).all in Qualified_Name.Tree
           and then Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Mark).all).Prefix).all in Invocation.Tree
           and then Lists.Length (Invocation.Tree (Tree_Ptr_Of
             (Qualified_Name.Tree (Tree_Ptr_Of (Mark).all).Prefix).all)
                .Operands) = 1
         then
            --  See Access_To
            Mark := Lists.Nth_Element (Invocation.Tree (Tree_Ptr_Of
              (Qualified_Name.Tree (Tree_Ptr_Of (Mark).all).Prefix).all)
                 .Operands, 1);
         end if;
         return
           (for some I in 1 .. Lists.Length (Tagged_Types) =>
              Lower (Subtree_Image (Lists.Nth_Element (Tagged_Types, I))) =
                Lower (Subtree_Image (Mark)));
      end Is_Tagged;
   begin
      for I in 1 .. Lists.Length (Items) loop
         if Not_Null (Lists.Nth_Element (Items, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all in
             Operation.Tree
         then
            declare
               Op : Operation.Tree renames Operation.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all);
            begin
               if (for some J in 1 .. Lists.Length (Op.Operation_Inputs) =>
                     Is_Tagged (Lists.Nth_Element (Op.Operation_Inputs, J)))
                 or else
                   (for some J in 1 .. Lists.Length (Op.Operation_Outputs) =>
                      Is_Tagged (Lists.Nth_Element (Op.Operation_Outputs, J)))
               then
                  for J in 1 .. Lists.Length (Op.Aspects) loop
                     for K in reverse 1 .. Marks.Last_Index loop
                        if Marks (K).Kind = Contract_Mark
                          and then PSC.Source_Positions."="
                            (Marks (K).Pos, Find_Source_Pos (Reference.Tree
                               (Tree_Ptr_Of (Lists.Nth_Element
                                  (Op.Aspects, J)).all).Key))
                        then
                           Marks.Delete (K);
                        end if;
                     end loop;
                  end loop;
               end if;
            end;
         end if;
      end loop;
   end Allow_Class_Contracts;

   procedure Complain_About_Class_Contracts is
   begin
      for I in reverse 1 .. Marks.Last_Index loop
         if Marks (I).Kind = Contract_Mark then
            Complain ("a class-wide precondition or postcondition is only "
                      & "allowed in the declaration of a primitive operation "
                      & "of a tagged type", Marks (I).Pos);
            Marks.Delete (I);
         end if;
      end loop;
   end Complain_About_Class_Contracts;

   procedure Complain_About_Packages is
   --  Report the aspect Global of the packages that aren't library units
   begin
      for I in reverse 1 .. Marks.Last_Index loop
         if Marks (I).Kind = Package_Mark then
            Complain (Not_For_Global, Marks (I).Pos);
            Marks.Delete (I);
         end if;
      end loop;
   end Complain_About_Packages;

   procedure Set_Private (Units : Lists.List) is
   begin
      for I in 1 .. Lists.Length (Units) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Units, I)).all in Module.Tree then
            Module.Tree (Tree_Ptr_Of (Lists.Nth_Element (Units, I)).all)
              .Is_Private_Child := True;
         end if;
      end loop;
   end Set_Private;

   procedure Allow_Global (Units : Lists.List) is
   --  Units has a library unit, so if it is a package then it can have the
   --  aspect Global.  Its mark is the last one.
   begin
      for I in 1 .. Lists.Length (Units) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Units, I)).all in Module.Tree
           and then Has_Global (Module.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Units, I)).all).Aspects)
         then
            for J in reverse 1 .. Marks.Last_Index loop
               if Marks (J).Kind = Package_Mark then
                  Marks.Delete (J);
                  return;
               end if;
            end loop;
         end if;
      end loop;
   end Allow_Global;

   procedure Check_No_Accepts (Start : Src_Pos) is
   begin
      Complain_After (Accept_Mark, Start,
        "an accept statement is not allowed in a loop with a procedural "
        & "iterator, whose body is a subprogram");
   end Check_No_Accepts;

   procedure End_Policies (Start : Src_Pos) is
   --  Forget the policies given in the region that begins at Start
   begin
      while not Policies.Is_Empty
        and then Is_After (Policies.Last_Element.Pos, Start)
      loop
         Policies.Delete_Last;
      end loop;
      while not Conflict_Policies.Is_Empty
        and then Is_After (Conflict_Policies.Last_Element.Pos, Start)
      loop
         Conflict_Policies.Delete_Last;
      end loop;
   end End_Policies;

   procedure End_Of_Body (Start : Src_Pos; Is_Task : Boolean := False) is
   --  Check what depends on the kind of body that directly contains it
   begin
      End_Policies (Start);
      Remove_After (Policy_Mark, Start);
      Complain_After (Raise_Mark, Start,
        """raise"" without a name is only allowed in an exception handler");
      Complain_After (Entry_Mark, Start,
        "an entry can only be declared in a task or protected unit");
      Complain_After (Terminate_Mark, Start,
        """terminate"" is only allowed in a select statement");
      if Is_Task then
         Remove_After (Accept_Mark, Start);
      else
         Complain_After (Accept_Mark, Start,
           "this statement is only allowed in a task body");
      end if;
      Remove_After (Return_Mark, Start);
      Remove_After (Body_Mark, Start);
      Mark (Body_Mark, Start);
   end End_Of_Body;

   procedure Check_No_Bodies (Start : Src_Pos) is
   --  Check a package declaration
   begin
      Complain_After (Body_Mark, Start,
        "a body is not allowed in a package declaration");
      Complain_After (Entry_Mark, Start,
        "an entry can only be declared in a task or protected unit");
   end Check_No_Bodies;

   procedure Check_Labels (Start : Src_Pos) is
   --  Check that the labels of a body or block are different
   begin
      for I in 1 .. Marks.Last_Index loop
         if Marks (I).Kind = Label_Mark
           and then Is_After (Marks (I).Pos, Start)
           and then (for some J in 1 .. I - 1 =>
                       Marks (J).Kind = Label_Mark
                       and then Is_After (Marks (J).Pos, Start)
                       and then PSC.Strings."=" (Marks (J).Name, Marks (I).Name))
         then
            Complain ("duplicate label", Marks (I).Pos);
         end if;
      end loop;
      Remove_After (Label_Mark, Start);
   end Check_Labels;

   procedure Check_Handlers (Start : Src_Pos) is
   --  Check that "others" comes last
      Earlier : Src_Pos;
      Seen : Boolean := False;
   begin
      for M of Marks loop
         if M.Kind in Handler_Mark | Others_Mark
           and then Is_After (M.Pos, Start)
         then
            if Seen then
               Complain ("the handler for ""others"" must be the last one",
                         (if M.Kind = Others_Mark then M.Pos else Earlier));
               Seen := False;
            end if;
            if M.Kind = Others_Mark then
               Seen := True;
               Earlier := M.Pos;
            end if;
         end if;
      end loop;
      Remove_After (Handler_Mark, Start);
      Remove_After (Others_Mark, Start);
      Remove_After (Raise_Mark, Start);
   end Check_Handlers;

   function Is_Others (Choices : Lists.List) return Boolean is
     (for some I in 1 .. Lists.Length (Choices) =>
        Is_Others (Lists.Nth_Element (Choices, I)));

   function Key_Of (Item : Optional_Tree) return Optional_Tree is
   --  Return the choice of a named association or alternative
     (if Not_Null (Item) and then Tree_Ptr_Of (Item).all in Reference.Tree
      then Reference.Tree (Tree_Ptr_Of (Item).all).Key
      else Null_Optional_Tree);

   procedure Check_After_Others
     (Earlier : Lists.List; Item : Optional_Tree) is
   --  Item is an alternative of a case statement that comes after Earlier
   begin
      if not Lists.Is_Empty (Earlier)
        and then Is_Others (Key_Of
          (Lists.Nth_Element (Earlier, Lists.Length (Earlier))))
      then
         Complain ("""others"" must be the last choice",
                   Find_Source_Pos (Item));
      end if;
   end Check_After_Others;

   procedure Check_Association
     (Earlier : Lists.List; Item : Optional_Tree; Pos : Src_Pos) is
   --  Item comes after Earlier, in an aggregate or a list of parameters
      Previous : constant Optional_Tree :=
        Lists.Nth_Element (Earlier, Lists.Length (Earlier));
   begin
      if Is_Others (Key_Of (Previous)) then
         Complain ("""others"" must be the last choice", Pos);
      elsif Not_Null (Key_Of (Previous)) and then Not_Null (Item)
        and then Tree_Ptr_Of (Item).all not in Reference.Tree
        and then Tree_Ptr_Of (Item).all not in For_Loop_Construct.Tree
      then
         Complain ("a positional association cannot follow a named one", Pos);
      end if;
   end Check_Association;

   procedure Check_No_Constraint (Indication : Optional_Tree) is
   --  Check that only a subtype mark is given
   begin
      if Not_Null (Indication)
        and then
          (Found_After (Accuracy_Mark, Find_Source_Pos (Indication))
           or else Tree_Ptr_Of (Indication).all in Reference.Tree
           or else
             (Tree_Ptr_Of (Indication).all in Invocation.Tree
              and then Invocation."="
                (Invocation.Tree (Tree_Ptr_Of (Indication).all).Kind,
                 Invocation.General_Invocation)))
      then
         Complain ("a constraint is not allowed here",
                   Find_Source_Pos (Indication));
      end if;
   end Check_No_Constraint;

   function Is_Box_Index (Index : Optional_Tree) return Boolean is
   --  Return True for "Mark range <>"
     (Not_Null (Key_Of (Index))
      and then Is_Others
        (Reference.Tree (Tree_Ptr_Of (Index).all).Referent));

   procedure Check_Indexes (Indexes : Lists.List) is
   begin
      for I in 2 .. Lists.Length (Indexes) loop
         if Is_Box_Index (Lists.Nth_Element (Indexes, I)) /=
           Is_Box_Index (Lists.Nth_Element (Indexes, 1))
         then
            Complain ("""<>"" is needed for all of the indexes or for none",
                      Find_Source_Pos (Lists.Nth_Element (Indexes, I)));
            exit;
         end if;
      end loop;
   end Check_Indexes;

   procedure Check_Object_Type (Obj_Type : YYSType; Has_Value : Boolean) is
   begin
      if Obj_Type.Kind = Type_Def and then Obj_Type.Def_Kind = Array_Def
        and then not Has_Value
        and then Is_Box_Index (Lists.Nth_Element (Obj_Type.Def_List, 1))
      then
         Complain ("a constant of an unconstrained type needs a value",
                   Obj_Type.Def_Pos);
      end if;
   end Check_Object_Type;

   procedure Check_Formal_Object
     (Pos : Src_Pos; Mode : Param_Decl.Param_Kind;
      Obj_Type, Default : Optional_Tree) is
   --  Check a formal object of a generic unit
      use type Param_Decl.Param_Kind;
   begin
      Check_No_Constraint (Obj_Type);
      if Mode = Param_Decl.Out_Param then
         Complain ("a formal object cannot have mode ""out""", Pos);
      elsif Mode = Param_Decl.Var_Param and then Not_Null (Default) then
         Complain ("an ""in out"" parameter cannot have a default", Pos);
      end if;
   end Check_Formal_Object;

   procedure Check_Designator (Name : Optional_Tree; Is_Function : Boolean) is
   --  Check that an operator symbol is one that can be declared
   begin
      if Not_Null (Name) and then Tree_Ptr_Of (Name).all in Identifier.Tree
      then
         declare
            Op : constant String := Lower (Id_Str (Name));
         begin
            if Op (Op'First) = '"'
              and then
                (not Is_Function
                 or else Op not in """and""" | """or""" | """xor""" | """="""
                   | """/=""" | """<""" | """<=""" | """>""" | """>=""" | """+"""
                   | """-""" | """&""" | """*""" | """/""" | """mod""" | """rem"""
                   | """**""" | """abs""" | """not""")
            then
               Complain ("not an operator that can be declared",
                         Find_Source_Pos (Name));
            end if;
         end;
      end if;
   end Check_Designator;

   function Is_Function (Op : Optional_Tree) return Boolean is
     (Not_Null (Op) and then Tree_Ptr_Of (Op).all in Operation.Tree
      and then Operation."="
        (Operation.Tree (Tree_Ptr_Of (Op).all).Operation_Kind,
         Operation.Function_Operation));

   package Profile_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, String);
   Library_Profiles : Profile_Maps.Map;
   --  The profile of each library subprogram that has a declaration

   procedure Check_Library_Subprogram (Items : Lists.List) is
   --  Check that a body of a library subprogram conforms to its declaration
   begin
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);

            function Image (Params : Lists.List; From : Positive := 1)
              return String is
              (if From > Lists.Length (Params) then ""
               else Subtree_Image (Lists.Nth_Element (Params, From)) & ";" &
                 Image (Params, From + 1));
         begin
            if Not_Null (Item)
              and then Tree_Ptr_Of (Item).all in Operation.Tree
              and then Not_Null
                (Operation.Tree (Tree_Ptr_Of (Item).all).Name)
            then
               declare
                  Op : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Item).all);
                  Name : constant String := Lower (Subtree_Image (Op.Name));
                  Profile : constant String := Lower
                    (Image (Op.Operation_Inputs) & "=>" &
                     Image (Op.Operation_Outputs));
               begin
                  if Is_Null (Op.Statements) then
                     Library_Profiles.Include (Name, Profile);
                  elsif Library_Profiles.Contains (Name)
                    and then Library_Profiles (Name) /= Profile
                  then
                     Complain ("the body does not conform to the declaration",
                               Find_Source_Pos (Op.Name));
                  end if;
               end;
            end if;
         end;
      end loop;
   end Check_Library_Subprogram;

   function Is_Hidden_Decl (Item : Optional_Tree) return Boolean is
   --  Return True for a declaration made by this parser
     (Is_Null (Item)
      or else Ada.Strings.Fixed.Index (Decl_Name (Item), "@") > 0);

   procedure Check_Task_Items (Items : Lists.List) is
   --  Check that a task declaration has only entries
   begin
      for I in 1 .. Lists.Length (Items) loop
         if not Is_Hidden_Decl (Lists.Nth_Element (Items, I)) then
            Complain ("only entries can be declared in a task",
                      Find_Source_Pos (Lists.Nth_Element (Items, I)));
         end if;
      end loop;
   end Check_Task_Items;

   procedure Check_Protected_Items
     (Items : Lists.List; In_Body : Boolean := False) is
   --  Check the declarations of a protected unit or body.  Unless In_Body, they
   --  are those of the visible part.
   begin
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            if not Is_Hidden_Decl (Item)
              and then Tree_Ptr_Of (Item).all not in Operation.Tree
              and then (In_Body
                        or else Tree_Ptr_Of (Item).all in Obj_Decl.Tree
                        or else Tree_Ptr_Of (Item).all in Type_Decl.Tree)
            then
               Complain
                 ("this declaration is not allowed in a protected " &
                  (if In_Body then "body" else "declaration"),
                  Find_Source_Pos (Item));
            end if;
         end;
      end loop;
   end Check_Protected_Items;

   procedure Check_Select (Start, Ending : Src_Pos) is
   --  Check the innermost select statement
      Info : Select_Info renames Selects (Selects.Last_Index);
      Has_Accept, Has_Delay, Has_Terminate, Has_Other : Boolean := False;
   begin
      for Alt of Info.Alternatives loop
         case Alt.First.Kind is
            when Accept_Stmt => Has_Accept := True;
            when Other_Stmt => Has_Other := True;
            when Delay_Stmt =>
               if Has_Terminate then
                  Complain ("""delay"" is not allowed with ""terminate""",
                            Find_Source_Pos (Alt.First.Tree));
               end if;
               Has_Delay := True;
            when Terminate_Stmt =>
               if Has_Terminate or else Has_Delay then
                  Complain ("""terminate"" is not allowed with another " &
                              """terminate"" or ""delay""",
                            Find_Source_Pos (Alt.First.Tree));
               end if;
               Has_Terminate := True;
               --  This one is where it should be
               Mark (Accept_Mark, Find_Source_Pos (Alt.First.Tree));
               for J in reverse 1 .. Marks.Last_Index loop
                  if Marks (J).Kind = Terminate_Mark
                    and then PSC.Source_Positions."="
                      (Marks (J).Pos.Line,
                       Find_Source_Pos (Alt.First.Tree).Line)
                  then
                     Marks.Delete (J);
                     exit;
                  end if;
               end loop;
         end case;
      end loop;
      Complain_After (Terminate_Mark, Start,
        """terminate"" must be an alternative of its own");
      if Info.Ending = Else_Part and then (Has_Delay or else Has_Terminate)
      then
         Complain ("""else"" is not allowed with ""delay"" or ""terminate""",
                   Info.Ending_Pos);
      end if;
      if not Has_Accept and then not Has_Other
        and then Info.Ending /= Abortable_Part
      then
         Complain ("a select statement needs an accept alternative", Ending);
      end if;
   end Check_Select;

   function Tasking_Attribute (Prefix, Attribute : Optional_Tree)
     return Optional_Tree is
   --  Return the call for an attribute of a task or entry, or a null tree
      Name : constant String := Lower (Id_Str (Attribute));
      Pos : constant Src_Pos := Find_Source_Pos (Attribute);
   begin
      if Name in "@callable" | "@terminated" then
         return Tasking_Call
           ((if Name = "@callable" then "Callable" else "Terminated"),
            Lists.Make ((1 => Object_Id (Expand_Call (Prefix)))), Pos);
      elsif Unit_Names.Is_Empty then
         return Null_Optional_Tree;
      elsif Name = "@caller" then
         return Result : constant Optional_Tree := Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Selection.Make
              (Prefix => Selection.Make
                 (Prefix => Id_Tree ("Ada", Pos),
                  Selector => Id_Tree ("Task_Identification", Pos)),
               Selector => Id_Tree ("Task_Id", Pos)),
            Operands => Lists.Make
              ((1 => Tasking_Call ("Caller", Lists.Empty_List, Pos))),
            Source_Pos => Pos)
         do
            --  Task_Id is a private type
            Tree_Ptr_Of (Result).Sees_Full_View := True;
         end return;
      elsif Name = "@count" then
         declare
            T : PSC.Trees.Tree'Class renames Tree_Ptr_Of (Prefix).all;
            Is_Family : constant Boolean := T in Invocation.Tree;
            Entry_Name : Optional_Tree :=
              (if Is_Family then Invocation.Tree (T).Prefix else Prefix);
         begin
            if Tree_Ptr_Of (Entry_Name).all in Selection.Tree then
               Entry_Name := Selection.Tree
                 (Tree_Ptr_Of (Entry_Name).all).Selector;
            end if;
            return Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Unit_Entity
                 (Unit_Names.Last_Element,
                  "Count@" & Lower (Id_Str (Entry_Name)), Pos),
               Operands => Lists.Make
                 ((Object_Id (Self_Name (Pos)),
                   Unit_Entity
                     (Unit_Names.Last_Element,
                      "Index@" & Lower (Id_Str (Entry_Name)), Pos),
                   (if Is_Family
                    then Lists.Nth_Element (Invocation.Tree (T).Operands, 1)
                    else Id_Tree ("0", Pos)))));
         end;
      else
         return Null_Optional_Tree;
      end if;
   end Tasking_Attribute;

   procedure No_Subunit (Token : YYSType) is
   --  Ada_Strict_Subunits replaces a stub by its subunit
   begin
      Yyerror ("Subunit not found", At_Token => Token);
   end No_Subunit;

   procedure Note_Subunit_Context
     (Name : String; Is_Use : Boolean;
      Pos, After : PSC.Source_Positions.Source_Position)
   is
      Result : Optional_Tree;
      First : Positive := Name'First;

      procedure Add (Id : PSC.Strings.U_String) is
      begin
         Result :=
           (if Is_Null (Result) then Identifier.Make (Id, Pos)
            else Qualified_Name.Make
              (Prefix => Result, Id => Identifier.Make (Id, Pos)));
      end Add;
   begin
      for I in Name'Range loop
         if I = Name'Last or else Name (I + 1) = '.' then
            Add (PSC.Syntax.Canonical_Spelling (Name (First .. I)));
            First := I + 2;
         end if;
      end loop;
      if Is_Use then
         Add (PSC.Strings.String_Lookup ("*"));
         Subunit_Uses.Append ((After, Result));
      else
         Lists.Append (Local_Uses, Result);
      end if;
   end Note_Subunit_Context;

   procedure Init is
   begin
      Subunit_Uses.Clear;
      Body_Starts.Clear;
      Operator_Names.Clear;
      Has_Boolean_Literals := False;
      Unit_Names.Clear;
      Statements_Seen.Clear;
      Extended_Returns.Clear;
      Simple_Returns.Clear;
      Selects.Clear;
      Marks.Clear;
      Policies.Clear;
      Conflict_Policies.Clear;
      Incomplete_Seen := False;
      Forbidden_Items.Clear;
      Start_New_Unit;
   end Init;

##%procedure_parse

end Ada_Strict_Parser;
