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

with Ada.Characters.Handling;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Ada_Strict_Goto;
with Ada_Strict_Lex;
with Ada_Strict_Lex_DFA;
with Ada_Strict_Parser;
with Ada_Strict_Shift_Reduce;

with PSC.Messages;
with PSC.Spelling;
with PSC.Strings;
with PSC.Syntax;

package body Ada_Strict_Recovery is

   use Ada.Strings.Unbounded;
   use Ada_Strict_Tokens;
   use PSC.Source_Positions;

   subtype U_String is PSC.Strings.U_String;
   use type U_String;
   use type PSC.Strings.U_String_Index;

   function "+" (S : String) return Unbounded_String
     renames To_Unbounded_String;

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   -------------- Tokens --------------

   type Token_Info is record
      Kind : Token := End_Of_Input;
      Str : U_String;
      --  What the parser is given.  See Canonical_Spelling.
      Text : U_String;
      --  As written
      Pos : Source_Position := Null_Source_Position;
      Length : Natural := 0;
      Is_First : Boolean := False;
      --  Whether this is the first token on its line
      Indent : Natural := 0;
      --  The column of the first token on the line, with tabs expanded
      Is_Accepted : Boolean := False;
      --  True for an "end" whose name is wrong, but was left as it is
   end record;

   package Token_Vectors is new Ada.Containers.Vectors (Positive, Token_Info);

   Tokens : Token_Vectors.Vector;
   --  The last one is End_Of_Input, once the file has been read

   Is_Read : Boolean := False;
   Next_Index : Positive := 1;
   --  The next token to give to the parser

   type Context_Item is record
      Before : Positive;
      Name : Unbounded_String;
      Is_Use : Boolean;
      Pos : Source_Position;
   end record;

   package Context_Vectors is
     new Ada.Containers.Vectors (Positive, Context_Item);

   Context : Context_Vectors.Vector;
   Next_Context : Positive := 1;

   subtype Reserved_Word is Token range Abort_Kw .. Xor_Kw;

   Max_Errors : constant := 100;
   --  Stop reading a file that has this many

   -------------- Repairs --------------

   --  Tokens From .. From + Drop - 1 are replaced by Added

   type New_Token is record
      Kind : Token := Error;
      Text : U_String;
   end record;

   Max_Added : constant := 24;
   type New_Token_Array is array (Positive range <>) of New_Token;

   type Repair is record
      From : Positive := 1;
      Drop : Natural := 0;
      Num_Added : Natural := 0;
      Added : New_Token_Array (1 .. Max_Added);
      Cost : Natural := 0;
      Is_Sure : Boolean := True;
      --  Whether the result is good enough for semantic analysis
      Message : Unbounded_String;
      --  May have several lines, each a separate message
      Pos : Source_Position := Null_Source_Position;
   end record;

   Current : Repair;
   --  The repair being tried, if Is_Trying.  Tk applies it.
   Is_Trying : Boolean := False;

   function Num_Tokens return Natural is
     (Tokens.Last_Index
        + (if Is_Trying then Current.Num_Added - Current.Drop else 0));

   function Tk (I : Positive) return Token_Info;
   --  Return the token with the given index.  Past the end this is
   --  End_Of_Input.

   function Tk (I : Positive) return Token_Info is
      J : Positive := I;
   begin
      if Is_Trying and then I >= Current.From then
         if I < Current.From + Current.Num_Added then
            return Result : Token_Info do
               Result.Kind := Current.Added (I - Current.From + 1).Kind;
               Result.Text := Current.Added (I - Current.From + 1).Text;
               Result.Str := Result.Text;
               Result.Indent := Tokens (Current.From).Indent;
            end return;
         end if;
         J := I - Current.Num_Added + Current.Drop;
      end if;
      return Tokens (Integer'Min (J, Tokens.Last_Index));
   end Tk;

   function Kind (I : Integer) return Token is
     (if I < 1 then End_Of_Input else Tk (I).Kind);

   function Image (T : Token) return String;
   --  Return the token as it is written, or a description of it

   function Image (T : Token) return String is
   begin
      case T is
         when End_Of_Input => return "end of file";
         when Error => return "error";
         when ',' => return ",";
         when ';' => return ";";
         when ':' => return ":";
         when '.' => return ".";
         when '+' => return "+";
         when '-' => return "-";
         when '*' => return "*";
         when '/' => return "/";
         when '(' => return "(";
         when ')' => return ")";
         when '[' => return "[";
         when ']' => return "]";
         when '<' => return "<";
         when '>' => return ">";
         when '|' => return "|";
         when '&' => return "&";
         when '=' => return "=";
         when '@' => return "@";
         when Prime => return "'";
         when Neq => return "/=";
         when Geq => return ">=";
         when Leq => return "<=";
         when Llabel => return "<<";
         when Rlabel => return ">>";
         when Power => return "**";
         when Assign => return ":=";
         when Box => return "<>";
         when Dot_Dot => return "..";
         when Refers_To => return "=>";
         when Char_Literal => return "character literal";
         when Integer_Literal | Real_Literal => return "number";
         when String_Literal => return "string";
         when Identifier => return "identifier";
         when Reserved_Word =>
            declare
               S : constant String := Lower (Token'Image (T));
            begin
               return S (S'First .. S'Last - 3);
            end;
      end case;
   end Image;

   function Quoted (S : String) return String is ('"' & S & '"');

   function Quoted (T : Token) return String is
     (if T in Char_Literal .. Identifier | End_Of_Input then Image (T)
      else Quoted (Image (T)));

   function Text_Of (I : Positive) return String is
     (PSC.Strings.To_String (Tk (I).Text));

   function Quoted_Text (I : Positive) return String is
     (if Kind (I) = End_Of_Input then "end of file"
      elsif Kind (I) in String_Literal | Char_Literal then Text_Of (I)
      else Quoted (Text_Of (I)));

   function New_Tok (T : Token) return New_Token is
     (T, PSC.Strings.String_Lookup
           ((if T = Identifier then "missing" else Image (T))));

   function End_Pos (I : Natural) return Source_Position;
   --  Return the position just after the token

   function End_Pos (I : Natural) return Source_Position is
   begin
      if I = 0 then
         return Tk (1).Pos;
      end if;
      return Result : Source_Position := Tk (I).Pos do
         Result.Col := Column_Number
           (Integer'Min (Integer (Result.Col) + Tk (I).Length,
                         Integer (Column_Number'Last)));
      end return;
   end End_Pos;

   type Saved_Report is record
      Message : Unbounded_String;
      Pos : Source_Position;
   end record;

   function Is_Before (Left, Right : Saved_Report) return Boolean is
     (Left.Pos.Line < Right.Pos.Line
      or else (Left.Pos.Line = Right.Pos.Line
               and then Left.Pos.Col < Right.Pos.Col));

   package Report_Vectors is
     new Ada.Containers.Vectors (Positive, Saved_Report);

   Reports : Report_Vectors.Vector;
   --  Messages about repairs that have not been shown yet, in the order of
   --  their positions.  The repairs are not always made in that order.

   Is_Repairing : Boolean := False;
   --  The messages of the parser, which come later, are shown at once

   procedure Show
     (Message : String; Pos : PSC.Source_Positions.Source_Position) is
   begin
      if PSC.Syntax.Echo_Input then
         --  Put it in the listing too
         PSC.Messages.Parser_Error (Message, Src_Pos => Pos);
      else
         PSC.Messages.Number_Of_Errors := PSC.Messages.Number_Of_Errors + 1;
         PSC.Messages.Put_Error (Message, Src_Pos => Pos);
      end if;
   end Show;

   procedure Report (Message : String; Pos : Source_Position) is
      New_Report : constant Saved_Report :=
        (To_Unbounded_String (Message), Pos);
      I : Natural := Reports.Last_Index;
   begin
      if Is_Repairing then
         while I > 0 and then Is_Before (New_Report, Reports (I)) loop
            I := I - 1;
         end loop;
         Reports.Insert (I + 1, New_Report);
      else
         Show (Message, Pos);
      end if;
   end Report;

   procedure Show_Reports is
   begin
      for R of Reports loop
         Show (To_String (R.Message), R.Pos);
      end loop;
      Reports.Clear;
   end Show_Reports;

   -------------- The recognizer --------------

   --  The parser's stack, without the values.  Nodes are never changed, so
   --  a Node_Id represents the state of the parser at some point.

   subtype Node_Id is Natural;
   No_Node : constant Node_Id := 0;
   Root : constant Node_Id := 1;

   type Node is record
      Parent : Node_Id;
      State : Natural;
      Symbol : Integer;
      --  Token'Pos, or the number of a nonterminal, which is negative
      First, Last : Natural;
      --  The tokens it covers.  First = Last + 1 if there are none.
   end record;

   type Node_Array is array (Positive range <>) of Node;
   type Node_Array_Ptr is access Node_Array;

   Nodes : Node_Array_Ptr := new Node_Array (1 .. 100_000);
   Num_Nodes : Natural := 0;

   package Node_Vectors is new Ada.Containers.Vectors (Positive, Node_Id);

   Before : Node_Vectors.Vector;
   --  The state before each token, as far as we have got

   Error_Code  : constant := -3000;
   Accept_Code : constant := -3001;
   --  See the text of the parser written by ayacc

   procedure Push (N : Node);

   procedure Push (N : Node) is
   begin
      if Num_Nodes = Nodes'Last then
         Nodes := new Node_Array'
           (Nodes.all & Node_Array'(1 .. Nodes'Length => (others => 0)));
      end if;
      Num_Nodes := Num_Nodes + 1;
      Nodes (Num_Nodes) := N;
   end Push;

   function Action (State : Natural; T : Integer) return Integer;
   --  Return what to do in the given state: the state to go to if it is not
   --  negative, a rule to reduce by, or one of the codes above

   function Action (State : Natural; T : Integer) return Integer is
      use Ada_Strict_Shift_Reduce;
      Index : Integer := Shift_Reduce_Offset (State);
   begin
      while Integer (Shift_Reduce_Matrix (Index).T) not in T | -1 loop
         Index := Index + 1;
      end loop;
      return Integer (Shift_Reduce_Matrix (Index).Act);
   end Action;

   function Advance
     (From : Node_Id; T : Token; I : Positive) return Node_Id;
   --  Return the state after reading T, which is the token with index I.
   --  Return No_Node if it is not allowed.  At the end of the input,
   --  return From if it is allowed.

   function Advance
     (From : Node_Id; T : Token; I : Positive) return Node_Id
   is
      use Ada_Strict_Goto;
      N : Node_Id := From;
   begin
      loop
         declare
            Act : constant Integer :=
              Action (Nodes (N).State, Token'Pos (T));
         begin
            if Act >= 0 then
               Push ((N, Act, Token'Pos (T), First | Last => I));
               return Num_Nodes;
            elsif Act = Accept_Code then
               return From;
            elsif Act = Error_Code then
               return No_Node;
            end if;

            --  Reduce
            declare
               Top : Node_Id := N;
               First : Natural := I;
               Last : Natural := I - 1;
               LHS : constant Integer := Get_LHS_Rule (-Act);
               Index : Integer;
            begin
               for K in 1 .. Rule_Length (-Act) loop
                  if K = 1 then
                     Last := Nodes (Top).Last;
                  end if;
                  First := Nodes (Top).First;
                  Top := Nodes (Top).Parent;
               end loop;
               Index := Goto_Offset (Nodes (Top).State);
               while Integer (Goto_Matrix (Index).Nonterm) /= LHS loop
                  Index := Index + 1;
               end loop;
               Push ((Top, Integer (Goto_Matrix (Index).Newstate), LHS,
                      First, Last));
               N := Num_Nodes;
            end;
         end;
      end loop;
   end Advance;

   function Allows (N : Node_Id; T : Token; I : Positive) return Boolean;
   --  Return whether T is allowed in the given state, before token I

   function Allows (N : Node_Id; T : Token; I : Positive) return Boolean is
      Mark : constant Natural := Num_Nodes;
      Result : constant Boolean := Advance (N, T, I) /= No_Node;
   begin
      Num_Nodes := Mark;
      return Result;
   end Allows;

   -------------- Constructs --------------

   type Construct_Kind is
     (An_If, A_Case, A_Loop, A_Record, A_Select, A_Block, A_Declare,
      A_Body, A_Declaration, An_Accept, A_Return, A_Parallel_Block,
      Parentheses);
   --  A_Declare is a block before its "begin".  A_Body has a "begin",
   --  and A_Declaration does not, or not yet.

   subtype Named is Construct_Kind range A_Block .. An_Accept;

   type Construct is record
      Kind : Construct_Kind;
      Start : Positive;
      --  The first token
      Body_Start : Positive;
      --  The "begin", if it has one, and otherwise the same as Start
   end record;

   package Construct_Vectors is
     new Ada.Containers.Vectors (Positive, Construct);

   function Open_Constructs (From : Node_Id) return Construct_Vectors.Vector;
   --  Return the constructs that have been started, but not ended, in the
   --  given state.  The innermost one is first.

   function Open_Constructs (From : Node_Id) return Construct_Vectors.Vector
   is
      Result : Construct_Vectors.Vector;
      N : Node_Id := From;

      --  The parser reduces only when it sees the next token, so the last
      --  construct can be complete and still have all of its parts on the
      --  stack.
      Num_Ends, Num_Closed : Natural := 0;
      --  The number of "end"s, and of closing parentheses, seen so far whose
      --  construct has not been seen
      Begin_At : Positive := 1;
      --  The last "begin" seen
      Above, Above_2 : Node_Id := No_Node;
      --  The node above N, and the one above that

      function Is_Terminal (N : Node_Id) return Boolean is
        (Nodes (N).Symbol >= 0);

      function Starts_With (N : Node_Id; T : Token) return Boolean is
        (Nodes (N).First <= Nodes (N).Last
         and then Kind (Nodes (N).First) = T);

      function Covers_Head (N : Node_Id; First, Last : Token) return Boolean
      is (not Is_Terminal (N) and then Starts_With (N, First)
          and then Kind (Nodes (N).Last) = Last);

      function Previous_Terminal (From : Node_Id) return Node_Id;
      --  Skip nonterminals

      function Previous_Terminal (From : Node_Id) return Node_Id is
         Result : Node_Id := From;
      begin
         while Result /= Root and then not Is_Terminal (Result) loop
            Result := Nodes (Result).Parent;
         end loop;
         return Result;
      end Previous_Terminal;

      function Has_Body return Boolean is
        (Above_2 /= No_Node and then not Is_Terminal (Above_2)
         and then (Starts_With (Above_2, Begin_Kw)
                   or else Starts_With (Above_2, End_Kw)));
      --  Return whether there is a complete body after the declarative part
      --  that follows N

      procedure Add (Kind : Construct_Kind; Start : Positive) is
      begin
         if Num_Ends > 0 then
            Num_Ends := Num_Ends - 1;
         else
            Result.Append
              ((Kind, Start,
                Body_Start =>
                  (if Kind in A_Body | A_Block then Begin_At else Start)));
         end if;
      end Add;

      procedure Find_Unit
        (Is_Node : Node_Id; Unit : out Node_Id);
      --  Given the node of an "is", return the node where the program unit
      --  starts, or No_Node if it is not that kind of "is"

      procedure Find_Unit
        (Is_Node : Node_Id; Unit : out Node_Id)
      is
         N : Node_Id := Nodes (Is_Node).Parent;
      begin
         Unit := No_Node;
         while N /= Root loop
            if Starts_With (N, Procedure_Kw)
              or else Starts_With (N, Function_Kw)
              or else Starts_With (N, Package_Kw)
              or else Starts_With (N, Entry_Kw)
            then
               Unit := N;
               return;
            elsif Is_Terminal (N) then
               if Starts_With (N, Task_Kw)
                 or else Starts_With (N, Protected_Kw)
               then
                  Unit := N;
                  return;
               elsif Kind (Nodes (N).First) not in Body_Kw | Not_Kw
                   | Overriding_Kw
                 and then not
                   (Kind (Nodes (N).First) = Type_Kw
                    and then Kind (Nodes (N).First - 1) in
                      Task_Kw | Protected_Kw)
               then
                  return;
               end if;
            end if;
            N := Nodes (N).Parent;
         end loop;
      end Find_Unit;

      Below, Unit : Node_Id;
   begin
      while N /= Root and then N /= No_Node loop
         if Is_Terminal (N)
           and then Kind (Nodes (N).First) /= Begin_Kw
           and then Nodes (N).First > 1
           and then Kind (Nodes (N).First - 1) = End_Kw
         then
            --  The "if" of "end if", for example
            null;
         elsif Is_Terminal (N) then
            case Kind (Nodes (N).First) is
               when End_Kw =>
                  Num_Ends := Num_Ends + 1;

               when ')' | ']' =>
                  Num_Closed := Num_Closed + 1;

               when '(' | '[' =>
                  if Num_Closed > 0 then
                     Num_Closed := Num_Closed - 1;
                  else
                     --  Anything found so far is part of an expression
                     Result.Clear;
                     Num_Ends := 0;
                     Add (Parentheses, Nodes (N).First);
                  end if;

               when If_Kw => Add (An_If, Nodes (N).First);

               when Case_Kw => Add (A_Case, Nodes (N).First);

               when Record_Kw => Add (A_Record, Nodes (N).First);

               when Loop_Kw =>
                  Below := Previous_Terminal (Nodes (N).Parent);
                  if Below /= Root
                    and then Kind (Nodes (Below).First) in For_Kw | While_Kw
                    and then Kind (Nodes (Below).First - 1) /= End_Kw
                  then
                     N := Below;
                  end if;
                  Add (A_Loop, Nodes (N).First);

               when Declare_Kw =>
                  if not Has_Body then
                     Add (A_Declare, Nodes (N).First);
                  end if;

               when Do_Kw =>
                  Below := Nodes (N).Parent;
                  if Starts_With (Below, Accept_Kw) then
                     Add (An_Accept, Nodes (Below).First);
                  else
                     Below := Previous_Terminal (Below);
                     while Below /= Root
                       and then Kind (Nodes (Below).First) not in
                         Return_Kw | Parallel_Kw | ';'
                     loop
                        Below := Previous_Terminal (Nodes (Below).Parent);
                     end loop;
                     if Starts_With (Below, Return_Kw) then
                        Add (A_Return, Nodes (Below).First);
                     else
                        Add (A_Parallel_Block, Nodes (Below).First);
                     end if;
                  end if;

               when Begin_Kw =>
                  Begin_At := Nodes (N).First;
                  Below := Nodes (N).Parent;
                  if Below /= Root and then not Is_Terminal (Below)
                    and then Nodes (Below).Parent /= No_Node
                  then
                     --  Skip the declarative part
                     declare
                        Head : constant Node_Id := Nodes (Below).Parent;
                     begin
                        if Is_Terminal (Head)
                          and then Kind (Nodes (Head).First) = Is_Kw
                        then
                           Find_Unit (Head, Unit);
                           if Unit /= No_Node then
                              N := Head;
                              Add (A_Body, Nodes (Unit).First);
                           else
                              Add (A_Block, Nodes (N).First);
                           end if;
                        elsif Is_Terminal (Head)
                          and then Kind (Nodes (Head).First) = Declare_Kw
                        then
                           N := Head;
                           Add (A_Block, Nodes (N).First);
                        elsif Covers_Head (Head, Task_Kw, Is_Kw) then
                           N := Head;
                           Add (A_Body, Nodes (N).First);
                        else
                           Add (A_Block, Nodes (N).First);
                        end if;
                     end;
                  else
                     Add (A_Block, Nodes (N).First);
                  end if;

               when Is_Kw =>
                  --  Not "is new", "is separate" or "is (expression)"
                  if (Above = No_Node
                      or else (not Is_Terminal (Above)
                               and then not Starts_With (Above, '(')))
                    and then not Has_Body
                  then
                     Find_Unit (N, Unit);
                     if Unit /= No_Node then
                        Add (A_Declaration, Nodes (Unit).First);
                     end if;
                  end if;

               when others => null;
            end case;
         elsif Covers_Head (N, Case_Kw, Is_Kw) then
            --  In a record
            Add (A_Case, Nodes (N).First);
         elsif Covers_Head (N, Select_Kw, Select_Kw) then
            Add (A_Select, Nodes (N).First);
         elsif Covers_Head (N, Task_Kw, Is_Kw)
           or else Covers_Head (N, Protected_Kw, Is_Kw)
         then
            if not Has_Body then
               Add (A_Declaration, Nodes (N).First);
            end if;
         end if;
         Above_2 := Above;
         Above := N;
         N := Nodes (N).Parent;
      end loop;
      return Result;
   end Open_Constructs;

   procedure Find_Name
     (C : Construct; First : out Positive; Last : out Natural);
   --  Find the name of a construct.  Last < First if it has none.

   procedure Find_Name
     (C : Construct; First : out Positive; Last : out Natural) is
   begin
      First := C.Start;
      Last := First - 1;
      case C.Kind is
         when A_Body | A_Declaration | An_Accept =>
            while Kind (First) in Overriding_Kw | Not_Kw | Procedure_Kw
              | Function_Kw | Package_Kw | Body_Kw | Task_Kw | Type_Kw
              | Protected_Kw | Entry_Kw | Accept_Kw
            loop
               First := First + 1;
            end loop;
         when A_Block =>
            if First > 2 and then Kind (First - 1) = ':'
              and then Kind (First - 2) = Identifier
            then
               First := First - 2;
               Last := First;
            end if;
            return;
         when others =>
            return;
      end case;
      Last := First - 1;
      while Kind (Last + 1) in Identifier | String_Literal loop
         Last := Last + 1;
         exit when Kind (Last + 1) /= '.';
         Last := Last + 1;
      end loop;
   end Find_Name;

   function Name_End (First : Positive) return Natural;
   --  Return the last token of the name that starts at First

   function Name_End (First : Positive) return Natural is
      Last : Natural := First - 1;
   begin
      while Kind (Last + 1) in Identifier | String_Literal loop
         Last := Last + 1;
         exit when Kind (Last + 1) /= '.';
         Last := Last + 1;
      end loop;
      return Last;
   end Name_End;

   function Same_Name
     (First_1 : Positive; Last_1 : Natural;
      First_2 : Positive; Last_2 : Natural) return Boolean is
     (Last_1 >= First_1 and then Last_1 - First_1 = Last_2 - First_2
      and then (for all I in 0 .. Last_1 - First_1 =>
                  Lower (Text_Of (First_1 + I))
                    = Lower (Text_Of (First_2 + I))));

   function Name_Image (First : Positive; Last : Natural) return String is
     (if Last < First then ""
      else Text_Of (First) & Name_Image (First + 1, Last));

   function Spec_End (I : Positive) return Natural;
   --  If a specification with no "is" starts at I, return the index of its
   --  final ';', and otherwise 0

   function Spec_End (I : Positive) return Natural is
      Depth : Natural := 0;
      J : Positive := I + 1;
   begin
      if Kind (I) not in Procedure_Kw | Function_Kw
        or else Kind (I - 1) in With_Kw | Access_Kw | Protected_Kw
      then
         return 0;
      end if;
      loop
         case Kind (J) is
            when '(' => Depth := Depth + 1;
            when ')' => Depth := Integer'Max (0, Depth - 1);
            when ';' =>
               if Depth = 0 then
                  return J;
               end if;
            when Is_Kw | Renames_Kw | Begin_Kw | End_Kw | End_Of_Input =>
               return 0;
            when others => null;
         end case;
         J := J + 1;
      end loop;
   end Spec_End;

   function Ends_Spec (I : Positive) return Boolean;
   --  Return whether the ';' at I is the end of a subprogram specification

   function Ends_Spec (I : Positive) return Boolean is
   begin
      for J in reverse 1 .. I - 1 loop
         if Kind (J) in Procedure_Kw | Function_Kw and then Spec_End (J) > 0
         then
            return Spec_End (J) = I;
         elsif Kind (J) in Is_Kw | Begin_Kw then
            return False;
         end if;
      end loop;
      return False;
   end Ends_Spec;

   function Spec_Named
     (First : Positive; Last : Natural; Before, After : Positive)
     return Natural;
   --  Return the ';' of the last specification between After and Before that
   --  has the given name, or 0

   function Spec_Named
     (First : Positive; Last : Natural; Before, After : Positive)
     return Natural is
   begin
      for I in reverse After .. Before loop
         if Kind (I) in Procedure_Kw | Function_Kw
           and then Same_Name (First, Last, I + 1, Name_End (I + 1))
         then
            return Spec_End (I);
         end if;
      end loop;
      return 0;
   end Spec_Named;

   function End_Is_Misplaced (N : Node_Id; I : Positive) return Boolean;
   --  I is an "end", in state N.  Return True if the name after it shows
   --  that it is not the end of the innermost construct.

   function End_Is_Misplaced (N : Node_Id; I : Positive) return Boolean is
   begin
      if Kind (I + 1) not in Identifier | String_Literal
        or else Tk (I).Is_Accepted
      then
         return False;
      end if;
      declare
         Open : constant Construct_Vectors.Vector := Open_Constructs (N);
         End_First : constant Positive := I + 1;
         End_Last : constant Natural := Name_End (I + 1);
         First : Positive;
         Last : Natural;
      begin
         if Open.Is_Empty or else Open (1).Kind not in Named then
            return False;
         end if;
         for C of Open loop
            if C.Kind in Named then
               Find_Name (C, First, Last);
               if Same_Name (First, Last, End_First, End_Last) then
                  return C /= Open (1);
               end if;
            end if;
         end loop;
         return Spec_Named
           (End_First, End_Last, Before => I, After => Open (1).Start + 1) > 0;
      end;
   end End_Is_Misplaced;

   -------------- Trying a repair --------------

   Look_Ahead : constant := 40;
   --  How many tokens after the error to try

   function Reach (R : Repair; Error_At : Positive) return Natural;
   --  Return the number of tokens after the error that can be read if the
   --  repair is made, but not more than Look_Ahead.
   --  Error_At is the index of the token that is not allowed.

   Closed : Boolean := False;
   --  Set by Reach.  True if the same token is still not allowed, but fewer
   --  constructs are open there.

   function Reach (R : Repair; Error_At : Positive) return Natural is
      Mark : constant Natural := Num_Nodes;
      N : Node_Id := Before (R.From);
      I : Positive := R.From;
      Start : constant Integer :=
        (if R.From + R.Drop > Error_At then R.From + R.Num_Added
         else Error_At + R.Num_Added - R.Drop);
      Result : Integer := Look_Ahead;
      Num_Open : Natural := 0;
   begin
      if R.Drop = 0 and then R.From < Error_At then
         Num_Open := Open_Constructs (Before (Error_At)).Last_Index;
      end if;
      Closed := False;
      Current := R;
      Is_Trying := True;
      while I < Start + Look_Ahead loop
         if Kind (I) = End_Kw and then End_Is_Misplaced (N, I) then
            Result := I - Start;
            exit;
         end if;
         N := Advance (N, Kind (I), I);
         if N = No_Node then
            Result := I - Start;
            exit;
         end if;
         exit when Kind (I) = End_Of_Input;
         I := I + 1;
         if I = Start and then Num_Open > 0 then
            Closed := Open_Constructs (N).Last_Index < Num_Open;
         end if;
      end loop;
      Is_Trying := False;
      Num_Nodes := Mark;
      if Result > 0 and then R.From + R.Drop > Error_At then
         --  Count the tokens that were dropped
         Result := Integer'Min
           (Look_Ahead, Result + R.From + R.Drop - Error_At);
      end if;
      return Integer'Max (0, Result);
   end Reach;

   function Total_Cost (R : Repair; Error_At : Positive) return Natural;
   --  Return the cost of the repair, or Natural'Last if it does not help

   function Total_Cost (R : Repair; Error_At : Positive) return Natural is
      Length : constant Natural := Reach (R, Error_At);
   begin
      return
        (case Length is
            when 0 => (if Closed then R.Cost + 2 else Natural'Last),
            when 1 => R.Cost + 12,
            when 2 => R.Cost + 8,
            when 3 => R.Cost + 6,
            when 4 .. 5 => R.Cost + 4,
            when 6 .. 9 => R.Cost + 2,
            when 10 .. Look_Ahead - 1 => R.Cost + 1,
            when others => R.Cost);
   end Total_Cost;

   function Is_Declared_Here (Str : U_String) return Boolean;
   --  Return whether the identifier seems to be declared in this file

   procedure Find_Repair (E : Positive; Best : out Repair;
                          Found : out Boolean);
   --  Find the best repair for an error at token E

   procedure Give_Up (E : Positive; Best : out Repair; Found : out Boolean);
   --  Return a repair that drops the item with the error

   Odd_Ends : Node_Vectors.Vector;
   --  Each "end" of a block or body that is not lined up with its start

   Is_Used_As_Name : array (Token) of Boolean := (others => False);
   --  Reserved words that were already reported as being used as a name

   function Is_Joined_Word (I : Positive) return Boolean;
   --  Return whether the token is a word such as "endif", or a misspelled
   --  "end".  These need a check of their own, since "endif;" could be a call.

   function Lacks_Is (I : Positive) return Boolean;
   --  Return whether I is the parenthesis after the result type of a
   --  function.  It looks like a constraint, but that is not allowed there,
   --  so an "is" must be missing, unless there is one after it.

   procedure Repair_All;
   --  Go through the tokens, and repair all of the errors

   procedure Read_All;
   --  Read all of the tokens of the file

   function Item_Start (I : Positive) return Positive;
   --  Return the first token of the statement, declaration or other item
   --  that I is part of

   function Item_Start (I : Positive) return Positive is
      Depth : Integer := 0;
   begin
      for J in reverse 2 .. I loop
         case Kind (J - 1) is
            when ')' =>
               Depth := Depth + 1;
            when '(' =>
               Depth := Integer'Max (0, Depth - 1);
            when ';' =>
               if Depth = 0 and then (J = I or else Tk (J).Is_First
                                      or else Kind (J) in Reserved_Word)
               then
                  return J;
               end if;
            when Begin_Kw | Then_Kw | Loop_Kw | Declare_Kw | Do_Kw
              | Refers_To | Record_Kw | Exception_Kw | Generic_Kw =>
               if Depth = 0 then
                  return J;
               end if;
            when Else_Kw =>
               if Depth = 0 and then Kind (J) /= If_Kw then
                  return J;
               end if;
            when Is_Kw | Private_Kw =>
               if Depth = 0 and then Tk (J).Is_First then
                  return J;
               end if;
            when others =>
               null;
         end case;
      end loop;
      return 1;
   end Item_Start;

   function Lacks_Is (I : Positive) return Boolean is
      J : Natural := I - 1;
      Depth : Natural := 0;
   begin
      if Kind (I) /= '(' or else Kind (J) /= Identifier then
         return False;
      end if;
      while Kind (J) in Identifier | '.' | Prime loop
         J := J - 1;
      end loop;
      if J = 0 or else Kind (J) /= Return_Kw then
         return False;
      end if;
      J := Item_Start (J);
      while Kind (J) in Overriding_Kw | Not_Kw loop
         J := J + 1;
      end loop;
      if Kind (J) /= Function_Kw then
         return False;
      end if;
      --  In "return String (1 .. 5) is", it really is a constraint
      J := I;
      loop
         Depth := Depth + (case Kind (J) is
                              when '(' => 1, when ')' => -1, when others => 0);
         J := J + 1;
         exit when Depth = 0;
         if Kind (J) in ';' | End_Of_Input then
            return True;
         end if;
      end loop;
      return Kind (J) /= Is_Kw;
   end Lacks_Is;

   function Is_Joined_Word (I : Positive) return Boolean is
     (Kind (I) = Identifier
      and then
        (Lower (Text_Of (I)) in "endif" | "endloop" | "endcase"
           | "endrecord" | "endselect"
         or else (Tk (I).Length in 2 .. 4
                  and then Kind (I + 1) = ';'
                  and then PSC.Spelling.Distance
                             (Lower (Text_Of (I)), "end") = 1))
      and then Kind (I + 1) in ';' | Identifier
      and then Kind (I - 1) = ';'
      and then not Is_Declared_Here (Tk (I).Str));

   -----------------
   -- Find_Repair --
   -----------------

   function To_Tokens (T : Token) return New_Token_Array is
     (1 => New_Tok (T));

   function Is_Unit (C : Construct; Is_Subprogram : Boolean) return Boolean;
   --  Return whether C is a subprogram, or another kind of program unit

   function Is_Unit (C : Construct; Is_Subprogram : Boolean) return Boolean
   is
      I : Positive := C.Start;
   begin
      if C.Kind not in A_Body | A_Declaration then
         return False;
      end if;
      while Kind (I) in Overriding_Kw | Not_Kw loop
         I := I + 1;
      end loop;
      return Is_Subprogram
        = (Kind (I) in Procedure_Kw | Function_Kw | Entry_Kw
           or else (Kind (I) = Task_Kw and then Kind (I + 1) = Body_Kw));
   end Is_Unit;

   function Closing (C : Construct) return New_Token_Array;
   --  Return the tokens that end the construct, or none if that is not clear

   function Closing (C : Construct) return New_Token_Array is
      First : Positive;
      Last : Natural;

      function Name return New_Token_Array;

      function Name return New_Token_Array is
         Result : New_Token_Array (1 .. Last - First + 1);
      begin
         for I in Result'Range loop
            Result (I) := (Kind (First + I - 1), Tk (First + I - 1).Text);
         end loop;
         return Result;
      end Name;

      function End_Of (T : Token) return New_Token_Array is
        (New_Tok (End_Kw), New_Tok (T), New_Tok (';'));
   begin
      Find_Name (C, First, Last);
      case C.Kind is
         when An_If => return End_Of (If_Kw);
         when A_Case => return End_Of (Case_Kw);
         when A_Loop => return End_Of (Loop_Kw);
         when A_Record => return End_Of (Record_Kw);
         when A_Select => return End_Of (Select_Kw);
         when A_Return => return End_Of (Return_Kw);
         when A_Parallel_Block => return End_Of (Do_Kw);
         when A_Block | A_Body | An_Accept =>
            return New_Tok (End_Kw) & Name & New_Tok (';');
         when A_Declaration =>
            if not Is_Unit (C, Is_Subprogram => True) then
               return New_Tok (End_Kw) & Name & New_Tok (';');
            end if;
         when A_Declare | Parentheses => null;
      end case;
      return (1 .. 0 => <>);
   end Closing;

   function Image (Added : New_Token_Array) return String;
   --  Return the tokens as they would be written

   function Image (Added : New_Token_Array) return String is
      Result : Unbounded_String;
   begin
      for I in Added'Range loop
         if I > Added'First
           and then Added (I).Kind not in ';' | '.'
           and then Added (I - 1).Kind /= '.'
         then
            Append (Result, " ");
         end if;
         Append (Result, PSC.Strings.To_String (Added (I).Text));
      end loop;
      return To_String (Result);
   end Image;

   function Not_Closed (C : Construct) return String is
     ("missing " & Quoted (Image (Closing (C))) & " to match "
      & Quoted (Lower (Text_Of (C.Start))) & " at line"
      & Tk (C.Start).Pos.Line'Image);

   function Dedent (C : Construct; Limit : Positive) return Positive;
   --  Return the first token after the start of C, but not after Limit, that
   --  seems not to belong to C, judging by the layout

   function Dedent (C : Construct; Limit : Positive) return Positive is
      Indent : constant Natural := Tk (C.Start).Indent;
   begin
      for I in C.Start + 1 .. Limit - 1 loop
         if Tk (I).Is_First and then Tk (I).Indent <= Indent
           and then Kind (I - 1) = ';'
           and then Kind (I) not in Else_Kw | Elsif_Kw | When_Kw | Or_Kw
             | Exception_Kw | Private_Kw | And_Kw | Llabel
           and then not (Kind (I) = Begin_Kw
                         and then Tk (I).Indent = Indent
                         and then (C.Kind in A_Declaration | A_Declare
                                   or else I = C.Body_Start))
           and then not (C.Kind = A_Select and then Kind (I) = Then_Kw)
         then
            return I;
         end if;
      end loop;
      return Limit;
   end Dedent;

   function Deeper_Lines (I : Positive) return Natural;
   --  I is an "end".  Return the start of the lines before it that are
   --  indented further, which it seems to be the end of, or 0.

   function Deeper_Lines (I : Positive) return Natural is
      Result : Natural := 0;
   begin
      for J in reverse 2 .. I - 1 loop
         if Tk (J).Is_First and then J < I then
            if Tk (J).Indent > Tk (I).Indent then
               Result := J;
            elsif Tk (J).Indent < Tk (I).Indent
              or else Kind (J) not in Exception_Kw | When_Kw
            then
               exit;
            end if;
         end if;
      end loop;
      return Result;
   end Deeper_Lines;

   function Is_Declared_Here (Str : U_String) return Boolean is
     (for some I in 1 .. Tokens.Last_Index =>
        Tokens (I).Kind = Identifier and then Tokens (I).Str = Str
        and then (Kind (I + 1) = ':'
                  or else (Kind (I + 1) = ','
                           and then Kind (I - 1) in ';' | Is_Kw | ',' | '(')
                  or else Kind (I - 1) in Procedure_Kw | Function_Kw
                    | Type_Kw | Subtype_Kw | Package_Kw | Entry_Kw | For_Kw));

   procedure Find_Repair
     (E : Positive; Best : out Repair; Found : out Boolean)
   is
      Best_Cost : Natural := Natural'Last;

      Max_Cost : constant := 14;
      --  Better to give up than to use a repair that costs more

      S : constant Positive := Item_Start (E);
      Q : constant Positive := (if Kind (E - 1) = End_Kw then E - 1 else E);
      --  The "end", if E is part of one

      Open : constant Construct_Vectors.Vector :=
        Open_Constructs (Before (Q));

      Is_Misplaced : constant Boolean :=
        Kind (E) = End_Kw and then End_Is_Misplaced (Before (E), E);

      Is_Same_Indent : constant Boolean :=
        not Open.Is_Empty
        and then Tk (Q).Indent = Tk (Open (1).Start).Indent;
      --  Whether Q is lined up with the innermost construct

      function Ends_Outer return Boolean;
      --  Return whether E is the name of a construct that is open, but is
      --  not the innermost one

      function Ends_Outer return Boolean is
         First : Positive;
         Last : Natural;
      begin
         for C of Open loop
            if C.Kind in Named and then C /= Open (1) then
               Find_Name (C, First, Last);
               if Same_Name (First, Last, E, Name_End (E)) then
                  return True;
               end if;
            end if;
         end loop;
         return False;
      end Ends_Outer;

      Impossible : constant := 1000;
      --  A cost that rules out a repair

      procedure Try
        (From : Positive; Drop : Natural; Added : New_Token_Array;
         Cost : Natural; Message : String;
         Pos : Source_Position := Null_Source_Position;
         Is_Sure : Boolean := True);
      --  Try a repair, and note it if it is the best one so far.
      --  If Pos is not given, use the position of From, or the end of the
      --  previous token if nothing is dropped.

      procedure Try
        (From : Positive; Drop : Natural; Added : New_Token_Array;
         Cost : Natural; Message : String;
         Pos : Source_Position := Null_Source_Position;
         Is_Sure : Boolean := True)
      is
         R : Repair;
         Total : Natural;
      begin
         if Cost >= Best_Cost or else Added'Length > Max_Added
           or else From > Before.Last_Index
         then
            return;
         end if;
         R.From := From;
         R.Drop := Drop;
         R.Num_Added := Added'Length;
         R.Added (1 .. Added'Length) := Added;
         R.Cost := Cost;
         Total := Total_Cost (R, E);
         if Total < Best_Cost and then Total <= Max_Cost then
            Best_Cost := Total;
            Found := True;
            Best := R;
            Best.Message := +Message;
            Best.Is_Sure := Is_Sure and then Cost < 9;
            Best.Pos :=
              (if Pos /= Null_Source_Position then Pos
               elsif Drop > 0 then Tk (From).Pos
               else End_Pos (From - 1));
         end if;
      end Try;

      function Should_Be (From, To : Positive; Added : New_Token_Array)
        return String;

      function Should_Be (From, To : Positive; Added : New_Token_Array)
        return String
      is
         Old : Unbounded_String := +Text_Of (From);
      begin
         for I in From + 1 .. To loop
            if Tk (I).Pos.Col /= End_Pos (I - 1).Col
              or else Tk (I).Pos.Line /= Tk (I - 1).Pos.Line
            then
               Append (Old, " ");
            end if;
            Append (Old, Text_Of (I));
         end loop;
         return Quoted (To_String (Old)) & " should be "
           & Quoted (Image (Added));
      end Should_Be;

      procedure Try_Insertions;
      --  One token that is missing

      procedure Try_Insertions is

         function Insert_Cost (T : Token; P : Positive) return Natural;

         function Insert_Cost (T : Token; P : Positive) return Natural is
            Starts_Line : constant Boolean := Tk (P).Is_First;
            Is_Spec : constant Boolean :=
              Kind (S) in Procedure_Kw | Function_Kw | Overriding_Kw;
            Is_Deeper : constant Boolean :=
              Starts_Line
              and then (Tk (P).Indent > Tk (S).Indent
                        or else Kind (P) = Begin_Kw);
         begin
            case T is
               when ';' =>
                  return
                    (if Is_Spec and then Is_Deeper then 8
                     elsif Starts_Line then 2
                     elsif Kind (P) in End_Kw | Else_Kw | Elsif_Kw then 3
                     else 7);
               when Is_Kw =>
                  return
                    (if not Starts_Line then 3
                     elsif not Is_Spec or else Is_Deeper then 2
                     else 8);
               when ')' => return 4;
               when Then_Kw | Loop_Kw | If_Kw | Case_Kw | Record_Kw
                 | Select_Kw =>
                  if Kind (P - 1) = End_Kw then
                     return (if Ends_Outer then Impossible
                             elsif Is_Same_Indent then 2 else 5);
                  elsif T in Then_Kw | Loop_Kw then
                     return (if Starts_Line then 2 else 4);
                  else
                     return 10;
                  end if;
               when Assign | Refers_To | ':' | ',' | Of_Kw | Return_Kw =>
                  return 5;
               when '(' | Dot_Dot | In_Kw | End_Kw => return 6;
               when Use_Kw =>
                  return (if Kind (S) = For_Kw then 5 else Impossible);
               when Tagged_Kw => return 9;
               when Identifier => return 12;
               when Begin_Kw | When_Kw | Constant_Kw | New_Kw | Range_Kw
                 | Array_Kw | Type_Kw | Procedure_Kw | Function_Kw
                 | '.' .. '/' | '[' .. '=' | Prime .. Power | And_Kw | Or_Kw | Xor_Kw | Mod_Kw
                 | Rem_Kw | Do_Kw | At_Kw
               =>
                  return 11;
               when others => return Impossible;
            end case;
         end Insert_Cost;
      begin
         for P in reverse Integer'Max (S, E - 6) .. E loop
            for T in Token loop
               if T not in Error | End_Of_Input | '@' | Box | Null_Kw
                 | Others_Kw
                 | Char_Literal .. String_Literal
                 and then Allows (Before (P), T, P)
               then
                  Try (P, 0, To_Tokens (T),
                       Cost => Insert_Cost (T, P)
                         + (if P = E then 0
                            elsif Tk (P).Is_First then 1
                            else E - P),
                       Message =>
                         (if T = Identifier then
                             "unexpected " & Quoted_Text (E)
                             & "; a name or an expression is missing"
                          elsif T in '+' .. '/' | '<' | '>' | '&' | '='
                            | Neq .. Leq | Power | And_Kw | Or_Kw | Xor_Kw
                            | Mod_Kw | Rem_Kw
                          then
                             "missing operator before " & Quoted_Text (P)
                          else "missing " & Quoted (T)),
                       Is_Sure => T /= Identifier,
                       Pos => (if T = Identifier then Tk (E).Pos
                               else Null_Source_Position));
               end if;
            end loop;
         end loop;

         if not Open.Is_Empty and then Open (1).Kind = Parentheses then
            if Tk (E).Is_First then
               Try (E, 0, (New_Tok (')'), New_Tok (';')), 5,
                    "missing "");""");
            end if;
            Try (E, 0, (New_Tok (')'), New_Tok (')')), 6, "missing ""))""");
         end if;
      end Try_Insertions;

      procedure Try_Replacements;
      --  One token that is wrong

      procedure Try_Replacements is
         function Replace_Cost (P : Positive; T : Token) return Natural;

         function Replace_Cost (P : Positive; T : Token) return Natural is
            K : constant Token := Kind (P);
            At_Line_End : constant Boolean := Tk (P + 1).Is_First;
         begin
            if K = Identifier and then T in Reserved_Word then
               declare
                  Word : constant String := Lower (Text_Of (P));
                  Right : constant String := Image (T);
               begin
                  if Is_Declared_Here (Tk (P).Str) then
                     return Impossible;
                  elsif PSC.Spelling.Is_Close (Word, Right) then
                     return
                       (if PSC.Spelling.Distance (Word, Right) = 1
                          and then Word'Length > 2
                        then 1 else 3);
                  elsif T = End_Kw and then Word'Length = 2
                    and then PSC.Spelling.Distance (Word, Right) = 1
                  then
                     return 2;
                  elsif Word'Length >= 4 and then Word'Length < Right'Length
                    and then Right (Right'First
                                    .. Right'First + Word'Length - 1) = Word
                  then
                     --  "func", "proc" or "const"
                     return 3;
                  end if;
                  return Impossible;
               end;
            elsif K in Reserved_Word and then T = Identifier then
               return (if K in End_Kw | Begin_Kw | Is_Kw then Impossible
                       elsif Is_Used_As_Name (K) then 1
                       elsif P > 1 and then Kind (P - 1) in Procedure_Kw
                         | Function_Kw | Type_Kw | Subtype_Kw | Package_Kw
                       then 3
                       elsif Kind (P + 1) = ':' then 3
                       else 9);
            elsif P > 1 and then Kind (P - 1) = End_Kw
              and then T in If_Kw | Loop_Kw | Case_Kw | Record_Kw | Select_Kw
              and then K in Reserved_Word
            then
               return
                 (if not Is_Same_Indent then 5
                  elsif K in For_Kw | While_Kw then 1
                  else 2);
            end if;

            if K in ',' .. '.' and then At_Line_End then
               return
                 (if T = ';' then 1
                  elsif K = ';' and then T = Is_Kw then 4
                  elsif K = ',' and then T = '.' then 4
                  elsif K = '.' and then T = ',' then 4
                  else Impossible);
            end if;

            return
              (case K is
                  when ';' =>
                     (case T is
                         when ':' => 4,
                         when ',' => 3,
                         when Is_Kw => (if Ends_Spec (P) then 2 else 9),
                         when others => Impossible),
                  when ':' =>
                     (case T is
                         when ';' => 3,
                         when Assign => 3,
                         when Refers_To | '=' => 4,
                         when Is_Kw => 5,
                         when others => Impossible),
                  when ',' =>
                     (case T is
                         when ';' => 3,
                         when '|' => 3,
                         when '.' => 4,
                         when others => Impossible),
                  when '.' =>
                     (case T is
                         when ';' => 3,
                         when ',' => 4,
                         when Dot_Dot => 3,
                         when others => Impossible),
                  when '=' =>
                     (case T is
                         when Assign => 2,
                         when Refers_To => 3,
                         when Is_Kw => 4,
                         when others => Impossible),
                  when Assign =>
                     (case T is
                         when '=' => 2,
                         when Refers_To => 3,
                         when Is_Kw => 4,
                         when others => Impossible),
                  when Refers_To =>
                     (case T is
                         when Geq => 3,
                         when Assign => 3,
                         when '=' => 4,
                         when Then_Kw => 4,
                         when others => Impossible),
                  when '|' => (if T = Or_Kw then 3 else Impossible),
                  when '&' => (if T = And_Kw then 5 else Impossible),
                  when ']' => (if T = ')' then 2 else Impossible),
                  when ')' => (if T = ']' then 2 else Impossible),
                  when Is_Kw =>
                     (case T is
                         when '=' => 5,
                         when ';' => 5,
                         when ':' | Assign => 5,
                         when Then_Kw | Loop_Kw => 5,
                         when others => Impossible),
                  when In_Kw => (if T = Of_Kw then 4 else Impossible),
                  when Of_Kw => (if T = In_Kw then 4 else Impossible),
                  when If_Kw => (if T = When_Kw then 3 else Impossible),
                  when When_Kw => (if T = If_Kw then 5 else Impossible),
                  when Do_Kw =>
                     (if T in Loop_Kw | Then_Kw | Is_Kw then 3
                      else Impossible),
                  when Then_Kw =>
                     (if T in Loop_Kw | Is_Kw then 3 else Impossible),
                  when Loop_Kw => (if T = Then_Kw then 3 else Impossible),
                  when Begin_Kw =>
                     (if T in Is_Kw | Then_Kw | Loop_Kw then 6
                      else Impossible),
                  when others => Impossible);
         end Replace_Cost;

         Cost : Natural;
      begin
         for P in reverse Integer'Max (1, E - 3) .. E loop
            if Kind (P) in Reserved_Word | Identifier | ',' .. '.'
              | ')' .. ']' | '|' .. '=' | Assign | Refers_To
            then
               for T in Token loop
                  if T in ',' .. Refers_To | Identifier .. Xor_Kw
                    and then T /= Kind (P)
                  then
                     Cost := Replace_Cost (P, T);
                     if Cost < Impossible and then Cost < Best_Cost
                       and then Allows (Before (P), T, P)
                     then
                        if T = Identifier then
                           Try (P, 1, (1 => (T, Tk (P).Text)),
                                Cost + 2 * (E - P),
                                (if Is_Used_As_Name (Kind (P)) then ""
                                 else "the reserved word " & Quoted_Text (P)
                                 & " cannot be used as a name"));
                        elsif Kind (P) = Identifier then
                           Try (P, 1, To_Tokens (T),
                                Cost + Integer'Max (0, E - P - 1),
                                Should_Be (P, P, To_Tokens (T)));
                        else
                           Try (P, 1, To_Tokens (T), Cost + 2 * (E - P),
                                Should_Be (P, P, To_Tokens (T)));
                        end if;
                     end if;
                  end if;
               end loop;
            end if;
         end loop;

         --  A subprogram of the wrong kind
         for P in reverse S .. E - 1 loop
            if Kind (P) = Procedure_Kw and then Kind (E) = Return_Kw then
               Try (P, 1, To_Tokens (Function_Kw), 3,
                    Should_Be (P, P, To_Tokens (Function_Kw)));
               exit;
            elsif Kind (P) = Function_Kw and then Kind (E) in Is_Kw | ';' then
               Try (P, 1, To_Tokens (Procedure_Kw), 7,
                    "missing ""return"" and the type of the result, "
                    & "or ""function"" should be ""procedure""",
                    Pos => End_Pos (E - 1));
               exit;
            end if;
         end loop;
      end Try_Replacements;

      procedure Try_Joins;
      --  Two tokens that should be something else

      procedure Try_Joins is

         procedure Join (P : Positive; Added : New_Token_Array);

         procedure Join (P : Positive; Added : New_Token_Array) is
         begin
            Try (P, 2, Added, 2, Should_Be (P, P + 1, Added));
         end Join;

         function Both (T1, T2 : Token) return New_Token_Array is
           (New_Tok (T1), New_Tok (T2));

         Second : Token;
      begin
         for P in Integer'Max (1, E - 1) .. E loop
            Second := Kind (P + 1);
            case Kind (P) is
               when ':' =>
                  if Second = '=' then
                     Join (P, To_Tokens (Assign));
                  end if;
               when '=' =>
                  case Second is
                     when '=' => Join (P, To_Tokens ('='));
                     when '>' => Join (P, To_Tokens (Refers_To));
                     when '<' => Join (P, To_Tokens (Leq));
                     when others => null;
                  end case;
               when '|' =>
                  if Second = '=' then
                     Join (P, To_Tokens (Neq));
                  elsif Second = '|' then
                     Join (P, Both (Or_Kw, Else_Kw));
                  end if;
               when '&' =>
                  if Second = '&' then
                     Join (P, Both (And_Kw, Then_Kw));
                  elsif Second = '=' then
                     Join (P, (New_Tok (Assign), New_Tok ('@'),
                               New_Tok ('&')));
                  end if;
               when '<' =>
                  if Second = '=' then
                     Join (P, To_Tokens (Leq));
                  elsif Second = '-' then
                     Join (P, To_Tokens (Assign));
                  elsif Second = '>' then
                     Join (P, To_Tokens (Box));
                  end if;
               when '>' =>
                  if Second = '=' then
                     Join (P, To_Tokens (Geq));
                  end if;
               when '.' =>
                  if Second = '.' then
                     Join (P, To_Tokens (Dot_Dot));
                  end if;
               when '*' | '+' | '-' | '/' =>
                  if Second = '=' then
                     Join (P, (New_Tok (Assign), New_Tok ('@'),
                               New_Tok (Kind (P))));
                     if Kind (P) = '/' then
                        Join (P, To_Tokens (Neq));
                     end if;
                  elsif Second = '*' and then Kind (P) = '*' then
                     Join (P, To_Tokens (Power));
                  elsif Second = '>' and then Kind (P) = '-' then
                     Join (P, To_Tokens (Refers_To));
                  end if;
               when others => null;
            end case;
         end loop;
      end Try_Joins;

      procedure Try_Deletions;
      --  One token too many

      procedure Try_Deletions is
      begin
         for P in reverse Integer'Max (1, E - 1) .. E loop
            if Kind (P) /= End_Of_Input then
               declare
                  Is_Repeated : constant Boolean :=
                    P > 1 and then Kind (P) = Kind (P - 1)
                    and then Tk (P).Str = Tk (P - 1).Str;
                  Is_Extra : constant Boolean :=
                    Is_Repeated or else Kind (P) in ';' | ')' | ',';
               begin
                  Try (P, 1, (1 .. 0 => <>),
                       Cost =>
                         (if Is_Repeated then 2
                          elsif Kind (P) = ';' and then P > 1
                            and then Kind (P - 1) in Then_Kw | Loop_Kw
                              | Else_Kw | Is_Kw | Begin_Kw | Do_Kw
                              | Record_Kw | Declare_Kw | Exception_Kw
                          then 2
                          elsif Is_Extra then 5
                          elsif Kind (P) in Reserved_Word then 10
                          elsif Kind (P) = Identifier then 8
                          else 10) + 5 * (E - P),
                       Message =>
                         (if Is_Extra then "extra " else "unexpected ")
                         & Quoted_Text (P));
               end;
            end if;
         end loop;
      end Try_Deletions;

      procedure Try_Closing;
      --  One or more constructs that are not ended

      procedure Try_Closing is

         procedure Close_At (P : Positive; Extra_Cost : Natural);

         procedure Close_At (P : Positive; Extra_Cost : Natural) is
            Here : constant Construct_Vectors.Vector :=
              (if P = Q then Open else Open_Constructs (Before (P)));
            Added : New_Token_Array (1 .. Max_Added);
            Num_Added : Natural := 0;
            Message : Unbounded_String;
            Cost : Natural;
         begin
            for I in 1 .. Integer'Min (8, Here.Last_Index) loop
               declare
                  Next : constant New_Token_Array := Closing (Here (I));
               begin
                  exit when Next'Length = 0
                    or else Num_Added + Next'Length > Max_Added;
                  Added (Num_Added + 1 .. Num_Added + Next'Length) := Next;
                  Num_Added := Num_Added + Next'Length;
                  if I > 1 then
                     Append (Message, ASCII.LF);
                  end if;
                  Append (Message, Not_Closed (Here (I)));
               end;
               Cost := 3 + I + Extra_Cost;
               if Kind (Q) = End_Kw and then Tk (Q).Is_First
                 and then I < Open.Last_Index
               then
                  --  The "end" should belong to the next one
                  Cost :=
                    (if Tk (Q).Indent = Tk (Open (I + 1).Start).Indent
                     then Cost - 2 else Cost + 2);
               end if;
               Try (P, 0, Added (1 .. Num_Added), Cost,
                    To_String (Message));
            end loop;
         end Close_At;

         Last : Positive := Q;
         P : Positive;
         Has_Dedent : Boolean := False;
      begin
         for C of Open loop
            exit when C.Kind = Parentheses;
            P := Dedent (C, Q);
            if P /= Q and then P /= Last then
               Has_Dedent := True;
               Close_At (P, 0);
            end if;
            Last := P;
         end loop;
         if Kind (Q) in End_Kw | End_Of_Input | Procedure_Kw
           | Function_Kw | Package_Kw | Type_Kw | Subtype_Kw | When_Kw
           | Else_Kw | Elsif_Kw | Exception_Kw | Private_Kw | Generic_Kw
           | Or_Kw | Task_Kw | Protected_Kw | With_Kw | Use_Kw | Entry_Kw
           | Overriding_Kw | Begin_Kw | Is_Kw | ':'
         then
            Close_At (Q, (if Has_Dedent then 2 else 0));
         end if;
      end Try_Closing;

      procedure Try_Units;
      --  A subprogram with ';' for "is", or with no "begin"

      procedure Try_Units is
         Num_Specs : Natural := 0;
         J : Natural;
      begin
         for I in reverse Integer'Max (1, E - 3000) .. E - 1 loop
            J := Spec_End (I);
            if J > 0 and then J < E - 1
              and then (not Tk (J + 1).Is_First
                        or else Tk (J + 1).Indent > Tk (I).Indent
                        or else (Kind (J + 1) = Begin_Kw
                                 and then Tk (J + 1).Indent = Tk (I).Indent)
                        or else Is_Misplaced)
            then
               Num_Specs := Num_Specs + 1;
               Try (J, 1, To_Tokens (Is_Kw), 2 + Num_Specs,
                    Should_Be (J, J, To_Tokens (Is_Kw)));
               exit when Num_Specs = 3;
            end if;
         end loop;

         --  A "begin" or "loop" that is missing before some lines that are
         --  indented further than an "end"
         declare
            procedure Try_Start (End_At : Positive);

            procedure Try_Start (End_At : Positive) is
               P : constant Natural := Deeper_Lines (End_At);
            begin
               if P > 1 and then Kind (P - 1) in ';' | Begin_Kw | Then_Kw
                 | Else_Kw | Loop_Kw | Refers_To | Do_Kw | Is_Kw
               then
                  if Kind (End_At + 1) = Loop_Kw then
                     Try (P, 0, To_Tokens (Loop_Kw), 4, "missing " & Quoted (Loop_Kw),
                          Pos => Tk (P).Pos);
                  elsif Kind (End_At + 1) in ';' | Identifier then
                     Try (P, 0, To_Tokens (Begin_Kw), 4, "missing " & Quoted (Begin_Kw),
                          Pos => Tk (P).Pos);
                  end if;
               end if;
            end Try_Start;
         begin
            if Kind (Q) = End_Kw then
               Try_Start (Q);
            end if;
            for I of reverse Odd_Ends loop
               if I < E and then I > E - 1000 then
                  Try_Start (I);
               end if;
            end loop;
         end;

         if S <= E and then not Is_Misplaced then
            declare
               Here : constant Construct_Vectors.Vector :=
                 Open_Constructs (Before (S));
               Is_Subprogram, Has_Begin : Boolean := False;
            begin
               if not Here.Is_Empty
                 and then Here (1).Kind in A_Declaration | A_Declare
               then
                  Is_Subprogram := Here (1).Kind = A_Declare
                    or else Is_Unit (Here (1), Is_Subprogram => True);
                  for I in E .. Tokens.Last_Index loop
                     if Tk (I).Is_First
                       and then Tk (I).Indent <= Tk (Here (1).Start).Indent
                     then
                        Has_Begin := Kind (I) = Begin_Kw
                          and then Tk (I).Indent
                                     = Tk (Here (1).Start).Indent;
                        exit when Kind (I) in End_Kw | Begin_Kw;
                     end if;
                  end loop;
                  if Kind (S) = End_Kw then
                     if Is_Subprogram then
                        Try (S, 0, (New_Tok (Begin_Kw), New_Tok (Null_Kw),
                                    New_Tok (';')), 4,
                             "missing ""begin"" and statements");
                     end if;
                  elsif Has_Begin then
                     J := S;
                     while Kind (J) not in ';' | End_Of_Input loop
                        J := J + 1;
                     end loop;
                     if J >= E and then Allows (Before (S), Pragma_Kw, S)
                       and then Kind (S) in Identifier | Return_Kw
                         | Exit_Kw | Raise_Kw | Null_Kw | Goto_Kw
                       and then Kind (S + 1) not in ':' | ','
                         | Identifier
                     then
                        Try (S, J - S + 1, (1 .. 0 => <>), 7,
                             "a statement is not allowed here; "
                             & "it should be after ""begin""",
                             Is_Sure => False);
                     end if;
                  else
                     Try (S, 0, To_Tokens (Begin_Kw),
                          (if Is_Subprogram then 3 else 8),
                          "missing " & Quoted (Begin_Kw), Pos => Tk (S).Pos);
                  end if;
               end if;
            end;
         end if;

         --  A declaration among statements
         for Q in Integer'Max (Tokens.First_Index, E - 2) .. E loop
            if Kind (Q) = Identifier
              and then (Q = Tokens.First_Index
                        or else Kind (Q - 1) in ';' | Begin_Kw | Then_Kw
                          | Else_Kw | Loop_Kw | Do_Kw | Refers_To)
              and then Allows (Before (Q), Null_Kw, Q)
              and then not Allows (Before (Q), Type_Kw, Q)
            then
               J := Q + 1;
               while Kind (J) = ',' and then Kind (J + 1) = Identifier loop
                  J := J + 2;
               end loop;
               if Kind (J) = ':'
                 and then Kind (J + 1) in Identifier | Constant_Kw
                   | Aliased_Kw | Array_Kw | Access_Kw | Not_Kw
               then
                  while Kind (J) not in ';' | End_Of_Input loop
                     J := J + 1;
                  end loop;
                  Try (Q, J - Q + 1, (1 .. 0 => <>), 1,
                       "a declaration is not allowed here; it should be "
                       & "before ""begin"", or in a block with ""declare""",
                       Is_Sure => False);
               end if;
            end if;
         end loop;
      end Try_Units;

      procedure Try_Others;

      procedure Try_Others is
         J : Positive;
      begin
         --  "else if" without its own "end if;".  The "end if;" of the outer
         --  one is missing in that case.
         for C of Open loop
            if C.Kind = An_If then
               for I in reverse C.Start + 1 .. Q - 1 loop
                  if Kind (I) = If_Kw and then Kind (I - 1) = Else_Kw
                    and then not Tk (I).Is_First
                    and then Tk (I).Indent = Tk (C.Start).Indent
                  then
                     Try (I - 1, 2, To_Tokens (Elsif_Kw), 1,
                          """else if"" should be ""elsif"", "
                          & "or there is an ""end if;"" missing");
                     exit;
                  end if;
               end loop;
               exit;
            end if;
         end loop;

         --  No statements
         if Kind (E) in End_Kw | Else_Kw | Elsif_Kw | When_Kw | Exception_Kw
           | Or_Kw | Then_Kw | End_Of_Input and then not Is_Misplaced
         then
            Try (E, 0, (New_Tok (Null_Kw), New_Tok (';')), 3,
                 "missing statement; use ""null;"" if there is nothing "
                 & "to do", Pos => Tk (E).Pos);
         end if;

         --  One "end" too many
         if Kind (Q) = End_Kw then
            J := Q;
            while Kind (J) not in ';' | End_Of_Input and then J < Q + 9 loop
               J := J + 1;
            end loop;
            if Kind (J) = ';' then
               declare
                  Dropped : New_Token_Array (Q .. J);
               begin
                  for I in Q .. J loop
                     Dropped (I) := (Kind (I), Tk (I).Text);
                  end loop;
                  Try (Q, J - Q + 1, (1 .. 0 => <>),
                       (if Open.Is_Empty then 5 else 7),
                       "extra " & Quoted (Image (Dropped)));
               end;
            end if;
         end if;
      end Try_Others;

      Used_As_Name : Token := Error;
   begin
      Best := (others => <>);
      Found := False;

      if Is_Joined_Word (E) then
         declare
            Word : constant String := Lower (Text_Of (E));
            Added : New_Token_Array := (New_Tok (End_Kw), New_Tok (If_Kw));
         begin
            for T in Reserved_Word loop
               if Image (T) = Word (Word'First + 3 .. Word'Last) then
                  Added (2) := New_Tok (T);
               end if;
            end loop;
            Best.From := E;
            Best.Drop := 1;
            Best.Num_Added := (if Word'Length <= 4 then 1 else 2);
            Best.Added (1 .. 2) := Added;
            Best.Message :=
              +Should_Be (E, E, Added (1 .. Best.Num_Added));
            Best.Pos := Tk (E).Pos;
            Found := True;
            return;
         end;
      end if;

      if Lacks_Is (E) then
         Try (E, 0, To_Tokens (Is_Kw), 1, "missing " & Quoted (Is_Kw));
         if Found then
            return;
         end if;
      end if;

      --  If two repairs have the same cost, the first one is used
      if not Is_Misplaced then
         Try_Replacements;
         Try_Joins;
         Try_Deletions;
         Try_Insertions;
      end if;
      Try_Others;
      Try_Units;
      Try_Closing;

      if Found and then Best.Num_Added = 1 and then Best.Drop = 1
        and then Best.Added (1).Kind = Identifier
      then
         --  Mention each word only once
         Used_As_Name := Kind (Best.From);
         Is_Used_As_Name (Used_As_Name) := True;
      end if;
   end Find_Repair;

   -------------
   -- Give_Up --
   -------------

   function Expected (E : Positive) return String;
   --  Describe the tokens that are allowed instead of E.  Return an empty
   --  string if there are too many.

   function Expected (E : Positive) return String is
      Is_Allowed : array (Token) of Boolean := (others => False);
      Result : Unbounded_String;
      Count : Natural := 0;
      Num_Listed : Natural := 0;
   begin
      for T in Token loop
         if T /= Error then
            Is_Allowed (T) := Allows (Before (E), T, E);
         end if;
      end loop;

      if Is_Allowed (While_Kw) then
         return "a statement was expected";
      elsif Is_Allowed (Subtype_Kw) then
         return "a declaration was expected";
      elsif Is_Allowed (Integer_Literal) then
         return "an expression was expected";
      elsif Is_Allowed (Separate_Kw) and then Is_Allowed (Generic_Kw) then
         return "a library unit was expected";
      end if;

      if Is_Allowed ('.') then
         --  A name could go on, but that is not worth saying
         Is_Allowed ('.') := False;
         Is_Allowed (Prime) := False;
         Is_Allowed ('(') := False;
      end if;
      if Is_Allowed ('&') then
         --  An expression could go on
         Is_Allowed ('+' .. '/') := (others => False);
         Is_Allowed ('<' .. '>') := (others => False);
         Is_Allowed ('&' .. '=') := (others => False);
         Is_Allowed (Neq .. Leq) := (others => False);
         for T of New_Token_Array'
           (New_Tok (Power), New_Tok (And_Kw), New_Tok (Or_Kw),
            New_Tok (Xor_Kw), New_Tok (Mod_Kw), New_Tok (Rem_Kw),
            New_Tok (In_Kw), New_Tok (Not_Kw))
         loop
            Is_Allowed (T.Kind) := False;
         end loop;
      end if;

      for T in Token loop
         if Is_Allowed (T) then
            Count := Count + 1;
         end if;
      end loop;
      if Count not in 1 .. 4 then
         return "";
      end if;
      for T in Token loop
         if Is_Allowed (T) then
            Num_Listed := Num_Listed + 1;
            if Num_Listed > 1 then
               Append (Result, (if Num_Listed = Count then " or " else ", "));
            end if;
            Append
              (Result, (if T = Identifier then "a name" else Quoted (T)));
         end if;
      end loop;
      return To_String (Result) & " was expected";
   end Expected;

   procedure Give_Up (E : Positive; Best : out Repair; Found : out Boolean) is
      N : Node_Id := Before (E);
      S : Positive := E;
      Message : constant String := "unexpected " & Quoted_Text (E)
        & (if Expected (E) = "" then "" else "; " & Expected (E));

      procedure Try
        (From : Positive; Drop : Natural; Added : New_Token_Array);

      procedure Try
        (From : Positive; Drop : Natural; Added : New_Token_Array)
      is
         R : Repair;
      begin
         R.From := From;
         R.Drop := Drop;
         R.Num_Added := Added'Length;
         R.Added (1 .. Added'Length) := Added;
         R.Is_Sure := False;
         R.Message := +Message;
         R.Pos := Tk (E).Pos;
         if Reach (R, E) >= Integer'Min
           (3, Tokens.Last_Index - Integer'Max (E, From + Drop) + 1)
         then
            Best := R;
            Found := True;
         end if;
      end Try;
   begin
      Best := (others => <>);
      Found := False;

      --  In a condition, replace all of it
      for I in reverse Integer'Max (1, E - 100) .. E loop
         if Kind (I) in If_Kw | Elsif_Kw | While_Kw | Case_Kw
           and then Kind (I - 1) /= End_Kw
         then
            for J in E .. Tokens.Last_Index loop
               if Kind (J) in Then_Kw | Loop_Kw | Is_Kw then
                  if I < E and then I < Before.Last_Index then
                     Try (I + 1, J - I - 1, To_Tokens (Identifier));
                     if Found then
                        return;
                     end if;
                  end if;
                  exit;
               end if;
               exit when Kind (J) = ';';
            end loop;
            exit;
         end if;
         exit when Kind (I) = ';';
      end loop;

      --  Find where an error is allowed
      loop
         if Action (Nodes (N).State, Token'Pos (Error)) >= 0 then
            for R in E .. Tokens.Last_Index loop
               if (R > E or else S < E)
                 and then
                   (Kind (R) = End_Of_Input
                    or else (R > 1 and then Kind (R - 1) = ';'
                             and then R > E)
                    or else (Tk (R).Is_First
                             and then Tk (R).Indent <= Tk (S).Indent))
               then
                  Try (S, R - S, (New_Tok (Error), New_Tok (';')));
                  if Found then
                     return;
                  end if;
               end if;
            end loop;
         end if;
         exit when N = Root;
         if Nodes (N).First <= Nodes (N).Last then
            S := Nodes (N).First;
         end if;
         N := Nodes (N).Parent;
      end loop;
   end Give_Up;

   ----------------
   -- Repair_All --
   ----------------

   procedure Repair_All is
      I : Positive := 1;
      N, Next : Node_Id;
      Best : Repair;
      Found : Boolean;
      Misplaced : Boolean;
      Num_Errors : Natural := 0;

      procedure Make (R : Repair);
      --  Make the repair in Tokens, report it, and set I and N to go on

      procedure Make (R : Repair) is
         Info : Token_Info;
         First : Positive := 1;
         Message : constant String := To_String (R.Message);
      begin
         for K in Message'Range loop
            if Message (K) = ASCII.LF then
               Report (Message (First .. K - 1), R.Pos);
               First := K + 1;
            end if;
         end loop;
         if Message'Length > 0 then
            Report (Message (First .. Message'Last), R.Pos);
         end if;

         for K in 1 .. R.Num_Added loop
            if K <= R.Drop then
               --  Keep the position
               Info := Tokens (R.From + K - 1);
            else
               Info := (Pos => End_Pos (R.From + K - 2),
                        Indent => Tokens (R.From).Indent, others => <>);
            end if;
            Info.Kind := R.Added (K).Kind;
            Info.Text := R.Added (K).Text;
            Info.Str := Info.Text;
            if K <= R.Drop then
               Tokens.Replace_Element (R.From + K - 1, Info);
            else
               Tokens.Insert (R.From + K - 1, Info);
            end if;
         end loop;
         if R.Drop > R.Num_Added then
            Tokens.Delete
              (R.From + R.Num_Added,
               Ada.Containers.Count_Type (R.Drop - R.Num_Added));
         end if;
         for C of Context loop
            if C.Before > R.From then
               C.Before := Integer'Max
                 (R.From, C.Before + R.Num_Added - R.Drop);
            end if;
         end loop;
         if not R.Is_Sure then
            PSC.Messages.Number_Of_Unrepaired_Errors :=
              PSC.Messages.Number_Of_Unrepaired_Errors + 1;
         end if;
         I := R.From;
         while not Odd_Ends.Is_Empty and then Odd_Ends.Last_Element >= I loop
            Odd_Ends.Delete_Last;
         end loop;
         N := Before (I);
         Before.Set_Length (Ada.Containers.Count_Type (I));
      end Make;

   begin
      Is_Repairing := True;
      Num_Nodes := 0;
      Push ((No_Node, 0, 0, 0, 0));
      Before.Clear;
      Odd_Ends.Clear;
      N := Root;
      loop
         if Before.Last_Index < I then
            Before.Append (N);
         end if;

         Misplaced := Kind (I) = End_Kw and then End_Is_Misplaced (N, I);
         Next :=
           (if Misplaced or else Is_Joined_Word (I) or else Lacks_Is (I)
            then No_Node
            else Advance (N, Kind (I), I));
         if Next /= No_Node then
            exit when Kind (I) = End_Of_Input;
            if Kind (I) = End_Kw then
               declare
                  Open : constant Construct_Vectors.Vector :=
                    Open_Constructs (N);
               begin
                  if not Open.Is_Empty
                    and then Open (1).Kind in A_Body | A_Block
                    and then Tk (I).Indent /= Tk (Open (1).Start).Indent
                  then
                     Odd_Ends.Append (I);
                  end if;
               end;
            end if;
            N := Next;
            I := I + 1;
         else
            Num_Errors := Num_Errors + 1;
            Find_Repair (I, Best, Found);
            if not Found and then Misplaced then
               --  The parser will complain about the name
               declare
                  Info : Token_Info := Tokens (I);
               begin
                  Info.Is_Accepted := True;
                  Tokens.Replace_Element (I, Info);
               end;
            else
               if not Found then
                  Give_Up (I, Best, Found);
               end if;
               if Found and then Num_Errors <= Max_Errors then
                  Make (Best);
               else
                  Report ("unexpected " & Quoted_Text (I)
                          & "; skipping the rest of the file", Tk (I).Pos);
                  PSC.Messages.Number_Of_Unrepaired_Errors :=
                    PSC.Messages.Number_Of_Unrepaired_Errors + 1;
                  declare
                     Info : Token_Info := Tokens (I);
                  begin
                     Info.Kind := End_Of_Input;
                     Tokens.Replace_Element (I, Info);
                  end;
                  Tokens.Set_Length (Ada.Containers.Count_Type (I));
                  exit;
               end if;
            end if;
         end if;
      end loop;
      Is_Repairing := False;
      Show_Reports;
   end Repair_All;

   --------------
   -- Read_All --
   --------------

   procedure Read_All is
      Info : Token_Info;
      Last_Pos : Source_Position := Null_Source_Position;
      Indent : Natural := 0;
      T : Token;

      procedure Add_String;
      --  Add a string.  If it is not terminated, guess where it was meant
      --  to end.

      procedure Add_String is
         Text : constant String := PSC.Strings.To_String (Info.Text);
         Last : Natural := Text'Last - 1;
      begin
         if Text (Text'Last) = '"' or else Text (Text'First) = '%' then
            Tokens.Append (Info);
            return;
         end if;
         while Last > Text'First and then Text (Last) in ')' | ';' | ' ' loop
            Last := Last - 1;
         end loop;
         Info.Text :=
           PSC.Strings.String_Lookup (Text (Text'First .. Last) & '"');
         Info.Str := Info.Text;
         Info.Length := Last - Text'First + 1;
         Tokens.Append (Info);
         Info.Is_First := False;
         for C of Text (Last + 1 .. Text'Last) loop
            Info.Pos.Col := Tokens.Last_Element.Pos.Col
              + Column_Number (Tokens.Last_Element.Length);
            Info.Length := 1;
            if C in ')' | ';' then
               Info.Kind := (if C = ')' then ')' else ';');
               Info.Text := PSC.Strings.String_Lookup ((1 => C));
               Info.Str := Info.Text;
               Tokens.Append (Info);
            end if;
         end loop;
      end Add_String;
   begin
      loop
         T := Ada_Strict_Lex.YYLex;
         if T = End_Of_Input then
            Info := (Kind => T, Pos => PSC.Syntax.Cur_Source_Pos,
                     Is_First => True, others => <>);
            Tokens.Append (Info);
            exit;
         end if;
         Info.Kind := T;
         Info.Str := YYLVal.Str;
         Info.Text := PSC.Strings.String_Lookup (Ada_Strict_Lex_DFA.YYText);
         Info.Pos := YYLVal.Source_Pos;
         Info.Length := Ada_Strict_Lex_DFA.YYLength;
         Info.Is_First := Info.Pos.File /= Last_Pos.File
           or else Info.Pos.Line /= Last_Pos.Line;
         if Info.Is_First then
            Indent := Integer'Max
              (1, (if PSC.Syntax.Col_Count = 0 then Integer (Info.Pos.Col)
                   else PSC.Syntax.Col_Count - Info.Length + 1));
         end if;
         Info.Indent := Indent;
         Last_Pos := Info.Pos;
         if T = String_Literal then
            Add_String;
         else
            Tokens.Append (Info);
         end if;
      end loop;
   end Read_All;

   -------------- Visible subprograms --------------

   procedure Init is
   begin
      Tokens.Clear;
      Context.Clear;
      Next_Index := 1;
      Next_Context := 1;
      Is_Read := False;
      Is_Trying := False;
      Is_Used_As_Name := (others => False);
   end Init;

   procedure Note_Subunit_Context (Name : String; Is_Use : Boolean) is
   begin
      Context.Append
        ((Tokens.Last_Index + 1, +Name, Is_Use, PSC.Syntax.Cur_Source_Pos));
   end Note_Subunit_Context;

   function YYLex return Token is
      Info : Token_Info;
   begin
      if not Is_Read then
         Is_Read := True;
         Read_All;
         Repair_All;
      end if;

      Info := Tk (Next_Index);

      --  Other code uses this as the current position
      if Info.Pos /= Null_Source_Position then
         PSC.Syntax.Cur_File := PSC.Strings.To_U_String (Info.Pos.File);
         PSC.Syntax.Lines := Natural (Info.Pos.Line);
         PSC.Syntax.Char_Count := Integer'Max
           (0, Integer (Info.Pos.Col) + Info.Length - 1);
         PSC.Syntax.Col_Count := PSC.Syntax.Char_Count;
      end if;

      while Next_Context <= Context.Last_Index
        and then Context (Next_Context).Before <= Next_Index
      loop
         Ada_Strict_Parser.Note_Subunit_Context
           (To_String (Context (Next_Context).Name),
            Context (Next_Context).Is_Use, Context (Next_Context).Pos,
            After => (if Next_Index > 1 then Tk (Next_Index - 1).Pos
                      else Null_Source_Position));
         Next_Context := Next_Context + 1;
      end loop;

      if Info.Kind /= End_Of_Input then
         YYLVal := (One_Token, Info.Pos, Info.Str);
         Next_Index := Next_Index + 1;
      end if;
      return Info.Kind;
   end YYLex;

end Ada_Strict_Recovery;
