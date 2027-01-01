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

--  Lexer for strict Ada (.ads, .adb, and the ACATS suffixes).  Unlike the
--  Ada202x lexer, it gives no meaning to layout, and takes reserved words
--  and identifiers in any case.  Process it with "aflex -i -s".

--  These start states determine whether an apostrophe is interpreted
--  as a "tick" (aka "prime") or as the start of a character literal.
--  ATTR means that there was a tick, so "delta" and "digits" are attributes.
%START TICK CHARLIT ATTR

STRING_LITERAL  (\"([^\"\n]|\"\")*[\"\n])

CHAR_LITERAL    (\'.\')

IDENTIFIER      [a-z][_a-z0-9]*
BAD_IDENTIFIER  [a-z][_a-z0-9]*([?#]|\$[_a-z0-9])[_a-z0-9?#]*

  -- The following are used to match all numeric literals.
  -- Note that double underscores are rejected.
DIGIT_SEQUENCE  [0-9]([_]?[0-9])*
HEX_SEQUENCE    [0-9a-f]([_]?[0-9a-f])*
EXPONENT        [e][-+]?{DIGIT_SEQUENCE}

%%

  -- Reserved words.  "all" can be followed by a tick, as in X.all'First,
  -- and so can the attributes Delta and Digits, as in T'Digits'Image.
"abort"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ABORT_kw; }
"abs"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ABS_kw; }
"abstract"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ABSTRACT_kw; }
"accept"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ACCEPT_kw; }
"access"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ACCESS_kw; }
"aliased"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ALIASED_kw; }
"all"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return ALL_kw; }
"and"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return AND_kw; }
"array"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ARRAY_kw; }
"at"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return AT_kw; }
"begin"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return BEGIN_kw; }
"body"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return BODY_kw; }
"case"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return CASE_kw; }
"constant"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return CONSTANT_kw; }
"declare"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DECLARE_kw; }
"delay"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DELAY_kw; }
<ATTR>"delta"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return DELTA_kw; }
"delta"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DELTA_kw; }
<ATTR>"digits"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return DIGITS_kw; }
"digits"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DIGITS_kw; }
"do"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DO_kw; }
"else"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ELSE_kw; }
"elsif"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ELSIF_kw; }
"end"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return END_kw; }
"entry"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ENTRY_kw; }
"exception"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return EXCEPTION_kw; }
"exit"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return EXIT_kw; }
"for"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return FOR_kw; }
"function"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return FUNCTION_kw; }
"generic"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return GENERIC_kw; }
"goto"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return GOTO_kw; }
"if"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return IF_kw; }
"in"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return IN_kw; }
"interface"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return INTERFACE_kw; }
"is"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return IS_kw; }
"limited"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return LIMITED_kw; }
"loop"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return LOOP_kw; }
"mod"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return MOD_kw; }
"new"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return NEW_kw; }
"not"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return NOT_kw; }
"null"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return NULL_kw; }
"of"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return OF_kw; }
"or"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return OR_kw; }
"others"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return OTHERS_kw; }
"out"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return OUT_kw; }
"overriding"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return OVERRIDING_kw; }
"package"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PACKAGE_kw; }
"parallel"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PARALLEL_kw; }
"pragma"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PRAGMA_kw; }
"private"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PRIVATE_kw; }
"procedure"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PROCEDURE_kw; }
"protected"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return PROTECTED_kw; }
"raise"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RAISE_kw; }
"range"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RANGE_kw; }
"record"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RECORD_kw; }
"rem"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return REM_kw; }
"renames"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RENAMES_kw; }
"requeue"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return REQUEUE_kw; }
"return"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RETURN_kw; }
"reverse"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return REVERSE_kw; }
"select"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return SELECT_kw; }
"separate"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return SEPARATE_kw; }
"some"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return SOME_kw; }
"subtype"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return SUBTYPE_kw; }
"synchronized"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return SYNCHRONIZED_kw; }
"tagged"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return TAGGED_kw; }
"task"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return TASK_kw; }
"terminate"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return TERMINATE_kw; }
"then"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return THEN_kw; }
"type"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return TYPE_kw; }
"until"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return UNTIL_kw; }
"use"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return USE_kw; }
"when"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return WHEN_kw; }
"while"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return WHILE_kw; }
"with"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return WITH_kw; }
"xor"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return XOR_kw; }

  -- Compound delimiters
"/="  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return NEQ; }
">="  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return GEQ; }
"<="  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return LEQ; }
"=>"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return REFERS_TO; }
"<<"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return LLABEL; }
">>"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return RLABEL; }
"**"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return POWER; }
":="  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ASSIGN; }
"<>"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return BOX; }
".."  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return DOT_DOT; }

  -- Single-character delimiters
<TICK>\'  { ECHO_L; ENTER (ATTR); yylval := Create_Token; return PRIME; }
"("  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('('); }
"["  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('['); }
"<"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('<'); }
">"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('>'); }
"*"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('*'); }
"+"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('+'); }
","  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return (','); }
"-"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('-'); }
"."  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('.'); }
"/"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('/'); }
":"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return (':'); }
";"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return (';'); }
"|"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('|'); }
"&"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('&'); }
"="  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('='); }
")"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return (')'); }
"]"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return (']'); }
"@"  { ECHO_L; ENTER (TICK); yylval := Create_Token; return ('@'); }

{BAD_IDENTIFIER}  {
        ECHO_L; ENTER (TICK);
        yylval := Create_Token;
        yyerror ("illegal character in an identifier", At_Token => yylval);
        return Identifier;
}

{IDENTIFIER}  {
        ECHO_L; ENTER (TICK);
        declare
           Tok : constant String := yytext;
        begin
           --  Case does not matter: use the first spelling seen
           yylval := Create_Token (Tok);
           yylval.Str := Canonical_Spelling (Tok);
           if Tok (Tok'Last) = '_'
             or else Ada.Strings.Fixed.Index (Tok, "__") > 0
           then
              yyerror ("misplaced underline in identifier",
                At_Token => yylval);
           end if;
           return Identifier;
        end;
}

  -- Numeric literals

{DIGIT_SEQUENCE}{EXPONENT}?  { ECHO_L; ENTER (CHARLIT); yylval := Create_Number; return Integer_Literal; }
{DIGIT_SEQUENCE}[.]{DIGIT_SEQUENCE}{EXPONENT}?  { ECHO_L; ENTER (CHARLIT); yylval := Create_Number; return Real_Literal; }
{DIGIT_SEQUENCE}[#]{HEX_SEQUENCE}[#]{EXPONENT}?  { ECHO_L; ENTER (CHARLIT); yylval := Create_Number; return Integer_Literal; }
{DIGIT_SEQUENCE}[#]{HEX_SEQUENCE}[.]{HEX_SEQUENCE}[#]{EXPONENT}?  { ECHO_L; ENTER (CHARLIT); yylval := Create_Number; return Real_Literal; }

  -- Replacements for the characters '#', '"' and '|' (RM J.2)

{DIGIT_SEQUENCE}[:]{HEX_SEQUENCE}[:]{EXPONENT}?  {
        ECHO_L; ENTER (CHARLIT);
        yylval := Create_Number (Replace (yytext, ':', '#'));
        return Integer_Literal;
}

{DIGIT_SEQUENCE}[:]{HEX_SEQUENCE}[.]{HEX_SEQUENCE}[:]{EXPONENT}?  {
        ECHO_L; ENTER (CHARLIT);
        yylval := Create_Number (Replace (yytext, ':', '#'));
        return Real_Literal;
}

[%]([^%"\n]|[%][%])*[%]  {
        ECHO_L; ENTER (TICK);
        --  TBD: "%%" should stand for one "%"
        declare
           Tok : String := yytext;
        begin
           Tok (Tok'First) := '"';
           Tok (Tok'Last) := '"';
           yylval := Create_Token (Tok);
        end;
        return String_Literal;
}

"!"  { ECHO_L; ENTER (CHARLIT); yylval := Create_Token; return ('|'); }

<CHARLIT>{CHAR_LITERAL}  {
        ECHO_L; ENTER (TICK);
        Check_Characters (yytext);
        yylval := Create_Token;
        return Char_Literal;
}

{STRING_LITERAL}  {
        declare
           Tok : constant String := yytext;
        begin
           ECHO_L (Tok); ENTER (TICK);
           Check_Characters (Tok);
           yylval := Create_Token (Tok);
           if Tok (Tok'Last) = ASCII.LF then
              yyerror ("unterminated string", At_Token => yylval);
              Display_Linenum;
           end if;
           return String_Literal;
        end;
}

"--".*  { ECHO_L; }

  -- Put in by Ada_Strict_Subunits
"$$"[0-9]+"$$"  {
        case Ada_Strict_Subunits.Kind_Of (yytext) is
           when Ada_Strict_Subunits.Position_Marker =>
              Ada_Strict_Subunits.Set_Position (yytext);
           when Ada_Strict_Subunits.With_Marker =>
              Ada_Strict_Recovery.Note_Subunit_Context
                (Ada_Strict_Subunits.Name_Of (yytext), Is_Use => False);
           when Ada_Strict_Subunits.Use_Marker =>
              Ada_Strict_Recovery.Note_Subunit_Context
                (Ada_Strict_Subunits.Name_Of (yytext), Is_Use => True);
        end case;
}

[ \r\t\f]+  { ECHO_L; }

[\n]  {
        if Echo_Input then
           Text_IO.New_Line;
        end if;
        Display_Linenum;
}

.  {
        declare
           Tok : constant String := yytext;
        begin
           ECHO_L (Tok);
           --  A line tabulation counts as a space, and Control-Z (at the
           --  end of some old files) is ignored
           if Tok (Tok'First) /= ASCII.VT
             and then Tok (Tok'First) /= ASCII.SUB
             and then not
               --  UTF-8 byte order mark at the start of the file
               (Lines = 1 and then Char_Count <= 3
                 and then Character'Pos (Tok (Tok'First)) in
                   16#EF# | 16#BB# | 16#BF#)
           then
              yylval := Create_Token (Tok);
              yyerror ("lexical error: '" & Tok & "'", At_Token => yylval);
              PSC.Messages.Number_Of_Unrepaired_Errors :=
                PSC.Messages.Number_Of_Unrepaired_Errors + 1;
           end if;
        end;
}

%%

with PSC.Literal_Texts;
with PSC.Messages;
with Ada_Strict_Tokens;
use  Ada_Strict_Tokens;
with Ada_Strict_Parser;
with Ada_Strict_Recovery;
with Ada_Strict_Subunits;
use  Ada_Strict_Parser;
with PSC.Source_Positions;
use  PSC.Source_Positions;
with PSC.Strings;
use  PSC.Strings;
with PSC.Syntax;
use  PSC.Syntax;
with Text_IO;
with Ada.Strings.Fixed;

package Ada_Strict_Lex is

   procedure Init;
   --  Called before each source file

   procedure ECHO_L (YYT : String := yytext);
   --  Bump Char_Count and Col_Count, and echo if Echo_Input is True

   function Create_Token (Text : String := yytext) return YYSType;
   --  Return a token for the parser, positioned at the start of Text

   function Create_Number (Text : String := yytext) return YYSType;
   --  Return a token for the numeric literal Text, in a form that A2X can
   --  handle, and remember the text in the source

   function Replace (S : String; From, To : Character) return String;
   --  Return S with each From changed to To

   function Trim_Zeros (S : String) return String;
   --  Return the numeric literal S in a form that A2X can handle: without
   --  extra leading zeros, and without an exponent if it is an integer.

   function yylex return Token;

end Ada_Strict_Lex;

package body Ada_Strict_Lex is

   procedure Init is
   begin
      Ada_Strict_Recovery.Init;
      Ada_Strict_Parser.Init;
   end Init;

   procedure ECHO_L (YYT : String := yytext) is
   begin
      Echo_Token (YYT);
   end ECHO_L;

   function Create_Token (Text : String := yytext) return YYSType is
      Src_Pos : Source_Position := Cur_Source_Pos;
   begin
      Src_Pos.Col := Column_Number'Max (1, Src_Pos.Col - yytext'Length + 1);
      return (One_Token, Src_Pos, String_Lookup (Text));
   end Create_Token;

   function Create_Number (Text : String := yytext) return YYSType is
      Trimmed : constant String := Trim_Zeros (Text);
      Result : constant YYSType := Create_Token (Trimmed);
   begin
      PSC.Literal_Texts.Note_Text
        (Result.Source_Pos, Changed => Trimmed, Original => yytext);
      return Result;
   end Create_Number;

   procedure Check_Literal (S : String) is
   --  Check the base, the digits and the exponent of a numeric literal
      First : constant Natural := Ada.Strings.Fixed.Index (S, "#");
      Last  : constant Natural := Ada.Strings.Fixed.Index
        (S, "#", Going => Ada.Strings.Backward);
      Is_Real : constant Boolean := Ada.Strings.Fixed.Index (S, ".") > 0;
      Base : Natural := 0;
   begin
      if First > 0 then
         for C of S (S'First .. First - 1) loop
            if C /= '_' and then Base < 1000 then
               Base := Base * 10 + Character'Pos (C) - Character'Pos ('0');
            end if;
         end loop;
         if Base not in 2 .. 16 then
            yyerror ("the base must be in the range 2 to 16");
            return;
         end if;
         for C of S (First + 1 .. Last - 1) loop
            if (case C is
                  when '0' .. '9' => Character'Pos (C) - Character'Pos ('0'),
                  when 'a' .. 'f' => Character'Pos (C) - Character'Pos ('a') + 10,
                  when 'A' .. 'F' => Character'Pos (C) - Character'Pos ('A') + 10,
                  when others => 0) >= Base
            then
               yyerror ("digit too large for the base");
               return;
            end if;
         end loop;
      end if;
      if not Is_Real then
         for I in Natural'Max (Last, S'First) .. S'Last - 1 loop
            if S (I) in 'e' | 'E' and then S (I + 1) = '-' then
               yyerror ("negative exponent in an integer literal");
            end if;
         end loop;
      end if;
   end Check_Literal;

   procedure Check_Characters (S : String) is
   --  Check for control characters in a character or string literal
   begin
      if (for some C of S =>
            C not in ' ' .. '~' and then Character'Pos (C) < 128
            and then C /= ASCII.LF)
      then
         yyerror ("control character in a literal");
      end if;
   end Check_Characters;

   function Trim_Zeros (S : String) return String is
      Is_Based : Boolean := False;
      Start : Positive := S'First;

      function Skip_Zeros (From : Positive) return Positive is
      --  Return the index of the first significant digit
         Result : Positive := From;
      begin
         while Result < S'Last and then S (Result) in '0' | '_'
           and then S (Result + 1) in '0' .. '9' | '_'
         loop
            Result := Result + 1;
         end loop;
         return Result;
      end Skip_Zeros;
   begin
      Check_Literal (S);
      Start := Skip_Zeros (S'First);
      for I in Start .. S'Last loop
         if S (I) = '#' then
            Is_Based := not Is_Based;
         elsif S (I) in 'e' | 'E' and then not Is_Based then
            declare
               Digit : constant Positive :=
                 (if S (I + 1) in '+' | '-' then I + 2 else I + 1);
            begin
               if S (I + 1) /= '-'
                 and then (for all C of S => C /= '.')
                 and then S'Last - Skip_Zeros (Digit) < 4
               then
                  --  A2X has no exponents in integer literals.  Put the zeros
                  --  at the end of the number, before the '#' if it is based.
                  declare
                     Zeros : constant String
                       (1 .. Natural'Value (S (Skip_Zeros (Digit) .. S'Last)))
                         := (others => '0');
                  begin
                     return
                       (if S (I - 1) = '#'
                        then S (Start .. I - 2) & Zeros & '#'
                        else S (Start .. I - 1) & Zeros);
                  end;
               end if;
               return S (Start .. Digit - 1) & S (Skip_Zeros (Digit) .. S'Last);
            end;
         end if;
      end loop;
      return S (Start .. S'Last);
   end Trim_Zeros;

   function Replace (S : String; From, To : Character) return String is
      Result : String := S;
   begin
      for C of Result loop
         if C = From then
            C := To;
         end if;
      end loop;
      return Result;
   end Replace;
##

end Ada_Strict_Lex;
