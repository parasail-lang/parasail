--  A calculator: a recursive-descent parser that computes the value of an
--  expression while reading it, and reports mistakes by exceptions.

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;
procedure Calculator is

   Syntax_Error : exception;

   function Evaluate (Text : String) return Integer is
      Pos : Positive := Text'First;  --  The next character to read

      function Current return Character is
        (if Pos > Text'Last then ASCII.NUL else Text (Pos));

      procedure Skip_Blanks is
      begin
         while Current = ' ' loop
            Pos := Pos + 1;
         end loop;
      end Skip_Blanks;

      procedure Expect (C : Character) is
      begin
         if Current /= C then
            raise Syntax_Error with "'" & C & "' expected at column"
              & Pos'Image;
         end if;
         Pos := Pos + 1;
         Skip_Blanks;
      end Expect;

      function Expression return Integer;

      function Number return Integer is
         First : constant Positive := Pos;
      begin
         while Current in '0' .. '9' loop
            Pos := Pos + 1;
         end loop;
         return Result : constant Integer :=
           Integer'Value (Text (First .. Pos - 1))
         do
            Skip_Blanks;
         end return;
      end Number;

      function Primary return Integer is
      begin
         case Current is
            when '0' .. '9' =>
               return Number;
            when '(' =>
               Expect ('(');
               return Result : constant Integer := Expression do
                  Expect (')');
               end return;
            when '-' =>
               Expect ('-');
               return -Primary;
            when ASCII.NUL =>
               raise Syntax_Error with "operand missing at the end";
            when others =>
               raise Syntax_Error
                 with "unexpected '" & Current & "' at column" & Pos'Image;
         end case;
      end Primary;

      function Term return Integer is
         Result : Integer := Primary;
      begin
         loop
            case Current is
               when '*' =>
                  Expect ('*');
                  Result := Result * Primary;
               when '/' =>
                  Expect ('/');
                  Result := Result / Primary;
               when others =>
                  return Result;
            end case;
         end loop;
      end Term;

      function Expression return Integer is
         Result : Integer := Term;
      begin
         while Current in '+' | '-' loop
            if Current = '+' then
               Expect ('+');
               Result := Result + Term;
            else
               Expect ('-');
               Result := Result - Term;
            end if;
         end loop;
         return Result;
      end Expression;

      Result : Integer;
   begin
      Skip_Blanks;
      Result := Expression;
      if Pos <= Text'Last then
         raise Syntax_Error
           with "unexpected '" & Current & "' at column" & Pos'Image;
      end if;
      return Result;
   end Evaluate;

   procedure Show (Text : String) is
   begin
      Put (Text & " =");
      Put_Line (Evaluate (Text)'Image);
   exception
      when E : Syntax_Error =>
         Put_Line ("? " & Exception_Message (E));
      when Constraint_Error =>
         Put_Line ("? division by zero");
   end Show;
begin
   Show ("1 + 2 * 3");
   Show ("(1 + 2) * 3");
   Show ("2 * (3 + 4) * 5 - -6 / 3");
   Show ("100 / 7 / 2");
   Show ("7 / (4 - 2 * 2)");
   Show ("(1 + 2");
   Show ("1 + * 2");
   Show ("3 4");
   Show ("5 +");
end Calculator;
