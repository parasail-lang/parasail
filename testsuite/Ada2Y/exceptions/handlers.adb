--  Raising and handling exceptions
with Ada.Exceptions; use Ada.Exceptions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Handlers is
   Too_Big, Too_Small : exception;
   type Table is array (1 .. 3) of Integer;
   T : Table := (1, 2, 3);
   subtype Small is Integer range 1 .. 10;
   Zero : Integer := 0;
   Level : Natural := 0;

   procedure Check (X : Integer) is
   begin
      if X > 100 then
         raise Too_Big with "value" & X'Image;
      elsif X < 0 then
         raise Too_Small;
      end if;
      Put_Line ("fine" & X'Image);
   end Check;

   procedure Try (N : Natural) is
      S : Small;
   begin
      case N is
         when 1 => Check (5);
         when 2 => Check (500);
         when 3 => Check (-1);
         when 4 => T (T'Last + N - 3) := 0;
         when 5 => S := Small (N * 3); Put_Line (S'Image);
         when 6 => Zero := N / Zero;
         when 7 => T (1) := Integer'Value ("12x");
         when 8 => raise Program_Error;
         when others => Put_Line ("end");
      end case;
   exception
      when E : Too_Big => Put_Line ("too big: " & Exception_Message (E));
      when Too_Small => Put_Line ("too small");
      when Constraint_Error => Put_Line ("constraint" & N'Image);
      when others => Put_Line ("other" & N'Image);
   end Try;

   procedure Nested (N : Natural) is
   begin
      Level := Level + 1;
      if N = 0 then
         raise Too_Small with "bottom";
      end if;
      Nested (N - 1);
   exception
      when Too_Small =>
         Put (N'Image);
         if N < 3 then
            raise;
         end if;
         New_Line;
   end Nested;

   function Safe (S : String) return Integer is
   begin
      return Integer'Value (S);
   exception
      when Constraint_Error => return -1;
   end Safe;
begin
   for I in 1 .. 9 loop
      Try (I);
   end loop;
   Nested (5);
   Put_Line (Level'Image & Safe ("77")'Image & Safe ("seven")'Image);
   begin
      declare
         S : constant Small := Safe ("x");
      begin
         Put_Line (S'Image);
      exception
         when Constraint_Error => Put_Line ("not this one");
      end;
   exception
      when Constraint_Error => Put_Line ("raised by a declaration");
   end;
   begin
      raise Too_Big;
   exception
      when Too_Small => Put_Line ("wrong handler");
      when E : others => Put_Line (Exception_Name (E));
   end;
end Handlers;
