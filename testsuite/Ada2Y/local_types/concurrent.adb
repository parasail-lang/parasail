--  Several tasks execute a subprogram with a local type
with Ada.Text_IO; use Ada.Text_IO;
procedure Concurrent is
   package P is
      type Root is abstract tagged null record;
      function Get (X : Root) return Integer is abstract;
      function Call (X : Root'Class) return Integer;
   end P;
   package body P is
      function Call (X : Root'Class) return Integer is
      begin
         delay 0.001;
         return Get (X);
      end Call;
   end P;
   function Work (N : Integer) return Integer is
      type T is new P.Root with null record;
      overriding function Get (X : T) return Integer is (N);
      O : T;
      Bad : Integer := 0;
   begin
      for I in 1 .. 50 loop
         if P.Call (O) /= N then Bad := Bad + 1; end if;
         if Get (O) /= N then Bad := Bad + 1; end if;
      end loop;
      return Bad;
   end Work;
   task type W (N : Integer);
   task body W is
      B : constant Integer := Work (N);
   begin
      if B /= 0 then Put_Line ("bad"); end if;
   end W;
begin
   declare
      A : W (1); B : W (2); C : W (3);
   begin
      null;
   end;
   Put_Line ("done");
end Concurrent;
