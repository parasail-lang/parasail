--  Functions nested in those of a package within a procedure
with Ada.Text_IO; use Ada.Text_IO;
procedure Local_Package is
   K : Integer := 5;
   package Inner is
      procedure Bump (By : Integer);
      function Twice (X : Integer) return Integer;
   end Inner;
   package body Inner is
      function Twice (X : Integer) return Integer is
         function Self return Integer is (X + K);
      begin
         return Self + X;
      end Twice;
      procedure Bump (By : Integer) is
         procedure Do_It is
         begin
            K := K + By;
         end Do_It;
      begin
         Do_It;
      end Bump;
   end Inner;
begin
   Inner.Bump (3);
   Put_Line (Integer'Image (K) & Integer'Image (Inner.Twice (4)));
end Local_Package;
