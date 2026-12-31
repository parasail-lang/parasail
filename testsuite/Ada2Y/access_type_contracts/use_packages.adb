with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
with Packages;
--  Types with contracts in the private part of a package, in a generic
--  package, and where the policy is Ignore
procedure Use_Packages is
   package Chars is new Packages.Handlers (Character, 3);
   package Flags is new Packages.Handlers (Boolean, 5);

   procedure Show (C : Character; N : Integer) is
   begin
      Put_Line (C & N'Image);
   end Show;

   procedure Show (B : Boolean; N : Integer) is
   begin
      Put_Line (B'Image & N'Image);
   end Show;

   H : constant Chars.Handler := Show'Access;

   package Unchecked is
      pragma Assertion_Policy (Ignore);
      type Act is access procedure (B : Boolean; N : Integer)
        with Pre => N > 100;
   end Unchecked;
   U : constant Unchecked.Act := Show'Access;
begin
   Packages.Call (Packages.Default, 2);
   begin
      Packages.Call (Packages.Default, 1);
   exception
      when Assertion_Error => Put_Line ("Hidden");
   end;
   H ('a', 2);
   for N in 2 .. 5 loop
      begin
         Flags.Run (Show'Access, True, N);
         Chars.Run (Show'Access, 'b', N);
      exception
         when Assertion_Error => Put_Line ("Handler" & N'Image);
      end;
   end loop;
   U (False, 1);
end Use_Packages;
