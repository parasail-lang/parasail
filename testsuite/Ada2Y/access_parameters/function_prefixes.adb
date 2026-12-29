--  The prefix is a function without parameters that returns an access value
with Ada.Text_IO; use Ada.Text_IO;
procedure Function_Prefixes is
   package P is
      type R is tagged limited record
         Count : Integer := 0;
      end record;
      procedure Step (X : in out R; By : Integer);
      procedure Show (X : in out R);
      type Class_Ref is access all R'Class;
      type Ref is access all R;
   end P;
   package body P is
      procedure Step (X : in out R; By : Integer) is
      begin
         X.Count := X.Count + By;
      end Step;
      procedure Show (X : in out R) is
      begin
         Put_Line (X.Count'Image);
      end Show;
   end P;
   use P;
   V : aliased R;
   function Next_Class return Class_Ref is
   begin
      Put_Line ("next");
      return V'Access;
   end Next_Class;
   function Next return Ref is (V'Access);

   --  Here Self.Set is an expanded name
   function Self return Ref is
      procedure Set (To : Integer) is
      begin
         V.Count := To;
      end Set;
   begin
      Self.Set (40);
      return V'Access;
   end Self;
begin
   Next_Class.Step (1);
   Next_Class.Show;
   Next.Step (By => 2);
   Next.Show;
   Next.all.Show;
   Self.Step (2);
   Next.Show;
end Function_Prefixes;
