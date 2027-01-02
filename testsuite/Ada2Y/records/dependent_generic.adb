with Ada.Text_IO; use Ada.Text_IO;
--  Components that depend on a discriminant of a generic formal type, and
--  those of an access type
procedure Dependent_Generic is
   type T is range 1 .. 5;

   generic
      type Index is range <>;
   package Rows is
      type Row is array (Index range <>) of Integer;
      type Rec (D : Index; E : Integer) is record
         case E is
            when 1      => R : Row (Index'First .. D);
            when others => null;
         end case;
      end record;
   end Rows;

   package T_Rows is new Rows (T);
   use T_Rows;

   type String_Ptr is access String;
   type Names (Last : Natural) is record
      Name : String_Ptr (1 .. Last);
   end record;

   X : Rec (5, 1) := (5, 1, (1, 2, 3, 4, 5));
   N : constant Names := (Last => 3, Name => new String'("abc"));
begin
   X.R (1) := 6;
   Put_Line (Boolean'Image (X = (5, 1, (6, 2, 3, 4, 5))));
   Put_Line (X.R'First'Image & X.R'Last'Image);
   Put_Line (N.Name.all);
   begin
      X := (5, 1, (1, 2, 3));
      Put_Line ("wrong");
   exception
      when Constraint_Error => Put_Line ("wrong length");
   end;
end Dependent_Generic;
