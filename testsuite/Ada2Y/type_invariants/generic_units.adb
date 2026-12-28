with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Invariants are checked at the end of operations of instances, if the
--  generic unit or the instance is visible outside the package of the type.
procedure Generic_Units is
   package Pkg is
      type T is private with Type_Invariant => Is_Good (T);
      function Is_Good (X : T) return Boolean;
      function Make (N : Integer) return T;
      generic
         N : Integer;
      procedure Set_To (X : in out T);
      generic
         N : Integer;
      package Setters is
         procedure Set (X : in out T);
         package Inner is
            procedure Set (X : in out T);
         end Inner;
         procedure Hidden_Set (X : in out T);
      private
         procedure Hide (X : in out T);
      end Setters;
      procedure Inside (X : in out T);
   private
      type T is record
         N : Integer := 1;
      end record;
      function Is_Good (X : T) return Boolean is (X.N > 0);
      function Make (N : Integer) return T is ((N => N));
   end Pkg;
   package body Pkg is
      procedure Set_To (X : in out T) is
      begin X.N := N; end Set_To;
      package body Setters is
         package body Inner is
            procedure Set (X : in out T) is
            begin X.N := N; end Set;
         end Inner;
         procedure Set (X : in out T) is
         begin X.N := N; end Set;
         procedure Hide (X : in out T) is
         begin X.N := N; end Hide;
         procedure Hidden_Set (X : in out T) is
         begin Hide (X); X.N := 1; end Hidden_Set;
      end Setters;
      procedure Set_Here is new Set_To (0);
      package Setters_Here is new Setters (0);
      package Local is
         procedure Set (X : in out T);
      end Local;
      package body Local is
         procedure Set (X : in out T) is
         begin X.N := 0; end Set;
      end Local;
      procedure Inside (X : in out T) is
      begin
         Set_Here (X);
         Setters_Here.Set (X);
         Setters_Here.Inner.Set (X);
         Local.Set (X);
         X.N := 1;
      end Inside;
   end Pkg;
   use Pkg;
   procedure Set_0 is new Set_To (0);
   procedure Set_1 is new Set_To (1);
   package Zero is new Setters (0);
   package One is new Setters (1);
   X : T := Make (5);
   procedure Try (Name : String; P : access procedure (X : in out T)) is
   begin
      P (X);
      Put_Line (Name & ": no exception");
   exception
      when Assertion_Error => Put_Line (Name & ": exception");
         X := Make (5);
   end Try;
   procedure P1 (X : in out T) is begin Set_0 (X); end P1;
   procedure P2 (X : in out T) is begin Set_1 (X); end P2;
   procedure P3 (X : in out T) is begin Zero.Set (X); end P3;
   procedure P4 (X : in out T) is begin One.Set (X); end P4;
   procedure P5 (X : in out T) is begin Zero.Inner.Set (X); end P5;
   procedure P6 (X : in out T) is begin Zero.Hidden_Set (X); end P6;
   procedure P8 (X : in out T) is begin Inside (X); end P8;
begin
   Try ("procedure 0", P1'Access);
   Try ("procedure 1", P2'Access);
   Try ("package 0", P3'Access);
   Try ("package 1", P4'Access);
   Try ("inner package 0", P5'Access);
   Try ("private operation", P6'Access);
   Try ("instances in the body", P8'Access);
end Generic_Units;
