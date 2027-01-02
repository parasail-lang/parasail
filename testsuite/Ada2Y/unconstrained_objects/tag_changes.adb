with Ada.Finalization; use Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;
--  Assignments that change the tag of a class-wide object (RM 5.2 (10)), and
--  the finalization of the former value
procedure Tag_Changes is
   package Shapes is
      type Shape is new Controlled with record
         Id : Integer := 0;
      end record;
      overriding procedure Adjust (X : in out Shape);
      overriding procedure Finalize (X : in out Shape);
      function Kind (X : Shape) return String is ("shape");

      type Circle is new Shape with record
         Radius : Integer := 1;
      end record;
      overriding procedure Finalize (X : in out Circle);
      overriding function Kind (X : Circle) return String is ("circle");

      type Pair is record
         A : Shape'Class := Shape'(Controlled with Id => 1);
         B : Shape'Class := Shape'(Controlled with Id => 2);
      end record;
      type List is array (Positive range <>) of Shape'Class;
      type Table is array (1 .. 2, 1 .. 2) of Shape'Class;
   end Shapes;
   package body Shapes is
      overriding procedure Adjust (X : in out Shape) is
      begin
         Put_Line ("  adjust" & X.Id'Image);
      end Adjust;
      overriding procedure Finalize (X : in out Shape) is
      begin
         Put_Line ("  finalize shape" & X.Id'Image);
      end Finalize;
      overriding procedure Finalize (X : in out Circle) is
      begin
         Put_Line ("  finalize circle" & X.Id'Image);
      end Finalize;
   end Shapes;
   use Shapes;

   procedure Set (X : in out Shape'Class; Y : Shape'Class) is
   begin
      Put_Line ("  constrained " & X'Constrained'Image);
      X := Y;
      Put_Line ("  now " & X.Kind);
   exception
      when Constraint_Error =>
         Put_Line ("  Constraint_Error, still " & X.Kind);
      when Program_Error =>
         Put_Line ("  Program_Error, still " & X.Kind);
   end Set;

   procedure Reset (X : out Shape'Class with Constrained => False) is
      New_Value : constant Shape := (Controlled with Id => 50);
   begin
      X := Shape'Class (New_Value);
   end Reset;

   C : Circle := (Shape'(Controlled with Id => 7) with Radius => 8);

   procedure Controlled_Objects is
      type Star is new Shape with null record;
      overriding function Kind (X : Star) return String is ("star");
      V : Shape'Class := Shape'(Controlled with Id => 10)
        with Constrained => False;
      W : Shape'Class := Shape'(Controlled with Id => 20);
      P : Pair;
      T : Star;
      L : List (1 .. 2) := (V, W);
   begin
      T.Id := 30;
      Put_Line ("V");
      V := Shape'Class (C);
      Put_Line (V.Kind);
      Put_Line ("Set (V)");
      Set (V, W);
      Put_Line ("Reset (V)");
      Set (V, C);
      Reset (V);
      Put_Line (V.Kind);
      Put_Line ("Set (W)");
      Set (W, C);
      Put_Line ("Set (Circle)");
      Set (C, W);
      Put_Line ("Set (P.A)");
      Set (P.A, C);
      Put_Line ("Star");
      Set (P.A, T);
      Put_Line ("Set (L (1))");
      Set (L (1), C);
      for X of L loop
         X := Shape'Class (C);
      end loop;
      Put_Line (L (2).Kind & " " & L (2)'Constrained'Image);
      Put_Line ("aggregate");
      begin
         P := (A => C, B => T);
         Put_Line ("no exception");
      exception
         when Program_Error => Put_Line ("Program_Error " & P.A.Kind);
      end;
      Put_Line ("array aggregate");
      begin
         L := (C, T);
         Put_Line ("no exception");
      exception
         when Program_Error => Put_Line ("Program_Error " & L (1).Kind);
      end;
      Put_Line ("record");
      P := (A => W, B => C);
      Put_Line (P.A.Kind & " " & P.B.Kind);
      Put_Line ("end");
   end Controlled_Objects;

   package Devices is
      type Device is interface;
      function Name (X : Device) return String is abstract;
      type Root is tagged record
         N : Integer := 1;
      end record;
      type Lamp is new Root and Device with record
         Watts : Integer := 60;
      end record;
      overriding function Name (X : Lamp) return String is
        ("lamp" & X.Watts'Image);
      type Motor is new Device with record
         Speed, Power : Integer := 5;
      end record;
      overriding function Name (X : Motor) return String is
        ("motor" & X.Speed'Image & X.Power'Image);
      type Slot is record
         D : Device'Class := Lamp'(N => 2, Watts => 40);
         Comment : String;
      end record;
      type Device_Ptr is access all Device'Class with Constrained => False;
   end Devices;
   use Devices;

   procedure Plug (X : in out Device'Class; Y : Device'Class) is
   begin
      X := Y;
   end Plug;

   S, Q : Slot;
   M : constant Motor := (1, 2);
   Ptr : constant Device_Ptr := new Lamp;
begin
   Controlled_Objects;
   Put_Line (S.D.Name);
   S.D := Device'Class (M);
   Put_Line (S.D.Name);
   Plug (Q.D, M);
   Q.Comment := "a motor";
   Put_Line (Q.D.Name);
   S := (D => Lamp'(N => 3, Watts => 100), Comment => "new lamp");
   Q := S;
   Plug (Q.D, M);
   Put_Line (S.D.Name & " " & Q.D.Name & " " & Q.Comment);
   Ptr.all := Device'Class (M);
   Put_Line (Ptr.Name);
   Plug (Ptr.all, S.D);
   Put_Line (Ptr.Name);
end Tag_Changes;
