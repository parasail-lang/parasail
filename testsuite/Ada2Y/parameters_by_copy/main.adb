with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   type Ptr is access Integer;
   type Def is new Integer with Default_Value => 42;
   type Arr is array (1 .. 3) of Integer;
   type Rec is record
      C : Integer := 1;
      P : Ptr;
   end record;
   type Rec_Ptr is access Rec;
   Failure : exception;
   V : Integer := 1;
   I : Integer := 1;
   A : Arr := (10, 20, 30);
   R : aliased Rec;
   Q : Rec_Ptr := new Rec;
   Q2 : Rec_Ptr := new Rec'(C => 100, P => null);
   D : Def := 5;
   B : Boolean := False;

   procedure Fail (X : in out Integer) is
   begin
      X := 99;
      raise Failure;
   end Fail;
   procedure See (X : in out Integer) is
   begin
      X := X + 1;
      Put_Line ("global" & V'Image & " parameter" & X'Image);
      V := 50;
      Put_Line ("global" & V'Image & " parameter" & X'Image);
   end See;
   procedure Move (X : in out Integer) is
   begin
      I := 3;
      Q := Q2;
      X := X + 1;
   end Move;
   procedure Get (X : out Ptr) is
   begin
      Put_Line ("null on entry: " & Boolean'Image (X = null));
   end Get;
   procedure Get_Def (X : out Def) is
   begin
      Put_Line ("default on entry:" & X'Image);
   end Get_Def;
   procedure Two (X, Y : in out Integer) is
   begin
      X := X + 1;
      Put_Line ("second" & Y'Image);
      Y := Y + 10;
   end Two;
   function Next (X : in out Integer) return Integer is
   begin
      X := X + 1;
      return X + V;
   end Next;
   procedure Flip (X : in out Boolean) is
   begin
      X := not X;
      Put_Line ("B " & B'Image);
   end Flip;
   procedure Nested (X : in out Integer) is
   begin
      Fail (X);
   exception
      when Failure => Put_Line ("nested" & X'Image);
   end Nested;
   N : Integer;
begin
   begin
      Fail (V);
   exception
      when Failure => Put_Line ("after exception" & V'Image);
   end;
   See (V);  Put_Line ("after See" & V'Image);
   Move (A (I));  Put_Line ("A" & A (1)'Image & A (3)'Image);
   Move (Q.C);  Put_Line ("Q.C" & Q.C'Image);
   Get (R.P);
   R.P := new Integer'(3);
   Get (R.P);
   Get_Def (D);
   V := 1;
   N := Next (V);  Put_Line ("Next" & N'Image & V'Image);
   Flip (B);  Put_Line ("B " & B'Image);
   Nested (V);  Put_Line ("V" & V'Image);
end Main;
