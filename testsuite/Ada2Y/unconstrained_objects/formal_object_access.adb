with Ada.Text_IO; use Ada.Text_IO;
--  'Access of a formal object: whether the actual object is constrained is
--  only known in the instance, so the check is made at run time
procedure Formal_Object_Access is
   type Shape is tagged record
      Id : Integer := 1;
   end record;
   type Circle is new Shape with null record;

   type Plain is access all Shape'Class with Constrained => True;
   type Flexible is access all Shape'Class with Constrained => False;

   generic
      X : in out Shape'Class;
      Name : String;
   procedure Try;
   procedure Try is
      P : Plain;
      F : Flexible;
   begin
      begin
         P := X'Unchecked_Access;
         Put_Line (Name & ": constrained" & P.Id'Image);
      exception
         when Constraint_Error => Put_Line (Name & ": not constrained");
      end;
      begin
         F := X'Unchecked_Access;
         F.all := Shape'Class (Circle'(Id => 7));
         Put_Line (Name & ": changed" & F.Id'Image);
      exception
         when Constraint_Error => Put_Line (Name & ": cannot be changed");
      end;
   end Try;

   A : aliased Shape'Class := Shape'(Id => 2);
   B : aliased Shape'Class := Shape'(Id => 3) with Constrained => False;
   procedure Try_A is new Try (A, "A");
   procedure Try_B is new Try (B, "B");
begin
   Try_A;
   Try_B;
   Put_Line (Boolean'Image (A in Circle) & " " & Boolean'Image (B in Circle));
end Formal_Object_Access;
