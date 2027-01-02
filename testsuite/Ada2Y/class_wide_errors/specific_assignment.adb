--  The value assigned to a class-wide variable has to be class-wide
--  (RM 5.2 (5/3))
procedure Specific_Assignment is
   package Types is
      type Shape is tagged record
         Id : Integer := 0;
      end record;
      type Circle is new Shape with null record;
   end Types;
   use Types;
   V : Shape'Class := Circle'(Id => 1);
   C : Circle;
begin
   V := C;                     --  ERROR:
   V := Circle'(Id => 3);      --  ERROR:
   V := Shape'Class (C);
end Specific_Assignment;
