--  The type of an aggregate cannot be class-wide, RM 4.3 (3)
procedure Class_Wide_Type is
   package P is
      type T is tagged record
         A, B : Integer := 0;
      end record;
   end P;
   use P;
   X : T'Class := T'Class'(A => 1, B => 2);  --  error
begin
   null;
end Class_Wide_Type;
