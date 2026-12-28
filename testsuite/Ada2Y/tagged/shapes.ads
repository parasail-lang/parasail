--  Used by class_wide_operations.adb
package Shapes is
   type Shape is tagged private;

   function Moved (S : Shape'Class; By : Integer) return Integer;

   function Kind (S : Shape) return Integer;

   --  Contracts can call functions that are declared later.
   function Size (S : Shape) return Integer
     with Pre => Is_Enabled (True), Post => Is_Small (Size'Result);

   function Is_Small (Value : Integer) return Boolean;
   function Is_Enabled (Value : Boolean) return Boolean;
private
   type Shape is tagged record
      Position : Integer := 10;
   end record;

   function Moved (S : Shape'Class; By : Integer) return Integer is
     (S.Position + By + S.Kind);
   function Kind (S : Shape) return Integer is (1000);
   function Size (S : Shape) return Integer is (S.Position);
   function Is_Small (Value : Integer) return Boolean is (Value <= 10);
   function Is_Enabled (Value : Boolean) return Boolean is (Value);
end Shapes;
