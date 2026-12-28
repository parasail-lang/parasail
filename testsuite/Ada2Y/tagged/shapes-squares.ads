--  Used by class_wide_operations.adb
package Shapes.Squares is
   type Square is new Shape with private;

   overriding function Kind (S : Square) return Integer;
private
   type Square is new Shape with null record;

   overriding function Kind (S : Square) return Integer is (2000);
end Shapes.Squares;
