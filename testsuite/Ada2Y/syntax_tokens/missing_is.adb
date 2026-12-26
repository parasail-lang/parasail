with Ada.Text_IO;
package body Missing_Is
   procedure One
   begin
      null;
   end One;

   function Two (X : Integer) return Integer
      Y : Integer := X;
   begin
      return Y;
   end Two;

   type Color (Red, Green);
end Missing_Is;
