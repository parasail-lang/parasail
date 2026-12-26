with Ada.Text_IO;
package body Shown is
   function Local (X : T) return String is ("<" & Image (X) & ">");
   procedure Show (X : T) is
      Y : constant T := X;
   begin
      Ada.Text_IO.Put_Line (Local (Y));
   end Show;
   procedure Show_Default is
   begin
      Show (Default);
   end Show_Default;
   function Same (X, Y : T) return Boolean is (X = Y);
end Shown;
