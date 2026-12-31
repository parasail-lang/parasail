with Ada.Text_IO; use Ada.Text_IO;
package body Packages is
   procedure Show (N : Integer) is
   begin
      Put_Line ("Show" & N'Image);
   end Show;

   procedure Call (F : Hidden; N : Integer) is
   begin
      F (N);
   end Call;

   function Default return Hidden is (Show'Access);

   package body Handlers is
      procedure Run (H : Handler; Item : T; N : Integer) is
      begin
         H (Item, N);
      end Run;
   end Handlers;
end Packages;
