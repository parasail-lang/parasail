--  The image of a class-wide object starts with the name of its type (RM 4.10)
with Ada.Text_IO; use Ada.Text_IO;
procedure Images is
   package P is
      type Buffer is synchronized interface;
      protected type Cell is new Buffer with
         function Get return Integer;
      private
         V : Integer := 0;
      end Cell;
      task type Worker is new Buffer with end Worker;
   end P;
   package body P is
      protected body Cell is
         function Get return Integer is (V);
      end Cell;
      task body Worker is begin null; end Worker;
   end P;
   use P;
   protected type Local is new Buffer with
      function Get return Integer;
   private
      V : Integer := 1;
   end Local;
   protected body Local is
      function Get return Integer is (V);
   end Local;

   procedure Show (B : Buffer'Class; Text : String) is
      Image : constant String := B'Image;
   begin
      --  What follows the name of the type depends on the implementation
      Put_Line (Image (1 .. Text'Length));
      Put_Line (Boolean'Image (Image (1 .. Text'Length) = Text));
      Put_Line (Boolean'Image (Image'Length > Text'Length + 2));
   end Show;
   X : Cell;
   Y : Worker;
   Z : Local;
begin
   Show (X, "IMAGES.P.CELL'");
   Show (Y, "IMAGES.P.WORKER'");
   Show (Z, "IMAGES.LOCAL'");
end Images;
