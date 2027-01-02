with Ada.Text_IO; use Ada.Text_IO;

package body Messages is

   procedure Get
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Message)
   is
      Length : Size;
   begin
      Size'Read (Stream, Length);
      Put_Line ("Get " & Item'Constrained'Image & Length'Image);
      declare
         Text : String (1 .. Length);
      begin
         String'Read (Stream, Text);
         Item := (Length, Text);
      end;
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end Get;

   overriding procedure Initialize (Item : in out Managed) is
   begin
      Put_Line ("Initialize " & Item'Constrained'Image & Item.Length'Image);
   end Initialize;

   overriding procedure Finalize (Item : in out Managed) is
   begin
      Put_Line ("Finalize " & Item'Constrained'Image & Item.Length'Image);
   end Finalize;

end Messages;
