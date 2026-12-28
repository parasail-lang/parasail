--  Ada.Strings.Text_Buffers (RM A.4.12)

package body Ada.Strings.Text_Buffers is

   function Current_Indent
     (Buffer : Root_Buffer_Type) return Text_Buffer_Count is (Buffer.Indent);

   procedure Increase_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent) is
   begin
      Buffer.Indent := Buffer.Indent + Amount;
   end Increase_Indent;

   procedure Decrease_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent) is
   begin
      Buffer.Indent := Buffer.Indent - Amount;
   end Decrease_Indent;

end Ada.Strings.Text_Buffers;
