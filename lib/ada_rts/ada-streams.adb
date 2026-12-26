with Ada.IO_Exceptions;
with Ada.Tags;

package body Ada.Streams is

   package Core renames A2X.Core.Tags;

   function Get_Byte (Buffer, Index : Integer) return Integer
     with Import, External_Name => "#stream_get_byte";
   procedure Put_Byte (Buffer, Index, Value : Integer)
     with Import, External_Name => "#stream_put_byte";

   procedure A2X_Put_Bytes
     (Stream : in out Root_Stream_Type; Buffer, Count : Integer)
   is
      Item : Stream_Element_Array (1 .. Stream_Element_Offset (Count));
   begin
      for I in Item'Range loop
         Item (I) := Stream_Element (Get_Byte (Buffer, Integer (I)));
      end loop;
      Write (Root_Stream_Type'Class (Stream), Item);
   end A2X_Put_Bytes;

   procedure A2X_Get_Bytes
     (Stream : in out Root_Stream_Type; Buffer, Count : Integer)
   is
      Item : Stream_Element_Array (1 .. Stream_Element_Offset (Count));
      Done : Stream_Element_Offset := 0;
      Last : Stream_Element_Offset;
   begin
      while Done < Item'Last loop
         Read
           (Root_Stream_Type'Class (Stream), Item (Done + 1 .. Item'Last),
            Last);
         if Last <= Done then
            raise Ada.IO_Exceptions.End_Error;
         end if;
         Done := Last;
      end loop;
      for I in Item'Range loop
         Put_Byte (Buffer, Integer (I), Integer (Item (I)));
      end loop;
   end A2X_Get_Bytes;

   procedure A2X_Put_Tag (Stream : in out Root_Stream_Type; Index : Integer) is
   begin
      String'Output
        (Root_Stream_Type'Class (Stream)'Unchecked_Access,
         Ada.Tags.External_Tag (Core.To_Tag (Index)));
   end A2X_Put_Tag;

   function A2X_Get_Tag
     (Stream : in out Root_Stream_Type; Ancestor : Integer) return Integer is
   begin
      return Core.To_Index
        (Ada.Tags.Descendant_Tag
           (String'Input (Root_Stream_Type'Class (Stream)'Unchecked_Access),
            Core.To_Tag (Ancestor)));
   end A2X_Get_Tag;

end Ada.Streams;
