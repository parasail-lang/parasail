--  Ada.Streams.Storage.Bounded (RM 13.13.1)

package Ada.Streams.Storage.Bounded
  with Pure, Nonblocking
is
   type Stream_Type (Max_Elements : Stream_Element_Count) is
     new Storage_Stream_Type with private
     with Default_Initial_Condition =>
       Element_Count (Stream_Type) = 0;

   overriding
   procedure Read
     (Stream : in out Stream_Type;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
     with Post =>
       (declare
           Num_Read : constant Stream_Element_Count :=
             Stream_Element_Count'Min
               (Element_Count (Stream)'Old, Item'Length);
        begin
           Last = Num_Read + Item'First - 1 and
           Element_Count (Stream) =
             Element_Count (Stream)'Old - Num_Read);

   overriding
   procedure Write
     (Stream : in out Stream_Type;
      Item   : in Stream_Element_Array)
     with Pre =>
            Element_Count (Stream) + Item'Length <= Stream.Max_Elements
              or else (raise Constraint_Error),
          Post =>
            Element_Count (Stream) =
              Element_Count (Stream)'Old + Item'Length;

   overriding
   function Element_Count (Stream : Stream_Type)
     return Stream_Element_Count
     with Post => Element_Count'Result <= Stream.Max_Elements;

   overriding
   procedure Clear (Stream : in out Stream_Type)
     with Post => Element_Count (Stream) = 0;

private
   type Stream_Type (Max_Elements : Stream_Element_Count) is
     new Storage_Stream_Type with record
      First : Stream_Element_Count := 1;
      Count : Stream_Element_Count := 0;
      --  Count elements are available; First is the index of the first one,
      --  and the one after the last element of Data is Data (1)
      Data  : Stream_Element_Array (1 .. Max_Elements);
   end record;
end Ada.Streams.Storage.Bounded;
