--  Ada.Streams.Storage (RM 13.13.1): attributes, extensions, the limits, and
--  streams in loops, whose storage has to be released
with Ada.Exceptions; use Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Streams.Storage.Bounded;
with Ada.Streams.Storage.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
procedure Storage_Streams is
   use Ada.Streams;

   package Logs is
      type Log is new Storage.Unbounded.Stream_Type with record
         Calls : Natural := 0;
      end record;
      overriding procedure Write
        (Stream : in out Log; Item : Stream_Element_Array);
   end Logs;
   package body Logs is
      overriding procedure Write
        (Stream : in out Log; Item : Stream_Element_Array) is
      begin
         Stream.Calls := Stream.Calls + 1;
         Storage.Unbounded.Stream_Type (Stream).Write (Item);
      end Write;
   end Logs;

   type Names is array (1 .. 2) of String (1 .. 3);
   type Stream_Access is access Storage.Unbounded.Stream_Type;

   Large : aliased Storage.Unbounded.Stream_Type;
   Small : aliased Storage.Bounded.Stream_Type (40);
   Log   : aliased Logs.Log;
   Ptr   : constant Stream_Access := new Storage.Unbounded.Stream_Type;
   Item  : Stream_Element_Array (1 .. 22_000);
   Last  : Stream_Element_Offset;
   Sum   : Natural := 0;
begin
   Names'Output (Large'Access, ("abc", "def"));
   Put_Line (Boolean'Image (Large.Element_Count > 6));
   Put_Line (Names'Input (Large'Access) (2));

   String'Output (Log'Access, "hello");
   Put_Line (String'Input (Log'Access) & Boolean'Image (Log.Calls > 0));
   Put_Line (Log.Element_Count'Image);

   Integer'Write (Ptr, 42);
   Put_Line (Integer'Input (Ptr)'Image);

   --  More elements than an array can have in the interpreter
   for K in Stream_Element range 1 .. 3 loop
      Large.Write (Stream_Element_Array'(1 .. 22_000 => K));
   end loop;
   Put_Line (Large.Element_Count'Image);
   for K in 1 .. 3 loop
      Large.Read (Item, Last);
      Sum := Sum + Integer (Item (1)) + 10 * Integer (Item (Last));
   end loop;
   Put_Line (Last'Image & Sum'Image & Large.Element_Count'Image);

   --  At the limit
   Small.Write ((1 .. 40 => 1));
   begin
      Small.Write ((1 => 2));
   exception
      when E : Constraint_Error =>
         Put_Line (Exception_Name (E) & Small.Element_Count'Image);
   end;
   Small.Read (Item, Last);
   Put_Line (Last'Image);
   begin
      Put_Line (Integer'Input (Small'Access)'Image);
   exception
      when E : Ada.IO_Exceptions.End_Error =>
         Put_Line (Exception_Name (E));
   end;

   Sum := 0;
   for K in 1 .. 20 loop
      declare
         Local : aliased Storage.Unbounded.Stream_Type;
         Part  : aliased Storage.Bounded.Stream_Type
           (Stream_Element_Count (K));
      begin
         for N in 1 .. K loop
            Stream_Element'Write (Local'Access, Stream_Element (N));
            Stream_Element'Write (Part'Access, Stream_Element (N));
         end loop;
         Sum := Sum + Integer (Stream_Element'Input (Local'Access))
           + 10 * Integer (Stream_Element'Input (Part'Access));
         Sum := Sum + 1000 * Integer (Part.Element_Count);
      end;
   end loop;
   Put_Line (Sum'Image);
end Storage_Streams;
