--  Compare the streams of Ada.Streams.Storage with a simple model, for
--  pseudo-random operations: element number N has the value N mod 256
with Ada.Streams.Storage.Bounded;
with Ada.Streams.Storage.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
procedure Storage_Model is
   use Ada.Streams;

   Seed : Integer := 7;

   function Next (Limit : Integer) return Integer is
   begin
      Seed := (Seed * 1103 + 12345) mod 65521;
      return Seed mod Limit;
   end Next;

   procedure Try
     (Name   : String;
      Stream : in out Storage.Storage_Stream_Type'Class;
      Max    : Stream_Element_Count;
      Longer : Positive;
      Rounds : Positive := 150)
   is
      Written, Consumed : Natural := 0;
      Wrong, Refused    : Natural := 0;

      procedure Check (Condition : Boolean) is
      begin
         if not Condition then
            Wrong := Wrong + 1;
         end if;
      end Check;
   begin
      for Round in 1 .. Rounds loop
         declare
            First : constant Stream_Element_Offset :=
              Stream_Element_Offset (Next (9) - 4);
            Item  : Stream_Element_Array
              (First .. First + Stream_Element_Offset (Next (Longer)) - 1);
            Count : constant Stream_Element_Count :=
              Stream_Element_Count (Written - Consumed);
            Last  : Stream_Element_Offset;
         begin
            if Next (2) = 0 then
               for I in Item'Range loop
                  Item (I) :=
                    Stream_Element'Mod (Written + Integer (I - First));
               end loop;
               begin
                  Stream.Write (Item);
                  Check (Count + Item'Length <= Max);
                  Written := Written + Item'Length;
               exception
                  when Constraint_Error =>
                     Check (Count + Item'Length > Max);
                     Refused := Refused + 1;
               end;
            else
               Stream.Read (Item, Last);
               Check (Last = First - 1 + Stream_Element_Count'Min
                        (Count, Item'Length));
               for I in First .. Last loop
                  Check (Item (I) = Stream_Element'Mod (Consumed));
                  Consumed := Consumed + 1;
               end loop;
            end if;
            Check (Stream.Element_Count =
                     Stream_Element_Count (Written - Consumed));
         end;
      end loop;
      Put_Line (Name & ":" & Wrong'Image & " wrong," & Refused'Image
                & " refused");
   end Try;

   Large : Storage.Unbounded.Stream_Type;
   Small : Storage.Bounded.Stream_Type (13);
   None  : Storage.Bounded.Stream_Type (0);
begin
   Try ("unbounded", Large, Stream_Element_Count'Last, 200);
   Large.Clear;
   Try ("long items", Large, Stream_Element_Count'Last, 2500, Rounds => 25);
   Try ("bounded", Small, 13, 9);
   Try ("nothing", None, 0, 3, Rounds => 30);
end Storage_Model;
