with Ada.Unchecked_Deallocation;

package body Ada.Containers.Chunked_Iterators is

   procedure Free is new
     Ada.Unchecked_Deallocation (Cursor_Array, Cursor_Array_Access);

   overriding procedure Finalize (Object : in out Chunk_Table) is
   begin
      if Object.Firsts /= null then
         Free (Object.Firsts);
      end if;
   end Finalize;

   function Is_Split (Object : Splitter) return Boolean is
     (Object.Chunks.Firsts /= null);

   procedure Split_Into_Chunks
     (Object     : in out Splitter;
      Max_Chunks : in     Interfaces.Chunk_Index)
   is
      Position : Cursor := First (Splitter'Class (Object));
      Length   : Natural := 0;
      Count    : Positive;
      Chunk    : Natural := 0;
   begin
      Check_Is_Split (Object, False);
      while Has_Element (Position) loop
         Length := Length + 1;
         Position := Next (Splitter'Class (Object), Position);
      end loop;
      Count := Natural'Max (1, Natural'Min (Length, Max_Chunks));
      Object.Chunks.Firsts := new Cursor_Array (1 .. Count);
      Position := First (Splitter'Class (Object));
      for I in 0 .. Length - 1 loop
         if Chunk < Count and then I = Chunk_Start (Chunk, Count, Length) then
            Chunk := Chunk + 1;
            Object.Chunks.Firsts (Chunk) := Position;
         end if;
         Position := Next (Splitter'Class (Object), Position);
      end loop;
   end Split_Into_Chunks;

   procedure Check_Is_Split
     (Object : Splitter'Class; Is_Split : Boolean := True) is
   begin
      if (Object.Chunks.Firsts /= null) /= Is_Split then
         raise Program_Error;
      end if;
   end Check_Is_Split;

   function Chunk_Count
     (Object : Splitter) return Interfaces.Chunk_Index is
   begin
      Check_Is_Split (Object);
      return Object.Chunks.Firsts'Length;
   end Chunk_Count;

   function First
     (Object : Splitter; Chunk : Interfaces.Chunk_Index) return Cursor is
   begin
      Check_Is_Split (Object);
      if Chunk > Object.Chunks.Firsts'Last then
         raise Program_Error;
      end if;
      return Object.Chunks.Firsts (Chunk);
   end First;

   function Next
     (Object   : Splitter;
      Position : Cursor;
      Chunk    : Interfaces.Chunk_Index) return Cursor
   is
      Result     : constant Cursor :=
        Next (Splitter'Class (Object), Position);
      No_Element : Cursor;
   begin
      Check_Is_Split (Object);
      if Chunk > Object.Chunks.Firsts'Last then
         raise Program_Error;
      elsif Chunk < Object.Chunks.Firsts'Last
        and then Result = Object.Chunks.Firsts (Chunk + 1)
      then
         return No_Element;
      end if;
      return Result;
   end Next;

end Ada.Containers.Chunked_Iterators;
