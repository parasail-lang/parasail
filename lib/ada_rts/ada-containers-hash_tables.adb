with Ada.Unchecked_Deallocation;

package body Ada.Containers.Hash_Tables is

   procedure Free is new
     Ada.Unchecked_Deallocation (Key_Type, Key_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Element_Type, Element_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Node, Node_Access);
   procedure Free is new
     Ada.Unchecked_Deallocation (Bucket_Array, Bucket_Access);
   procedure Deallocate is new
     Ada.Unchecked_Deallocation (Table, Table_Access);

   function Length (T : Table_Access) return Natural is
     (if T = null then 0 else T.Length);

   function Capacity (T : Table_Access) return Natural is
     (if T = null then 0 else Natural (T.Size));

   procedure Reserve (T : in out Table_Access; Capacity : Natural) is
      New_Size : Hash_Type := 8;
      Next     : Node_Access;
      Bucket   : Hash_Type;
   begin
      if T = null then
         T := new Table;
      end if;
      while New_Size < Hash_Type (Capacity) loop
         New_Size := 2 * New_Size;
      end loop;
      if New_Size <= T.Size then
         return;
      end if;
      if T.Buckets /= null then
         Free (T.Buckets);
      end if;
      T.Buckets := new Bucket_Array'(0 .. New_Size - 1 => null);
      T.Size := New_Size;
      Next := T.Head;
      while Next /= null loop
         Bucket := Next.Hash_Code mod New_Size;
         Next.Chain := T.Buckets (Bucket);
         T.Buckets (Bucket) := Next;
         Next := Next.After;
      end loop;
   end Reserve;

   function First (T : Table_Access) return Node_Access is
     (if T = null then null else T.Head);

   function Next (N : Node_Access) return Node_Access is
     (N.After);

   function Find
     (T : Table_Access; Key : Key_Type; Code : Hash_Type) return Node_Access
   is
      Result : Node_Access;
   begin
      if Length (T) = 0 then
         return null;
      end if;
      Result := T.Buckets (Code mod T.Size);
      while Result /= null loop
         exit when Result.Hash_Code = Code
           and then Equivalent_Keys (Result.Key.all, Key);
         Result := Result.Chain;
      end loop;
      return Result;
   end Find;

   function Find (T : Table_Access; Key : Key_Type) return Node_Access is
     (if Length (T) = 0 then null else Find (T, Key, Hash (Key)));

   procedure Insert
     (T : in out Table_Access; Key : Key_Type;
      N : out Node_Access; Inserted : out Boolean)
   is
      Code   : constant Hash_Type := Hash (Key);
      Bucket : Hash_Type;
   begin
      N := Find (T, Key, Code);
      if N /= null then
         Inserted := False;
         return;
      end if;
      Reserve (T, Length (T) + 1);
      Bucket := Code mod T.Size;
      N := new Node;
      N.Key := new Key_Type'(Key);
      N.Hash_Code := Code;
      N.Chain := T.Buckets (Bucket);
      T.Buckets (Bucket) := N;
      N.Before := T.Tail;
      if T.Tail = null then
         T.Head := N;
      else
         T.Tail.After := N;
      end if;
      T.Tail := N;
      T.Length := T.Length + 1;
      Inserted := True;
   end Insert;

   procedure Free_Node (N : Node_Access) is
      Old : Node_Access := N;
   begin
      Free (Old.Key);
      if Old.Element /= null then
         Free (Old.Element);
      end if;
      Free (Old);
   end Free_Node;

   procedure Remove_From_Bucket (T : Table_Access; N : Node_Access) is
      Bucket : constant Hash_Type := N.Hash_Code mod T.Size;
      Prior  : Node_Access := T.Buckets (Bucket);
   begin
      if Prior = N then
         T.Buckets (Bucket) := N.Chain;
      else
         while Prior.Chain /= N loop
            Prior := Prior.Chain;
         end loop;
         Prior.Chain := N.Chain;
      end if;
   end Remove_From_Bucket;

   procedure Replace_Key (T : Table_Access; N : Node_Access; Key : Key_Type) is
      Code   : constant Hash_Type := Hash (Key);
      Bucket : constant Hash_Type := Code mod T.Size;
      Old    : Key_Access := N.Key;
      Copy   : constant Key_Access := new Key_Type'(Key);
   begin
      Remove_From_Bucket (T, N);
      N.Key := Copy;
      N.Hash_Code := Code;
      N.Chain := T.Buckets (Bucket);
      T.Buckets (Bucket) := N;
      Free (Old);
   end Replace_Key;

   procedure Delete (T : Table_Access; N : Node_Access) is
   begin
      Remove_From_Bucket (T, N);
      if N.Before = null then
         T.Head := N.After;
      else
         N.Before.After := N.After;
      end if;
      if N.After = null then
         T.Tail := N.Before;
      else
         N.After.Before := N.Before;
      end if;
      T.Length := T.Length - 1;
      Free_Node (N);
   end Delete;

   procedure Clear (T : Table_Access) is
      Old, Next : Node_Access;
   begin
      if T /= null then
         Next := T.Head;
         T.Head := null;
         T.Tail := null;
         T.Length := 0;
         if T.Size > 0 then
            for B in 0 .. T.Size - 1 loop
               T.Buckets (B) := null;
            end loop;
         end if;
         while Next /= null loop
            Old := Next;
            Next := Next.After;
            Free_Node (Old);
         end loop;
      end if;
   end Clear;

   procedure Free (T : in out Table_Access) is
   begin
      Check_Cursors (T);
      if T /= null then
         Clear (T);
         if T.Buckets /= null then
            Free (T.Buckets);
         end if;
         Deallocate (T);
      end if;
   end Free;

   function Copy (T : Table_Access) return Table_Access is
      Result   : Table_Access;
      Next     : Node_Access;
      New_Node : Node_Access;
      Inserted : Boolean;
   begin
      if Length (T) > 0 then
         Reserve (Result, T.Length);
         Next := T.Head;
         while Next /= null loop
            Insert (Result, Next.Key.all, New_Node, Inserted);
            if Next.Element /= null then
               New_Node.Element := new Element_Type'(Next.Element.all);
            end if;
            Next := Next.After;
         end loop;
      end if;
      return Result;
   end Copy;

   procedure Check_Cursors (T : Table_Access) is
   begin
      if T /= null then
         Tampering.Check_Cursors (T.Counts);
      end if;
   end Check_Cursors;

   procedure Check_Elements (T : Table_Access) is
   begin
      if T /= null then
         Tampering.Check_Elements (T.Counts);
      end if;
   end Check_Elements;

end Ada.Containers.Hash_Tables;
