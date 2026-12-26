with Ada.Unchecked_Deallocation;
package body Sorted_Trees is

   Num_Nodes : Natural := 0;

   function Nodes_In_Use return Natural is (Num_Nodes);

   procedure Free is new Ada.Unchecked_Deallocation (Node, Link);

   function Find (T : Tree; K : Key) return Link is
      Next : Link := T.Root;
   begin
      while Next /= null loop
         if K < Next.K then
            Next := Next.Left;
         elsif Next.K < K then
            Next := Next.Right;
         else
            exit;
         end if;
      end loop;
      return Next;
   end Find;

   procedure Insert (T : in out Tree; K : Key; V : Value) is

      procedure Insert_Below (L : in out Link) is
      begin
         if L = null then
            L := new Node'(K, V, null, null);
            Num_Nodes := Num_Nodes + 1;
            T.Size := T.Size + 1;
         elsif K < L.K then
            Insert_Below (L.Left);
         elsif L.K < K then
            Insert_Below (L.Right);
         else
            L.V := V;
         end if;
      end Insert_Below;

   begin
      Insert_Below (T.Root);
   end Insert;

   function Contains (T : Tree; K : Key) return Boolean is
     (Find (T, K) /= null);

   function Element (T : Tree; K : Key) return Value is
      Found : constant Link := Find (T, K);
   begin
      if Found = null then
         raise Not_Found;
      end if;
      return Found.V;
   end Element;

   function Size (T : Tree) return Natural is (T.Size);

   function Height (T : Tree) return Natural is
      function Height_Of (L : Link) return Natural is
        (if L = null then 0
         else 1 + Natural'Max (Height_Of (L.Left), Height_Of (L.Right)));
   begin
      return Height_Of (T.Root);
   end Height;

   procedure Iterate (T : Tree) is
      procedure Visit (L : Link) is
      begin
         if L /= null then
            Visit (L.Left);
            Process (L.K, L.V);
            Visit (L.Right);
         end if;
      end Visit;
   begin
      Visit (T.Root);
   end Iterate;

   overriding procedure Adjust (T : in out Tree) is
      function Copy (L : Link) return Link is
      begin
         if L = null then
            return null;
         end if;
         Num_Nodes := Num_Nodes + 1;
         return new Node'(L.K, L.V, Copy (L.Left), Copy (L.Right));
      end Copy;
   begin
      T.Root := Copy (T.Root);
   end Adjust;

   overriding procedure Finalize (T : in out Tree) is
      procedure Free_All (L : in out Link) is
      begin
         if L /= null then
            Free_All (L.Left);
            Free_All (L.Right);
            Free (L);
            Num_Nodes := Num_Nodes - 1;
         end if;
      end Free_All;
   begin
      Free_All (T.Root);
      T.Size := 0;
   end Finalize;

end Sorted_Trees;
