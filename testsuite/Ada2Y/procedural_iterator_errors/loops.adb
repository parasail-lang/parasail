procedure Loops is
   procedure Each (P : access procedure (N : Integer)) is null;
   procedure Update (P : access procedure (N : in out Integer)) is null;
   procedure Each_In_Parallel (P : access procedure (N : Integer)) is null
     with Parallel_Iterator;
   procedure Each_Exitable (P : access procedure (N : Integer)) is null
     with Allows_Exit;

   type Action is access procedure (N : Integer);
   procedure Named (P : Action) is null;
   function Total (P : access procedure (N : Integer)) return Integer is (0);
   procedure Print (N : Integer) is null;

   protected Store is
      entry Each_Item (P : access procedure (N : Integer));
   end Store;
   protected body Store is
      entry Each_Item (P : access procedure (N : Integer)) when True is
      begin
         null;
      end Each_Item;
   end Store;

   type Iterating is access procedure (P : access procedure (N : Integer));
   Chosen : Iterating := Each'Access;

   task Server is
      entry Stop;
   end Server;
   task body Server is
   begin
      for (N) of Each loop
         accept Stop;                            --  not in a loop body
      end loop;
   end Server;
begin
   for (N) of Named loop null; end loop;         --  not anonymous
   for (N) of Total loop null; end loop;         --  a function
   for (N) of Store.Each_Item loop null; end loop;  --  an entry
   for (N) of Chosen loop null; end loop;        --  needs (<>)
   for (N) of Chosen (<>) loop null; end loop;
   for (N, M) of Each loop null; end loop;       --  one parameter
   for (N : Float) of Each loop null; end loop;  --  Integer
   for (N : Integer) of Update loop null; end loop;  --  "in out"
   for (N) of Each loop
      N := 1;                                    --  a constant
   end loop;
   for (N) of Each_In_Parallel loop null; end loop;     --  parallel
   parallel for (N) of Each loop null; end loop;        --  not parallel
   Each_In_Parallel (Print'Access);              --  needs Parallel_Calls
   for (N) of Each loop
      exit when N = 3;                           --  doesn't allow exit
   end loop;
   Outer :
   for (N) of Each loop
      for (M) of Each_Exitable loop
         exit when M = 3;
         exit Outer when N = M;                  --  Outer doesn't allow it
      end loop;
   end loop Outer;
   for (N) of Each_Exitable loop
      return;
   end loop;
end Loops;
