procedure Aspects is
   Yes : Boolean := True;
   No  : constant Boolean := 1 > 2;

   procedure Good (P : access procedure (N : Integer)) is null
     with Allows_Exit => not No, Parallel_Iterator => No;
   procedure None is null
     with Allows_Exit;                           --  no parameter for a body
   procedure Two (P, Q : access procedure (N : Integer)) is null
     with Parallel_Iterator;                     --  two such parameters
   procedure Not_Static (P : access procedure (N : Integer)) is null
     with Allows_Exit => Yes;                    --  not static
   procedure Both (P : access procedure (N : Integer)) is null
     with Allows_Exit, Parallel_Iterator;        --  not both

   protected Store is
      entry Each (P : access procedure (N : Integer))
        with Allows_Exit;                        --  not for an entry
   end Store;
   protected body Store is
      entry Each (P : access procedure (N : Integer)) when True is
      begin
         null;
      end Each;
   end Store;

   package Drawers is
      type Drawer is interface;
      procedure Search
        (D : Drawer; P : access procedure (N : Integer)) is abstract
        with Allows_Exit;
      type Small is new Drawer with null record;
      overriding procedure Search
        (D : Small; P : access procedure (N : Integer))  --  must allow exit
        is null;
   end Drawers;
begin
   null;
end Aspects;
