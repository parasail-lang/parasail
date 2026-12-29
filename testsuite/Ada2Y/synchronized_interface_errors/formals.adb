--  Formal interfaces and formal derived types, 12.5.1 and 12.5.5
procedure Formals is
   package P is
      type Plain is interface;
      type Lim   is limited interface;
      type Sync  is synchronized interface;
      type S2    is synchronized interface and Lim;
      type Tasks is task interface;
      type Abs_T is abstract tagged null record;
      type Con   is new Plain with null record;
      type L_Con is limited new Lim with null record;
      task type T is new S2 with end T;
      task type U;
   end P;

   package body P is
      task body T is begin null; end T;
      task body U is begin null; end U;
   end P;
   use P;

   generic
      type I is synchronized interface;
   package G_Sync is end G_Sync;
   generic
      type I is synchronized interface and Lim;
   package G_Sync_Lim is end G_Sync_Lim;
   generic
      type D is new Plain with private;
   package G_Derived is end G_Derived;
   generic
      type D is synchronized new Lim with private;
   package G_Sync_Derived is end G_Sync_Derived;
   generic
      type F is tagged private;
   package G_Tagged is end G_Tagged;
   generic
      type D is limited new Sync with private;           --  "synchronized"
      type E is synchronized new Plain with private;     --  not limited
   package G_Wrong is end G_Wrong;

   package OK1 is new G_Sync (Sync);
   package OK2 is new G_Sync (S2);
   package OK3 is new G_Sync_Lim (S2);
   package OK4 is new G_Derived (Con);
   package OK5 is new G_Sync_Derived (T);
   package OK6 is new G_Tagged (Con);

   package E1 is new G_Sync (Lim);              --  limited
   package E2 is new G_Sync (Tasks);            --  task
   package E3 is new G_Sync (Con);              --  not an interface
   package E4 is new G_Sync_Lim (Sync);         --  not derived from Lim
   package E5 is new G_Sync_Derived (L_Con);    --  not synchronized
   package E6 is new G_Sync_Derived (U);        --  not derived from Lim
   package E7 is new G_Tagged (Abs_T);          --  abstract
begin
   null;
end Formals;
