--  Kinds of interfaces, and what can be derived from them: 3.9.4, 9.1, 9.4
procedure Kinds is
   package P is
      type Plain  is interface;
      type Lim    is limited interface;
      type Sync   is synchronized interface;
      type Tasks  is task interface;
      type Prots  is protected interface;
      type Root   is tagged null record;
      type L_Root is tagged limited null record;
      type Number is range 1 .. 10;

      --  These are correct
      type S1 is synchronized interface and Lim;
      type T1 is task interface and Lim and Sync and S1;
      type P1 is protected interface and Sync and Prots;
      type E1 is new Root and Plain and Lim with null record;
      type E2 is limited new Lim with null record;
      type E3 is new Lim with null record;
      type E4 is new L_Root and Lim with null record;
      task type T2 is new Lim and Tasks with end T2;
      protected type P2 is new Prots and S1 with end P2;
   end P;

   package Q is
      use P;
      type I1 is limited interface and Plain;        --  not limited
      type I2 is task interface and Prots;           --  protected
      type I3 is protected interface and Tasks;      --  task
      type I4 is synchronized interface and Tasks;   --  task
      type I5 is limited interface and Sync;         --  synchronized
      type I6 is interface and Root;                 --  not an interface
      type I7 is interface and Number;               --  not an interface
      type E1 is new Root and Sync with null record;    --  synchronized
      type E2 is limited new Lim and Plain with null record;  --  not limited
      type E3 is new L_Root and Plain with null record;       --  not limited
      type E4 is new Root and Root with null record;    --  not an interface
      type E5 is new T2 with null record;               --  a task type
      type E6 is new Number with null record;           --  not tagged
      task type T3 is new Prots with end T3;            --  protected
      task type T4 is new Plain with end T4;            --  not limited
      protected type P3 is new Tasks with end P3;       --  task
      protected P4 is new Root with end P4;             --  not an interface
   end Q;
begin
   null;
end Kinds;
