--  Private types and private extensions, 7.3 (7), and formal types, 12.5
procedure Views is
   package P is
      type Lim   is limited interface;
      type Sync  is synchronized interface;
      type Tasks is task interface;
      type Prots is protected interface;
      type Root  is tagged limited null record;

      type V1 is synchronized new Lim with private;
      type V2 is synchronized new Lim and Sync with private;
      type V3 is limited new Lim with private;
      type V4 is limited private;
      type V5 is synchronized new Lim with private;      --  not synchronized
      type V6 is limited new Lim with private;           --  synchronized
      type V7 is tagged limited private;                 --  not tagged
      type V8 is tagged limited private;                 --  has an interface
      type V9 is limited new Root and Lim with private;  --  lacks an interface
      type W1 is limited new Sync with private;          --  "synchronized"
      type W2 is synchronized new Root with private;     --  not an interface
      type W3 is synchronized new Tasks and Prots with private;   --  both
   private
      task type V1 is new Lim with end V1;
      protected type V2 is new Sync and Lim with end V2;
      type V3 is limited new Lim with null record;
      task type V4 is new Lim with end V4;
      type V5 is limited new Lim with null record;
      protected type V6 is new Lim with end V6;
      task type V7 is end V7;
      type V8 is limited new Lim with null record;
      type V9 is limited new Root with null record;
      task type W1 is new Sync with end W1;
      type W2 is new Root with null record;
      task type W3 is new Tasks with end W3;
   end P;
begin
   null;
end Views;
