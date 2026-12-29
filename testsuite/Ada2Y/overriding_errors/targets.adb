--  Targets of requeue and select statements, RM 9.5.4, 9.7.2, 9.7.4
procedure Targets is
   package P is
      type Source is synchronized interface;
      procedure Get (S : in out Source; N : Integer) is abstract
        with Synchronization => By_Entry;
      procedure Class_Wide (S : in out Source'Class; N : Integer) is null;
   end P;
   use P;

   protected type Cell is
      entry A (N : Integer);
      entry B (N : Float);
      entry C;
      procedure Set (N : Integer);
   end Cell;

   protected body Cell is
      entry A (N : Integer) when True is
      begin
         requeue B;                                             --  Wrong
      end A;
      entry B (N : Float) when True is
      begin
         requeue C;                                             --  Right
      end B;
      entry C when True is
      begin
         requeue A;                                             --  Wrong
      end C;
      procedure Set (N : Integer) is null;
   end Cell;

   task type Router (To : access Source'Class; Next : access Cell) is
      entry E (N : Integer);
      entry F (N : Float);
   end Router;

   task body Router is
      procedure Use_It (Fixed : Cell) is null;
      Local : Cell;
   begin
      accept E (N : Integer) do
         requeue To.Get;                                        --  Right
      end E;
      accept F (N : Float) do
         requeue To.Get;                                        --  Wrong
      end F;
      accept E (N : Integer) do
         requeue Next.A with abort;                             --  Right
      end E;
      accept E (N : Integer) do
         requeue Cell'(Local).A;                                --  Wrong
      end E;
   end Router;

   procedure Call (S : in out Source'Class; C : in out Cell) is
      procedure Renamed (N : Integer) renames C.A;
   begin
      select
         S.Get (1);                                             --  Right
      else
         null;
      end select;
      select
         Renamed (1);                                           --  Right
      or
         delay 1.0;
      end select;
      select
         Class_Wide (S, 1);                                     --  Wrong
      else
         null;
      end select;
      select
         C.Set (1);                                             --  Wrong
      then abort
         null;
      end select;
   end Call;
begin
   null;
end Targets;
