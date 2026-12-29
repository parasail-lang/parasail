--  Calls through an interface and the aspect Global (RM 6.1.2)
procedure Global_Calls is
   package P is
      Count : Integer := 0;
      type Buffer is synchronized interface;
      procedure Put (B : in out Buffer; N : Integer) is abstract
        with Synchronization => By_Entry, Global => in out Count;
      procedure Fast (B : in out Buffer) is abstract
        with Synchronization => By_Entry, Global => null;
   end P;
   use P;
   procedure A (B : in out Buffer'Class) with Global => null;
   procedure A (B : in out Buffer'Class) is
   begin
      B.Put (1);                  --  Wrong
      B.Fast;                     --  Right
   end A;
   procedure T (B : in out Buffer'Class) with Global => null;
   procedure T (B : in out Buffer'Class) is
   begin
      select
         B.Put (1);               --  Wrong
      or
         delay 1.0;
      end select;
      select
         B.Fast;                  --  Right
      else
         null;
      end select;
   end T;
   procedure U (B : in out Buffer'Class) with Global => null;
   procedure U (B : in out Buffer'Class) is
   begin
      select
         B.Put (1);               --  Wrong
      then abort
         null;
      end select;
   end U;
begin null; end Global_Calls;
