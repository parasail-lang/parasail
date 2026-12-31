--  Global and Nonblocking of a type with contracts still concern the calls
procedure Effects is
   X : Integer := 0;
   type Quiet is access procedure (N : Integer)
     with Global => null, Nonblocking, Pre => N > 0;
   type Loud is access procedure (N : Integer)
     with Global => in out all, Nonblocking => False, Pre => N > 0;

   procedure Set (N : Integer) with Nonblocking => False is
   begin
      X := N;
   end Set;

   procedure Skip (N : Integer) is null
     with Global => null, Nonblocking;

   procedure Try (Q : Quiet; L : Loud) with Global => null, Nonblocking is
   begin
      Q (1);
      L (1);                                                --  Error
   end Try;

   Q : Quiet := Skip'Access;
   L : Loud := Set'Access;
begin
   Q := Set'Access;                                         --  Error
   Try (Q, L);
end Effects;
