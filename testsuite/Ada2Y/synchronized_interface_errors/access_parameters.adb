--  The same aspects for subprograms with access parameters, and for those with
--  a class-wide precondition
procedure Access_Parameters is
   package P is
      Count : Integer := 0;
      type Root is tagged null record;
      procedure Chk (B : in out Root; N : Integer)
        with Pre'Class => N > 0, Global => in out Count, Nonblocking => False;
      procedure Acc (B : access Root)
        with Global => in out Count, Nonblocking => False;
      procedure Quiet (B : access Root)
        with Global => null, Nonblocking;
   end P;
   package body P is
      procedure Chk (B : in out Root; N : Integer) is begin Count := N; end Chk;
      procedure Acc (B : access Root) is begin Count := 1; end Acc;
      procedure Quiet (B : access Root) is null;
   end P;
   use P;
   procedure G (B : access Root'Class) with Global => null;
   procedure G (B : access Root'Class) is
   begin
      B.Chk (2);     --  Wrong
      B.Acc;         --  Wrong
      Acc (B);       --  Wrong
      B.Quiet;       --  Right
   end G;
   procedure N (B : access Root'Class) with Nonblocking;
   procedure N (B : access Root'Class) is
   begin
      B.Chk (2);     --  Wrong
      B.Acc;         --  Wrong
      Acc (B);       --  Wrong
      B.Quiet;       --  Right
   end N;
begin
   null;
end Access_Parameters;
