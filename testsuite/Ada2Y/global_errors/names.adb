--  Aspects that are not legal by themselves
procedure Names is

   package P is
      A, B : Integer := 0;
      Limit : constant Integer := 10;

      procedure P1 with Global => in out A;
      procedure P2 with Global => in out Missing;          --  ERROR
      procedure P3 with Global => in out Limit;            --  OK, an object
      procedure P4 with Global => (in A; in out A);        --  ERROR
      procedure P5 with Global => (in all; out B);
      procedure P6 with Global => in out P1;               --  ERROR
      procedure P7 with Global'Class => null;              --  ERROR

      type T is range 1 .. 10
        with Global => null;                               --  ERROR
   end P;

   package body P is
      procedure P1 is null;
      procedure P2 is null;
      procedure P3 is null;
      procedure P4 is null;
      procedure P5 is null;
      procedure P6 is null;
      procedure P7 is null;
   end P;
begin
   P.P1;
end Names;
