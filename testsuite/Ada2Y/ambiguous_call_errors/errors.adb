--  Calls that fit two visible subprograms (RM 8.4 (11), 8.6)

procedure Errors is

   package A is
      procedure P is null;
      procedure Q (X : Integer) is null;
      procedure Only_A is null;
   end A;

   package B is
      procedure P (Z : Integer := 3) is null;
      procedure Q (X : Integer; Y : Integer := 0) is null;
   end B;

   package R1 is
      procedure Same renames A.Only_A;
      procedure Twice (X : Integer) renames A.Q;
      function Get return Integer is (1);
   end R1;

   package R2 is
      procedure Same renames A.Only_A;
      procedure Twice (X : Integer) renames R1.Twice;
      function Get return Integer renames R1.Get;
      procedure Only_A renames A.Only_A;
   end R2;

   procedure Local is null;
   procedure Local (X : Integer := 1) is null;

   procedure Inner is
      use A, B;
      procedure P is null;                                -- OK.
   begin
      P (1);                                              -- OK.
      P;                                                  -- ERROR:
   end Inner;

   procedure Hiding is
      use R1, R2;
      procedure Same renames A.Only_A;                    -- OK.
   begin
      Same;                                               -- OK.
   end Hiding;

   N : Integer;
begin
   Local;                                                 -- ERROR:
   Local (2);                                             -- OK.
   declare
      use A, B;
   begin
      P;                                                  -- ERROR:
      P (4);                                              -- OK.
      A.P;                                                -- OK.
      Q (1);                                              -- ERROR:
      Q (1, 2);                                           -- OK.
      Q (X => 1);                                         -- ERROR:
      B.Q (1);                                            -- OK.
   end;
   declare
      use R1, R2;
   begin
      Same;                                               -- ERROR:
      R1.Same;                                            -- OK.
      Twice (1);                                          -- ERROR:
      N := Get;                                           -- ERROR:
      N := R2.Get;                                        -- OK.
      Only_A;                                             -- OK.
   end;
   declare
      use A, R2;
   begin
      Only_A;                                             -- ERROR:
   end;
   declare
      use R1;
   begin
      Same;                                               -- OK.
      N := Get;                                           -- OK.
   end;
end Errors;
