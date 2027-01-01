--  Class-wide expressions where a specific type is expected (RM 3.9.2, 4.5.7)
procedure Errors is

   package Pack is
      type Root is tagged null record;
      procedure Op (X : Root; Y : Root);
      type Left is new Root with null record;
      type Right is new Root with null record;
      type Stranger is tagged null record;
   end Pack;
   package body Pack is
      procedure Op (X : Root; Y : Root) is null;
   end Pack;
   use Pack;

   Yes : Boolean := True;
   T : Root;
   L : Left;
   R : Right;
   S : Stranger;
   C : Root'Class := L;

   procedure Wide (X : Root'Class) is null;

   V1 : Root := (if Yes then T else Root (L));                     -- OK.
   V2 : Root := (if Yes then T else L);                            -- ERROR:
   V3 : Root := (if Yes then T else C);                            -- ERROR:
   V4 : Root := C;                                                 -- ERROR:
   V5 : Root'Class := (if Yes then L else R);                      -- OK.
   V6 : Root'Class := (case Yes is when True => L,                 -- OK.
                                   when False => C);

begin
   V1 := (case Yes is when True => T, when False => R);            -- ERROR:
   Wide ((if Yes then L else S));                                  -- ERROR:
   Wide ((if Yes then L else C));                                  -- OK.
   Op (T, T);                                                      -- OK.
   Op (C, C);                                                      -- OK.
   V1 := Root (C);                                                 -- OK.
end Errors;
