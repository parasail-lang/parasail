--  Class-wide expressions in other places (RM 3.9.2 (9/1), 4.7 (3))
procedure Others_Too is
   package Pack is
      type Root is tagged null record;
      function Get return Root'Class;
   private
      function Get return Root'Class is (Root'(null record));
   end Pack;
   use Pack;

   C : Root'Class := Get;
   type Ref is access Root;

   function F_1 return Root is (C);                                -- ERROR:
   function F_2 (X : Root := C) return Integer is (1);             -- ERROR:
   V_1 : constant Root := Get;                                     -- ERROR:
   V_2 : Ref := new Root'(C);                                      -- ERROR:
   V_3 : Root := Root'(C);                                         -- ERROR:
   V_4 : Root renames C;                                           -- ERROR:
   V_5 : Root := Root (Get);                                       -- OK.
   V_6 : Ref := new Root'(Root (C));                               -- OK.
begin
   V_5 := (C);                                                     -- ERROR:
end Others_Too;
