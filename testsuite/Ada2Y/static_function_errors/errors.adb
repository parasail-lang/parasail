--  Rules for static expression functions (RM 6.8, 4.9)
procedure Errors is

   Var : Integer := 3;
   Con : constant Integer := 4;
   Yes : Boolean := True;
   subtype Dynamic is Integer range 1 .. Var;
   type Rec is record
      C : Integer;
   end record;

   function Plain (X : Integer) return Integer is (X + 1);          -- OK.
   function Good (X : Integer) return Integer is (X + Con)          -- OK.
     with Static;

   function F_1 (X : Integer) return Integer is (X)
     with Static => Yes;                                            -- ERROR:
   function F_2 (X : Integer) return Integer
     with Static;                                                   -- ERROR:
   function F_2 (X : Integer) return Integer is (X);
   function F_3 (X : Integer) return Integer;
   function F_3 (X : Integer) return Integer is (X)
     with Static;                                                   -- ERROR:
   procedure P_4 is null
     with Static;                                                   -- ERROR:

   function F_5 (X : Integer) return Integer is
     (X + Var)                                                      -- ERROR:
     with Static;
   function F_6 (X : Integer) return Integer is
     (Plain (X))                                                    -- ERROR:
     with Static;
   function F_7 (X : Integer) return Integer is
     (if X = 0 then 1 else F_7 (X - 1))                             -- ERROR:
     with Static;

   function F_8 (X : in out Integer) return Integer is (3)
     with Static;                                                   -- ERROR:
   function F_9 (X : Dynamic) return Integer is (3)
     with Static;                                                   -- ERROR:
   function F_10 (X : Rec) return Integer is (3)
     with Static;                                                   -- ERROR:
   function F_11 (X : Integer) return Dynamic is (3)
     with Static;                                                   -- ERROR:

   function F_12 (X : Integer) return Integer is (X)
     with Static, Pre => X > 3;                                     -- ERROR:
   function F_13 (X : Integer) return Integer is (X)
     with Static, Post => F_13'Result > 3;                          -- ERROR:
   function F_14 (X : Integer) return Integer is (X)                -- OK.
     with Static => False, Pre => X > 3;

   type T_1 is range 1 .. Good (1);                                 -- OK.
   type T_2 is range 1 .. Good (Var);                               -- ERROR:
   type T_3 is range 1 .. Plain (1);                                -- ERROR:
   type T_4 is range 1 .. F_14 (5);                                 -- ERROR:
   N_1 : constant := Good (1);                                      -- OK.
   N_2 : constant := Plain (1);                                     -- ERROR:

begin
   case Var is
      when Good (1) => null;                                        -- OK.
      when 5 => null;                                               -- ERROR:
      when others => null;
   end case;
end Errors;
