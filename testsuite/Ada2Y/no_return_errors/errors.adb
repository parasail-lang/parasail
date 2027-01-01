--  Mistakes with nonreturning subprograms (RM 6.5.1)
procedure Errors is

   Var : Boolean := True;
   procedure Not_Static with No_Return => Var;                     -- ERROR:
   procedure Not_Static is
   begin
      raise Program_Error;
   end Not_Static;

   procedure Returns (N : Integer) with No_Return;
   procedure Returns (N : Integer) is
      procedure Inner is
      begin
         return;                                                   -- OK.
      end Inner;
   begin
      if N > 0 then
         Inner;
         return;                                                   -- ERROR:
      end if;
      raise Constraint_Error;
   end Returns;

   generic
   procedure Gen with No_Return;
   procedure Gen is
   begin
      return;                                                      -- ERROR:
   end Gen;

   function Fail return Integer with No_Return;
   function Fail return Integer is
   begin
      return raise Program_Error;                                  -- OK.
   end Fail;

   function Value (N : Integer) return Integer with No_Return;
   function Value (N : Integer) return Integer is
   begin
      case N is
         when 1 =>
            return Fail;                                           -- OK.
         when 2 =>
            return N;                                              -- ERROR:
         when 3 =>
            return Fail + 1;                                       -- ERROR:
         when 4 =>
            return Integer'Max (1, 2);                             -- ERROR:
         when 5 =>
            return Result : Integer do                             -- ERROR:
               Result := Fail;
            end return;
         when others =>
            return (Value (N - 1));                                -- OK.
      end case;
   end Value;

   procedure Null_Proc is null with No_Return;                     -- ERROR:

   procedure Plain (N : Integer) is null;

   procedure Good_Body (N : Integer) with No_Return;
   procedure Good_Body (N : Integer) renames Returns;              -- OK.

   procedure Bad_Body (N : Integer) with No_Return;
   procedure Bad_Body (N : Integer) renames Plain;                 -- ERROR:

   procedure Not_A_Body (N : Integer) renames Plain;               -- OK.

   package Pack is
      type Root is tagged null record;
      procedure Stop (X : Root) with No_Return;
      procedure Go (X : Root);

      type Good is new Root with null record;
      overriding procedure Stop (X : Good) with No_Return;         -- OK.
      overriding procedure Go (X : Good) with No_Return;           -- OK.

      type Bad is new Root with null record;
      overriding procedure Stop (X : Bad);                         -- ERROR:

      type Middle is new Root with null record;
      type Last is new Middle with null record;
      overriding procedure Stop (X : Last);                        -- ERROR:

      type Iface is interface;
      procedure Halt (X : Iface) is abstract with No_Return;
      type Impl is new Iface with null record;
      overriding procedure Halt (X : Impl);                        -- ERROR:

      type Number is range 1 .. 10;
      procedure Stop (X : Number) with No_Return;
      type New_Number is new Number;
      overriding procedure Stop (X : New_Number);                  -- OK.
   end Pack;

   package body Pack is
      procedure Stop (X : Root) is
      begin
         raise Program_Error;
      end Stop;
      procedure Go (X : Root) is null;

      overriding procedure Stop (X : Good) is
      begin
         raise Program_Error;
      end Stop;
      overriding procedure Go (X : Good) is
      begin
         raise Program_Error;
      end Go;

      overriding procedure Stop (X : Bad) is null;
      overriding procedure Stop (X : Last) is null;
      overriding procedure Halt (X : Impl) is null;

      procedure Stop (X : Number) is
      begin
         raise Program_Error;
      end Stop;
      overriding procedure Stop (X : New_Number) is null;
   end Pack;

begin
   null;
end Errors;
