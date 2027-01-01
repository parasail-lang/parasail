--  Rules of AI22-0090-1 and AI22-0093-1
procedure Errors_2y is

   procedure Stop is
   begin
      raise Program_Error;
   end Stop;

   procedure Halt with No_Return;
   procedure Halt is
   begin
      raise Program_Error;
   end Halt;

   generic
      with procedure Action with No_Return;
   package Gen is
      procedure Run with No_Return;
   end Gen;
   package body Gen is
      procedure Run renames Action;                                -- OK.
   end Gen;

   package Good is new Gen (Halt);                                 -- OK.
   package Bad is new Gen (Stop);                                  -- ERROR:

   generic
   procedure Gen_Proc with No_Return;
   procedure Gen_Proc is
   begin
      raise Program_Error;
   end Gen_Proc;

   generic
   procedure Gen_Plain;
   procedure Gen_Plain is null;

   procedure Inst_1 is new Gen_Proc with No_Return;                -- OK.
   procedure Inst_2 is new Gen_Proc with No_Return => False;       -- ERROR:
   procedure Inst_3 is new Gen_Plain with No_Return;               -- ERROR:
   procedure Inst_4 is new Gen_Plain with No_Return => False;      -- OK.

   procedure Null_1 is null with No_Return => False;               -- OK.
   procedure Null_2 with No_Return;
   procedure Null_2 is null;                                       -- ERROR:

   function Fail return Integer is (raise Program_Error)           -- OK.
     with No_Return;
   function Fail_Too return Integer is ((Fail)) with No_Return;    -- OK.
   function Three return Integer is (3) with No_Return;            -- ERROR:

begin
   null;
end Errors_2y;
