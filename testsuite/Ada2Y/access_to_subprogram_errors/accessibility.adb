--  Accessibility levels of subprograms and access types, RM 3.10.2 (32/5) and
--  4.6 (24.25/6).  The places marked as errors are illegal.
procedure Accessibility is
   type Proc is access procedure;
   type Prot is access protected procedure;
   procedure Hi is null;
   P : Proc := Hi'Access;
   V : Prot;
   O : access procedure := Hi'Access;

   procedure Run (C : access procedure) is
      L : access procedure := C;                                    -- ERROR:
   begin
      C.all;
      P := Proc (C);                                                -- ERROR:
      P := C.all'Access;                                            -- ERROR:
   end Run;

   protected type Pt is
      procedure S;
   end Pt;
   protected body Pt is
      procedure S is null;
   end Pt;

   function Result return Proc is
      procedure Inner is null;
   begin
      return Inner'Access;                                          -- ERROR:
   end Result;

   package Pack is
      type In_Package is access procedure;
      procedure Op is null;
   end Pack;

   type Rec is record
      C : access procedure;
   end record;
   R : Rec := (C => Hi'Access);                                     -- OK.

   procedure Nested is
      type Local is access procedure;
      type Derived is new Proc;
      L : Local := Hi'Access;                                       -- OK.
      D : Derived := Hi'Access;                                     -- OK.
      X : Pack.In_Package := Pack.Op'Access;                        -- OK.
      Obj : Pt;
      procedure Inner is null;
   begin
      L := Inner'Access;                                            -- OK.
      P := Inner'Access;                                            -- ERROR:
      O := Inner'Access;                                            -- ERROR:
      D := Inner'Access;                                            -- ERROR:
      X := Inner'Access;                                            -- ERROR:
      R.C := Inner'Access;                                          -- ERROR:
      R := (C => Inner'Access);                                     -- ERROR:
      V := Obj.S'Access;                                            -- ERROR:
      P := Pack.Op'Access;                                          -- OK.
      P := Proc (D);                                                -- OK.
      P := Proc (L);                                                -- ERROR:
      L := Local (P);                                               -- OK.
      Run (Inner'Access);                                           -- OK.
      declare
         procedure In_Block is null;
         type Block_Type is access procedure;
         B : Block_Type := In_Block'Access;                         -- OK.
      begin
         L := In_Block'Access;                                      -- ERROR:
         B := Inner'Access;                                         -- OK.
      end;
   end Nested;
begin
   Nested;
end Accessibility;
