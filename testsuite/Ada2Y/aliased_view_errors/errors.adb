--  X'Access is only for an aliased view of an object (RM 3.10.2)

procedure Errors is

   type Ptr is access all Integer;
   type Const_Ptr is access constant Integer;
   type Vec is array (1 .. 3) of Integer;
   type Aliased_Vec is array (1 .. 3) of aliased Integer;
   type Rec is record
      Plain : Integer := 0;
      Is_Aliased : aliased Integer := 0;
   end record;
   type Rec_Ptr is access all Rec;
   type Root is tagged null record;
   type Root_Ptr is access all Root;
   type Class_Ptr is access all Root'Class;
   type Pool_Ptr is access Integer;

   task type Worker;
   type Worker_Ptr is access all Worker;
   task body Worker is
   begin
      null;
   end Worker;

   type Disc (D : access Integer) is limited null record;

   X : Integer := 1;
   Y : aliased Integer := 2;
   C : constant Integer := 3;
   CA : aliased constant Integer := 4;
   V : Vec := (others => 0);
   VA : aliased Vec := (others => 0);
   AV : Aliased_Vec := (others => 0);
   R : Rec;
   RA : aliased Rec;
   T : Root;
   TA : aliased Root;
   W : Worker;
   Pool : Pool_Ptr := new Integer'(5);
   Re_X : Integer renames X;
   Re_Y : Integer renames Y;
   Re_E : Integer renames AV (2);
   Re_V : Integer renames V (2);

   P : Ptr;
   CP : Const_Ptr;
   RP : Rec_Ptr;
   TP : Root_Ptr;
   KP : Class_Ptr;
   WP : Worker_Ptr;

   D1 : Disc (X'Access);                                  -- ERROR:
   D2 : Disc (Y'Access);                                  -- OK.

   procedure Take (Q : access Integer) is null;

   procedure Params
     (A : in out Integer; B : aliased in out Integer;
      E : in out Rec; F : in out Root; G : in out Root'Class) is
   begin
      P := A'Unchecked_Access;                            -- ERROR:
      P := B'Unchecked_Access;                            -- OK.
      RP := E'Unchecked_Access;                           -- ERROR:
      P := E.Plain'Unchecked_Access;                      -- ERROR:
      P := E.Is_Aliased'Unchecked_Access;                 -- OK.
      TP := F'Unchecked_Access;                           -- OK.
      KP := G'Unchecked_Access;                           -- OK.
   end Params;

   function Extended return Rec is
   begin
      return Result : Rec do
         RP := Result'Unchecked_Access;                   -- ERROR:
         P := Result.Is_Aliased'Unchecked_Access;         -- OK.
      end return;
   end Extended;

begin
   P := X'Access;                                         -- ERROR:
   P := X'Unchecked_Access;                               -- ERROR:
   P := Y'Access;                                         -- OK.
   CP := C'Access;                                        -- ERROR:
   CP := CA'Access;                                       -- OK.
   P := V (1)'Access;                                     -- ERROR:
   P := VA (1)'Access;                                    -- ERROR:
   P := AV (1)'Access;                                    -- OK.
   RP := R'Access;                                        -- ERROR:
   RP := RA'Access;                                       -- OK.
   P := R.Plain'Access;                                   -- ERROR:
   P := RA.Plain'Access;                                  -- ERROR:
   P := R.Is_Aliased'Access;                              -- OK.
   TP := T'Access;                                        -- ERROR:
   KP := T'Access;                                        -- ERROR:
   KP := TA'Access;                                       -- OK.
   WP := W'Access;                                        -- ERROR:
   P := Pool.all'Access;                                  -- OK.
   RP := RP.all'Access;                                   -- OK.
   P := RP.Plain'Access;                                  -- ERROR:
   P := Re_X'Access;                                      -- ERROR:
   P := Re_Y'Access;                                      -- OK.
   P := Re_E'Access;                                      -- OK.
   P := Re_V'Access;                                      -- ERROR:
   Take (X'Access);                                       -- ERROR:
   Take (Y'Access);                                       -- OK.
   for E of V loop
      P := E'Unchecked_Access;                            -- ERROR:
   end loop;
   for E of AV loop
      P := E'Unchecked_Access;                            -- OK.
   end loop;
end Errors;
