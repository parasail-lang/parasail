with Ada.Text_IO; use Ada.Text_IO;

--  Profiles of access types that have parameters or results of other
--  access-to-subprogram types (RM 3.10)

procedure Higher_Order is
   type Func is access function (I : Integer) return Integer;
   type Folder is access function (F : Func; N : Integer) return Integer;
   type Maker is access function (N : Integer) return Func;
   type User is access procedure (F : Folder; M : Maker);

   function Twice (I : Integer) return Integer is (2 * I);
   function Square (I : Integer) return Integer is (I * I);

   function Sum (F : Func; N : Integer) return Integer is
     (if N = 0 then 0 else F (N) + Sum (F, N - 1));

   function Choose (N : Integer) return Func is
   begin
      if N = 1 then
         return Twice'Access;
      else
         return Square'Access;
      end if;
   end Choose;

   procedure Show (F : Folder; M : Maker) is
   begin
      Put_Line (F (M (1), 3)'Image & F.all (M.all (2), 3)'Image);
   end Show;

   V : constant User := Show'Access;
begin
   V (Sum'Access, Choose'Access);
end Higher_Order;
