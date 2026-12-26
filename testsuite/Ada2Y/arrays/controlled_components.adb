--  Arrays with controlled components: each one is adjusted and finalized
--  separately

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
procedure Controlled_Components is
   type Arr is array (1 .. 3) of Unbounded_String;
   type Un is array (Positive range <>) of Unbounded_String;
   type Mat is array (1 .. 2, 1 .. 2) of Unbounded_String;
   function "+" (S : String) return Unbounded_String renames To_Unbounded_String;
   function Get return Un is ((+"g1", +"g2"));
   procedure Show (U : Un) is begin for E of U loop Put (To_String (E) & " "); end loop; New_Line; end Show;
   A : Arr := (others => +"abc");
   B : Arr := A;
   C : Arr := (1 => +"one", others => A (2));
   D : Un (1 .. 2) := Get; E : Un (1 .. 2) := D;
   M : Mat := ((+"a", +"b"), others => (others => +"z"));
begin
   A (1) := +"changed"; A (2) := +"too"; B := C; C := A;
   D := (+"new", E (1)); E := D (1 .. 2); D := Get;
   Show ((1 .. 2 => +"param")); Show (E); Show (D); Show (Get);
   for X of A loop Put (To_String (X) & " "); end loop;
   for X of B loop Put (To_String (X) & " "); end loop;
   for X of C loop Put (To_String (X) & " "); end loop;
   New_Line;
   for I in M'Range (1) loop for J in M'Range (2) loop Put (To_String (M (I, J))); end loop; end loop;
   New_Line;
end Controlled_Components;
