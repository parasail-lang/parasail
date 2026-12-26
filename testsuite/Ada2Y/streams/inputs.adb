--  'Input as the value of an out parameter

with Ada.Text_IO; use Ada.Text_IO;
with Memory_Streams; use Memory_Streams;
procedure Inputs is
   type Kind is (House, Flat);
   type Service (K : Kind := House) is record
      Name : String (1 .. 4);
      case K is when House => A : Integer; when Flat => B : Boolean; end case;
   end record;
   type Q is (Spring, Summer, Fall);
   subtype M is Positive range 1 .. 3;
   type Hist is array (Q range <>, M range <>) of Integer;
   type Month is range 1 .. 12;
   S : aliased Memory_Stream (2000);
   H : Service (Flat);
   T : Hist (Spring .. Summer, M) := (others => (others => 9));
   procedure Get (X : out Service; N : out Month; Y : out Hist) is
   begin
      X := Service'Input (S'Access); 
      N := Month'Input (S'Access);
      Y := Hist'Input (S'Access);
   end Get;
   N : Month := 1;
begin
   Service'Output (S'Access, (Flat, "abcd", True));
   Month'Output (S'Access, 7);
   Hist'Output (S'Access, ((1, 2, 3), (4, 5, 6)));
   Get (H, N, T);
   Put_Line (H.Name & H.B'Image & N'Image & T (Summer, 3)'Image);
end Inputs;
