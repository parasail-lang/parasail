--  User-defined stream attributes, and those of a class

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams; use Ada.Streams;
with Memory_Streams; use Memory_Streams;
procedure User_Defined is
   package P is
      type Animal is tagged record Legs : Integer; end record;
      function Noise (A : Animal) return String is ("...");
      type Dog is new Animal with record Name : String (1 .. 3); end record;
      function Noise (A : Dog) return String is (A.Name & " barks");
      type Secret is record N : Integer; end record;
      procedure Put_It (S : not null access Root_Stream_Type'Class; X : Secret);
      procedure Get_It (S : not null access Root_Stream_Type'Class; X : out Secret);
      for Secret'Write use Put_It;
      for Secret'Read use Get_It;
      type Holder is record A : Integer; B : Secret; end record;
      type Hidden is new Secret;
   end P;
   package body P is
      procedure Put_It (S : not null access Root_Stream_Type'Class; X : Secret) is
      begin
         Put_Line ("writing a secret");
         Integer'Write (S, X.N + 1000);
      end Put_It;
      procedure Get_It (S : not null access Root_Stream_Type'Class; X : out Secret) is
      begin
         Put_Line ("reading a secret");
         Integer'Read (S, X.N);
      end Get_It;
   end P;
   use P;
   S : aliased Memory_Stream (1000);
   H : Holder; X : Secret; D : Hidden;
begin
   Secret'Write (S'Access, (N => 1));
   Secret'Read (S'Access, X);
   Put_Line (X.N'Image);
   Holder'Write (S'Access, (5, (N => 2)));
   Holder'Read (S'Access, H);
   Put_Line (H.A'Image & H.B.N'Image);
   Hidden'Write (S'Access, (N => 3));
   Hidden'Read (S'Access, D);
   Put_Line (D.N'Image);
   Animal'Class'Output (S'Access, Animal'Class (Dog'(4, "Rex")));
   Animal'Class'Output (S'Access, Animal'Class (Animal'(Legs => 6)));
   for I in 1 .. 2 loop
      declare
         A : constant Animal'Class := Animal'Class'Input (S'Access);
      begin
         Put_Line (A.Legs'Image & " " & Noise (A));
      end;
   end loop;
end User_Defined;
