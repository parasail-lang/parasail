--  The attribute Nonblocking (RM 9.5 (20/5))
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   procedure Q with Nonblocking;
   procedure Q is null;
   procedure R;
   procedure R is null;
   package P with Nonblocking is
      procedure S;
      procedure T with Nonblocking => False;
   end P;
   package body P is
      procedure S is null;
      procedure T is null;
   end P;
   generic
      with procedure F;
      type Ty is private;
   package G with Nonblocking => F'Nonblocking is
      procedure H with Nonblocking => F'Nonblocking and Ty'Nonblocking;
      B : constant Boolean := F'Nonblocking;
   end G;
   package body G is
      procedure H is null;
   end G;
   package I is new G (Q, Integer);
   package J is new G (R, Integer);
   C : constant Boolean := Q'Nonblocking;
begin
   Put_Line (Q'Nonblocking'Image & R'Nonblocking'Image & P.S'Nonblocking'Image
             & P.T'Nonblocking'Image);
   Put_Line (I.H'Nonblocking'Image & J.H'Nonblocking'Image
             & P'Nonblocking'Image);
   Put_Line (I.B'Image & J.B'Image & C'Image);
   Put_Line (Integer'Nonblocking'Image);
end Main;
