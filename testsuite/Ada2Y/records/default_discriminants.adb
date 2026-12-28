with Ada.Text_IO; use Ada.Text_IO;
--  Aggregates with "<>" for discriminants and what depends on them,
--  RM 4.3.1
procedure Default_Discriminants is
   type Matrix is array (Integer range <>, Integer range <>) of Integer;
   subtype Size is Integer range 0 .. 9;
   type Table (Rows : Size := 2; Cols : Size := 3) is record
      M : Matrix (1 .. Rows, 1 .. Cols);
   end record;
   T : Table := (Rows => <>, Cols => <>, M => (others => (others => 7)));

   subtype Number is Integer range 1 .. 9_999;
   type Account (N : Number := 1; Term : Boolean := False) is record
      Is_Loan : Boolean := N in 5_000 .. 9_999;
      case N is
         when 1 .. 4_999 =>
            Savings : Integer := 10;
            case Term is
               when False => null;
               when True => Maturity : Integer := N + 1;
            end case;
         when 5_000 .. 9_999 =>
            Loan : Integer := (if Term then 20 else 30);
            case Term is
               when False => null;
               when True => Repayment : Integer := N + 2;
            end case;
      end case;
   end record;
   A : Account;

   procedure Show is
   begin
      Put (A.N'Image & ' ' & A.Term'Image & ' ' & A.Is_Loan'Image);
      if A.N < 5_000 then
         Put (A.Savings'Image);
         if A.Term then
            Put (A.Maturity'Image);
         end if;
      else
         Put (A.Loan'Image);
         if A.Term then
            Put (A.Repayment'Image);
         end if;
      end if;
      New_Line;
   end Show;
begin
   Put_Line (T.M'Length (1)'Image & T.M'Length (2)'Image & T.M (2, 3)'Image);
   T := (Rows => 5, Cols => <>, M => (others => (others => 8)));
   Put_Line (T.M'Length (1)'Image & T.M'Length (2)'Image & T.M (5, 3)'Image);
   A := (N => <>, Term => <>, Is_Loan => <>, Savings => <>);
   Show;
   A := (N => 5_000, Term => <>, Is_Loan => <>, Loan => <>);
   Show;
   A := (N => <>, Term => True, Is_Loan => <>, Savings => <>, Maturity => 4);
   Show;
   A := (N => <>, Term => True, Is_Loan => True, Savings => <>,
         Maturity => <>);
   Show;
   A := (others => <>);
   Show;
   A := (N => 7_000, others => <>);
   Show;
   A := (N => 7_000, Term => True, others => <>);
   Show;
end Default_Discriminants;
