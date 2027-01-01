--  A component with a box in an aggregate is one object, also if the type is
--  declared in another package: nothing else is finalized.
with Ada.Text_IO; use Ada.Text_IO; with Ada.Finalization;
procedure Box_Components is
   type Mark is new Ada.Finalization.Limited_Controlled with null record;
   overriding procedure Finalize (X : in out Mark) is begin Put_Line ("fin"); end;
   subtype OMark is Mark;    type View (D : Integer) is limited record S : Mark; end record;
   function F (X : Integer) return View;
   function F (X : Integer) return View is begin return (D => X, S => <>); end F;
   package P is
      function F (X : Integer) return View;
      function G (X : Integer) return View is ((D => X, S => <>));
   end P;
   package body P is
      function F (X : Integer) return View is begin return (D => X, S => <>); end F;
   end P;
   package Q is
      type Mark is new Ada.Finalization.Limited_Controlled with null record;
      type View (D : Integer) is limited record S : OMark; end record;
      function G (X : Integer) return View is ((D => X, S => <>));
      type View2 (D : Integer) is limited record S : Mark; end record;
      overriding procedure Finalize (X : in out Mark);
      function G2 (X : Integer) return View2 is ((D => X, S => <>));
   end Q;
   package body Q is
   overriding procedure Finalize (X : in out Mark) is begin Put_Line ("fin"); end;
   end Q;
begin
   Put_Line ("F"); declare X : View := F (1); begin Put_Line ("in"); end;
   Put_Line ("P.F"); declare X : View := P.F (1); begin Put_Line ("in"); end;
   Put_Line ("P.G"); declare X : View := P.G (1); begin Put_Line ("in"); end;
   Put_Line ("Q.G"); declare X : Q.View := Q.G (1); begin Put_Line ("in"); end;
   Put_Line ("Q.G2"); declare X : Q.View2 := Q.G2 (1); begin Put_Line ("in"); end;
   Put_Line ("agg"); declare X : Q.View2 := (1, S => <>); begin Put_Line ("in"); end;
   Put_Line ("agg"); declare X : View := (1, S => <>); begin Put_Line ("in"); end;
end Box_Components;
