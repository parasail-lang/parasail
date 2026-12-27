--  A child package that uses the variables and constants of its parent
package Tank is
   Level : Integer := 10;
   Start : constant Integer := Level;
private
   Hidden : Integer := 5;
end Tank;
