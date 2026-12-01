-- Seed: 7430461197808372383,11309814752796497745

entity i is
  port (k : in bit; itj : linkage real; ixa : buffer integer_vector(2 downto 3));
end i;

architecture tgyaqjmi of i is
  
begin
  -- Single-driven assignments
  ixa <= (others => 0);
end tgyaqjmi;

library ieee;
use ieee.std_logic_1164.all;

entity sl is
  port (bkvvy : inout std_logic);
end sl;

architecture zvkngp of sl is
  signal rlghiebc : integer_vector(2 downto 3);
  signal zopdc : real;
  signal eievbf : bit;
  signal unkfzor : integer_vector(2 downto 3);
  signal rac : real;
  signal gvvpjtcdq : integer_vector(2 downto 3);
  signal ibfjhp : real;
  signal lajqtqp : bit;
begin
  pmyhlu : entity work.i
    port map (k => lajqtqp, itj => ibfjhp, ixa => gvvpjtcdq);
  lkeiljihnu : entity work.i
    port map (k => lajqtqp, itj => rac, ixa => unkfzor);
  tdt : entity work.i
    port map (k => eievbf, itj => zopdc, ixa => rlghiebc);
  
  -- Single-driven assignments
  lajqtqp <= lajqtqp;
  eievbf <= eievbf;
  
  -- Multi-driven assignments
  bkvvy <= bkvvy;
end zvkngp;



-- Seed after: 1021441821176884815,11309814752796497745
