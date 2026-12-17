-- Seed: 11024987903992007598,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity bxeh is
  port (ftadmx : in std_logic_vector(1 to 4); twe : in real; vwet : in real);
end bxeh;

architecture n of bxeh is
  
begin
  
end n;

entity htvyomdi is
  port (l : buffer bit; trmyzmr : in integer);
end htvyomdi;

library ieee;
use ieee.std_logic_1164.all;

architecture clpmrvwck of htvyomdi is
  signal lwp : real;
  signal mrp : real;
  signal ioear : real;
  signal y : std_logic_vector(1 to 4);
  signal qe : real;
  signal oly : std_logic_vector(1 to 4);
begin
  diimrhlyw : entity work.bxeh
    port map (ftadmx => oly, twe => qe, vwet => qe);
  feehqqltyu : entity work.bxeh
    port map (ftadmx => oly, twe => qe, vwet => qe);
  nymnkdw : entity work.bxeh
    port map (ftadmx => y, twe => ioear, vwet => mrp);
  iwycudaxg : entity work.bxeh
    port map (ftadmx => oly, twe => lwp, vwet => ioear);
  
  -- Single-driven assignments
  l <= '1';
  ioear <= 2#1.10100#;
  qe <= 2#10001.0#;
  
  -- Multi-driven assignments
  oly <= ('W', 'X', '-', 'X');
  oly <= "X-UL";
end clpmrvwck;

entity mketl is
  port (kehm : buffer time; om : out boolean_vector(2 to 2));
end mketl;

library ieee;
use ieee.std_logic_1164.all;

architecture oqngulmc of mketl is
  signal ffti : real;
  signal oextqrtn : std_logic_vector(1 to 4);
begin
  xc : entity work.bxeh
    port map (ftadmx => oextqrtn, twe => ffti, vwet => ffti);
  
  -- Single-driven assignments
  om <= (others => FALSE);
  ffti <= 1.41140;
  kehm <= kehm;
  
  -- Multi-driven assignments
  oextqrtn <= oextqrtn;
  oextqrtn <= oextqrtn;
end oqngulmc;



-- Seed after: 11458271342716164385,14000770986744136287
