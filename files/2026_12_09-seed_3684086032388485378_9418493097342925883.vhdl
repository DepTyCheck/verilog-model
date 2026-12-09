-- Seed: 3684086032388485378,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity cmdutofwr is
  port (rcewapahit : inout std_logic_vector(0 to 0));
end cmdutofwr;

architecture kuzk of cmdutofwr is
  
begin
  -- Multi-driven assignments
  rcewapahit <= "H";
  rcewapahit <= rcewapahit;
  rcewapahit <= "W";
  rcewapahit <= (others => 'W');
end kuzk;

entity igvmog is
  port (ptsoxr : buffer bit);
end igvmog;

library ieee;
use ieee.std_logic_1164.all;

architecture vuikuuxh of igvmog is
  signal tcv : std_logic_vector(0 to 0);
  signal eqiyjmdthl : std_logic_vector(0 to 0);
begin
  zj : entity work.cmdutofwr
    port map (rcewapahit => eqiyjmdthl);
  ngfl : entity work.cmdutofwr
    port map (rcewapahit => tcv);
  hle : entity work.cmdutofwr
    port map (rcewapahit => eqiyjmdthl);
  
  -- Single-driven assignments
  ptsoxr <= ptsoxr;
  
  -- Multi-driven assignments
  eqiyjmdthl <= eqiyjmdthl;
  eqiyjmdthl <= (others => '1');
  eqiyjmdthl <= tcv;
end vuikuuxh;

library ieee;
use ieee.std_logic_1164.all;

entity ciaduki is
  port (wuf : buffer std_logic_vector(4 to 0));
end ciaduki;

library ieee;
use ieee.std_logic_1164.all;

architecture iiipmgmh of ciaduki is
  signal fu : std_logic_vector(0 to 0);
  signal mpuazkrp : bit;
begin
  lkrirxt : entity work.igvmog
    port map (ptsoxr => mpuazkrp);
  idezzgw : entity work.cmdutofwr
    port map (rcewapahit => fu);
end iiipmgmh;



-- Seed after: 3582660504860593370,9418493097342925883
