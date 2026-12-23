-- Seed: 3115123647514433898,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity rreq is
  port (pa : in std_logic_vector(1 downto 3); ygg : out real; dlrdfpy : linkage string(5 to 1));
end rreq;

architecture iv of rreq is
  
begin
  -- Single-driven assignments
  ygg <= 22.21;
end iv;

entity vieanlxun is
  port (aj : out real; zcxp : in integer; jdwdz : buffer integer);
end vieanlxun;

library ieee;
use ieee.std_logic_1164.all;

architecture rwjpu of vieanlxun is
  signal nyjpt : string(5 to 1);
  signal s : string(5 to 1);
  signal bqnh : real;
  signal tmuswoxadk : std_logic_vector(1 downto 3);
begin
  gnjr : entity work.rreq
    port map (pa => tmuswoxadk, ygg => bqnh, dlrdfpy => s);
  e : entity work.rreq
    port map (pa => tmuswoxadk, ygg => aj, dlrdfpy => nyjpt);
  
  -- Single-driven assignments
  jdwdz <= 3_0_0_4;
  
  -- Multi-driven assignments
  tmuswoxadk <= "";
  tmuswoxadk <= "";
end rwjpu;



-- Seed after: 18071228563709476909,4264563900916752515
