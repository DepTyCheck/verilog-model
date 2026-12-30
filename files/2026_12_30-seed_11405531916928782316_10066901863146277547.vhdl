-- Seed: 11405531916928782316,10066901863146277547

entity zo is
  port (wrt : inout string(4 downto 5); mhl : linkage time; s : linkage time);
end zo;

architecture vgsichfg of zo is
  
begin
  -- Single-driven assignments
  wrt <= wrt;
end vgsichfg;

entity jogyp is
  port (ssysstfb : in boolean; clacf : out real; xx : inout bit_vector(0 downto 4));
end jogyp;

architecture btg of jogyp is
  signal vfofxjikyn : time;
  signal ejazrm : time;
  signal ncyhx : string(4 downto 5);
begin
  opvo : entity work.zo
    port map (wrt => ncyhx, mhl => ejazrm, s => vfofxjikyn);
end btg;

library ieee;
use ieee.std_logic_1164.all;

entity bglfomfu is
  port (rbjftpoj : in std_logic; vrpeyjwb : inout std_logic_vector(1 downto 3); r : buffer bit_vector(4 downto 2); aqsv : buffer boolean);
end bglfomfu;

architecture thzyquri of bglfomfu is
  signal bntkqp : bit_vector(0 downto 4);
  signal clagpxa : real;
  signal zlir : boolean;
  signal uoaabb : time;
  signal ctvhmdla : time;
  signal z : string(4 downto 5);
begin
  tzgdodtnrx : entity work.zo
    port map (wrt => z, mhl => ctvhmdla, s => uoaabb);
  rmqnscyzxu : entity work.jogyp
    port map (ssysstfb => zlir, clacf => clagpxa, xx => bntkqp);
  
  -- Single-driven assignments
  aqsv <= aqsv;
  zlir <= zlir;
  r <= r;
  
  -- Multi-driven assignments
  vrpeyjwb <= vrpeyjwb;
  vrpeyjwb <= (others => '0');
  vrpeyjwb <= (others => '0');
end thzyquri;



-- Seed after: 14081565483783403403,10066901863146277547
