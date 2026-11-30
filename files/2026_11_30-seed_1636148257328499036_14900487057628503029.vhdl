-- Seed: 1636148257328499036,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (s : linkage std_logic; cap : linkage time_vector(3 downto 4); faxopen : linkage std_logic; czm : inout std_logic_vector(4 downto 1));
end a;

architecture ntctdlqui of a is
  
begin
  -- Multi-driven assignments
  czm <= ('W', '0', 'U', '1');
  czm <= "ZXXL";
end ntctdlqui;

entity lxs is
  port (ugoupha : linkage real; e : linkage bit_vector(1 to 4));
end lxs;

library ieee;
use ieee.std_logic_1164.all;

architecture ldhoaip of lxs is
  signal eupvfbk : std_logic_vector(4 downto 1);
  signal sui : std_logic;
  signal dxdaedb : time_vector(3 downto 4);
  signal pwu : std_logic_vector(4 downto 1);
  signal vdchnpp : std_logic;
  signal ljyjfl : time_vector(3 downto 4);
  signal ltffl : std_logic_vector(4 downto 1);
  signal qxgneut : time_vector(3 downto 4);
  signal sv : std_logic;
begin
  qx : entity work.a
    port map (s => sv, cap => qxgneut, faxopen => sv, czm => ltffl);
  bzhiq : entity work.a
    port map (s => sv, cap => ljyjfl, faxopen => vdchnpp, czm => pwu);
  lbryz : entity work.a
    port map (s => sv, cap => dxdaedb, faxopen => sui, czm => eupvfbk);
  
  -- Multi-driven assignments
  eupvfbk <= ltffl;
  pwu <= eupvfbk;
  eupvfbk <= ('L', 'X', '1', 'X');
  ltffl <= pwu;
end ldhoaip;



-- Seed after: 16213566745168630949,14900487057628503029
