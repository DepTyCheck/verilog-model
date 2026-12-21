-- Seed: 5097522554614019718,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (e : out bit_vector(1 downto 1); wfwgopctk : out std_logic; um : in integer_vector(4 downto 2));
end c;

architecture kfsnwa of c is
  
begin
  
end kfsnwa;

library ieee;
use ieee.std_logic_1164.all;

entity cbdnkijf is
  port (hldatdupwq : out bit_vector(4 to 1); lcokbzkln : in std_logic; xlb : buffer std_logic);
end cbdnkijf;

library ieee;
use ieee.std_logic_1164.all;

architecture raclvzlhy of cbdnkijf is
  signal hfrszthna : integer_vector(4 downto 2);
  signal m : std_logic;
  signal rhzdiuc : bit_vector(1 downto 1);
  signal ct : std_logic;
  signal nt : bit_vector(1 downto 1);
  signal bsdygj : bit_vector(1 downto 1);
  signal vgr : integer_vector(4 downto 2);
  signal nos : bit_vector(1 downto 1);
begin
  f : entity work.c
    port map (e => nos, wfwgopctk => xlb, um => vgr);
  uvyna : entity work.c
    port map (e => bsdygj, wfwgopctk => xlb, um => vgr);
  dxvpy : entity work.c
    port map (e => nt, wfwgopctk => ct, um => vgr);
  krfbhasq : entity work.c
    port map (e => rhzdiuc, wfwgopctk => m, um => hfrszthna);
  
  -- Single-driven assignments
  hfrszthna <= vgr;
  vgr <= (2#0_1_0#, 8#775#, 16#7A0#);
  hldatdupwq <= (others => '0');
  
  -- Multi-driven assignments
  xlb <= 'L';
  xlb <= xlb;
  xlb <= '1';
end raclvzlhy;

library ieee;
use ieee.std_logic_1164.all;

entity shtrpn is
  port (gfsalzmqrj : inout severity_level; muhutudzy : linkage real; loam : linkage std_logic_vector(0 downto 3));
end shtrpn;

library ieee;
use ieee.std_logic_1164.all;

architecture setv of shtrpn is
  signal lrniwkubhf : integer_vector(4 downto 2);
  signal idc : bit_vector(1 downto 1);
  signal pbkwma : std_logic;
  signal iunvt : std_logic;
  signal yrlxcp : bit_vector(4 to 1);
begin
  yybh : entity work.cbdnkijf
    port map (hldatdupwq => yrlxcp, lcokbzkln => iunvt, xlb => pbkwma);
  tgl : entity work.c
    port map (e => idc, wfwgopctk => pbkwma, um => lrniwkubhf);
  
  -- Multi-driven assignments
  pbkwma <= iunvt;
end setv;



-- Seed after: 9768078608981083567,16975599239068076935
