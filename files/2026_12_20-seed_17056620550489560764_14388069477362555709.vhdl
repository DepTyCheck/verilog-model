-- Seed: 17056620550489560764,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity hnmgmhcbxm is
  port (ltshxfzbp : out std_logic; ljuydpt : inout integer; iusgim : buffer std_logic; kazqgfnyy : out real_vector(3 to 4));
end hnmgmhcbxm;

architecture u of hnmgmhcbxm is
  
begin
  -- Single-driven assignments
  kazqgfnyy <= kazqgfnyy;
  ljuydpt <= ljuydpt;
  
  -- Multi-driven assignments
  iusgim <= 'H';
  iusgim <= 'H';
  iusgim <= 'X';
end u;

library ieee;
use ieee.std_logic_1164.all;

entity hkaux is
  port (gercqtfcpz : buffer real; ptvegk : buffer time; crclyi : buffer std_logic_vector(2 to 0); pymunr : out std_logic);
end hkaux;

library ieee;
use ieee.std_logic_1164.all;

architecture wlihiwxd of hkaux is
  signal rjuqwbmv : real_vector(3 to 4);
  signal uw : std_logic;
  signal feaw : integer;
begin
  npjnc : entity work.hnmgmhcbxm
    port map (ltshxfzbp => pymunr, ljuydpt => feaw, iusgim => uw, kazqgfnyy => rjuqwbmv);
  
  -- Single-driven assignments
  gercqtfcpz <= 16#9.93C#;
  ptvegk <= 2_0_1.2010 ns;
  
  -- Multi-driven assignments
  pymunr <= pymunr;
  pymunr <= 'W';
  pymunr <= 'X';
  pymunr <= 'L';
end wlihiwxd;

entity askfojrj is
  port (gqq : buffer string(3 downto 3); ay : in time);
end askfojrj;

library ieee;
use ieee.std_logic_1164.all;

architecture umbh of askfojrj is
  signal yawxii : std_logic_vector(2 to 0);
  signal awqlnpnm : time;
  signal bu : real;
  signal f : real_vector(3 to 4);
  signal gidkt : std_logic;
  signal kzvrnz : integer;
  signal jvurjc : std_logic;
begin
  mvizfxk : entity work.hnmgmhcbxm
    port map (ltshxfzbp => jvurjc, ljuydpt => kzvrnz, iusgim => gidkt, kazqgfnyy => f);
  kax : entity work.hkaux
    port map (gercqtfcpz => bu, ptvegk => awqlnpnm, crclyi => yawxii, pymunr => gidkt);
  
  -- Single-driven assignments
  gqq <= gqq;
  
  -- Multi-driven assignments
  gidkt <= 'L';
  jvurjc <= 'H';
  yawxii <= yawxii;
  jvurjc <= '-';
end umbh;



-- Seed after: 12381904037532318452,14388069477362555709
