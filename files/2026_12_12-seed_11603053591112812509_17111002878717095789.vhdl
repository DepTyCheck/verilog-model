-- Seed: 11603053591112812509,17111002878717095789

entity mxhcf is
  port (r : inout integer; h : buffer real);
end mxhcf;

architecture bdcnykag of mxhcf is
  
begin
  -- Single-driven assignments
  h <= h;
  r <= 2#00#;
end bdcnykag;

entity uvbssa is
  port (bskqfcgka : linkage time);
end uvbssa;

architecture euvrkrknsv of uvbssa is
  signal u : real;
  signal ygo : integer;
  signal sjpybp : real;
  signal vtj : integer;
  signal hrwb : real;
  signal inxpcevmeu : integer;
  signal vhxijl : real;
  signal svrmtfke : integer;
begin
  dzpk : entity work.mxhcf
    port map (r => svrmtfke, h => vhxijl);
  q : entity work.mxhcf
    port map (r => inxpcevmeu, h => hrwb);
  za : entity work.mxhcf
    port map (r => vtj, h => sjpybp);
  cdberagbvs : entity work.mxhcf
    port map (r => ygo, h => u);
end euvrkrknsv;

library ieee;
use ieee.std_logic_1164.all;

entity lincssxpt is
  port (aohf : inout std_logic; x : buffer time);
end lincssxpt;

architecture aaoochk of lincssxpt is
  signal xrfxsaycbo : real;
  signal l : integer;
  signal h : real;
  signal pn : integer;
begin
  pgo : entity work.mxhcf
    port map (r => pn, h => h);
  aqce : entity work.uvbssa
    port map (bskqfcgka => x);
  tyu : entity work.mxhcf
    port map (r => l, h => xrfxsaycbo);
  
  -- Multi-driven assignments
  aohf <= 'W';
  aohf <= aohf;
  aohf <= aohf;
end aaoochk;



-- Seed after: 16349324662267898212,17111002878717095789
