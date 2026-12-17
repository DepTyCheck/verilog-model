-- Seed: 12866918566907070196,14000770986744136287

entity iuuifilueo is
  port (ciyrcb : inout integer; pumclopl : in character; yem : in time);
end iuuifilueo;

architecture dqtdeui of iuuifilueo is
  
begin
  -- Single-driven assignments
  ciyrcb <= ciyrcb;
end dqtdeui;

entity xubzjqwie is
  port (tyxiaedx : buffer real; v : in time);
end xubzjqwie;

architecture zxw of xubzjqwie is
  signal fxdashmpvo : integer;
  signal fn : time;
  signal mjaugsoe : character;
  signal argvlsmga : integer;
  signal t : character;
  signal oxujxhhhr : integer;
  signal aohywizw : character;
  signal cebqvwuy : integer;
begin
  iqzcdwpm : entity work.iuuifilueo
    port map (ciyrcb => cebqvwuy, pumclopl => aohywizw, yem => v);
  jpsykgzegc : entity work.iuuifilueo
    port map (ciyrcb => oxujxhhhr, pumclopl => t, yem => v);
  hqggyrdcy : entity work.iuuifilueo
    port map (ciyrcb => argvlsmga, pumclopl => mjaugsoe, yem => fn);
  qauk : entity work.iuuifilueo
    port map (ciyrcb => fxdashmpvo, pumclopl => aohywizw, yem => fn);
  
  -- Single-driven assignments
  tyxiaedx <= tyxiaedx;
  fn <= 1 min;
  mjaugsoe <= aohywizw;
  aohywizw <= 't';
  t <= 'c';
end zxw;

library ieee;
use ieee.std_logic_1164.all;

entity xywr is
  port (uvsmwge : out std_logic; uffev : in boolean_vector(3 to 2));
end xywr;

architecture rp of xywr is
  signal elnywooebj : real;
  signal y : character;
  signal pns : integer;
  signal gs : time;
  signal m : real;
  signal nkzizxe : time;
  signal dthypghmxp : character;
  signal lfypofuqh : integer;
begin
  imaloyce : entity work.iuuifilueo
    port map (ciyrcb => lfypofuqh, pumclopl => dthypghmxp, yem => nkzizxe);
  mlusqdtd : entity work.xubzjqwie
    port map (tyxiaedx => m, v => gs);
  nlrbti : entity work.iuuifilueo
    port map (ciyrcb => pns, pumclopl => y, yem => gs);
  wvtggnjgmt : entity work.xubzjqwie
    port map (tyxiaedx => elnywooebj, v => nkzizxe);
  
  -- Single-driven assignments
  dthypghmxp <= 'q';
  y <= y;
  
  -- Multi-driven assignments
  uvsmwge <= '-';
end rp;



-- Seed after: 7753390052208392644,14000770986744136287
