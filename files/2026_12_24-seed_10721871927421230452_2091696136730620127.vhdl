-- Seed: 10721871927421230452,2091696136730620127

entity blfzwbse is
  port (so : linkage integer; lccnfhghcp : buffer time; umebajf : out real);
end blfzwbse;

architecture sclpjlfmyr of blfzwbse is
  
begin
  -- Single-driven assignments
  lccnfhghcp <= lccnfhghcp;
  umebajf <= 16#9_7_6_F_A.F#;
end sclpjlfmyr;

entity gtzequ is
  port (jpxu : linkage character);
end gtzequ;

architecture p of gtzequ is
  signal kwyitsov : real;
  signal iu : time;
  signal rrwbtf : integer;
  signal lxixufgbo : real;
  signal vomrefybz : time;
  signal u : integer;
  signal dmjuqhi : real;
  signal bl : time;
  signal so : integer;
begin
  uvlag : entity work.blfzwbse
    port map (so => so, lccnfhghcp => bl, umebajf => dmjuqhi);
  yxdtkhkf : entity work.blfzwbse
    port map (so => u, lccnfhghcp => vomrefybz, umebajf => lxixufgbo);
  npsd : entity work.blfzwbse
    port map (so => rrwbtf, lccnfhghcp => iu, umebajf => kwyitsov);
end p;

entity obcvoi is
  port (viataic : out severity_level);
end obcvoi;

architecture xvzqzqov of obcvoi is
  signal ijujhuhop : character;
  signal emjzecad : character;
  signal jhpjdlhpb : real;
  signal m : time;
  signal cua : integer;
begin
  r : entity work.blfzwbse
    port map (so => cua, lccnfhghcp => m, umebajf => jhpjdlhpb);
  bgrwb : entity work.gtzequ
    port map (jpxu => emjzecad);
  mrshnn : entity work.gtzequ
    port map (jpxu => ijujhuhop);
end xvzqzqov;

library ieee;
use ieee.std_logic_1164.all;

entity nzup is
  port (w : buffer severity_level; bg : buffer time; tfrwcjasus : in std_logic_vector(4 to 1); mwxuf : buffer real);
end nzup;

architecture hjhmxjvpwh of nzup is
  signal gvvffzcoz : character;
  signal rn : real;
  signal jfu : integer;
  signal spxwiy : severity_level;
  signal yyuqkdlx : severity_level;
begin
  usmknux : entity work.obcvoi
    port map (viataic => yyuqkdlx);
  llna : entity work.obcvoi
    port map (viataic => spxwiy);
  tmyui : entity work.blfzwbse
    port map (so => jfu, lccnfhghcp => bg, umebajf => rn);
  xhnc : entity work.gtzequ
    port map (jpxu => gvvffzcoz);
  
  -- Single-driven assignments
  mwxuf <= 8#1_2_2.7#;
  w <= w;
end hjhmxjvpwh;



-- Seed after: 3476280485740186831,2091696136730620127
