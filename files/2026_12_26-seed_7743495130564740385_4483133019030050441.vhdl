-- Seed: 7743495130564740385,4483133019030050441

entity xvgedxc is
  port (xio : linkage real; w : inout time_vector(3 to 1));
end xvgedxc;

architecture vccj of xvgedxc is
  
begin
  -- Single-driven assignments
  w <= (others => 0 ns);
end vccj;

entity bmfyxguh is
  port (tgsrvyb : out integer; lbq : buffer severity_level; evunubqxkp : linkage real_vector(3 to 3));
end bmfyxguh;

architecture ixcqxtzdlx of bmfyxguh is
  signal l : time_vector(3 to 1);
  signal rfpcgo : real;
  signal dougmon : time_vector(3 to 1);
  signal wgo : real;
begin
  cwaotzfw : entity work.xvgedxc
    port map (xio => wgo, w => dougmon);
  xzpwxq : entity work.xvgedxc
    port map (xio => rfpcgo, w => l);
  
  -- Single-driven assignments
  lbq <= ERROR;
  tgsrvyb <= tgsrvyb;
end ixcqxtzdlx;

library ieee;
use ieee.std_logic_1164.all;

entity rnymfjvo is
  port (yrkoaj : linkage real; hvqnavuq : in bit; ajkygbwmm : in std_logic);
end rnymfjvo;

architecture nkj of rnymfjvo is
  signal ty : time_vector(3 to 1);
  signal dfj : real_vector(3 to 3);
  signal yrbzvlz : severity_level;
  signal clqmz : integer;
  signal nsonpvqu : real_vector(3 to 3);
  signal pnykrqiwts : severity_level;
  signal yqimvppaqi : integer;
begin
  aupf : entity work.bmfyxguh
    port map (tgsrvyb => yqimvppaqi, lbq => pnykrqiwts, evunubqxkp => nsonpvqu);
  umij : entity work.bmfyxguh
    port map (tgsrvyb => clqmz, lbq => yrbzvlz, evunubqxkp => dfj);
  q : entity work.xvgedxc
    port map (xio => yrkoaj, w => ty);
end nkj;



-- Seed after: 14069903997281139336,4483133019030050441
