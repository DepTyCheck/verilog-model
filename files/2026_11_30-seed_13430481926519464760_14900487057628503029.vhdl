-- Seed: 13430481926519464760,14900487057628503029

entity eig is
  port (stishxj : out time; cbwxyujhc : buffer real; lbgrvlzbmh : out severity_level);
end eig;

architecture fgdhsbuki of eig is
  
begin
  -- Single-driven assignments
  stishxj <= 8#357# ns;
  cbwxyujhc <= cbwxyujhc;
  lbgrvlzbmh <= lbgrvlzbmh;
end fgdhsbuki;

entity qpu is
  port (mfxvdbkapo : inout bit; uqtzwmxp : linkage time_vector(2 to 3));
end qpu;

architecture quil of qpu is
  signal rnl : severity_level;
  signal yz : real;
  signal lg : time;
  signal zx : severity_level;
  signal vafpncz : real;
  signal lfxjraikx : time;
begin
  p : entity work.eig
    port map (stishxj => lfxjraikx, cbwxyujhc => vafpncz, lbgrvlzbmh => zx);
  r : entity work.eig
    port map (stishxj => lg, cbwxyujhc => yz, lbgrvlzbmh => rnl);
  
  -- Single-driven assignments
  mfxvdbkapo <= '1';
end quil;

library ieee;
use ieee.std_logic_1164.all;

entity os is
  port (wvxy : in std_logic; sznikitlpw : in std_logic_vector(1 to 1));
end os;

architecture wxlldcmil of os is
  signal owbjv : time_vector(2 to 3);
  signal w : bit;
  signal vpgjc : severity_level;
  signal wqrnyyzps : real;
  signal x : time;
  signal skfy : severity_level;
  signal mq : real;
  signal kgerv : time;
begin
  urembanoq : entity work.eig
    port map (stishxj => kgerv, cbwxyujhc => mq, lbgrvlzbmh => skfy);
  grlmy : entity work.eig
    port map (stishxj => x, cbwxyujhc => wqrnyyzps, lbgrvlzbmh => vpgjc);
  pmjjhyztzc : entity work.qpu
    port map (mfxvdbkapo => w, uqtzwmxp => owbjv);
end wxlldcmil;



-- Seed after: 3582836257999905597,14900487057628503029
