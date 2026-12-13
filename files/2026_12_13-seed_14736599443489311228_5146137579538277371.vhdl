-- Seed: 14736599443489311228,5146137579538277371

entity ffttwxgs is
  port (wg : buffer real);
end ffttwxgs;

architecture ktl of ffttwxgs is
  
begin
  -- Single-driven assignments
  wg <= 0_1_3.321;
end ktl;

entity qxb is
  port (lxmufnp : inout time_vector(3 to 4));
end qxb;

architecture vdgtpqfdmw of qxb is
  signal wxjrxkxnsx : real;
begin
  qpw : entity work.ffttwxgs
    port map (wg => wxjrxkxnsx);
  
  -- Single-driven assignments
  lxmufnp <= (8#6_1_4_7# us, 4_4_1 ps);
end vdgtpqfdmw;

library ieee;
use ieee.std_logic_1164.all;

entity h is
  port (i : linkage std_logic_vector(4 to 2); bpsk : inout std_logic; dfiyrkvl : linkage real);
end h;

architecture okwze of h is
  signal cxc : real;
  signal zmghzxkq : real;
  signal aqzltuuj : real;
  signal bswcbnarxr : real;
begin
  lhjcvt : entity work.ffttwxgs
    port map (wg => bswcbnarxr);
  daek : entity work.ffttwxgs
    port map (wg => aqzltuuj);
  gmpluabq : entity work.ffttwxgs
    port map (wg => zmghzxkq);
  mzeuowocq : entity work.ffttwxgs
    port map (wg => cxc);
  
  -- Multi-driven assignments
  bpsk <= bpsk;
  bpsk <= 'H';
  bpsk <= bpsk;
end okwze;



-- Seed after: 10286364476118636551,5146137579538277371
