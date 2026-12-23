-- Seed: 11160769357018294435,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity plfcw is
  port (kioaldli : inout std_logic; codn : linkage integer; rld : inout time; do : buffer bit);
end plfcw;

architecture cnon of plfcw is
  
begin
  -- Single-driven assignments
  rld <= 3 sec;
  do <= do;
  
  -- Multi-driven assignments
  kioaldli <= 'U';
  kioaldli <= kioaldli;
end cnon;

entity uvqh is
  port (oqbtwp : in time_vector(1 to 2));
end uvqh;

library ieee;
use ieee.std_logic_1164.all;

architecture pzwskm of uvqh is
  signal yqnxcqhwrz : bit;
  signal kccdrrtle : time;
  signal a : integer;
  signal xtstajsse : std_logic;
  signal fbkg : bit;
  signal kujdnqv : time;
  signal lp : integer;
  signal kbj : bit;
  signal lydp : time;
  signal otj : integer;
  signal zgbdffp : std_logic;
  signal wtxwiwuuzq : bit;
  signal xolatmm : time;
  signal ayoxzakv : integer;
  signal ukmx : std_logic;
begin
  w : entity work.plfcw
    port map (kioaldli => ukmx, codn => ayoxzakv, rld => xolatmm, do => wtxwiwuuzq);
  le : entity work.plfcw
    port map (kioaldli => zgbdffp, codn => otj, rld => lydp, do => kbj);
  aybtjtt : entity work.plfcw
    port map (kioaldli => zgbdffp, codn => lp, rld => kujdnqv, do => fbkg);
  pmlmqcel : entity work.plfcw
    port map (kioaldli => xtstajsse, codn => a, rld => kccdrrtle, do => yqnxcqhwrz);
end pzwskm;



-- Seed after: 8626717538557761662,4264563900916752515
