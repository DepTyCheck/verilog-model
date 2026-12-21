-- Seed: 2473495655314228882,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity de is
  port (wpwh : out real; dlqz : inout real_vector(2 downto 1); spel : in std_logic_vector(1 to 2); sfg : out time_vector(1 to 0));
end de;

architecture xpfnyiyu of de is
  
begin
  -- Single-driven assignments
  sfg <= sfg;
  wpwh <= wpwh;
  dlqz <= dlqz;
end xpfnyiyu;

entity khcdyeynnz is
  port (gmqzg : out integer_vector(1 to 0); esrqxxrj : in real);
end khcdyeynnz;

library ieee;
use ieee.std_logic_1164.all;

architecture tjeghsvtsx of khcdyeynnz is
  signal eqsdtr : time_vector(1 to 0);
  signal qcbnpuk : std_logic_vector(1 to 2);
  signal kxxnkxqqwb : real_vector(2 downto 1);
  signal wljjf : real;
begin
  nezhvfgke : entity work.de
    port map (wpwh => wljjf, dlqz => kxxnkxqqwb, spel => qcbnpuk, sfg => eqsdtr);
  
  -- Single-driven assignments
  gmqzg <= gmqzg;
  
  -- Multi-driven assignments
  qcbnpuk <= ('0', '1');
end tjeghsvtsx;

library ieee;
use ieee.std_logic_1164.all;

entity ztn is
  port (zocvregbch : inout time; gw : buffer real; pmwsn : out std_logic_vector(1 to 2));
end ztn;

library ieee;
use ieee.std_logic_1164.all;

architecture tspfuorpub of ztn is
  signal bwm : real;
  signal wxxze : integer_vector(1 to 0);
  signal lghqwc : time_vector(1 to 0);
  signal ouz : std_logic_vector(1 to 2);
  signal ivsnxcqmmq : real_vector(2 downto 1);
  signal gzbqsxxozw : time_vector(1 to 0);
  signal jcjfryjik : real_vector(2 downto 1);
  signal wtnik : real;
begin
  ftqezq : entity work.de
    port map (wpwh => wtnik, dlqz => jcjfryjik, spel => pmwsn, sfg => gzbqsxxozw);
  inqxzwxhg : entity work.de
    port map (wpwh => gw, dlqz => ivsnxcqmmq, spel => ouz, sfg => lghqwc);
  ihkcispae : entity work.khcdyeynnz
    port map (gmqzg => wxxze, esrqxxrj => bwm);
  
  -- Single-driven assignments
  bwm <= 8#2_6.3#;
  zocvregbch <= zocvregbch;
  
  -- Multi-driven assignments
  pmwsn <= "HH";
  ouz <= ('0', '-');
  ouz <= pmwsn;
  pmwsn <= pmwsn;
end tspfuorpub;



-- Seed after: 14456555235839789341,16975599239068076935
