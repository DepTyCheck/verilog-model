-- Seed: 16455310870605442582,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity mdizgyeytu is
  port (rmw : buffer integer; xphum : buffer integer_vector(0 to 3); jmd : inout std_logic_vector(2 to 3); rt : buffer real);
end mdizgyeytu;

architecture xvg of mdizgyeytu is
  
begin
  -- Single-driven assignments
  rt <= 2#0_1_1_1_1.0010#;
  
  -- Multi-driven assignments
  jmd <= "00";
end xvg;

entity yzn is
  port (uat : in time; gwiqfcji : buffer severity_level; hzzr : in boolean; namezz : out boolean);
end yzn;

library ieee;
use ieee.std_logic_1164.all;

architecture g of yzn is
  signal vv : real;
  signal rbetlgk : std_logic_vector(2 to 3);
  signal iez : integer_vector(0 to 3);
  signal a : integer;
  signal nmq : real;
  signal gmdv : std_logic_vector(2 to 3);
  signal hce : integer_vector(0 to 3);
  signal taofskv : integer;
begin
  ulrkdamz : entity work.mdizgyeytu
    port map (rmw => taofskv, xphum => hce, jmd => gmdv, rt => nmq);
  ssquglkd : entity work.mdizgyeytu
    port map (rmw => a, xphum => iez, jmd => rbetlgk, rt => vv);
  
  -- Single-driven assignments
  gwiqfcji <= gwiqfcji;
  namezz <= TRUE;
  
  -- Multi-driven assignments
  gmdv <= gmdv;
  rbetlgk <= "XW";
  gmdv <= gmdv;
end g;



-- Seed after: 6374687607858082721,10850445930471280403
