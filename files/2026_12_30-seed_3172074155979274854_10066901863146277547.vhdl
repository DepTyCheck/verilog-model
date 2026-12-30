-- Seed: 3172074155979274854,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity efbux is
  port (zbzhhojm : out real_vector(3 to 4); rmwzax : in std_logic; mg : linkage std_logic);
end efbux;

architecture fd of efbux is
  
begin
  -- Single-driven assignments
  zbzhhojm <= (1_0_3_2.1401, 8#0_0.2_1_7_6_2#);
end fd;

library ieee;
use ieee.std_logic_1164.all;

entity v is
  port (dbyndu : out std_logic; pfrgfnzcrk : out std_logic);
end v;

library ieee;
use ieee.std_logic_1164.all;

architecture zej of v is
  signal kuzzv : std_logic;
  signal zpcstklr : real_vector(3 to 4);
  signal iifgsmfi : std_logic;
  signal oqsvruohqt : real_vector(3 to 4);
  signal ltzscok : std_logic;
  signal ai : std_logic;
  signal hnxd : real_vector(3 to 4);
begin
  gwwdmcfdeb : entity work.efbux
    port map (zbzhhojm => hnxd, rmwzax => ai, mg => ltzscok);
  ct : entity work.efbux
    port map (zbzhhojm => oqsvruohqt, rmwzax => ai, mg => iifgsmfi);
  g : entity work.efbux
    port map (zbzhhojm => zpcstklr, rmwzax => ai, mg => kuzzv);
  
  -- Multi-driven assignments
  pfrgfnzcrk <= kuzzv;
  dbyndu <= ltzscok;
  iifgsmfi <= '1';
  pfrgfnzcrk <= 'H';
end zej;



-- Seed after: 4111035183579755196,10066901863146277547
