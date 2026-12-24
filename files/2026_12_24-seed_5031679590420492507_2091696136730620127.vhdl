-- Seed: 5031679590420492507,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity ycylgxqz is
  port (fwgeq : in std_logic; z : buffer std_logic);
end ycylgxqz;

architecture iizb of ycylgxqz is
  
begin
  -- Multi-driven assignments
  z <= fwgeq;
end iizb;

entity lsejnsy is
  port (mqivi : buffer time);
end lsejnsy;

library ieee;
use ieee.std_logic_1164.all;

architecture jmnpqraqkj of lsejnsy is
  signal w : std_logic;
  signal dlq : std_logic;
  signal bj : std_logic;
begin
  cryornr : entity work.ycylgxqz
    port map (fwgeq => bj, z => dlq);
  tyt : entity work.ycylgxqz
    port map (fwgeq => w, z => bj);
  pqqw : entity work.ycylgxqz
    port map (fwgeq => w, z => w);
  
  -- Multi-driven assignments
  bj <= 'H';
  w <= dlq;
  dlq <= '-';
  bj <= '-';
end jmnpqraqkj;



-- Seed after: 13246177499966285203,2091696136730620127
