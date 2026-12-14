-- Seed: 8269627308842625782,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity tywtj is
  port (w : out time_vector(4 to 3); air : in std_logic_vector(1 to 1); mm : out boolean_vector(1 downto 0); kj : out bit_vector(2 downto 2));
end tywtj;

architecture qcpmblzvv of tywtj is
  
begin
  
end qcpmblzvv;

library ieee;
use ieee.std_logic_1164.all;

entity fhi is
  port (ajg : buffer integer_vector(1 downto 4); p : buffer std_logic; gpaqzcwkz : inout std_logic; ubn : linkage integer);
end fhi;

library ieee;
use ieee.std_logic_1164.all;

architecture j of fhi is
  signal iuror : bit_vector(2 downto 2);
  signal elwhkp : boolean_vector(1 downto 0);
  signal ae : std_logic_vector(1 to 1);
  signal sgvz : time_vector(4 to 3);
  signal xvwcuxw : bit_vector(2 downto 2);
  signal vnqjvekj : boolean_vector(1 downto 0);
  signal iyx : time_vector(4 to 3);
  signal uedl : bit_vector(2 downto 2);
  signal ux : boolean_vector(1 downto 0);
  signal bemdg : time_vector(4 to 3);
  signal kybzgf : bit_vector(2 downto 2);
  signal uptsdikuhb : boolean_vector(1 downto 0);
  signal soffyo : std_logic_vector(1 to 1);
  signal xdwi : time_vector(4 to 3);
begin
  zgpurttjb : entity work.tywtj
    port map (w => xdwi, air => soffyo, mm => uptsdikuhb, kj => kybzgf);
  bap : entity work.tywtj
    port map (w => bemdg, air => soffyo, mm => ux, kj => uedl);
  yynccmmjzi : entity work.tywtj
    port map (w => iyx, air => soffyo, mm => vnqjvekj, kj => xvwcuxw);
  fldzqt : entity work.tywtj
    port map (w => sgvz, air => ae, mm => elwhkp, kj => iuror);
  
  -- Single-driven assignments
  ajg <= (others => 0);
  
  -- Multi-driven assignments
  p <= 'H';
  ae <= soffyo;
end j;



-- Seed after: 16469595041175416166,6550258720498920545
