-- Seed: 4364320093449000378,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity psyrbriqzp is
  port (zlktetl : linkage std_logic_vector(2 to 4); xnzoc : out std_logic_vector(1 to 1); injrtlfksy : in std_logic);
end psyrbriqzp;

architecture g of psyrbriqzp is
  
begin
  -- Multi-driven assignments
  xnzoc <= "0";
end g;

entity xvinryrq is
  port (nmscxai : linkage real_vector(4 downto 4); tcqisepzx : out real);
end xvinryrq;

library ieee;
use ieee.std_logic_1164.all;

architecture atdwoq of xvinryrq is
  signal zdyqx : std_logic;
  signal l : std_logic_vector(1 to 1);
  signal uipw : std_logic_vector(2 to 4);
  signal zzbjzd : std_logic_vector(2 to 4);
  signal iyrji : std_logic;
  signal z : std_logic_vector(1 to 1);
  signal ehkxmap : std_logic_vector(2 to 4);
  signal qif : std_logic;
  signal enufhyr : std_logic_vector(1 to 1);
  signal aal : std_logic_vector(2 to 4);
begin
  d : entity work.psyrbriqzp
    port map (zlktetl => aal, xnzoc => enufhyr, injrtlfksy => qif);
  rzdgrq : entity work.psyrbriqzp
    port map (zlktetl => ehkxmap, xnzoc => z, injrtlfksy => iyrji);
  tvr : entity work.psyrbriqzp
    port map (zlktetl => zzbjzd, xnzoc => z, injrtlfksy => iyrji);
  tvhgs : entity work.psyrbriqzp
    port map (zlktetl => uipw, xnzoc => l, injrtlfksy => zdyqx);
  
  -- Single-driven assignments
  tcqisepzx <= tcqisepzx;
  
  -- Multi-driven assignments
  zdyqx <= 'Z';
end atdwoq;



-- Seed after: 1087014165317949233,9127757137519758991
