-- Seed: 11746690541964122701,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity pns is
  port (msxbgza : in std_logic);
end pns;

architecture i of pns is
  
begin
  
end i;

library ieee;
use ieee.std_logic_1164.all;

entity jdxfx is
  port (iyzw : inout std_logic_vector(4 downto 0); hxekpyr : buffer character; q : linkage std_logic_vector(3 downto 2); tphwfyun : linkage time);
end jdxfx;

architecture blshms of jdxfx is
  
begin
  -- Single-driven assignments
  hxekpyr <= 'v';
  
  -- Multi-driven assignments
  iyzw <= "W0W-Z";
  iyzw <= ('H', 'X', 'W', 'U', 'U');
  iyzw <= ('Z', 'W', 'U', 'L', '0');
  iyzw <= "ZWL-L";
end blshms;

entity ecxe is
  port (s : in time_vector(0 to 1); xqjhmzfges : out character; mz : in bit_vector(1 downto 1));
end ecxe;

library ieee;
use ieee.std_logic_1164.all;

architecture vujbaofoz of ecxe is
  signal ujm : time;
  signal bujsstaok : std_logic_vector(3 downto 2);
  signal atcnbpd : character;
  signal h : std_logic_vector(4 downto 0);
  signal lfevoyc : std_logic;
begin
  cj : entity work.pns
    port map (msxbgza => lfevoyc);
  tg : entity work.jdxfx
    port map (iyzw => h, hxekpyr => atcnbpd, q => bujsstaok, tphwfyun => ujm);
  
  -- Multi-driven assignments
  lfevoyc <= 'L';
  h <= h;
end vujbaofoz;



-- Seed after: 10914767004482408426,17111002878717095789
