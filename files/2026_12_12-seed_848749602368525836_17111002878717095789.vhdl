-- Seed: 848749602368525836,17111002878717095789

entity jkcxwrdd is
  port (jwbui : in integer; slhmq : linkage integer);
end jkcxwrdd;

architecture d of jkcxwrdd is
  
begin
  
end d;

entity mqth is
  port (prztuadw : inout integer);
end mqth;

architecture tgtddu of mqth is
  signal mf : integer;
  signal nmdrxypma : integer;
  signal tjpsk : integer;
  signal bnvybmaha : integer;
begin
  mjengvx : entity work.jkcxwrdd
    port map (jwbui => bnvybmaha, slhmq => prztuadw);
  fmdye : entity work.jkcxwrdd
    port map (jwbui => prztuadw, slhmq => bnvybmaha);
  onsybksg : entity work.jkcxwrdd
    port map (jwbui => prztuadw, slhmq => tjpsk);
  pxmlm : entity work.jkcxwrdd
    port map (jwbui => nmdrxypma, slhmq => mf);
end tgtddu;

library ieee;
use ieee.std_logic_1164.all;

entity oqywx is
  port (rxfycuo : buffer real_vector(3 downto 2); gddxbbmmbl : inout std_logic_vector(3 downto 0));
end oqywx;

architecture qdullpae of oqywx is
  signal kfxvkiwd : integer;
  signal gkclq : integer;
  signal vgjgdtle : integer;
  signal ltws : integer;
begin
  vqlhixnp : entity work.jkcxwrdd
    port map (jwbui => ltws, slhmq => vgjgdtle);
  h : entity work.mqth
    port map (prztuadw => gkclq);
  asnxs : entity work.jkcxwrdd
    port map (jwbui => kfxvkiwd, slhmq => kfxvkiwd);
  hjdnpcmz : entity work.jkcxwrdd
    port map (jwbui => ltws, slhmq => ltws);
  
  -- Multi-driven assignments
  gddxbbmmbl <= gddxbbmmbl;
  gddxbbmmbl <= ('L', '-', '0', '-');
  gddxbbmmbl <= gddxbbmmbl;
end qdullpae;

library ieee;
use ieee.std_logic_1164.all;

entity ez is
  port (cjxiznx : buffer std_logic);
end ez;

architecture cbqa of ez is
  
begin
  -- Multi-driven assignments
  cjxiznx <= 'L';
  cjxiznx <= cjxiznx;
  cjxiznx <= '-';
end cbqa;



-- Seed after: 11512828679931400788,17111002878717095789
