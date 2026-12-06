-- Seed: 7813266003027251196,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity ax is
  port (tqufhbqcj : inout time; ltyjey : in character; vnjsgtram : buffer std_logic);
end ax;

architecture t of ax is
  
begin
  -- Single-driven assignments
  tqufhbqcj <= 1 hr;
  
  -- Multi-driven assignments
  vnjsgtram <= vnjsgtram;
  vnjsgtram <= 'Z';
end t;

library ieee;
use ieee.std_logic_1164.all;

entity otb is
  port (mebjlxfq : out std_logic);
end otb;

library ieee;
use ieee.std_logic_1164.all;

architecture tjf of otb is
  signal iqwcjteuh : time;
  signal ptcq : time;
  signal p : std_logic;
  signal c : time;
  signal icqxbihlb : character;
  signal fmdsoac : time;
begin
  oizb : entity work.ax
    port map (tqufhbqcj => fmdsoac, ltyjey => icqxbihlb, vnjsgtram => mebjlxfq);
  towxvlixrp : entity work.ax
    port map (tqufhbqcj => c, ltyjey => icqxbihlb, vnjsgtram => p);
  xk : entity work.ax
    port map (tqufhbqcj => ptcq, ltyjey => icqxbihlb, vnjsgtram => mebjlxfq);
  w : entity work.ax
    port map (tqufhbqcj => iqwcjteuh, ltyjey => icqxbihlb, vnjsgtram => mebjlxfq);
  
  -- Single-driven assignments
  icqxbihlb <= 'x';
  
  -- Multi-driven assignments
  mebjlxfq <= mebjlxfq;
  mebjlxfq <= mebjlxfq;
  mebjlxfq <= mebjlxfq;
end tjf;



-- Seed after: 4557879844287792410,15332573895350793837
