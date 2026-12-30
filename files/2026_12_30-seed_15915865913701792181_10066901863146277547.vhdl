-- Seed: 15915865913701792181,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity mvgv is
  port (olymqtsk : inout std_logic_vector(0 to 2); te : linkage std_logic_vector(1 downto 4); twgw : linkage std_logic; wsxxl : linkage std_logic);
end mvgv;

architecture l of mvgv is
  
begin
  -- Multi-driven assignments
  olymqtsk <= ('Z', 'Z', 'Z');
  olymqtsk <= olymqtsk;
  olymqtsk <= ('H', 'Z', 'Z');
  olymqtsk <= ('L', 'L', 'H');
end l;

library ieee;
use ieee.std_logic_1164.all;

entity psmwsc is
  port (sljuqhox : out std_logic_vector(2 to 2); ie : inout severity_level; lijj : linkage real);
end psmwsc;

library ieee;
use ieee.std_logic_1164.all;

architecture d of psmwsc is
  signal rjqr : std_logic;
  signal uzfjbqf : std_logic_vector(1 downto 4);
  signal axnhsfna : std_logic_vector(0 to 2);
  signal rywqqhpota : std_logic;
  signal hjgyal : std_logic;
  signal xi : std_logic_vector(1 downto 4);
  signal hlkn : std_logic_vector(0 to 2);
  signal za : std_logic;
  signal r : std_logic_vector(1 downto 4);
  signal vjlr : std_logic_vector(0 to 2);
begin
  tixmjdklp : entity work.mvgv
    port map (olymqtsk => vjlr, te => r, twgw => za, wsxxl => za);
  vvttfano : entity work.mvgv
    port map (olymqtsk => hlkn, te => xi, twgw => hjgyal, wsxxl => rywqqhpota);
  k : entity work.mvgv
    port map (olymqtsk => vjlr, te => xi, twgw => za, wsxxl => za);
  caww : entity work.mvgv
    port map (olymqtsk => axnhsfna, te => uzfjbqf, twgw => za, wsxxl => rjqr);
  
  -- Single-driven assignments
  ie <= WARNING;
  
  -- Multi-driven assignments
  uzfjbqf <= r;
end d;



-- Seed after: 16171954536500681421,10066901863146277547
