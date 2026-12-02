-- Seed: 13737549306071080424,2259663154338362583

entity ijufvtbp is
  port (mqk : in time);
end ijufvtbp;

architecture gpxitc of ijufvtbp is
  
begin
  
end gpxitc;

entity zh is
  port (o : buffer bit; buwgmkhzg : in bit_vector(3 downto 3));
end zh;

architecture xfcaa of zh is
  signal ylbgva : time;
  signal gvzmeury : time;
begin
  a : entity work.ijufvtbp
    port map (mqk => gvzmeury);
  zoqniein : entity work.ijufvtbp
    port map (mqk => ylbgva);
  
  -- Single-driven assignments
  o <= o;
  gvzmeury <= 2 ms;
  ylbgva <= gvzmeury;
end xfcaa;

library ieee;
use ieee.std_logic_1164.all;

entity hsx is
  port (vq : in real; uv : inout integer; eegoe : out std_logic_vector(1 to 4); zg : inout time);
end hsx;

architecture q of hsx is
  signal pi : time;
  signal wcuyd : time;
  signal vvsqpa : time;
begin
  qx : entity work.ijufvtbp
    port map (mqk => vvsqpa);
  tsmoggga : entity work.ijufvtbp
    port map (mqk => wcuyd);
  hv : entity work.ijufvtbp
    port map (mqk => pi);
  
  -- Single-driven assignments
  zg <= wcuyd;
  
  -- Multi-driven assignments
  eegoe <= ('U', 'Z', 'W', 'U');
end q;

entity jbczzk is
  port (h : buffer time; bgqpk : inout real_vector(0 downto 2));
end jbczzk;

library ieee;
use ieee.std_logic_1164.all;

architecture rusud of jbczzk is
  signal gqwryyip : integer;
  signal xknqu : real;
  signal tgjjki : integer;
  signal ouhm : real;
  signal s : time;
  signal wjbnpsfx : time;
  signal jox : std_logic_vector(1 to 4);
  signal ou : integer;
  signal irimmocxel : real;
begin
  jfhwlpvq : entity work.hsx
    port map (vq => irimmocxel, uv => ou, eegoe => jox, zg => wjbnpsfx);
  rshkiezw : entity work.ijufvtbp
    port map (mqk => s);
  okpar : entity work.hsx
    port map (vq => ouhm, uv => tgjjki, eegoe => jox, zg => h);
  ded : entity work.hsx
    port map (vq => xknqu, uv => gqwryyip, eegoe => jox, zg => s);
  
  -- Multi-driven assignments
  jox <= ('W', 'U', '-', 'W');
end rusud;



-- Seed after: 3800302444832063476,2259663154338362583
