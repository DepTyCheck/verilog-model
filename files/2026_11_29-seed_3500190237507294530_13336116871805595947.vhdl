-- Seed: 3500190237507294530,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity w is
  port (g : out std_logic_vector(1 to 2); kayfw : buffer std_logic_vector(4 downto 3); cd : linkage real; gibf : in std_logic);
end w;

architecture vdks of w is
  
begin
  -- Multi-driven assignments
  kayfw <= "-U";
end vdks;

entity ceyl is
  port (kbwncjx : out real);
end ceyl;

library ieee;
use ieee.std_logic_1164.all;

architecture ser of ceyl is
  signal gywl : std_logic;
  signal kz : real;
  signal dpfcqxbzws : std_logic_vector(4 downto 3);
  signal ugptho : std_logic;
  signal ds : real;
  signal si : std_logic_vector(1 to 2);
  signal jvhujhsy : std_logic;
  signal zlqxbezts : real;
  signal mnmdhlpc : std_logic_vector(4 downto 3);
begin
  mim : entity work.w
    port map (g => mnmdhlpc, kayfw => mnmdhlpc, cd => zlqxbezts, gibf => jvhujhsy);
  dtpm : entity work.w
    port map (g => mnmdhlpc, kayfw => si, cd => ds, gibf => ugptho);
  walcr : entity work.w
    port map (g => si, kayfw => dpfcqxbzws, cd => kz, gibf => jvhujhsy);
  z : entity work.w
    port map (g => mnmdhlpc, kayfw => mnmdhlpc, cd => kbwncjx, gibf => gywl);
  
  -- Multi-driven assignments
  mnmdhlpc <= ('H', 'U');
  mnmdhlpc <= mnmdhlpc;
  ugptho <= 'W';
end ser;



-- Seed after: 8618266788532459785,13336116871805595947
