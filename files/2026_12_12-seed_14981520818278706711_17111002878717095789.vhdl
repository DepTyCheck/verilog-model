-- Seed: 14981520818278706711,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity txinzr is
  port (aziexd : out real; sroeqxahz : out severity_level; mnftsfk : linkage std_logic_vector(1 to 2));
end txinzr;

architecture unmccl of txinzr is
  
begin
  -- Single-driven assignments
  aziexd <= aziexd;
  sroeqxahz <= sroeqxahz;
end unmccl;

entity vfo is
  port (eytay : linkage boolean; laywtmu : in real; ecoyvuipm : inout time);
end vfo;

library ieee;
use ieee.std_logic_1164.all;

architecture dbn of vfo is
  signal b : severity_level;
  signal az : real;
  signal baybi : severity_level;
  signal mkbbamry : real;
  signal kmkjo : std_logic_vector(1 to 2);
  signal cfvu : severity_level;
  signal mq : real;
  signal ykmj : std_logic_vector(1 to 2);
  signal p : severity_level;
  signal ert : real;
begin
  ylhkjerf : entity work.txinzr
    port map (aziexd => ert, sroeqxahz => p, mnftsfk => ykmj);
  mqelfjkcml : entity work.txinzr
    port map (aziexd => mq, sroeqxahz => cfvu, mnftsfk => kmkjo);
  vkog : entity work.txinzr
    port map (aziexd => mkbbamry, sroeqxahz => baybi, mnftsfk => kmkjo);
  kqt : entity work.txinzr
    port map (aziexd => az, sroeqxahz => b, mnftsfk => kmkjo);
end dbn;

entity ado is
  port (q : inout time; ataqrdzor : linkage real_vector(4 to 0));
end ado;

library ieee;
use ieee.std_logic_1164.all;

architecture kesfnzjic of ado is
  signal r : std_logic_vector(1 to 2);
  signal iyap : severity_level;
  signal aweynvjz : real;
  signal huerinoxck : std_logic_vector(1 to 2);
  signal ahbni : severity_level;
  signal ihgrsbg : real;
begin
  nms : entity work.txinzr
    port map (aziexd => ihgrsbg, sroeqxahz => ahbni, mnftsfk => huerinoxck);
  yotswf : entity work.txinzr
    port map (aziexd => aweynvjz, sroeqxahz => iyap, mnftsfk => r);
  
  -- Single-driven assignments
  q <= q;
end kesfnzjic;

library ieee;
use ieee.std_logic_1164.all;

entity cqssfkdds is
  port (nuuezhbfnr : linkage integer_vector(1 to 1); mqifxo : out std_logic; qzunje : buffer std_logic_vector(1 to 1); ebfvc : out time);
end cqssfkdds;

library ieee;
use ieee.std_logic_1164.all;

architecture a of cqssfkdds is
  signal muzbrcdm : std_logic_vector(1 to 2);
  signal cu : severity_level;
  signal fvcd : real;
  signal kqzsu : boolean;
  signal sumyvbiy : std_logic_vector(1 to 2);
  signal wxppvgln : severity_level;
  signal mfykhgkgpq : real;
  signal adjake : real_vector(4 to 0);
  signal sej : time;
begin
  atdixyg : entity work.ado
    port map (q => sej, ataqrdzor => adjake);
  vtns : entity work.txinzr
    port map (aziexd => mfykhgkgpq, sroeqxahz => wxppvgln, mnftsfk => sumyvbiy);
  b : entity work.vfo
    port map (eytay => kqzsu, laywtmu => fvcd, ecoyvuipm => ebfvc);
  dirhzjfoz : entity work.txinzr
    port map (aziexd => fvcd, sroeqxahz => cu, mnftsfk => muzbrcdm);
  
  -- Multi-driven assignments
  qzunje <= (others => '0');
  qzunje <= qzunje;
  qzunje <= (others => 'U');
end a;



-- Seed after: 1680481904130969749,17111002878717095789
