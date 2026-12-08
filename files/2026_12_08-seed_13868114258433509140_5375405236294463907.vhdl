-- Seed: 13868114258433509140,5375405236294463907

entity mvpjkwuw is
  port (fgrpg : in time; pjlxbznlx : out integer_vector(4 to 0); qhkzk : out severity_level);
end mvpjkwuw;

architecture exddoxnyf of mvpjkwuw is
  
begin
  -- Single-driven assignments
  pjlxbznlx <= (others => 0);
  qhkzk <= WARNING;
end exddoxnyf;

library ieee;
use ieee.std_logic_1164.all;

entity mqhxxwrsr is
  port (pnqdq : in std_logic);
end mqhxxwrsr;

architecture nuodxfjgq of mqhxxwrsr is
  signal eujfjwollk : severity_level;
  signal nlqydxquio : integer_vector(4 to 0);
  signal gusde : time;
  signal hidxhpxgs : severity_level;
  signal zpzdsct : integer_vector(4 to 0);
  signal mlj : severity_level;
  signal r : integer_vector(4 to 0);
  signal iokxge : time;
begin
  taxelcfcd : entity work.mvpjkwuw
    port map (fgrpg => iokxge, pjlxbznlx => r, qhkzk => mlj);
  kderaclc : entity work.mvpjkwuw
    port map (fgrpg => iokxge, pjlxbznlx => zpzdsct, qhkzk => hidxhpxgs);
  eqbusoc : entity work.mvpjkwuw
    port map (fgrpg => gusde, pjlxbznlx => nlqydxquio, qhkzk => eujfjwollk);
  
  -- Single-driven assignments
  iokxge <= 3 sec;
end nuodxfjgq;

library ieee;
use ieee.std_logic_1164.all;

entity xbvizbeq is
  port (xcongdlydf : inout time; zg : linkage integer; fiu : out std_logic_vector(3 to 2));
end xbvizbeq;

architecture qfxhcnq of xbvizbeq is
  signal uxmpaqckn : severity_level;
  signal un : integer_vector(4 to 0);
  signal gffelzv : time;
  signal dgyeamskhz : severity_level;
  signal yphqemvh : integer_vector(4 to 0);
  signal kbqhtar : time;
begin
  ijobn : entity work.mvpjkwuw
    port map (fgrpg => kbqhtar, pjlxbznlx => yphqemvh, qhkzk => dgyeamskhz);
  jq : entity work.mvpjkwuw
    port map (fgrpg => gffelzv, pjlxbznlx => un, qhkzk => uxmpaqckn);
  
  -- Multi-driven assignments
  fiu <= (others => '0');
  fiu <= fiu;
  fiu <= fiu;
  fiu <= (others => '0');
end qfxhcnq;

library ieee;
use ieee.std_logic_1164.all;

entity bvj is
  port (kj : inout time; e : in std_logic_vector(0 to 1); wzcd : out time; dnthztnymj : inout time);
end bvj;

library ieee;
use ieee.std_logic_1164.all;

architecture jwbgpc of bvj is
  signal fmkg : integer;
  signal wjmelarpw : time;
  signal aklcf : std_logic_vector(3 to 2);
  signal dexs : integer;
  signal fst : time;
begin
  kkickdcenq : entity work.xbvizbeq
    port map (xcongdlydf => fst, zg => dexs, fiu => aklcf);
  aakmuczdjy : entity work.xbvizbeq
    port map (xcongdlydf => wjmelarpw, zg => fmkg, fiu => aklcf);
  
  -- Single-driven assignments
  wzcd <= fst;
  kj <= kj;
  dnthztnymj <= wzcd;
  
  -- Multi-driven assignments
  aklcf <= aklcf;
  aklcf <= aklcf;
  aklcf <= aklcf;
  aklcf <= aklcf;
end jwbgpc;



-- Seed after: 478621884693835672,5375405236294463907
