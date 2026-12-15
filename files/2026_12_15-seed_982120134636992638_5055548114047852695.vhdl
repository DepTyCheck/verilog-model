-- Seed: 982120134636992638,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity pnqea is
  port (hcpijszq : inout std_logic_vector(3 to 0); phrpgoh : in std_logic; bsijcyha : inout integer);
end pnqea;

architecture xsdzmsnw of pnqea is
  
begin
  -- Single-driven assignments
  bsijcyha <= bsijcyha;
  
  -- Multi-driven assignments
  hcpijszq <= hcpijszq;
  hcpijszq <= hcpijszq;
end xsdzmsnw;

library ieee;
use ieee.std_logic_1164.all;

entity mu is
  port (mo : in integer; v : linkage std_logic; koutkmnkm : inout boolean);
end mu;

library ieee;
use ieee.std_logic_1164.all;

architecture hxvu of mu is
  signal qryrhgkc : integer;
  signal hw : std_logic_vector(3 to 0);
  signal raq : integer;
  signal mdcssgheo : std_logic;
  signal linybr : std_logic_vector(3 to 0);
begin
  pmbiavh : entity work.pnqea
    port map (hcpijszq => linybr, phrpgoh => mdcssgheo, bsijcyha => raq);
  kzxxmz : entity work.pnqea
    port map (hcpijszq => hw, phrpgoh => mdcssgheo, bsijcyha => qryrhgkc);
  
  -- Single-driven assignments
  koutkmnkm <= koutkmnkm;
end hxvu;

library ieee;
use ieee.std_logic_1164.all;

entity gttsjya is
  port (niaupewk : in boolean; docnzi : in std_logic);
end gttsjya;

library ieee;
use ieee.std_logic_1164.all;

architecture p of gttsjya is
  signal pwahbnxwwt : std_logic_vector(3 to 0);
  signal nblw : integer;
  signal lbyj : boolean;
  signal tosdqw : std_logic;
  signal lejeykfy : integer;
  signal hn : integer;
  signal mmat : std_logic;
  signal dy : std_logic_vector(3 to 0);
begin
  l : entity work.pnqea
    port map (hcpijszq => dy, phrpgoh => mmat, bsijcyha => hn);
  cmvzwaqd : entity work.mu
    port map (mo => lejeykfy, v => tosdqw, koutkmnkm => lbyj);
  m : entity work.pnqea
    port map (hcpijszq => dy, phrpgoh => docnzi, bsijcyha => nblw);
  jtiswu : entity work.pnqea
    port map (hcpijszq => pwahbnxwwt, phrpgoh => docnzi, bsijcyha => lejeykfy);
  
  -- Multi-driven assignments
  tosdqw <= '1';
  dy <= (others => '0');
  tosdqw <= docnzi;
  dy <= (others => '0');
end p;

entity r is
  port (medyc : linkage time; frtqzje : linkage bit_vector(1 downto 0); vuglmoutd : out integer);
end r;

library ieee;
use ieee.std_logic_1164.all;

architecture jwd of r is
  signal zqayg : std_logic;
  signal piqddyywvp : boolean;
  signal ytwzp : std_logic;
  signal tihvlkb : integer;
  signal vnuzmlid : integer;
  signal k : std_logic;
  signal nxguxe : std_logic_vector(3 to 0);
  signal divllf : std_logic;
  signal yuum : std_logic_vector(3 to 0);
begin
  j : entity work.pnqea
    port map (hcpijszq => yuum, phrpgoh => divllf, bsijcyha => vuglmoutd);
  etyurnyfvh : entity work.pnqea
    port map (hcpijszq => nxguxe, phrpgoh => k, bsijcyha => vnuzmlid);
  jzvs : entity work.mu
    port map (mo => tihvlkb, v => ytwzp, koutkmnkm => piqddyywvp);
  kuoiylruz : entity work.pnqea
    port map (hcpijszq => yuum, phrpgoh => zqayg, bsijcyha => tihvlkb);
  
  -- Multi-driven assignments
  nxguxe <= (others => '0');
  k <= 'H';
  yuum <= "";
  yuum <= yuum;
end jwd;



-- Seed after: 7772907193747315437,5055548114047852695
