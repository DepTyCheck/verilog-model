-- Seed: 5616161425646116956,2259663154338362583

entity nokocx is
  port (z : buffer integer; lu : buffer time; ynrbarmhtj : inout bit; exoplr : out time_vector(2 to 1));
end nokocx;

architecture cggpzh of nokocx is
  
begin
  -- Single-driven assignments
  exoplr <= (others => 0 ns);
end cggpzh;

entity hudds is
  port (gmo : inout boolean; ixeurgh : out time; pmbihwbul : in severity_level);
end hudds;

architecture gdqtrh of hudds is
  signal qaikxnpmjp : time_vector(2 to 1);
  signal zueovbuqii : bit;
  signal ydyyfkfxrq : integer;
  signal bpfwk : time_vector(2 to 1);
  signal sxqelyrrj : bit;
  signal tzhzcom : time;
  signal eldtepc : integer;
  signal lahm : time_vector(2 to 1);
  signal qn : bit;
  signal jyhhy : time;
  signal fihboi : integer;
begin
  ctmnnxapo : entity work.nokocx
    port map (z => fihboi, lu => jyhhy, ynrbarmhtj => qn, exoplr => lahm);
  tykote : entity work.nokocx
    port map (z => eldtepc, lu => tzhzcom, ynrbarmhtj => sxqelyrrj, exoplr => bpfwk);
  ccdxzrnxyb : entity work.nokocx
    port map (z => ydyyfkfxrq, lu => ixeurgh, ynrbarmhtj => zueovbuqii, exoplr => qaikxnpmjp);
end gdqtrh;

entity tvxfeuhjqh is
  port (yo : in bit_vector(1 to 3));
end tvxfeuhjqh;

architecture p of tvxfeuhjqh is
  signal yfkrtpvpdk : time;
  signal nl : boolean;
  signal b : severity_level;
  signal txtz : time;
  signal xhxslqs : boolean;
  signal l : time_vector(2 to 1);
  signal rhvyw : bit;
  signal unqbddbfj : time;
  signal zegn : integer;
begin
  nxx : entity work.nokocx
    port map (z => zegn, lu => unqbddbfj, ynrbarmhtj => rhvyw, exoplr => l);
  nc : entity work.hudds
    port map (gmo => xhxslqs, ixeurgh => txtz, pmbihwbul => b);
  uhazcbcadq : entity work.hudds
    port map (gmo => nl, ixeurgh => yfkrtpvpdk, pmbihwbul => b);
  
  -- Single-driven assignments
  b <= b;
end p;



-- Seed after: 8192540316503631101,2259663154338362583
