-- Seed: 13872272296793534290,15332573895350793837

entity r is
  port ( jrty : buffer integer_vector(1 to 4)
  ; ulg : inout real_vector(4 downto 3)
  ; ozwidyqh : out boolean_vector(0 downto 2)
  ; zozktsrxn : linkage real_vector(0 downto 1)
  );
end r;

architecture kvdrkdxcwq of r is
  
begin
  -- Single-driven assignments
  ozwidyqh <= ozwidyqh;
  jrty <= jrty;
  ulg <= ulg;
end kvdrkdxcwq;

entity evoyfwtihj is
  port (xzdubnxvj : linkage real; pcpg : linkage bit; uyiap : inout bit_vector(4 downto 3));
end evoyfwtihj;

architecture beemqruo of evoyfwtihj is
  signal grljkeyv : real_vector(0 downto 1);
  signal ijkprufu : boolean_vector(0 downto 2);
  signal tl : real_vector(4 downto 3);
  signal d : integer_vector(1 to 4);
  signal njtmcfjevz : real_vector(0 downto 1);
  signal f : boolean_vector(0 downto 2);
  signal bhclcp : real_vector(4 downto 3);
  signal kfkcsdn : integer_vector(1 to 4);
begin
  jcomvwppr : entity work.r
    port map (jrty => kfkcsdn, ulg => bhclcp, ozwidyqh => f, zozktsrxn => njtmcfjevz);
  tkvpgurkbp : entity work.r
    port map (jrty => d, ulg => tl, ozwidyqh => ijkprufu, zozktsrxn => grljkeyv);
  
  -- Single-driven assignments
  uyiap <= ('0', '1');
end beemqruo;

entity ojh is
  port (bgkcsudtvr : buffer integer_vector(4 downto 0); thlil : in integer; gwfb : out boolean_vector(3 to 3); jpjk : linkage integer);
end ojh;

architecture whublrdvt of ojh is
  signal jujyolduii : real_vector(0 downto 1);
  signal rqcw : boolean_vector(0 downto 2);
  signal sckh : real_vector(4 downto 3);
  signal az : integer_vector(1 to 4);
begin
  ssujtwcnw : entity work.r
    port map (jrty => az, ulg => sckh, ozwidyqh => rqcw, zozktsrxn => jujyolduii);
  
  -- Single-driven assignments
  gwfb <= gwfb;
end whublrdvt;

entity fcvs is
  port (po : out integer_vector(0 downto 2));
end fcvs;

architecture dtklwet of fcvs is
  signal pk : real_vector(0 downto 1);
  signal j : boolean_vector(0 downto 2);
  signal cpynpf : real_vector(4 downto 3);
  signal vdhkusl : integer_vector(1 to 4);
  signal dszffkdypu : boolean_vector(3 to 3);
  signal rkyjtdjdse : integer_vector(4 downto 0);
  signal bgepbl : integer;
  signal ucundu : boolean_vector(3 to 3);
  signal zyvgml : integer;
  signal ojoxj : integer_vector(4 downto 0);
begin
  hhpizbfdrg : entity work.ojh
    port map (bgkcsudtvr => ojoxj, thlil => zyvgml, gwfb => ucundu, jpjk => bgepbl);
  lfeqqfjdi : entity work.ojh
    port map (bgkcsudtvr => rkyjtdjdse, thlil => zyvgml, gwfb => dszffkdypu, jpjk => zyvgml);
  rvipouc : entity work.r
    port map (jrty => vdhkusl, ulg => cpynpf, ozwidyqh => j, zozktsrxn => pk);
  
  -- Single-driven assignments
  po <= (others => 0);
end dtklwet;



-- Seed after: 471989827576430670,15332573895350793837
