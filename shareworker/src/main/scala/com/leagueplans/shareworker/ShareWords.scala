package com.leagueplans.shareworker

private[shareworker] object ShareWords {
  /** The words that new share IDs are made from. They're the names of items that are short, tell apart
    * easily, and wouldn't be awkward in a link.
    *
    * An ID is only the name that a plan is stored under, so words can be added or taken out without
    * breaking the links that already use them.
    */
  val all: Vector[String] =
    """|absorption abyssal-book abyssal-head abyssal-whip accordion acetic-acid acorn ad-coupon address-form
      |admiral-pie aether-rune afro aga-paste aggy agility-cape agility-hood agility-mix agility-tome air-block
      |air-diamond air-nerve air-orb air-rune air-talisman air-tiara airtight-pot aivas-bust aldarium ale-yeast
      |alliance-log ambrosia amethyst amitire-stew ammo-mould amulet-mould amylase-pack anchovies anchovy-oil
      |ancient-brew ancient-coif ancient-coin ancient-halo ancient-hilt ancient-icon ancient-lamp ancient-mace
      |ancient-map ancient-mix ancient-note ancient-page anger-mace anger-spear anger-sword angler-boots
      |angler-hat angler-top anglerfish anima-portal ankou-bone ankou-gloves ankou-mask ankou-socks ankou-top
      |antifire-mix antler-guard apple-barrel apple-mush apple-pie apples aranea-boots araxyte-fang
      |araxyte-head arcane-sigil arcenia-root arceuus-hood archer-helm archer-icon archers-ring archibald
      |archive-key arclight arder-powder ardrigal arena-book arkan-blade armadyl-brew armadyl-coif armadyl-halo
      |armadyl-hilt armour-shard arrow-shaft artefact ashes astral-nerve astral-rune asylum-key asyn-remains
      |atlatl-dart attack-cape attack-hood attack-mix attas-seed avantoe avantoe-seed awful-anthem axe-head
      |baby-mole bagged-roses baguette bait-pack baked-potato ballad balloon-toad balsa-logs bamboo banana
      |banana-cape banana-hat banana-stew bandages bandos-boots bandos-chaps bandos-cloak bandos-coif
      |bandos-halo bandos-hilt bandos-mitre bandos-stole bank-key bank-note banshee-mask banshee-robe
      |banshee-top bar-magnet barbed-arrow barbed-bolts bark bark-sample barley barley-malt barley-seed baron
      |barrel barrel-stand barricade basalt base-key base-plans basilisk-jaw basket basket-pack bass
      |bat-bonemeal bat-bones bat-shish bat-wing batta-tin battered-key battlehat battlestaff bauble-box
      |beacon-ring beam beanie bear-feet bear-fur bear-ribs beaten-book beaver bedabin-key bedsheet bee-box
      |beef beef-fillet beer-glass bell-bauble bell-jar belt-buckle beret-mask big-banana big-bass big-bonemeal
      |big-bones big-bucket big-pearl big-shark big-snowball binding-book bird-book bird-feed bird-mask
      |bird-snare blamish-oil blasted-ore blessed-axe blessed-lamp blessed-pot blindweed bloated-toad bluefin
      |bluegill bluish-key blunt-arrow blunt-axe boar-bone boat-bottle bobble-hat bobble-scarf body-core
      |body-rune body-tiara bolt-cutters bolt-mould bolt-pouch bolt-rack bone-beads bone-bolts bone-charm
      |bone-club bone-dagger bone-mace bone-seeds bone-spear bone-staff bonecrusher bones bow-string bowl
      |bowl-wig box-bauble box-trap bran branch brass-key bread bread-dough breadcrumbs bream-scales briefcase
      |bright-pearl brine-sabre brittle-key broad-arrows broad-bolts broav broken-arrow broken-charm broken-egg
      |broken-glass broken-pipe broken-staff brooch bruma-herb bruma-root bruma-torch brush buchu-leaf
      |buchu-seed bucket bucket-helm bug-lantern bulging-sack bull-bones bullet-arrow bullroarer bunny-ears
      |bunny-feet bunny-legs bunny-paws bunny-top burning-claw buttons cabbage cabbage-cape cabbage-rune
      |cabbage-seed cactus-seed cactus-spine cadantine cake cake-hat cake-tin calcite callisto-cub calquat-keg
      |camel-mask camo-bottoms camo-helmet camo-top camorra-bust camphor-logs camphor-seed camulet candle
      |candy-cane candy-onion canister cannon-base cannon-stand canopic-jar canvas-piece capacitor cape-pouch
      |carrot carrot-sword carved-gem case-file casket casket-piece cat cat-ears cat-mask catfish cave-eel
      |cave-worms cavefish cavern-grubs cavern-key caviar cedar-logs cedar-plank cell-key chain chaos-core
      |chaos-rune chaos-tiara charcoal charged-cell charged-ice charged-onyx charred-key chart cheese
      |chewed-bones chicken-cage chicken-feet chicken-head chicken-legs chicken-wing chihuahua chilhuac-red
      |chinchompa chisel chitin choco-serum chompy-chick chopped-tuna chores chronicle cicely cider cinnamon
      |citizen-top clan-cloak clay clay-head clear-liquid cleaver clockwork clown-mask clown-shoes clue-box
      |coal coal-bag cobweb-cape coconut-milk cod code-key cog coif coin-pouch coin-purse coins cold-key
      |colour-wheel combat-lamp combat-mix combination common-tench commorb compost compost-pack conch-shell
      |conductor cooked-bream cooked-kyatt cooked-meat cooking-cape cooking-hood cooler copper-ore coral-key
      |corgi corgi-puppy cosmic-nerve cosmic-rune cosmic-tiara cotton-boll cotton-seed cotton-yarn cow-bone
      |cow-mask cow-shoes cow-slippers cow-top cow-trousers cowbells cowhide crab-claw crab-helmet crab-paste
      |crab-pot crackers crandor-map crane-claw crank-wheel crate-part crate-ring cream-boots cream-hat
      |crest-part crier-bell crier-coat crier-hat crossbow crowbar crunchy-tray crushed-gem crushed-nest
      |crypt-key crypt-map crystal-axe crystal-body crystal-bow crystal-dust crystal-helm crystal-key
      |crystal-legs crystal-orb crystal-ore crystal-saw crystal-seed cube cube-part cure-crate current-duck
      |curry curry-leaf curved-bone cyclops-bone cyclops-head cylinder daconia-rock daeyalt-ore damiana-tea
      |damp-egg damp-key damp-planks damp-sticks damp-tablet dark-acorn dark-bow dark-claw dark-crab
      |dark-dagger dark-dye dark-journal dark-key dark-relic dark-totem darklight dawnbringer deadwood-log
      |declaration deed deerstalker defence-cape defence-hood defence-mix demon-feet demon-tear demonic-tome
      |desert-bait desert-boots desert-legs desert-robe desert-shirt desert-top detonator diamond diamond-key
      |diamond-ring digweed directionals directions dirty-blast dirty-note dirty-robe dirty-shirt distillator
      |dog-boots dog-disguise dom dossier dragon-arrow dragon-axe dragon-bar dragon-bolts dragon-bones
      |dragon-boots dragon-cane dragon-claws dragon-dart dragon-hasta dragon-key dragon-knife dragon-limbs
      |dragon-mace dragon-nails dragon-spear dragon-token dragonfruit dragonstone drake-bones dramen-staff
      |dream-log dream-potion dream-vial dreamy-lamp dried-cocoa drift-net druid-pouch druid-ribs dry-sticks
      |dual-sai duke-note dull-knife dust-nerve dust-rune dusty-book dusty-key dusty-lamp dusty-note dwarf-brew
      |dwarf-cake dwarf-weed dwarven-lore dwellberries dyed-orange dynamite dynamite-pot eagle-cape earmuffs
      |earth-block earth-nerve earth-orb earth-rune earth-tiara easter-bun easter-egg easter-hat easter-ring
      |echo-axe echo-boots echo-crystal echo-harpoon echo-pearl echo-pickaxe eclipse-red ectophial eek
      |eel-sushi efh-salt egg egg-box egg-cushion egg-potato egg-whisk eggnog elder-maul elder-potion
      |elder-wand eldritch-orb elkhorn-frag elven-boots elven-dawn elven-gloves elven-signet emberlight emerald
      |emerald-key emerald-lens emerald-ring emperor-ring empty-box empty-bucket empty-cup empty-jug
      |empty-oyster empty-sack empty-vial enchant-onyx energy-disk energy-mix engine ent-branch ent-seed
      |equa-leaves etchings eternal-gem ethenea event-lamp evil-root excalibur eye-amulet facemask fake-beak
      |fake-beard fancy-boots fancy-carrot fancy-gem fancy-tiara farming-cape farming-hood farseer-helm
      |fayrg-bones feather feather-pack fedora ferret festive-egg festive-pot fez fibula-piece field-arrow
      |field-ration fighter-hat fillets final-letter fine-cloth fine-silk fire-block fire-cape fire-feather
      |fire-nerve fire-orb fire-ruby fire-rune fire-tiara fish-barrel fish-chunks fish-food fish-offcuts
      |fish-pie fish-sack fishbowl fishing-bait fishing-cape fishing-hood fishing-mix fishing-pass fishing-rod
      |fishing-tome five-barrels fixed-device fiyr-remains flamtaer-bag flash-powder flax flax-seed flippers
      |flower-crown flyer flypaper forestry-hat forestry-kit forestry-top forlorn-boot four-barrels fox-bone
      |fox-fluff fox-fur fox-whistle fresh-fish fresh-leaves fried-onions frog-mask frog-spawn frog-token
      |frogburger frozen-cache frozen-jug frozen-tear frozen-vase fruit-batta fruit-blast frying-pan
      |full-bucket full-crest full-folder full-jug full-kettle fungicide fur-head fur-sample fuse gadderhammer
      |game-book garden-brush garden-cane garden-pie garlic gem-bag gem-pouch gem-sack gem-satchel gem-tote
      |ghostly-hood ghoul-bone gianne-dough giant-bones giant-boot giant-carp giant-key giant-krill giant-nib
      |giant-pen giant-pouch gilded-axe gilded-book gilded-boots gilded-coif gilded-cross gilded-hasta
      |gilded-key gilded-spade gilded-spear gilded-totem gnome-amulet gnome-cake gnome-scarf gnome-spice
      |gnomeball goat-horn goat-ribs goblin-book goblin-cake goblin-gifts goblin-mail goblin-mask goblin-skull
      |goblin-stew gold-amulet gold-bar gold-bowl gold-dust gold-helmet gold-leaf gold-locks gold-ore
      |gold-paint gold-ring gold-satchel gold-seal gold-tiara golden-apron golden-bowl golden-key golden-pot
      |golden-rings golden-tench golden-wool golem-primer golpar golpar-seed good-anthem gooey-note gorak-claws
      |gout-tuber goutweed graahk-fur graahk-legs graahk-top gracefish graceful-top grail-bell grain granite
      |granite-body granite-dust granite-helm granite-legs granite-maul granite-ring grape-barrel grape-seed
      |grapes grass-seed greyhound grid-note grim-robe grimy-golpar grimy-huasca grimy-kwuarm grimy-note
      |ground-ashes ground-cod ground-guam ground-kelp ground-tooth grubby-key grym-leaf guam-leaf guam-seed
      |guam-tar guam-vial guide-book guppy guthix-cape guthix-chaps guthix-cloak guthix-coif guthix-halo
      |guthix-mitre guthix-rest guthix-staff guthix-stole gypsum haddock haddock-eye halibut halibut-tail
      |hallowfell ham-boots ham-cloak ham-gloves ham-hood ham-joint ham-logo ham-robe ham-shirt hammer hand-fan
      |hand-mirror handkerchief hard-hat hard-leather harpoon harpoonfish harralander hat-eyepatch hay-sack
      |healer-hat healer-horn healer-icon healing-vial heavy-box heavy-casket heavy-frame hellcat hellpuppy
      |herb-box herb-sack herbi herby-tuft heron herring hespori-bark hespori-seed holos-powder honey
      |honey-locust hot-kettle house-keys huasca huasca-seed huberte huge-halibut huge-pearl hunter-cape
      |hunter-hood hunter-kit hunting-mix husky husky-puppy hydra-bones hydra-tail iasor-seed ice-arrows
      |ice-cooler ice-diamond ice-gloves ice-quartz icon-segment icosahedron icy-basalt icy-chest icy-jumper
      |icy-key ikkle-hydra imbued-heart imp-mask impling-jar infernal-axe infernal-eel infinity-hat
      |infinity-top infused-wand ink-bottle inky-paint inky-paper inky-quill insect-net intelligence
      |invitations iou irit-leaf irit-seed irit-tar ironman-helm ivory-comb jackal-bone jad-jumper jad-plush
      |jad-slippers jade jade-amulet jade-bolts jade-machete jade-ring jaguar-egg jaguar-fur jaguar-mask
      |jail-key jam jatoba-logs jerboa-tail jester-cape jester-hat jester-scarf jewel-shard jewels jogre-bone
      |jonas-mask journal-page jovkai-key jug jumbo-squid juniper-logs jute-fibre jute-seed karambwanji
      |karamthulhu katana kebab kebab-mix kebbit-bolts kebbit-claws kebbit-spike kebbit-teeth kebbity-tuft
      |kelda-hops kelda-seed kelda-stout kelp keris kettle key-print keys khali-brew kindling king-worm kitten
      |knapsack knife knife-blade kodai-potion kodai-wand korbal-herb kourend-map kronos-seed kruk-jr
      |kuhu-essence kurask-head kwuarm kwuarm-seed kyatt-fur kyatt-hat kyatt-legs kyatt-top labrador ladder-top
      |lamp lantadyme lantern-lens larch-logs larch-plank large-cog large-egg large-hat large-pouch large-rock
      |large-spade larupia-ear larupia-fur larupia-hat larupia-legs larupia-top lava-eel lava-nerve lava-rune
      |lava-scale law-nerve law-rune law-talisman law-tiara lazy-cat lead-bar lead-ore lean-snail leather
      |leather-body leather-cowl leaves leechfin left-boot leftovers lemon lemon-chunks lemon-slices lens-mould
      |letvek lever-handle library-note lift-manual light-beer light-box light-frame light-orb lightbearer lime
      |lime-chunks lime-slices limestone linen-yarn lion-toy liquid-honey lizardkicker loach loar-remains
      |lobster lobster-pot locator-orb lockpick locust-meat log-basket log-brace logs long-rope long-vine
      |longbow loot-key looting-bag lost-bag lovakite-bar lovakite-ore love-letter lumber-order lumber-patch
      |lunar-amulet lunar-bar lunar-boots lunar-cape lunar-glass lunar-gloves lunar-helm lunar-legs lunar-ore
      |lunar-ring lunar-signet lunar-staff lunar-torso lye-paste lynx-bone lyre machete mackerel maggot-egg
      |magic-beans magic-box magic-cape magic-dolmen magic-dust magic-egg magic-fang magic-glue magic-hood
      |magic-leaves magic-logs magic-mix magic-potion magic-roots magic-seed magic-shield magic-staff
      |magic-stock magic-stone magic-string magical-orb magma-helm magus-icon magus-ring manor-key manta-ray
      |manual map-piece map-scrap maple-leaves maple-logs maple-roots maple-seed maple-shield maple-stock
      |maple-syrup marble-block marigolds marlin marr-vial marrentill masori-body masori-chaps masori-mask
      |mastaba-key master-wand mature-cider max-cape max-hood maze-key meat-pie meat-pizza medium-cell
      |medium-cog medium-pouch metal-bar metal-key metal-sheet metal-spade meter milk-sample mime-boots
      |mime-gloves mime-legs mime-mask mime-top mimic minced-meat mind-core mind-helmet mind-nerve mind-rune
      |mind-shield mind-tiara mining-cape mining-hood mining-prop mining-tome minnow mint-cake mirror mist-rune
      |mith-grapple mixalot mixed-blast mixed-punch model-ship mogre-bone mogre-head mogre-mace molch-pearl
      |mole-claw molten-glass molten-sugar monkey-bar monkey-bones monkey-cage monkey-paw monkey-skin
      |monkey-skull monkey-tail monkfish monocle mooleta moon-key moonclan-hat mossy-key mottled-eel
      |mouldy-block mouldy-doll mourner-top mouse-toy mox-paste moxi mr-mcgroot mucky-note mud mud-pie mud-rune
      |muddy-key muddy-rock mulch mulled-pine muphin murky-potion murky-water musca-powder museum-map mushroom
      |mushroom-pie music-cape music-hood music-scroll music-sheet muspah-spike my-notes myre-snelm myrmel-key
      |mystery-box mystic-boots mystic-cards mystic-hat mystic-jewel naphtha-mix narwhal-horn narwhal-tusk
      |nasturtiums nature-nerve nature-rune nature-tiara nectar needle nest-box nest-hat nettle-tea nettles
      |new-key newcomer-map newspaper nexling nickel-ore nid nightshade nihil-dust nihil-horn nihil-shard noon
      |nose-peg noxifer noxifer-seed nuggets numbers-note nunchaku nurse-hat oak-leaves oak-logs oak-longbow
      |oak-plank oak-roots oak-sapling oak-seedling oak-shield oak-shortbow oak-stock obligator observations
      |ochre-snelm oculus-orb odd-key oddskull odium-ward ogre-arrow ogre-bellows ogre-bow ogre-relic ogre-ribs
      |ogre-tooth oil-can oil-lamp oil-lantern oily-cloth old-boot old-cog old-coin old-cup old-diary
      |old-journal old-key old-letter old-onion old-robe old-symbol old-tablet old-tooth old-wool old-writing
      |olive-oil olmlet omega-egg one-barrel onion onion-seed onyx onyx-amulet onyx-bolts onyx-key onyx-ring
      |opal opal-amulet opal-bolts opal-machete opal-ring orange orangefin orb orca-blubber orca-teeth
      |order-form orders-note orion ork-skull ornament ornate-boots ornate-cape ornate-helm ornate-knife
      |ornate-legs ornate-skull ornate-top osprey-beak ourg-bones oyster oyster-pearl package padded-spoon
      |paddlefish pages palm-leaf palm-sapling panning-tray pantaloons papaya-fruit papyrus partial-note
      |partyhat-set paste pastry-dough peace-treaty peach pearl-bolts penguin-mask pentamid pet-kraken pet-rock
      |pet-zilyana pheasant-egg pheasant-hat phoenix phren-bark picture picture-map pie-dish pie-shell
      |pigeon-cage pike pillar-coral pillar-frag pineapple pipe-ring pipe-section pirate-boots pirate-hat
      |pith-helmet pitta-bread pitta-dough pizza-base plain-pizza plank plank-sack plant-cure plunder plushy
      |poem poem-scroll portrait pot pot-lid potato potato-sack potato-seed potion-note pottery powerbox
      |prayer-book prayer-cape prayer-hood prayer-mix prayer-note preform present primed-bar prize-key
      |progress-hat prop-sword protest-note pufferfish pug pug-puppy pugel pulley-beam pumpkin pungent-pot
      |puppet-box pure-essence purplefin puzzle-box pyjama-top pyramid-top pyre-logs quest-lamp quetzal-feed
      |quetzin quicklime rabbit-bone rabbit-foot rabbit-mould rabbit-snare railing rain-bow rainbow-cape
      |rainbow-crab rainbow-fish raisins rake rake-handle rake-head ram-mask ram-skull ramrod ranarr-seed
      |ranarr-weed ranger-boots ranger-hat ranging-cape ranging-hood ranging-mix rapier rat-bone raurg-bones
      |ray-barbs recipe redberries redberry-pie redwood-logs reindeer-hat repair-kit repair-plank request-note
      |restore-mix reward-token right-boot ring-mould ritual-mulch rivets riyl-remains roast-frog roast-rabbit
      |robert-bust rock-cake rock-golem rock-hammer rock-pick rock-sample rocky rod-dust rod-mould roe
      |rogue-boots rogue-gloves rogue-kit rogue-mask rogue-top roll rolling-pin rondache rope rosemary
      |rotten-apple rotten-diary rotten-food rotten-meat royal-crown royal-decree rubber-tube rubium-geode ruby
      |ruby-amulet ruby-bolts ruby-ring ruined-guppy ruined-tetra runite-bar runite-bolts runite-limbs
      |runite-ore runner-boots runner-hat rusty-casket rusty-coin rusty-key rusty-locket rusty-sword sack-pack
      |sacred-eel sacred-oil sailing-cape sailing-hood salax-salt salmon saltpetre salve-amulet salve-shard
      |samoyed sand sandbag sandstone sandworms sandy-hand sandy-paint sanfew-serum santa-boots santa-gloves
      |santa-hat santa-jacket santa-mask santa-suit sapphire sapphire-key sardine saucepan saw sawdust
      |scarab-mould scarecrow scrap-paper scrapey-bark scroll-sack scrying-orb scurry sea-salt sea-shell
      |sea-turtle seagull-wing seal-fur sealed-vase searing-page seaweed secateurs secret-page seed-box
      |seed-dibber seed-pack seed-packets seercull seers-icon seers-ring seren-halo serpent-rope serrated-key
      |servery-dish servery-stew sextant shade-robe shadow-key shadow-sword shadum-key shale-tablet shaman-mask
      |shaman-robe shark shark-lure shark-paint sharp-knife shears shed-key sheep-feed shiba shiba-puppy
      |shiny-glass shiny-key shiny-pearl ship-ticket shoes short-note short-vine shortbow shrimps sickle-mould
      |sieve silk silver-bar silver-bolts silver-book silver-cup silver-dust silver-locks silver-ore
      |silver-paint silverlight silverware sinew sinister-key sink-plug sito-foil skavid-map skeletal-top
      |sketch skewer skewer-stick skis skotos skull-piece skull-staple slashed-book slate-tablet slayer-bell
      |slayer-cape slayer-hood slayer-ring slayer-tome sled sleeping-cap slimy-key slimy-tablet sluglings
      |small-cog small-pearl small-pick small-pouch smiths-boots smiths-tunic smoke-nerve smoke-powder
      |smoke-quartz smoke-rune smoker-fuel smol-heredit smolcano smooth-leaf snail-shell snake-basket
      |snake-charm snake-hide snake-mask snake-spine snake-weed snakeskin snapdragon snape-grass snow-globe
      |snowball snowman-ring soaked-page soda-ash soft-clay soggy-bread soiled-page sole solid-key soul-bearer
      |soul-cape soul-essence soul-journey soul-nerve soul-rune soul-shard soup sourhog-foot spade spade-handle
      |spade-head spaniel spanner spatula special-cake special-cup special-egg specimen-jar spell-scroll spice
      |spicy-sauce spicy-stew spicy-tomato spider-hat spider-snack spiked-boots spinach-roll spine spined-body
      |spined-boots spined-chaps spined-helm spiny-helmet spirit-seed split-log spooky-boots spooky-chair
      |spooky-egg spooky-hood spooky-robe spooky-skirt spork spotted-cape sprout-spy spyglass square-stone
      |squid-beak squid-paste sraracha staff stale-bread stamina-mix star-amulet star-bauble star-flower
      |star-shard stardust starter-bow starter-cape steam-nerve steam-rune stethoscope stew sticky-leaf
      |sticky-note stingray-fin stone-bowl stone-head stone-scarab stone-seal stony-basalt stormy-key
      |strange-book strange-box strange-icon strange-list strawberries strawberry strength-mix strong-cell
      |studded-body stuffed-dog sturdy-boots sugar sulphur summer-pie sunbeam-ale sunfire-rune sunspear
      |sunstone super-attack super-energy super-kebab supercompost suqah-hide suqah-tooth surge-potion
      |swamp-lizard swamp-paste swamp-tar swamp-weed sweet-herb sweetcorn sweetgrubs swift-blade swift-marlin
      |sword-pommel swordfish tackle-box tacks tailfeathers tailfin talbora tangleroot tankard tarromin
      |tarromin-tar tatty-note tatty-page te-salt tea-flask tea-leaves teacher-wand teak-leaves teak-logs
      |teak-plank teak-sapling teak-seed teak-stock teal-boots teal-gloves teal-hat teapot teddy teleorb
      |temple-coin temple-key tephra termites tern-beak tern-feather tetra the-dogsword the-stuff the-wardens
      |thick-dye thieving-bag thin-snail thread tiara tiara-mould tiger-toy tile timber-beam time-bubble
      |tin-cup tin-ore tinderbox tiny-fish tiny-net tiny-pearl tiny-tempor toad-batta toadflax tofu tokkul
      |tomato tomato-seed tomberries tongs toolkit top-hat topaz-amulet topaz-bolts topaz-ring torch torn-page
      |torstol torstol-seed totem touch-paper tower-key toxic-powder toy-cat toy-doll toy-mouse toy-ship
      |toy-soldier tracking-map translation trapdoor-key treasure-map treaty tree-bauble tree-skirt tree-top
      |trimmed-fur trinket-dust tristan-bust troll-bone troll-potion trolley trollweiss trout trowel
      |truth-serum tuna tuna-potato turoth-leg twigs twill-accord twisted-bow twisted-cane two-barrels
      |tyras-helm ultor-icon ultor-ring ultracompost umbral-coral umbral-frag uncooked-egg uncut-jade
      |uncut-onyx uncut-opal uncut-ruby uncut-zenyte undead-twigs unfired-bowl unfired-cup unfired-pot
      |unicorn-bone unicorn-horn unsired unusual-fish urt-salt used-folder valuables valve-wheel vampyre-book
      |vampyre-dust vanilla-pod varrock-cake vase vase-lid vault-key venator-bow venator-fang venator-icon
      |venator-ring venom-gland vial vile-ashes vine-flower vine-seed virtus-mask vitur-key voice-potion
      |void-orb void-seal voidwaker volatile-orb volcanic-ash vorki vulture-wing wampum-belt warm-gloves
      |warm-key warning-note warrior-helm warrior-icon warrior-ring washing-bowl washing-line wasp-dart
      |wasp-sting waste-gems watch water-block water-nerve water-orb water-rune water-tiara watering-can
      |watermelon waterskin wax waxwood-log weak-cell weapon-frame web-cloak weeds weird-gloop wester-fish
      |wester-lemon whale-bones whitefish wig wild-pie willow-logs willow-roots willow-seed willow-stock
      |wily-cat wine-labels wisp witch-boots witch-cape witch-hat witch-robes witch-top wizard-boots wizard-hat
      |woad-leaf woad-seed wolf-bone wolf-cloak wolf-mask wolf-whistle wolfbane wood-carving wooden-cat
      |wooden-disk wooden-spoon wooden-stock wool woolly-hat woolly-scarf worm-batta worm-hole worms
      |worn-journal wrath-nerve wrath-rune wrath-tiara wrench wyrm-bones wyvern-bones xerician-hat xerician-top
      |yami yellowfin yew-leaves yew-logs yew-longbow yew-roots yew-sapling yew-seed yew-seedling yew-shield
      |yew-shortbow yew-stock yommi-totem yorkie yorkie-puppy youngllef zamorak-brew zamorak-cape zamorak-coif
      |zamorak-halo zamorak-hilt zamorak-mix zaryte-bow zenyte zenyte-ring zenyte-shard zogre-bone zombie-axe
      |zombie-bone zombie-boots zombie-head zombie-mask zombie-shirt""".stripMargin.split("\\s+").toVector
}
