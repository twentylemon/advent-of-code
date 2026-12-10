package org.lemon.advent.year2022

private object Day07:

  def listFiles(lines: Iterator[String]): Map[List[String], Int] =
    val (_, files) = lines.foldLeft((List.empty[String], Map.empty[List[String], Int])) { case ((cwd, files), line) =>
      line match
        case "$ cd .." => (cwd.tail, files)
        case "$ cd /" => (Nil, files)
        case s"$$ cd $dir" => (dir :: cwd, files)
        case "$ ls" | s"dir $_" => (cwd, files)
        case s"$size $name" => (cwd, files.updated(name :: cwd, size.toInt))
    }
    files

  def directorySizes(input: String) = listFiles(input.linesIterator).toSeq
    .flatMap((path, size) => path.tails.drop(1).map(_ -> size))
    .groupMapReduce(_._1)(_._2)(_ + _)

  def part1(input: String) =
    directorySizes(input).values
      .filter(_ <= 100000)
      .sum

  def part2(input: String) =
    val total = 70000000
    val required = 30000000
    val sizes = directorySizes(input)
    val unused = total - sizes(Nil)
    val needToIce = required - unused
    sizes.values
      .filter(_ >= needToIce)
      .min
