# ss.py --- Simple Static site generator

## Commentary:

## ToDo:

# [ ] Fix `./pub/{sub}` (error at line 139) not being created
# automatically

## Code:

__author__ = "Heinrich van Tol Taver"
__version__ = "0.0.5"

import argparse
import gzip
import logging
import os
import shutil

if __name__ == "__main__":
    parser = argparse.ArgumentParser(
        prog="Simple Static",
        description="My own static site generator.")

    parser.add_argument("--pub", "-p", help="overrides default ./pub/ output folder.")
    parser.add_argument("--compress", "-c", help="compresses files with gzip.", action="store_true")
    parser.add_argument("--verbose", "-v", action="store_true")

    args = parser.parse_args()

    logging.basicConfig(
        level=logging.DEBUG if args.verbose else logging.INFO,
        format="%(levelname)-5s: %(message)s"
    )

    logging.info("Starting Simple Static site generator...")

    dir_src = "./src"
    dir_pub = args.pub or "./pub/"

    logging.debug(f"dir_src: {dir_src}")
    logging.debug(f"dir_pub: {dir_pub}")

    subdomains = []

    with os.scandir(dir_src) as src:
        for sub in src:
            subdomains.append(sub.name)

    logging.debug(f"subdomains: {subdomains}")

    for sub in subdomains:
        logging.info(f"{sub}: Building...")

        template = open(f"{dir_src}/{sub}/templates/default.html")

        logging.debug(f"{sub} template: {template}")

        main_indent = 0

        for line in template:
            try:
                if line.index("%MAIN"):
                    main_indent = line.index("%MAIN")
            except:
                continue

            logging.debug(f"{sub} template main_indent: {main_indent}")

        template.seek(0)

        pages = []

        for path, dirs, files in os.walk(f"{dir_src}/{sub}/pages"):
            for f in files:
                pages.append(f"{path}/{f}")

        logging.debug(f"{sub} pages: {pages}")

        for page in pages:
            dest_file = page.replace(f"./src/{sub}/pages/", "")
            dest_dir = "/".join(dest_file.split("/")[:-1])

            logging.debug(f"{sub} {dest_file} dest_file: {dest_file}")
            logging.debug(f"{sub} {dest_file} dest_dir: {dest_dir}")

            if dest_dir != "":
                try:
                    os.makedirs(f"{dir_pub}{sub}/{dest_dir}")
                except:
                    pass

            if (os.path.isdir(page)):
                continue

            if (not page.endswith(".html") and os.path.isfile(page)):
                logging.debug(f"{sub} {dest_file}: Copying to {dir_pub}{sub}/{dest_file}")

                shutil.copyfile(page, f"{dir_pub}{sub}/{dest_file}")

                if args.compress:
                    logging.debug(f"{sub} {dest_file}: Compressing...")

                    with open(f"{dir_pub}{sub}/{dest_file}", "rb") as f_in:
                        with gzip.open(f"{dir_pub}{sub}/{dest_file}.gz", "wb") as f_out:
                            shutil.copyfileobj(f_in, f_out)

                continue

            # TODO: think about the mechanism another time. The idea
            #       here is to grab the main domain's legal stuff and
            #       just copy it into the subdomain
            has_legal = False
            with open(page) as p:
                logging.info(f"{sub} {dest_file}: Building...")

                main_header = {}
                main_data = ""

                header_reading = True
                data_index = 0

                for index, line in enumerate(p):
                    if header_reading == True:
                        if line.startswith("  -->"):
                            header_reading = False
                            data_index = index + 2 # contabiliza a linha vazia
                        else:
                            try:
                                key_value = line.split(":")
                                main_header[key_value[0].strip().upper()] = key_value[1].strip()
                            except:
                                continue
                    else:
                        if index < data_index:
                            continue
                        elif index == data_index:
                            main_data += line.rstrip()
                        else:
                            main_data += f"\n{' ' * main_indent}{line.rstrip()}"

                logging.debug(f"{sub} {dest_file} main_header: {main_header}")
                logging.debug(f"{sub} {dest_file} main_data: {main_data}")

                with open(f"{dir_pub}{sub}/{dest_file}", "w") as out:
                    out_data = template.read()

                    out_data = out_data.replace("%MAIN", main_data)

                    for key in main_header:
                        out_data = out_data.replace(f"%{key}", main_header[key])

                    for line in out_data.split("\n"):
                        try:
                            # if dest_file.split("/")[0] in line:
                            #     out_data = out_data.replace(line, line.replace("%CURRENT-PAGE", "header__link_current"))
                            # else:
                            #     out_data = out_data.replace(line, line.replace("%CURRENT-PAGE", ""))

                            if dest_file == "index.html" and 'href="/"' in line:
                                out_data = out_data.replace(line, line.replace("%CURRENT-PAGE", "page-header__link_current"))
                            elif dest_file.split("/")[0] in line:
                                out_data = out_data.replace(line, line.replace("%CURRENT-PAGE", "page-header__link_current"))
                            else:
                                out_data = out_data.replace(line, line.replace("%CURRENT-PAGE", ""))

                        except:
                            continue

                    out.write(out_data)

                if args.compress:
                    logging.info(f"{sub} {dest_file}: Compressing...")

                    with open(f"{dir_pub}{sub}/{dest_file}", "rb") as f_in:
                        with gzip.open(f"{dir_pub}{sub}/{dest_file}.gz", "wb") as f_out:
                            shutil.copyfileobj(f_in, f_out)

                template.seek(0)

        logging.info(f"{sub}: Done")

    template.close()

# ss.py ends here
